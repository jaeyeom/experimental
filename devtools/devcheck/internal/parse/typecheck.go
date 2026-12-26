package parse

import (
	"regexp"
	"strconv"
	"strings"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
)

var (
	goDiagRe      = regexp.MustCompile(`^\s*(.+?\.go):(\d+)(?::(\d+))?:\s+(.+)$`)
	tscParenRe    = regexp.MustCompile(`^\s*(.+?)\((\d+),(\d+)\):\s+(error|warning)\s+(TS\d+):\s+(.+)$`)
	tscPrettyRe   = regexp.MustCompile(`^\s*(.+?):(\d+):(\d+)\s+-\s+(error|warning)\s+(TS\d+):\s+(.+)$`)
	mypyDiagRe    = regexp.MustCompile(`^\s*(.+?):(\d+)(?::(\d+))?:\s+(error|warning|note):\s+(.+?)(?:\s+\[([A-Za-z0-9_-]+)\])?$`)
	pyrightLineRe = regexp.MustCompile(`^\s*(.+?):(\d+):(\d+)\s+-\s+(error|warning|information):\s+(.+?)(?:\s+\(([A-Za-z0-9_-]+)\))?$`)
	tyInlineRe    = regexp.MustCompile(`^\s*(.+?):(\d+)(?::(\d+))?:\s+(error|warning|info)(?:\[([A-Za-z0-9_.:-]+)\])?:?\s+(.+)$`)
	tyHeaderRe    = regexp.MustCompile(`^\s*(error|warning|info)(?:\[([A-Za-z0-9_.:-]+)\])?:\s+(.+)$`)
	tyLocationRe  = regexp.MustCompile(`^\s*-->\s+(.+?):(\d+)(?::(\d+))?\s*$`)
)

func parseTypecheck(in Input) ([]profile.Diagnostic, bool) {
	switch in.ParserName {
	case "go-vet":
		kind := in.Kind
		if kind == "" {
			kind = profile.DiagnosticLint
		}
		return parseGoCompilerLines(combineOutput(in.Stdout, in.Stderr), "go-vet", kind), true
	case "go-build":
		return parseGoCompilerLines(combineOutput(in.Stdout, in.Stderr), "go-build", profile.DiagnosticTypecheck), true
	case "tsc":
		return parseTSC(combineOutput(in.Stdout, in.Stderr)), true
	case "mypy":
		return parseMypy(combineOutput(in.Stdout, in.Stderr)), true
	case "pyright":
		return parsePyright(in), true
	case "ty":
		return parseTy(in), true
	default:
		return nil, false
	}
}

func parseGoCompilerLines(output, tool string, kind profile.DiagnosticKind) []profile.Diagnostic {
	var diags []profile.Diagnostic
	for _, raw := range strings.Split(output, "\n") {
		m := goDiagRe.FindStringSubmatch(raw)
		if m == nil {
			continue
		}
		diags = append(diags, profile.Diagnostic{
			Kind:     kind,
			Tool:     tool,
			File:     m[1],
			Line:     atoiZero(m[2]),
			Col:      atoiZero(m[3]),
			Severity: profile.SeverityError,
			Message:  m[4],
		})
	}
	return diags
}

func parseTSC(output string) []profile.Diagnostic {
	var diags []profile.Diagnostic
	for _, raw := range strings.Split(output, "\n") {
		m := tscParenRe.FindStringSubmatch(raw)
		if m == nil {
			m = tscPrettyRe.FindStringSubmatch(raw)
		}
		if m == nil {
			continue
		}
		diags = append(diags, profile.Diagnostic{
			Kind:     profile.DiagnosticTypecheck,
			Tool:     "tsc",
			File:     m[1],
			Line:     atoiZero(m[2]),
			Col:      atoiZero(m[3]),
			Code:     m[5],
			Severity: parseSeverity(m[4]),
			Message:  m[6],
		})
	}
	return diags
}

func parseMypy(output string) []profile.Diagnostic {
	var diags []profile.Diagnostic
	for _, raw := range strings.Split(output, "\n") {
		m := mypyDiagRe.FindStringSubmatch(raw)
		if m == nil {
			continue
		}
		diags = append(diags, profile.Diagnostic{
			Kind:     profile.DiagnosticTypecheck,
			Tool:     "mypy",
			File:     m[1],
			Line:     atoiZero(m[2]),
			Col:      atoiZero(m[3]),
			Code:     m[6],
			Severity: parseSeverity(m[4]),
			Message:  m[5],
		})
	}
	return diags
}

type pyrightReport struct {
	GeneralDiagnostics []pyrightDiagnostic `json:"generalDiagnostics"`
}

type pyrightDiagnostic struct {
	File     string        `json:"file"`
	Severity string        `json:"severity"`
	Message  string        `json:"message"`
	Rule     string        `json:"rule"`
	Range    *pyrightRange `json:"range"`
}

type pyrightRange struct {
	Start pyrightPos `json:"start"`
	End   pyrightPos `json:"end"`
}

type pyrightPos struct {
	Line      int `json:"line"`
	Character int `json:"character"`
}

func parsePyright(in Input) []profile.Diagnostic {
	if diags := tryJSONPayloads(in, parsePyrightJSON); len(diags) > 0 {
		return diags
	}
	return parsePyrightLines(combineOutput(in.Stdout, in.Stderr), "pyright")
}

func parsePyrightJSON(payload string) []profile.Diagnostic {
	var report pyrightReport
	if !decodeJSONFrom(payload, '{', &report) || len(report.GeneralDiagnostics) == 0 {
		return nil
	}
	diags := make([]profile.Diagnostic, 0, len(report.GeneralDiagnostics))
	for _, item := range report.GeneralDiagnostics {
		d := profile.Diagnostic{
			Kind:     profile.DiagnosticTypecheck,
			Tool:     "pyright",
			File:     item.File,
			Code:     item.Rule,
			Severity: parseSeverity(item.Severity),
			Message:  item.Message,
		}
		if item.Range != nil {
			d.Line = item.Range.Start.Line + 1
			d.Col = item.Range.Start.Character + 1
			d.EndLine = item.Range.End.Line + 1
			d.EndCol = item.Range.End.Character + 1
		}
		diags = append(diags, d)
	}
	return diags
}

func parsePyrightLines(output, tool string) []profile.Diagnostic {
	var diags []profile.Diagnostic
	for _, raw := range strings.Split(output, "\n") {
		m := pyrightLineRe.FindStringSubmatch(raw)
		if m == nil {
			continue
		}
		diags = append(diags, profile.Diagnostic{
			Kind:     profile.DiagnosticTypecheck,
			Tool:     tool,
			File:     m[1],
			Line:     atoiZero(m[2]),
			Col:      atoiZero(m[3]),
			Code:     m[6],
			Severity: parseSeverity(m[4]),
			Message:  m[5],
		})
	}
	return diags
}

type tyGitLabIssue struct {
	Description string `json:"description"`
	CheckName   string `json:"check_name"` //nolint:tagliatelle // External GitLab/ty JSON schema.
	Severity    string `json:"severity"`
	Location    struct {
		Path  string `json:"path"`
		Lines struct {
			Begin int `json:"begin"`
		} `json:"lines"`
	} `json:"location"`
}

func parseTy(in Input) []profile.Diagnostic {
	if diags := tryJSONPayloads(in, parseTyJSON); len(diags) > 0 {
		return diags
	}
	output := combineOutput(in.Stdout, in.Stderr)
	if diags := parseTyLines(output); len(diags) > 0 {
		return diags
	}
	return parsePyrightLines(output, "ty")
}

func parseTyJSON(payload string) []profile.Diagnostic {
	var items []tyGitLabIssue
	if !decodeJSONFrom(payload, '[', &items) || len(items) == 0 {
		return nil
	}
	var diags []profile.Diagnostic
	for _, item := range items {
		if item.Location.Path == "" || item.Description == "" {
			continue
		}
		diags = append(diags, profile.Diagnostic{
			Kind:     profile.DiagnosticTypecheck,
			Tool:     "ty",
			File:     item.Location.Path,
			Line:     item.Location.Lines.Begin,
			Code:     item.CheckName,
			Severity: parseSeverity(item.Severity),
			Message:  item.Description,
		})
	}
	return diags
}

func parseTyLines(output string) []profile.Diagnostic {
	var diags []profile.Diagnostic
	var pending *profile.Diagnostic
	for _, raw := range strings.Split(output, "\n") {
		if m := tyLocationRe.FindStringSubmatch(raw); m != nil && pending != nil {
			pending.File = m[1]
			pending.Line = atoiZero(m[2])
			pending.Col = atoiZero(m[3])
			diags = append(diags, *pending)
			pending = nil
			continue
		}
		if m := tyInlineRe.FindStringSubmatch(raw); m != nil {
			diags = append(diags, profile.Diagnostic{
				Kind:     profile.DiagnosticTypecheck,
				Tool:     "ty",
				File:     m[1],
				Line:     atoiZero(m[2]),
				Col:      atoiZero(m[3]),
				Code:     m[5],
				Severity: parseSeverity(m[4]),
				Message:  m[6],
			})
			pending = nil
			continue
		}
		if m := tyHeaderRe.FindStringSubmatch(raw); m != nil {
			pending = &profile.Diagnostic{
				Kind:     profile.DiagnosticTypecheck,
				Tool:     "ty",
				Code:     m[2],
				Severity: parseSeverity(m[1]),
				Message:  m[3],
			}
		}
	}
	return diags
}

func atoiZero(raw string) int {
	if raw == "" {
		return 0
	}
	n, err := strconv.Atoi(raw)
	if err != nil {
		return 0
	}
	return n
}
