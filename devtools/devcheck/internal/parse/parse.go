// Package parse converts raw output from linters, typecheckers, test runners,
// and formatters into normalized profile.Diagnostic values and smart failure excerpts.
package parse

import (
	"encoding/json"
	"regexp"
	"strings"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
)

var ansiEscapeRe = regexp.MustCompile(`\x1b\[[0-9;?]*[ -/]*[@-~]`)

// Input supplies raw command output and step metadata to Parse.
type Input struct {
	ParserName string
	Tool       string
	Unit       string
	Kind       profile.DiagnosticKind
	Stdout     string
	Stderr     string
}

// Parse runs the named structured parser on in and returns normalized diagnostics.
// It returns nil if the parser is unknown, the output is malformed, or no
// structured diagnostics could be parsed.
func Parse(in Input) []profile.Diagnostic {
	if in.ParserName == "" {
		return nil
	}
	var diags []profile.Diagnostic
	if d, ok := parseLinter(in); ok {
		diags = d
	} else if d, ok := parseTypecheck(in); ok {
		diags = d
	} else if d, ok := parseTest(in); ok {
		diags = d
	} else if in.ParserName == "format-files" {
		diags = parseFormatFiles(in)
	} else {
		return nil
	}
	return finalizeDiagnostics(diags, in.Unit)
}

func finalizeDiagnostics(diags []profile.Diagnostic, unit string) []profile.Diagnostic {
	if len(diags) == 0 {
		return nil
	}
	out := make([]profile.Diagnostic, 0, len(diags))
	for _, d := range diags {
		d.File = strings.TrimSpace(d.File)
		d.TestName = strings.TrimSpace(d.TestName)
		d.Message = strings.TrimSpace(stripANSI(d.Message))
		d.Code = strings.TrimSpace(d.Code)
		if d.Unit == "" {
			d.Unit = unit
		}
		if d.File == "" && d.TestName == "" {
			continue
		}
		if d.Message == "" {
			continue
		}
		if !d.Severity.Valid() {
			d.Severity = profile.SeverityError
		}
		clampPositions(&d)
		out = append(out, d)
	}
	if len(out) == 0 {
		return nil
	}
	return out
}

func clampPositions(d *profile.Diagnostic) {
	if d.Line < 0 {
		d.Line = 0
	}
	if d.Col < 0 {
		d.Col = 0
	}
	if d.EndLine < 0 || (d.EndLine > 0 && d.EndLine < d.Line) {
		d.EndLine = 0
		d.EndCol = 0
		return
	}
	if d.EndCol < 0 || (d.EndLine == d.Line && d.EndCol > 0 && d.EndCol < d.Col) {
		d.EndCol = 0
	}
}

func stripANSI(s string) string {
	if !strings.ContainsRune(s, '\x1b') {
		return s
	}
	return ansiEscapeRe.ReplaceAllString(s, "")
}

func combineOutput(stdout, stderr string) string {
	out := strings.TrimSpace(stripANSI(stdout))
	errOut := strings.TrimSpace(stripANSI(stderr))
	switch {
	case out != "" && errOut != "":
		return out + "\n" + errOut
	case errOut != "":
		return errOut
	default:
		return out
	}
}

func parseSeverity(raw string) profile.Severity {
	switch strings.ToLower(strings.TrimSpace(raw)) {
	case "warning", "warn":
		return profile.SeverityWarning
	case "info", "information", "note", "help":
		return profile.SeverityInfo
	case "hint", "style":
		return profile.SeverityHint
	default:
		return profile.SeverityError
	}
}

func jsonPayloads(in Input) []string {
	var out []string
	if strings.TrimSpace(in.Stdout) != "" {
		out = append(out, stripANSI(in.Stdout))
	}
	if strings.TrimSpace(in.Stderr) != "" {
		out = append(out, stripANSI(in.Stderr))
	}
	return out
}

// decodeJSONFrom attempts to decode a JSON value starting with startChar,
// skipping prefixed non-JSON banner lines (including bracketed log prefixes).
func decodeJSONFrom(payload string, startChar byte, dst any) bool {
	candidates := jsonStartCandidates(payload, startChar, 20)
	for _, idx := range candidates {
		dec := json.NewDecoder(strings.NewReader(payload[idx:]))
		if dec.Decode(dst) == nil {
			return true
		}
	}
	return false
}

func jsonStartCandidates(payload string, startChar byte, limit int) []int {
	var out []int
	first := strings.IndexByte(payload, startChar)
	if first < 0 {
		return nil
	}
	atLineStart := true
	for i := 0; i < len(payload) && len(out) < limit; i++ {
		c := payload[i]
		if c == '\n' {
			atLineStart = true
			continue
		}
		if c == startChar && atLineStart {
			out = append(out, i)
			atLineStart = false
			continue
		}
		if c != ' ' && c != '\t' && c != '\r' {
			atLineStart = false
		}
	}
	if len(out) == 0 {
		out = append(out, first)
	}
	return out
}
