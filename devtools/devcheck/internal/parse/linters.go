package parse

import (
	"encoding/json"
	"fmt"
	"strings"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
)

func parseLinter(in Input) ([]profile.Diagnostic, bool) {
	switch in.ParserName {
	case "golangci-lint":
		return tryJSONPayloads(in, parseGolangci), true
	case "unnecessary-interface-assertion-linter":
		return tryJSONPayloads(in, parseUnnecessaryIfaceAssertion), true
	case "ruff":
		return tryJSONPayloads(in, parseRuff), true
	case "eslint":
		return tryJSONPayloads(in, parseEslint), true
	case "biome":
		return tryJSONPayloads(in, parseBiome), true
	case "shellcheck":
		return tryJSONPayloads(in, parseShellcheck), true
	case "buf":
		return tryJSONPayloads(in, parseBuf), true
	case "cargo-clippy":
		return tryJSONPayloads(in, parseCargoClippy), true
	default:
		return nil, false
	}
}

func tryJSONPayloads(in Input, fn func(string) []profile.Diagnostic) []profile.Diagnostic {
	for _, payload := range jsonPayloads(in) {
		if diags := fn(payload); len(diags) > 0 {
			return diags
		}
	}
	return nil
}

type golangciReport struct {
	Issues []golangciIssue `json:"Issues"` //nolint:tagliatelle // External golangci-lint JSON schema.
}

type golangciIssue struct {
	FromLinter string      `json:"FromLinter"` //nolint:tagliatelle // External golangci-lint JSON schema.
	Text       string      `json:"Text"`       //nolint:tagliatelle // External golangci-lint JSON schema.
	Severity   string      `json:"Severity"`   //nolint:tagliatelle // External golangci-lint JSON schema.
	Pos        golangciPos `json:"Pos"`        //nolint:tagliatelle // External golangci-lint JSON schema.
}

type golangciPos struct {
	Filename string `json:"Filename"` //nolint:tagliatelle // External golangci-lint JSON schema.
	Line     int    `json:"Line"`     //nolint:tagliatelle // External golangci-lint JSON schema.
	Column   int    `json:"Column"`   //nolint:tagliatelle // External golangci-lint JSON schema.
}

func parseGolangci(payload string) []profile.Diagnostic {
	var report golangciReport
	if !decodeJSONFrom(payload, '{', &report) || len(report.Issues) == 0 {
		return nil
	}
	diags := make([]profile.Diagnostic, 0, len(report.Issues))
	for _, item := range report.Issues {
		diags = append(diags, profile.Diagnostic{
			Kind:     profile.DiagnosticLint,
			Tool:     "golangci-lint",
			File:     item.Pos.Filename,
			Line:     item.Pos.Line,
			Col:      item.Pos.Column,
			Code:     item.FromLinter,
			Severity: parseSeverity(item.Severity),
			Message:  item.Text,
		})
	}
	return diags
}

type ifaceAssertionIssue struct {
	FilePath string `json:"filePath"`
	Line     int    `json:"line"`
	Column   int    `json:"column"`
	Severity string `json:"severity"`
	Message  string `json:"message"`
	ToolName string `json:"toolName"`
}

func parseUnnecessaryIfaceAssertion(payload string) []profile.Diagnostic {
	var items []ifaceAssertionIssue
	if !decodeJSONFrom(payload, '[', &items) || len(items) == 0 {
		return nil
	}
	diags := make([]profile.Diagnostic, 0, len(items))
	for _, item := range items {
		tool := item.ToolName
		if tool == "" {
			tool = "unnecessary-interface-assertion-linter"
		}
		diags = append(diags, profile.Diagnostic{
			Kind:     profile.DiagnosticLint,
			Tool:     tool,
			File:     item.FilePath,
			Line:     item.Line,
			Col:      item.Column,
			Severity: parseSeverity(item.Severity),
			Message:  item.Message,
		})
	}
	return diags
}

type ruffIssue struct {
	Code        string    `json:"code"`
	Message     string    `json:"message"`
	Filename    string    `json:"filename"`
	Severity    string    `json:"severity"`
	Location    ruffPoint `json:"location"`
	EndLocation ruffPoint `json:"end_location"` //nolint:tagliatelle // External ruff JSON schema.
}

type ruffPoint struct {
	Row    int `json:"row"`
	Column int `json:"column"`
}

func parseRuff(payload string) []profile.Diagnostic {
	var items []ruffIssue
	if !decodeJSONFrom(payload, '[', &items) || len(items) == 0 {
		return nil
	}
	diags := make([]profile.Diagnostic, 0, len(items))
	for _, item := range items {
		diags = append(diags, profile.Diagnostic{
			Kind:     profile.DiagnosticLint,
			Tool:     "ruff",
			File:     item.Filename,
			Line:     item.Location.Row,
			Col:      item.Location.Column,
			EndLine:  item.EndLocation.Row,
			EndCol:   item.EndLocation.Column,
			Code:     item.Code,
			Severity: parseSeverity(item.Severity),
			Message:  item.Message,
		})
	}
	return diags
}

type eslintFileReport struct {
	FilePath string          `json:"filePath"`
	Messages []eslintMessage `json:"messages"`
}

type eslintMessage struct {
	RuleID    string `json:"ruleId"`
	Severity  int    `json:"severity"`
	Message   string `json:"message"`
	Line      int    `json:"line"`
	Column    int    `json:"column"`
	EndLine   int    `json:"endLine"`
	EndColumn int    `json:"endColumn"`
}

func parseEslint(payload string) []profile.Diagnostic {
	var reports []eslintFileReport
	if !decodeJSONFrom(payload, '[', &reports) || len(reports) == 0 {
		return nil
	}
	var diags []profile.Diagnostic
	for _, fileReport := range reports {
		for _, msg := range fileReport.Messages {
			if msg.Message == "" {
				continue
			}
			sev := profile.SeverityError
			if msg.Severity == 1 {
				sev = profile.SeverityWarning
			}
			diags = append(diags, profile.Diagnostic{
				Kind:     profile.DiagnosticLint,
				Tool:     "eslint",
				File:     fileReport.FilePath,
				Line:     msg.Line,
				Col:      msg.Column,
				EndLine:  msg.EndLine,
				EndCol:   msg.EndColumn,
				Code:     msg.RuleID,
				Severity: sev,
				Message:  msg.Message,
			})
		}
	}
	return diags
}

type biomeReport struct {
	Diagnostics []biomeDiagnostic `json:"diagnostics"`
}

type biomeDiagnostic struct {
	Severity    string          `json:"severity"`
	Description string          `json:"description"`
	Message     json.RawMessage `json:"message"`
	Category    string          `json:"category"`
	Location    biomeLocation   `json:"location"`
}

type biomeLocation struct {
	Path  json.RawMessage `json:"path"`
	Start biomePoint      `json:"start"`
	End   biomePoint      `json:"end"`
}

type biomePoint struct {
	Line   int `json:"line"`
	Column int `json:"column"`
}

func parseBiome(payload string) []profile.Diagnostic {
	var report biomeReport
	if !decodeJSONFrom(payload, '{', &report) || len(report.Diagnostics) == 0 {
		return nil
	}
	diags := make([]profile.Diagnostic, 0, len(report.Diagnostics))
	for _, diag := range report.Diagnostics {
		msg := biomeMessage(diag.Message, diag.Description)
		if msg == "" {
			continue
		}
		file := biomePath(diag.Location.Path)
		if file == "" {
			file = "."
		}
		diags = append(diags, profile.Diagnostic{
			Kind:     profile.DiagnosticLint,
			Tool:     "biome",
			File:     file,
			Line:     diag.Location.Start.Line,
			Col:      diag.Location.Start.Column,
			EndLine:  diag.Location.End.Line,
			EndCol:   diag.Location.End.Column,
			Code:     diag.Category,
			Severity: parseSeverity(diag.Severity),
			Message:  msg,
		})
	}
	return diags
}

func biomePath(raw json.RawMessage) string {
	if len(raw) == 0 {
		return ""
	}
	var s string
	if json.Unmarshal(raw, &s) == nil {
		return s
	}
	var obj struct {
		File string `json:"file"`
	}
	if json.Unmarshal(raw, &obj) == nil {
		return obj.File
	}
	return ""
}

func biomeMessage(raw json.RawMessage, fallback string) string {
	if len(raw) > 0 {
		var s string
		if json.Unmarshal(raw, &s) == nil && strings.TrimSpace(s) != "" {
			return s
		}
		var parts []struct {
			Content string `json:"content"`
		}
		if json.Unmarshal(raw, &parts) == nil {
			var b strings.Builder
			for _, p := range parts {
				b.WriteString(p.Content)
			}
			if strings.TrimSpace(b.String()) != "" {
				return b.String()
			}
		}
	}
	return fallback
}

type shellcheckIssue struct {
	File      string `json:"file"`
	Line      int    `json:"line"`
	EndLine   int    `json:"endLine"`
	Column    int    `json:"column"`
	EndColumn int    `json:"endColumn"`
	Level     string `json:"level"`
	Code      int    `json:"code"`
	Message   string `json:"message"`
}

func parseShellcheck(payload string) []profile.Diagnostic {
	var items []shellcheckIssue
	if !decodeJSONFrom(payload, '[', &items) || len(items) == 0 {
		return nil
	}
	diags := make([]profile.Diagnostic, 0, len(items))
	for _, item := range items {
		code := ""
		if item.Code > 0 {
			code = fmt.Sprintf("SC%d", item.Code)
		}
		diags = append(diags, profile.Diagnostic{
			Kind:     profile.DiagnosticLint,
			Tool:     "shellcheck",
			File:     item.File,
			Line:     item.Line,
			Col:      item.Column,
			EndLine:  item.EndLine,
			EndCol:   item.EndColumn,
			Code:     code,
			Severity: parseSeverity(item.Level),
			Message:  item.Message,
		})
	}
	return diags
}

type bufIssue struct {
	Path        string `json:"path"`
	StartLine   int    `json:"start_line"`   //nolint:tagliatelle // External buf JSON schema.
	StartColumn int    `json:"start_column"` //nolint:tagliatelle // External buf JSON schema.
	EndLine     int    `json:"end_line"`     //nolint:tagliatelle // External buf JSON schema.
	EndColumn   int    `json:"end_column"`   //nolint:tagliatelle // External buf JSON schema.
	Type        string `json:"type"`
	Message     string `json:"message"`
}

func parseBuf(payload string) []profile.Diagnostic {
	var diags []profile.Diagnostic
	for _, raw := range strings.Split(payload, "\n") {
		line := strings.TrimSpace(raw)
		if !strings.HasPrefix(line, "{") {
			continue
		}
		var item bufIssue
		if json.Unmarshal([]byte(line), &item) != nil {
			continue
		}
		if item.Path == "" || item.Message == "" {
			continue
		}
		diags = append(diags, profile.Diagnostic{
			Kind:     profile.DiagnosticLint,
			Tool:     "buf",
			File:     item.Path,
			Line:     item.StartLine,
			Col:      item.StartColumn,
			EndLine:  item.EndLine,
			EndCol:   item.EndColumn,
			Code:     item.Type,
			Severity: profile.SeverityError,
			Message:  item.Message,
		})
	}
	return diags
}

type cargoMessageEvent struct {
	Reason  string       `json:"reason"`
	Message cargoMessage `json:"message"`
}

type cargoMessage struct {
	Message string         `json:"message"`
	Code    *cargoCode     `json:"code"`
	Level   string         `json:"level"`
	Spans   []cargoMsgSpan `json:"spans"`
}

type cargoCode struct {
	Code string `json:"code"`
}

type cargoMsgSpan struct {
	FileName    string `json:"file_name"`    //nolint:tagliatelle // External cargo JSON schema.
	LineStart   int    `json:"line_start"`   //nolint:tagliatelle // External cargo JSON schema.
	LineEnd     int    `json:"line_end"`     //nolint:tagliatelle // External cargo JSON schema.
	ColumnStart int    `json:"column_start"` //nolint:tagliatelle // External cargo JSON schema.
	ColumnEnd   int    `json:"column_end"`   //nolint:tagliatelle // External cargo JSON schema.
	IsPrimary   bool   `json:"is_primary"`   //nolint:tagliatelle // External cargo JSON schema.
}

func parseCargoClippy(payload string) []profile.Diagnostic {
	var diags []profile.Diagnostic
	for _, raw := range strings.Split(payload, "\n") {
		line := strings.TrimSpace(raw)
		if !strings.HasPrefix(line, "{") {
			continue
		}
		var ev cargoMessageEvent
		if json.Unmarshal([]byte(line), &ev) != nil || ev.Reason != "compiler-message" {
			continue
		}
		if len(ev.Message.Spans) == 0 || ev.Message.Message == "" {
			continue
		}
		span := primaryCargoSpan(ev.Message.Spans)
		code := ""
		if ev.Message.Code != nil {
			code = ev.Message.Code.Code
		}
		diags = append(diags, profile.Diagnostic{
			Kind:     profile.DiagnosticLint,
			Tool:     "cargo-clippy",
			File:     span.FileName,
			Line:     span.LineStart,
			Col:      span.ColumnStart,
			EndLine:  span.LineEnd,
			EndCol:   span.ColumnEnd,
			Code:     code,
			Severity: parseCargoLevel(ev.Message.Level),
			Message:  ev.Message.Message,
		})
	}
	return diags
}

func primaryCargoSpan(spans []cargoMsgSpan) cargoMsgSpan {
	for _, s := range spans {
		if s.IsPrimary {
			return s
		}
	}
	return spans[0]
}

func parseCargoLevel(level string) profile.Severity {
	lower := strings.ToLower(strings.TrimSpace(level))
	if strings.HasPrefix(lower, "error") {
		return profile.SeverityError
	}
	return parseSeverity(lower)
}
