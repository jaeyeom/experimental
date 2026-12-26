package parse

import (
	"strings"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
)

func parseFormatFiles(in Input) []profile.Diagnostic {
	tool := in.Tool
	if tool == "" {
		tool = "format-files"
	}
	var diags []profile.Diagnostic
	for _, raw := range strings.Split(stripANSI(in.Stdout), "\n") {
		file := strings.TrimSpace(raw)
		if file == "" {
			continue
		}
		diags = append(diags, profile.Diagnostic{
			Kind:     profile.DiagnosticFormat,
			Tool:     tool,
			Unit:     in.Unit,
			File:     file,
			Severity: profile.SeverityError,
			Message:  "file is not formatted",
			Fixable:  true,
		})
	}
	return diags
}
