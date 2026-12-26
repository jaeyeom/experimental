package render

import (
	"bytes"
	"encoding/json"
	"fmt"
	"io"
	"strings"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/plan"
)

// WritePlan renders p as compact human-readable text or deterministic JSON.
func WritePlan(w io.Writer, p *plan.ExecutionPlan, asJSON bool) error {
	if p == nil {
		return fmt.Errorf("execution plan cannot be nil")
	}
	if asJSON {
		return encodeJSON(w, p, "execution plan")
	}
	var buf bytes.Buffer
	writePlanHeader(&buf, p)
	if len(p.Stages) == 0 {
		buf.WriteString("no steps planned\n")
	}
	for _, stage := range p.Stages {
		fmt.Fprintf(&buf, "stage %d: %s\n", stage.Number, stage.Name)
		for _, step := range stage.Steps {
			fmt.Fprintf(&buf, "  %s\n", formatPlanStep(step))
		}
	}
	if _, err := w.Write(buf.Bytes()); err != nil {
		return fmt.Errorf("write plan: %w", err)
	}
	return nil
}

func writePlanHeader(buf *bytes.Buffer, p *plan.ExecutionPlan) {
	meta := []string{"mode: " + string(p.Mode)}
	if p.Direct {
		meta = append(meta, "direct")
	}
	if p.GitScope != "" {
		meta = append(meta, fmt.Sprintf("scope: %s (%d files)", p.GitScope, len(p.ChangedFiles)))
	}
	fmt.Fprintf(buf, "plan: %s (%s)\n", p.Name, strings.Join(meta, ", "))
}

func formatPlanStep(step plan.Step) string {
	var tags []string
	switch {
	case step.Skipped:
		tags = append(tags, "skip")
	case step.IsWrapper && step.Scope != plan.ScopeWrapper:
		tags = append(tags, "wrapper", string(step.Scope))
	default:
		tags = append(tags, string(step.Scope))
	}

	prefix := step.Dir
	if step.Language != "" {
		prefix += " " + step.Language
	}
	line := fmt.Sprintf("%s [%s]: %s", prefix, strings.Join(tags, ", "), step.Display())
	if step.Skipped && step.SkipReason != "" {
		line += " (" + step.SkipReason + ")"
	}
	return line
}

func encodeJSON(w io.Writer, v any, label string) error {
	enc := json.NewEncoder(w)
	enc.SetIndent("", "  ")
	enc.SetEscapeHTML(false)
	if err := enc.Encode(v); err != nil {
		return fmt.Errorf("encode %s json: %w", label, err)
	}
	return nil
}
