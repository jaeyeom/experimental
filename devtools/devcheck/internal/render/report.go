package render

import (
	"bytes"
	"fmt"
	"io"
	"strings"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/exec"
)

const rawTailMaxLines = 30

// WriteReport renders a staged execution RunReport as terse text or JSON.
func WriteReport(w io.Writer, report *exec.RunReport, verbose, asJSON bool) error {
	if report == nil {
		return fmt.Errorf("run report cannot be nil")
	}
	if asJSON {
		return encodeJSON(w, report, "run report")
	}
	var buf bytes.Buffer
	if len(report.Stages) == 0 {
		buf.WriteString("no steps executed\n")
	}
	for _, stage := range report.Stages {
		writeStageReport(&buf, stage, verbose)
	}
	fmt.Fprintf(&buf, "summary: %d passed, %d failed, %d skipped (%dms)\n",
		report.Passed, report.Failed, report.Skipped, report.DurationMS)
	if _, err := w.Write(buf.Bytes()); err != nil {
		return fmt.Errorf("write report: %w", err)
	}
	return nil
}

func writeStageReport(buf *bytes.Buffer, stage exec.StageResult, verbose bool) {
	if stage.Skipped {
		fmt.Fprintf(buf, "stage %d: %s (skipped)\n", stage.Number, stage.Name)
	} else {
		fmt.Fprintf(buf, "stage %d: %s\n", stage.Number, stage.Name)
	}
	for _, res := range stage.Steps {
		writeStepResult(buf, res, verbose)
	}
}

func writeStepResult(buf *bytes.Buffer, res exec.StepResult, verbose bool) {
	switch res.Status {
	case exec.StatusPassed:
		fmt.Fprintf(buf, "  ok  %s (%s) %dms\n", res.Step.Name, res.Step.Dir, res.DurationMS)
		if verbose && res.RawOutput != "" {
			writeIndentedBlock(buf, res.RawOutput, true)
		}
	case exec.StatusSkipped:
		if res.Step.SkipReason != "" {
			fmt.Fprintf(buf, "  skip  %s (%s) - %s\n", res.Step.Name, res.Step.Dir, res.Step.SkipReason)
			return
		}
		fmt.Fprintf(buf, "  skip  %s (%s)\n", res.Step.Name, res.Step.Dir)
	case exec.StatusFailed:
		writeFailedStep(buf, res, verbose)
	}
}

func writeFailedStep(buf *bytes.Buffer, res exec.StepResult, verbose bool) {
	reason := fmt.Sprintf("exit %d", res.ExitCode)
	if res.Error != "" {
		reason = res.Error
	}
	fmt.Fprintf(buf, "  FAIL  %s (%s) %s %dms\n", res.Step.Name, res.Step.Dir, reason, res.DurationMS)
	if len(res.Diagnostics) > 0 {
		for _, diag := range res.Diagnostics {
			fmt.Fprintf(buf, "    %s\n", diag.String())
		}
		if verbose && res.RawOutput != "" {
			writeIndentedBlock(buf, res.RawOutput, true)
		}
		return
	}
	if res.RawOutput != "" {
		writeIndentedBlock(buf, res.RawOutput, verbose)
	}
}

func writeIndentedBlock(buf *bytes.Buffer, text string, full bool) {
	lines := strings.Split(strings.TrimRight(text, "\n"), "\n")
	if !full && len(lines) > rawTailMaxLines {
		omitted := len(lines) - rawTailMaxLines
		fmt.Fprintf(buf, "    ... (%d earlier lines omitted)\n", omitted)
		lines = lines[omitted:]
	}
	for _, line := range lines {
		fmt.Fprintf(buf, "    %s\n", line)
	}
}
