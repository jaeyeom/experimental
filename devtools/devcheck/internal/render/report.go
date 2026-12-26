package render

import (
	"bytes"
	"fmt"
	"io"
	"slices"
	"strings"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/exec"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
)

const (
	rawTailMaxLines = 30
	// DefaultMaxIssues is the default total cap on displayed diagnostics in text reports.
	DefaultMaxIssues = 25
	groupThreshold   = 5
	groupSampleSize  = 3
)

// ReportOptions controls text and JSON formatting of a RunReport.
type ReportOptions struct {
	Verbose   bool
	JSON      bool
	MaxIssues int
	ShowAll   bool
}

// WriteReport renders a staged execution RunReport as terse text or JSON using default issue budgeting.
func WriteReport(w io.Writer, report *exec.RunReport, verbose, asJSON bool) error {
	return WriteReportWithOptions(w, report, ReportOptions{
		Verbose: verbose,
		JSON:    asJSON,
	})
}

// WriteReportWithOptions renders a staged execution RunReport using opts.
func WriteReportWithOptions(w io.Writer, report *exec.RunReport, opts ReportOptions) error {
	if report == nil {
		return fmt.Errorf("run report cannot be nil")
	}
	if opts.JSON {
		return encodeJSON(w, report, "run report")
	}
	rw := &reportWriter{
		opts:      opts,
		remaining: maxIssuesLimit(opts),
	}
	if len(report.Stages) == 0 {
		rw.buf.WriteString("no steps executed\n")
	}
	for _, stage := range report.Stages {
		rw.writeStage(stage)
	}
	if rw.omitted > 0 {
		fmt.Fprintf(&rw.buf, "... and %d more (pass --all or --json)\n", rw.omitted)
	}
	fmt.Fprintf(&rw.buf, "summary: %d passed, %d failed, %d skipped (%dms)\n",
		report.Passed, report.Failed, report.Skipped, report.DurationMS)
	if _, err := w.Write(rw.buf.Bytes()); err != nil {
		return fmt.Errorf("write report: %w", err)
	}
	return nil
}

func maxIssuesLimit(opts ReportOptions) int {
	if opts.ShowAll {
		return -1
	}
	if opts.MaxIssues > 0 {
		return opts.MaxIssues
	}
	return DefaultMaxIssues
}

type reportWriter struct {
	buf       bytes.Buffer
	opts      ReportOptions
	remaining int
	omitted   int
}

func (rw *reportWriter) writeStage(stage exec.StageResult) {
	if stage.Skipped {
		fmt.Fprintf(&rw.buf, "stage %d: %s (skipped)\n", stage.Number, stage.Name)
	} else {
		fmt.Fprintf(&rw.buf, "stage %d: %s\n", stage.Number, stage.Name)
	}
	for _, res := range stage.Steps {
		rw.writeStepResult(res)
	}
}

func (rw *reportWriter) writeStepResult(res exec.StepResult) {
	switch res.Status {
	case exec.StatusPassed:
		fmt.Fprintf(&rw.buf, "  ok  %s (%s) %dms\n", res.Step.Name, res.Step.Dir, res.DurationMS)
		if rw.opts.Verbose && res.RawOutput != "" {
			writeIndentedBlock(&rw.buf, res.RawOutput, true)
		}
	case exec.StatusSkipped:
		if res.Step.SkipReason != "" {
			fmt.Fprintf(&rw.buf, "  skip  %s (%s) - %s\n", res.Step.Name, res.Step.Dir, res.Step.SkipReason)
			return
		}
		fmt.Fprintf(&rw.buf, "  skip  %s (%s)\n", res.Step.Name, res.Step.Dir)
	case exec.StatusFailed:
		rw.writeFailedStep(res)
	}
}

func (rw *reportWriter) writeFailedStep(res exec.StepResult) {
	reason := fmt.Sprintf("exit %d", res.ExitCode)
	if res.Error != "" {
		reason = res.Error
	}
	fmt.Fprintf(&rw.buf, "  FAIL  %s (%s) %s %dms\n", res.Step.Name, res.Step.Dir, reason, res.DurationMS)
	if len(res.Diagnostics) > 0 {
		rw.writeDiagnostics(res.Diagnostics)
		if rw.opts.Verbose && res.RawOutput != "" {
			writeIndentedBlock(&rw.buf, res.RawOutput, true)
		}
		return
	}
	if !rw.opts.Verbose && res.FailureExcerpt != "" {
		writeIndentedBlock(&rw.buf, res.FailureExcerpt, true)
		return
	}
	if res.RawOutput != "" {
		writeIndentedBlock(&rw.buf, res.RawOutput, rw.opts.Verbose)
	}
}

type groupKey struct {
	tool string
	code string
}

func (rw *reportWriter) writeDiagnostics(raw []profile.Diagnostic) {
	diags := normalizeDiagnostics(raw)
	if rw.opts.ShowAll {
		for _, diag := range diags {
			fmt.Fprintf(&rw.buf, "    %s\n", diag.String())
		}
		return
	}

	groupCounts := countDiagnosticGroups(diags)
	groupedDone := make(map[groupKey]bool)
	for i, diag := range diags {
		key := groupKey{tool: diag.Tool, code: diag.Code}
		total := groupCounts[key]
		if diag.Code != "" && total > groupThreshold {
			if groupedDone[key] {
				continue
			}
			groupedDone[key] = true
			rw.writeGroupedDiagnostics(diags[i:], key, total)
			continue
		}
		if rw.remaining == 0 {
			rw.omitted++
			continue
		}
		fmt.Fprintf(&rw.buf, "    %s\n", diag.String())
		rw.remaining--
	}
}

func (rw *reportWriter) writeGroupedDiagnostics(rest []profile.Diagnostic, key groupKey, total int) {
	showCount := min(groupSampleSize, rw.remaining)
	if showCount == 0 {
		rw.omitted += total
		return
	}
	fmt.Fprintf(&rw.buf, "    [%s:%s] %d issues (showing %d):\n", key.tool, key.code, total, showCount)
	shown := 0
	for _, d := range rest {
		if d.Tool != key.tool || d.Code != key.code {
			continue
		}
		if shown >= showCount {
			break
		}
		fmt.Fprintf(&rw.buf, "    %s\n", d.String())
		shown++
		rw.remaining--
	}
	rw.omitted += total - shown
}

func countDiagnosticGroups(diags []profile.Diagnostic) map[groupKey]int {
	counts := make(map[groupKey]int)
	for _, d := range diags {
		if d.Code == "" {
			continue
		}
		counts[groupKey{tool: d.Tool, code: d.Code}]++
	}
	return counts
}

func normalizeDiagnostics(raw []profile.Diagnostic) []profile.Diagnostic {
	diags := append([]profile.Diagnostic(nil), raw...)
	slices.SortFunc(diags, compareDiagnostics)
	return slices.CompactFunc(diags, sameDiagnostic)
}

func compareDiagnostics(a, b profile.Diagnostic) int {
	if c := severityRank(a.Severity) - severityRank(b.Severity); c != 0 {
		return c
	}
	if c := strings.Compare(a.File, b.File); c != 0 {
		return c
	}
	if a.Line != b.Line {
		return a.Line - b.Line
	}
	if a.Col != b.Col {
		return a.Col - b.Col
	}
	if c := strings.Compare(a.TestName, b.TestName); c != 0 {
		return c
	}
	if c := strings.Compare(a.Code, b.Code); c != 0 {
		return c
	}
	if c := strings.Compare(a.Tool, b.Tool); c != 0 {
		return c
	}
	return strings.Compare(a.Message, b.Message)
}

func sameDiagnostic(a, b profile.Diagnostic) bool {
	return a.Kind == b.Kind &&
		a.Tool == b.Tool &&
		a.Severity == b.Severity &&
		a.File == b.File &&
		a.Line == b.Line &&
		a.Col == b.Col &&
		a.Code == b.Code &&
		a.TestName == b.TestName &&
		a.Message == b.Message
}

func severityRank(s profile.Severity) int {
	switch s {
	case profile.SeverityError:
		return 0
	case profile.SeverityWarning:
		return 1
	case profile.SeverityInfo:
		return 2
	case profile.SeverityHint:
		return 3
	default:
		return 4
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
