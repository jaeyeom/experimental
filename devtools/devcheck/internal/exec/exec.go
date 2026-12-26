// Package exec runs staged devcheck execution plans using go-cmdexec.
package exec

import (
	"context"
	"path/filepath"
	"slices"
	"strings"
	"sync"
	"time"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/parse"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/plan"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
	executor "github.com/jaeyeom/go-cmdexec"
)

const defaultMaxConcurrency = 4

// StepStatus describes the outcome of a single planned step.
type StepStatus string

const (
	// StatusPassed indicates the step completed with no errors.
	StatusPassed StepStatus = "passed"
	// StatusFailed indicates the step exited non-zero, errored, or emitted check failures.
	StatusFailed StepStatus = "failed"
	// StatusSkipped indicates the step was not executed.
	StatusSkipped StepStatus = "skipped"
)

// StepResult captures the outcome of executing one plan.Step.
type StepResult struct {
	Step           plan.Step            `json:"step"`
	Status         StepStatus           `json:"status"`
	ExitCode       int                  `json:"exitCode"`
	Duration       time.Duration        `json:"-"`
	DurationMS     int64                `json:"durationMs"`
	Diagnostics    []profile.Diagnostic `json:"diagnostics,omitempty"`
	FailureExcerpt string               `json:"failureExcerpt,omitempty"`
	RawOutput      string               `json:"rawOutput,omitempty"`
	Error          string               `json:"error,omitempty"`
}

// StageResult groups the step results for a single stage.
type StageResult struct {
	Number  int          `json:"number"`
	Name    string       `json:"name"`
	Skipped bool         `json:"skipped,omitempty"`
	Steps   []StepResult `json:"steps"`
}

// RunReport summarizes the complete execution of an ExecutionPlan.
type RunReport struct {
	Root       string        `json:"root"`
	Name       string        `json:"name"`
	Mode       plan.Mode     `json:"mode"`
	FailFast   bool          `json:"failFast,omitempty"`
	Stages     []StageResult `json:"stages"`
	Passed     int           `json:"passed"`
	Failed     int           `json:"failed"`
	Skipped    int           `json:"skipped"`
	Duration   time.Duration `json:"-"`
	DurationMS int64         `json:"durationMs"`
}

// HasFailures reports whether any executed step failed.
func (r *RunReport) HasFailures() bool {
	return r != nil && r.Failed > 0
}

// Options configures staged plan execution.
type Options struct {
	Executor       executor.Executor
	FailFast       bool
	Verbose        bool
	MaxConcurrency int
}

// Run executes p sequentially by stage, running independent steps within each
// stage concurrently while serializing steps that share a non-empty LockGroup.
func Run(ctx context.Context, p *plan.ExecutionPlan, opts Options) *RunReport {
	start := time.Now()
	runner := opts.Executor
	if runner == nil {
		runner = executor.NewBasicExecutor()
	}
	maxConc := opts.MaxConcurrency
	if maxConc <= 0 {
		maxConc = defaultMaxConcurrency
	}

	report := &RunReport{
		Root:     p.Root,
		Name:     p.Name,
		Mode:     p.Mode,
		FailFast: opts.FailFast,
		Stages:   make([]StageResult, 0, len(p.Stages)),
	}

	halted := false
	for _, stage := range p.Stages {
		if halted {
			sr := skipStage(stage, "skipped after earlier stage failure (--fail-fast)")
			report.Stages = append(report.Stages, sr)
			report.Skipped += len(sr.Steps)
			continue
		}
		sr := runStage(ctx, p.Root, stage, runner, maxConc, opts.Verbose)
		report.Stages = append(report.Stages, sr)
		stageFailed := false
		for _, res := range sr.Steps {
			switch res.Status {
			case StatusPassed:
				report.Passed++
			case StatusFailed:
				report.Failed++
				stageFailed = true
			case StatusSkipped:
				report.Skipped++
			}
		}
		if opts.FailFast && stageFailed {
			halted = true
		}
	}

	report.Duration = time.Since(start)
	report.DurationMS = report.Duration.Milliseconds()
	return report
}

func skipStage(stage plan.Stage, reason string) StageResult {
	steps := make([]StepResult, len(stage.Steps))
	for i, step := range stage.Steps {
		if !step.Skipped {
			step.Skipped = true
			step.SkipReason = reason
		}
		steps[i] = StepResult{
			Step:   step,
			Status: StatusSkipped,
		}
	}
	return StageResult{
		Number:  stage.Number,
		Name:    stage.Name,
		Skipped: true,
		Steps:   steps,
	}
}

func runStage(ctx context.Context, root string, stage plan.Stage, runner executor.Executor, maxConc int, verbose bool) StageResult {
	results := make([]StepResult, len(stage.Steps))
	locks := newLockPool()
	sem := make(chan struct{}, maxConc)
	var wg sync.WaitGroup

	for i, step := range stage.Steps {
		if step.Skipped {
			results[i] = StepResult{
				Step:   step,
				Status: StatusSkipped,
			}
			continue
		}
		wg.Add(1)
		go func(idx int, s plan.Step) {
			defer wg.Done()
			results[idx] = executeStep(ctx, root, s, runner, locks, sem, verbose)
		}(i, step)
	}
	wg.Wait()

	return StageResult{
		Number: stage.Number,
		Name:   stage.Name,
		Steps:  results,
	}
}

func executeStep(ctx context.Context, root string, step plan.Step, runner executor.Executor, locks *lockPool, sem chan struct{}, verbose bool) StepResult {
	if step.LockGroup != "" {
		mu := locks.get(step.LockGroup)
		mu.Lock()
		defer mu.Unlock()
	}

	select {
	case sem <- struct{}{}:
		defer func() { <-sem }()
	case <-ctx.Done():
		return StepResult{
			Step:   step,
			Status: StatusFailed,
			Error:  ctx.Err().Error(),
		}
	}

	cfg := buildToolConfig(root, step)
	start := time.Now()
	res, err := runner.Execute(ctx, cfg)
	elapsed := time.Since(start)
	if err != nil {
		return StepResult{
			Step:       step,
			Status:     StatusFailed,
			Duration:   elapsed,
			DurationMS: elapsed.Milliseconds(),
			Error:      err.Error(),
		}
	}
	if res == nil {
		return StepResult{
			Step:       step,
			Status:     StatusFailed,
			Duration:   elapsed,
			DurationMS: elapsed.Milliseconds(),
			Error:      "executor returned nil result",
		}
	}
	if res.EndTime.After(res.StartTime) {
		elapsed = res.EndTime.Sub(res.StartTime)
	}

	return buildStepResult(step, res, elapsed, verbose)
}

func buildToolConfig(root string, step plan.Step) executor.ToolConfig {
	workDir := root
	if step.Dir != "" && step.Dir != "." {
		workDir = filepath.Join(root, filepath.FromSlash(step.Dir))
	}
	cfg := executor.ToolConfig{
		Command:    step.Command,
		Args:       append([]string(nil), step.Args...),
		WorkingDir: workDir,
		Timeout:    step.Timeout,
	}
	if step.IsShell {
		cfg.CommandBuilder = &executor.ShellCommandBuilder{}
	}
	return cfg
}

func buildStepResult(step plan.Step, res *executor.ExecutionResult, elapsed time.Duration, verbose bool) StepResult {
	sr := StepResult{
		Step:       step,
		ExitCode:   res.ExitCode,
		Duration:   elapsed,
		DurationMS: elapsed.Milliseconds(),
		Status:     StatusPassed,
	}
	tool := step.Name
	if tool == "" {
		tool = step.Command
	}
	if isListFormatFailure(step, res) {
		sr.Status = StatusFailed
		sr.ExitCode = 1
		sr.Diagnostics = parse.Parse(parse.Input{
			ParserName: "format-files",
			Tool:       tool,
			Unit:       step.Unit,
			Kind:       profile.DiagnosticFormat,
			Stdout:     res.Output,
		})
	} else if res.ExitCode != 0 {
		sr.Status = StatusFailed
		sr.Diagnostics = parse.Parse(parse.Input{
			ParserName: step.ParserName,
			Tool:       tool,
			Unit:       step.Unit,
			Kind:       kindForPhase(step.Phase),
			Stdout:     res.Output,
			Stderr:     res.Stderr,
		})
	}
	if sr.Status == StatusFailed || verbose {
		sr.RawOutput = combineOutput(res.Output, res.Stderr)
	}
	if sr.Status == StatusFailed && len(sr.Diagnostics) == 0 && sr.RawOutput != "" {
		sr.FailureExcerpt = parse.ExtractFailureExcerpt(sr.RawOutput)
	}
	return sr
}

// isListFormatFailure detects formatters in -l mode exiting 0 while reporting unformatted files on stdout.
func isListFormatFailure(step plan.Step, res *executor.ExecutionResult) bool {
	if step.Mode != plan.ModeCheck || res.ExitCode != 0 {
		return false
	}
	isFormatList := step.ParserName == "format-files" ||
		step.Command == "gofumpt" || step.Command == "gofmt" ||
		(step.Command == "shfmt" && slices.Contains(step.Args, "-l"))
	return isFormatList && strings.TrimSpace(res.Output) != ""
}

func kindForPhase(phase profile.Phase) profile.DiagnosticKind {
	switch phase {
	case profile.PhaseFormat:
		return profile.DiagnosticFormat
	case profile.PhaseLint:
		return profile.DiagnosticLint
	case profile.PhaseTypecheck:
		return profile.DiagnosticTypecheck
	case profile.PhaseTest:
		return profile.DiagnosticTest
	default:
		return profile.DiagnosticBuild
	}
}

func combineOutput(stdout, stderr string) string {
	out := strings.TrimSpace(stdout)
	errOut := strings.TrimSpace(stderr)
	switch {
	case out != "" && errOut != "":
		return out + "\n" + errOut
	case errOut != "":
		return errOut
	default:
		return out
	}
}

type lockPool struct {
	mu    sync.Mutex
	locks map[string]*sync.Mutex
}

func newLockPool() *lockPool {
	return &lockPool{locks: make(map[string]*sync.Mutex)}
}

func (p *lockPool) get(group string) *sync.Mutex {
	p.mu.Lock()
	defer p.mu.Unlock()
	mu, ok := p.locks[group]
	if !ok {
		mu = &sync.Mutex{}
		p.locks[group] = mu
	}
	return mu
}
