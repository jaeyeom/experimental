package exec

import (
	"context"
	"fmt"
	"sync"
	"sync/atomic"
	"testing"
	"time"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/plan"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
	executor "github.com/jaeyeom/go-cmdexec"
)

type funcExecutor struct {
	fn func(ctx context.Context, cfg executor.ToolConfig) (*executor.ExecutionResult, error)
}

func (f funcExecutor) Execute(ctx context.Context, cfg executor.ToolConfig) (*executor.ExecutionResult, error) {
	return f.fn(ctx, cfg)
}

func (f funcExecutor) IsAvailable(string) bool { return true }

func TestRunStagesSequentially(t *testing.T) {
	var stage1Done atomic.Bool
	var mu sync.Mutex
	var events []string
	record := func(s string) {
		mu.Lock()
		events = append(events, s)
		mu.Unlock()
	}

	p := &plan.ExecutionPlan{
		Root: "/repo",
		Name: "seq",
		Mode: plan.ModeCheck,
		Stages: []plan.Stage{
			{
				Number: 1, Name: "format",
				Steps: []plan.Step{{Name: "fmt", Phase: profile.PhaseFormat, Dir: ".", Command: "fmt", Mode: plan.ModeCheck}},
			},
			{
				Number: 2, Name: "lint+typecheck",
				Steps: []plan.Step{{Name: "lint", Phase: profile.PhaseLint, Dir: ".", Command: "lint", Mode: plan.ModeCheck}},
			},
			{
				Number: 3, Name: "test",
				Steps: []plan.Step{{Name: "test", Phase: profile.PhaseTest, Dir: ".", Command: "test", Mode: plan.ModeCheck}},
			},
		},
	}

	runner := funcExecutor{fn: func(_ context.Context, cfg executor.ToolConfig) (*executor.ExecutionResult, error) {
		if cfg.Command == "lint" && !stage1Done.Load() {
			return nil, fmt.Errorf("stage 2 started before stage 1 finished")
		}
		record(cfg.Command)
		if cfg.Command == "fmt" {
			stage1Done.Store(true)
		}
		now := time.Now()
		return &executor.ExecutionResult{Command: cfg.Command, ExitCode: 0, StartTime: now, EndTime: now}, nil
	}}

	report := Run(context.Background(), p, Options{Executor: runner})
	if report.HasFailures() || report.Passed != 3 {
		t.Fatalf("unexpected report: %+v", report)
	}
	if len(events) != 3 || events[0] != "fmt" || events[1] != "lint" || events[2] != "test" {
		t.Fatalf("events = %v, want [fmt lint test]", events)
	}
}

func TestRunConcurrentWithinStageAndSerializesLockGroup(t *testing.T) {
	var inFlightCargo atomic.Int32
	var maxCargo atomic.Int32
	bothIndependent := make(chan struct{})
	var arrivedIndep atomic.Int32

	p := &plan.ExecutionPlan{
		Root: "/repo",
		Name: "conc",
		Mode: plan.ModeCheck,
		Stages: []plan.Stage{
			{
				Number: 2, Name: "lint+typecheck",
				Steps: []plan.Step{
					{Name: "cargo-clippy", Dir: ".", Command: "cargo", Args: []string{"clippy"}, LockGroup: "cargo", Mode: plan.ModeCheck},
					{Name: "cargo-check", Dir: ".", Command: "cargo", Args: []string{"check"}, LockGroup: "cargo", Mode: plan.ModeCheck},
					{Name: "ruff", Dir: ".", Command: "ruff", Mode: plan.ModeCheck},
					{Name: "eslint", Dir: ".", Command: "eslint", Mode: plan.ModeCheck},
				},
			},
		},
	}

	runner := funcExecutor{fn: func(ctx context.Context, cfg executor.ToolConfig) (*executor.ExecutionResult, error) {
		switch cfg.Command {
		case "cargo":
			cur := inFlightCargo.Add(1)
			for {
				prev := maxCargo.Load()
				if cur <= prev || maxCargo.CompareAndSwap(prev, cur) {
					break
				}
			}
			select {
			case <-bothIndependent:
			case <-ctx.Done():
				inFlightCargo.Add(-1)
				return nil, ctx.Err()
			}
			inFlightCargo.Add(-1)
		case "ruff", "eslint":
			if arrivedIndep.Add(1) == 2 {
				close(bothIndependent)
			}
			select {
			case <-bothIndependent:
			case <-ctx.Done():
				return nil, ctx.Err()
			}
		}
		now := time.Now()
		return &executor.ExecutionResult{Command: cfg.Command, ExitCode: 0, StartTime: now, EndTime: now}, nil
	}}

	ctx, cancel := context.WithTimeout(context.Background(), 2*time.Second)
	defer cancel()
	report := Run(ctx, p, Options{Executor: runner, MaxConcurrency: 4})
	if report.HasFailures() || report.Passed != 4 {
		t.Fatalf("unexpected report: %+v", report)
	}
	if maxCargo.Load() != 1 {
		t.Fatalf("cargo LockGroup ran %d concurrently, want 1", maxCargo.Load())
	}
}

func TestRunFailFastAndGofumptListMode(t *testing.T) {
	mock := executor.NewMockExecutor()
	now := time.Now()
	mock.ExpectCommand("gofumpt").
		WillReturn(&executor.ExecutionResult{
			Command: "gofumpt", ExitCode: 0, Output: "a.go\nb.go\n",
			StartTime: now, EndTime: now,
		}, nil).Once().Build()

	p := &plan.ExecutionPlan{
		Root: "/repo",
		Name: "ff",
		Mode: plan.ModeCheck,
		Stages: []plan.Stage{
			{
				Number: 1, Name: "format",
				Steps: []plan.Step{
					{Name: "gofumpt", Phase: profile.PhaseFormat, Unit: ".", Dir: ".", Command: "gofumpt", Args: []string{"-l", "."}, Mode: plan.ModeCheck},
					{Name: "skipped-fmt", Phase: profile.PhaseFormat, Unit: ".", Dir: ".", Command: "shfmt", Skipped: true, SkipReason: "no matching changed files", Mode: plan.ModeCheck},
				},
			},
			{
				Number: 3, Name: "test",
				Steps: []plan.Step{
					{Name: "go-test", Phase: profile.PhaseTest, Unit: ".", Dir: ".", Command: "go", Args: []string{"test", "./..."}, Mode: plan.ModeCheck},
				},
			},
		},
	}

	report := Run(context.Background(), p, Options{Executor: mock, FailFast: true})
	if !report.HasFailures() || report.Failed != 1 || report.Skipped != 2 {
		t.Fatalf("unexpected report: %+v", report)
	}
	if len(mock.GetCallHistory()) != 1 {
		t.Fatalf("fail-fast executed %d commands, want 1", len(mock.GetCallHistory()))
	}
	if len(report.Stages[0].Steps[0].Diagnostics) != 2 {
		t.Fatalf("expected 2 format diagnostics, got %+v", report.Stages[0].Steps[0].Diagnostics)
	}
	if !report.Stages[1].Skipped || report.Stages[1].Steps[0].Status != StatusSkipped {
		t.Fatalf("expected stage 3 skipped: %+v", report.Stages[1])
	}
}

func TestRunExecutorErrorAndNilResult(t *testing.T) {
	p := &plan.ExecutionPlan{
		Root: "/repo",
		Name: "errs",
		Mode: plan.ModeCheck,
		Stages: []plan.Stage{
			{
				Number: 2, Name: "lint+typecheck",
				Steps: []plan.Step{
					{Name: "boom", Dir: ".", Command: "boom", Mode: plan.ModeCheck},
					{Name: "nilres", Dir: ".", Command: "nilres", Mode: plan.ModeCheck},
				},
			},
		},
	}
	runner := funcExecutor{fn: func(_ context.Context, cfg executor.ToolConfig) (*executor.ExecutionResult, error) {
		if cfg.Command == "boom" {
			return nil, fmt.Errorf("exec failed")
		}
		return nil, nil
	}}
	report := Run(context.Background(), p, Options{Executor: runner})
	if report.Failed != 2 {
		t.Fatalf("failed = %d, want 2", report.Failed)
	}
	if report.Stages[0].Steps[0].Error != "exec failed" || report.Stages[0].Steps[1].Error != "executor returned nil result" {
		t.Fatalf("unexpected errors: %+v", report.Stages[0].Steps)
	}
}
