package render

import (
	"bytes"
	"encoding/json"
	"fmt"
	"strings"
	"testing"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/exec"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/plan"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
)

func TestWritePlanCompactAndJSON(t *testing.T) {
	p := &plan.ExecutionPlan{
		Root:         "/repo",
		Name:         "demo",
		Mode:         plan.ModeCheck,
		Direct:       true,
		GitScope:     "changed",
		ChangedFiles: []string{"main.go"},
		Stages: []plan.Stage{
			{
				Number: 1, Name: "format",
				Steps: []plan.Step{
					{Name: "gofumpt", Phase: profile.PhaseFormat, Language: "go", Unit: ".", Dir: ".", Command: "gofumpt", Args: []string{"-l", "main.go"}, Scope: plan.ScopeFiles, Mode: plan.ModeCheck},
					{Name: "shfmt", Phase: profile.PhaseFormat, Language: "shell", Unit: ".", Dir: ".", Command: "shfmt", Args: []string{"-d"}, Scope: plan.ScopeFiles, Skipped: true, SkipReason: "no matching changed files", Mode: plan.ModeCheck},
				},
			},
			{
				Number: 3, Name: "test",
				Steps: []plan.Step{
					{Name: "bazel-test", Phase: profile.PhaseTest, Unit: ".", Dir: ".", Command: "bazel", Args: []string{"test", "//pkg/..."}, Scope: plan.ScopePackages, IsWrapper: true, Mode: plan.ModeCheck},
				},
			},
		},
	}

	var buf bytes.Buffer
	if err := WritePlan(&buf, p, false); err != nil {
		t.Fatal(err)
	}
	out := buf.String()
	for _, want := range []string{
		"plan: demo (mode: check, direct, scope: changed (1 files))",
		"stage 1: format",
		". go [files]: gofumpt -l main.go",
		". shell [skip]: shfmt -d (no matching changed files)",
		"stage 3: test",
		". [wrapper, packages]: bazel test //pkg/...",
	} {
		if !strings.Contains(out, want) {
			t.Errorf("plan output missing %q:\n%s", want, out)
		}
	}

	buf.Reset()
	if err := WritePlan(&buf, p, true); err != nil {
		t.Fatal(err)
	}
	var decoded plan.ExecutionPlan
	if err := json.Unmarshal(buf.Bytes(), &decoded); err != nil {
		t.Fatalf("invalid plan JSON: %v", err)
	}
	if decoded.Name != "demo" || len(decoded.Stages) != 2 {
		t.Fatalf("unexpected decoded plan: %+v", decoded)
	}
}

func TestWriteReportCompactTailAndJSON(t *testing.T) {
	var lines []string
	for i := 1; i <= 40; i++ {
		lines = append(lines, fmt.Sprintf("line-%02d", i))
	}
	report := &exec.RunReport{
		Root:       "/repo",
		Name:       "demo",
		Mode:       plan.ModeCheck,
		Passed:     1,
		Failed:     1,
		Skipped:    1,
		DurationMS: 120,
		Stages: []exec.StageResult{
			{
				Number: 1, Name: "format",
				Steps: []exec.StepResult{
					{Step: plan.Step{Name: "gofumpt", Dir: "."}, Status: exec.StatusPassed, DurationMS: 20, RawOutput: "verbose-only"},
					{Step: plan.Step{Name: "shfmt", Dir: ".", SkipReason: "no matching changed files"}, Status: exec.StatusSkipped},
				},
			},
			{
				Number: 2, Name: "lint+typecheck",
				Steps: []exec.StepResult{
					{Step: plan.Step{Name: "golangci-lint", Dir: "."}, Status: exec.StatusFailed, ExitCode: 1, DurationMS: 100, RawOutput: strings.Join(lines, "\n")},
				},
			},
		},
	}

	var buf bytes.Buffer
	if err := WriteReport(&buf, report, false, false); err != nil {
		t.Fatal(err)
	}
	out := buf.String()
	for _, want := range []string{
		"ok  gofumpt (.) 20ms",
		"skip  shfmt (.) - no matching changed files",
		"FAIL  golangci-lint (.) exit 1 100ms",
		"... (10 earlier lines omitted)",
		"line-40",
		"summary: 1 passed, 1 failed, 1 skipped (120ms)",
	} {
		if !strings.Contains(out, want) {
			t.Errorf("report output missing %q:\n%s", want, out)
		}
	}
	for _, bad := range []string{"Next Steps", "verbose-only", "line-01", "✅", "❌", "⚠️"} {
		if strings.Contains(out, bad) {
			t.Errorf("report output unexpectedly contained %q:\n%s", bad, out)
		}
	}

	buf.Reset()
	if err := WriteReport(&buf, report, true, false); err != nil {
		t.Fatal(err)
	}
	if !strings.Contains(buf.String(), "line-01") || !strings.Contains(buf.String(), "verbose-only") {
		t.Fatalf("verbose report missing full output:\n%s", buf.String())
	}

	buf.Reset()
	if err := WriteReport(&buf, report, false, true); err != nil {
		t.Fatal(err)
	}
	var decoded exec.RunReport
	if err := json.Unmarshal(buf.Bytes(), &decoded); err != nil {
		t.Fatalf("invalid report JSON: %v", err)
	}
	if decoded.Failed != 1 {
		t.Fatalf("unexpected decoded report: %+v", decoded)
	}
}

func TestWriteDoctorCompactAndJSON(t *testing.T) {
	doc := &DoctorReport{
		Tool:    "devcheck",
		Status:  DoctorStatusFail,
		Offline: true,
		Root:    "/repo",
		Name:    "demo",
		Stacks:  []string{"go", "make"},
		Configs: map[string]string{"golangci-lint": ".golangci.yml"},
		Available: []profile.ToolStatus{
			{Name: "go", Available: true, Path: "/usr/bin/go"},
		},
		Missing: []profile.ToolStatus{
			{Name: "golangci-lint", Available: false, RequiredBy: []string{"go", ".golangci.yml"}, NeededBy: []string{"lint"}},
		},
		Checks: []DoctorCheck{
			{Name: "repo-tools", Status: DoctorStatusFail, Detail: "missing: golangci-lint"},
		},
	}

	var buf bytes.Buffer
	if err := WriteDoctor(&buf, doc, false); err != nil {
		t.Fatal(err)
	}
	out := buf.String()
	for _, want := range []string{
		"doctor: demo (/repo)",
		"stacks: go, make",
		"configs: golangci-lint=.golangci.yml",
		"ok  go (/usr/bin/go)",
		"MISSING  golangci-lint (needed by: go, .golangci.yml; phases: lint)",
		"status: fail (1 missing tool)",
	} {
		if !strings.Contains(out, want) {
			t.Errorf("doctor output missing %q:\n%s", want, out)
		}
	}

	buf.Reset()
	if err := WriteDoctor(&buf, doc, true); err != nil {
		t.Fatal(err)
	}
	var decoded DoctorReport
	if err := json.Unmarshal(buf.Bytes(), &decoded); err != nil {
		t.Fatalf("invalid doctor JSON: %v", err)
	}
	if decoded.Tool != "devcheck" || decoded.Status != DoctorStatusFail || len(decoded.Missing) != 1 {
		t.Fatalf("unexpected decoded doctor: %+v", decoded)
	}

	// Non-tool failed check (e.g. invalid .devcheck.yaml) renders cleanly.
	cfgFail := &DoctorReport{
		Tool:   "devcheck",
		Status: DoctorStatusFail,
		Root:   "/repo",
		Name:   "demo",
		Checks: []DoctorCheck{
			{Name: "config", Status: DoctorStatusFail, Detail: "validate config .devcheck.yaml: unsupported version 2"},
		},
	}
	buf.Reset()
	if err := WriteDoctor(&buf, cfgFail, false); err != nil {
		t.Fatal(err)
	}
	for _, want := range []string{"checks:", "FAIL  config: validate config .devcheck.yaml: unsupported version 2", "status: fail"} {
		if !strings.Contains(buf.String(), want) {
			t.Errorf("doctor config failure output missing %q:\n%s", want, buf.String())
		}
	}
}
