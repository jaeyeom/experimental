package main

import (
	"bytes"
	"context"
	"encoding/json"
	"os"
	"path/filepath"
	"strings"
	"testing"
	"time"

	"github.com/chorong-sh/chorong/pkg/toolcli"
	devexec "github.com/jaeyeom/experimental/devtools/devcheck/internal/exec"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/plan"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/render"
	executor "github.com/jaeyeom/go-cmdexec"
)

func TestBareAndHelpExitZero(t *testing.T) {
	for _, args := range [][]string{{}, {"-h"}, {"--help"}, {"help"}} {
		var stdout, stderr bytes.Buffer
		code := run(context.Background(), args, &stdout, &stderr, executor.NewMockExecutor())
		if code != 0 || stderr.Len() != 0 {
			t.Fatalf("%v: exit=%d stderr=%q", args, code, stderr.String())
		}
		for _, sub := range []string{"inspect", "plan", "check", "fix", "doctor", "version"} {
			if !strings.Contains(stdout.String(), sub) {
				t.Errorf("%v: usage missing %q:\n%s", args, sub, stdout.String())
			}
		}
	}
}

func TestVersionSubcommandAndFlag(t *testing.T) {
	for _, args := range [][]string{{"version"}, {"--version"}} {
		var stdout, stderr bytes.Buffer
		code := run(context.Background(), args, &stdout, &stderr, executor.NewMockExecutor())
		if code != 0 || stderr.Len() != 0 || !strings.HasPrefix(stdout.String(), "devcheck ") {
			t.Fatalf("%v: exit=%d stdout=%q stderr=%q", args, code, stdout.String(), stderr.String())
		}
	}

	var stdout, stderr bytes.Buffer
	code := run(context.Background(), []string{"version", "--json"}, &stdout, &stderr, executor.NewMockExecutor())
	if code != 0 || stderr.Len() != 0 {
		t.Fatalf("version --json: exit=%d stderr=%q", code, stderr.String())
	}
	var vo toolcli.VersionOutput
	if err := json.Unmarshal(stdout.Bytes(), &vo); err != nil {
		t.Fatalf("decode version json: %v\n%s", err, stdout.String())
	}
	if vo.Tool != "devcheck" || vo.Version == "" {
		t.Fatalf("unexpected VersionOutput: %+v", vo)
	}
}

func TestInvalidSubcommandsAndFlagsExitTwo(t *testing.T) {
	tests := [][]string{
		{"bogus"},
		{"--unknown"},
		{"plan", "--only", "docs"},
		{"plan", "--changed", "--staged"},
		{"check", "a", "b"},
		{"check", "--max-issues", "-1"},
		{"fix", "--bogus"},
		{"doctor", "a", "b"},
	}
	for _, args := range tests {
		var stdout, stderr bytes.Buffer
		code := run(context.Background(), args, &stdout, &stderr, executor.NewMockExecutor())
		if code != 2 {
			t.Errorf("%v: exit=%d, want 2 (stderr=%q)", args, code, stderr.String())
		}
	}
}

func TestPlanSubcommandCheckFixDirectAndJSON(t *testing.T) {
	withBinsOnPath(t, "make", "gofumpt", "golangci-lint", "go", "ruff", "pytest")
	dir := t.TempDir()
	writeTestFile(t, dir, "Makefile", "check:\n\tgo test ./...\nformat:\n\tgofumpt -w .\nfix:\n\tgolangci-lint run --fix\n")
	writeTestFile(t, dir, "go.mod", "module example.com/poly\n")
	writeTestFile(t, dir, "main.go", "package main\nfunc main() {}\n")
	writeTestFile(t, dir, "pyproject.toml", "[project]\nname = \"py\"\n")
	writeTestFile(t, dir, "app.py", "x = 1\n")

	mock := executor.NewMockExecutor()
	var stdout, stderr bytes.Buffer

	code := run(context.Background(), []string{"plan", dir}, &stdout, &stderr, mock)
	if code != 0 || !strings.Contains(stdout.String(), "make check") {
		t.Fatalf("plan exit=%d stdout=%q stderr=%q", code, stdout.String(), stderr.String())
	}

	stdout.Reset()
	code = run(context.Background(), []string{"plan", "--direct", "--json", dir}, &stdout, &stderr, mock)
	if code != 0 {
		t.Fatalf("plan --direct --json exit=%d stderr=%q", code, stderr.String())
	}
	var decoded plan.ExecutionPlan
	if err := json.Unmarshal(stdout.Bytes(), &decoded); err != nil {
		t.Fatalf("decode plan json: %v\n%s", err, stdout.String())
	}
	if !decoded.Direct || len(decoded.Stages) != 3 {
		t.Fatalf("unexpected direct plan: %+v", decoded)
	}

	stdout.Reset()
	code = run(context.Background(), []string{"plan", "--fix", "--direct", dir}, &stdout, &stderr, mock)
	if code != 0 {
		t.Fatalf("plan --fix --direct exit=%d stderr=%q", code, stderr.String())
	}
	out := stdout.String()
	for _, want := range []string{"gofumpt -w .", "ruff format", "golangci-lint run --fix", "ruff check --fix"} {
		if !strings.Contains(out, want) {
			t.Errorf("fix plan missing %q:\n%s", want, out)
		}
	}
	if len(mock.GetCallHistory()) != 0 {
		t.Fatalf("plan executed %d commands", len(mock.GetCallHistory()))
	}

	stdout.Reset()
	stderr.Reset()
	code = run(context.Background(), []string{"plan", "--changed", dir}, &stdout, &stderr, mock)
	if code != 1 || !strings.Contains(stderr.String(), "git") {
		t.Fatalf("plan --changed without git: exit=%d stderr=%q", code, stderr.String())
	}
}

func TestCheckAndFixSubcommands(t *testing.T) {
	withBinsOnPath(t, "gofumpt", "golangci-lint", "go")
	dir := t.TempDir()
	writeTestFile(t, dir, "go.mod", "module example.com/app\n")
	writeTestFile(t, dir, "main.go", "package main\nfunc main() {}\n")

	now := time.Now()
	mockFail := executor.NewMockExecutor()
	mockFail.ExpectCommand("gofumpt").
		WillReturn(&executor.ExecutionResult{
			Command: "gofumpt", ExitCode: 0, Output: "main.go\n",
			StartTime: now, EndTime: now,
		}, nil).Once().Build()

	var stdout, stderr bytes.Buffer
	code := run(context.Background(), []string{"check", "--only", "format", "--fail-fast", dir}, &stdout, &stderr, mockFail)
	if code != 1 || !strings.Contains(stdout.String(), "FAIL  gofumpt") || !strings.Contains(stdout.String(), "main.go") {
		t.Fatalf("check format failure: exit=%d stdout=%q stderr=%q", code, stdout.String(), stderr.String())
	}

	mockPass := executor.NewMockExecutor()
	mockPass.ExpectCommand("gofumpt").
		WillReturn(&executor.ExecutionResult{Command: "gofumpt", ExitCode: 0, StartTime: now, EndTime: now}, nil).Once().Build()
	mockPass.ExpectCommand("golangci-lint").
		WillReturn(&executor.ExecutionResult{Command: "golangci-lint", ExitCode: 0, StartTime: now, EndTime: now}, nil).Once().Build()
	stdout.Reset()
	stderr.Reset()
	code = run(context.Background(), []string{"fix", "--json", dir}, &stdout, &stderr, mockPass)
	if code != 0 {
		t.Fatalf("fix --json exit=%d stdout=%q stderr=%q", code, stdout.String(), stderr.String())
	}
	var rep devexec.RunReport
	if err := json.Unmarshal(stdout.Bytes(), &rep); err != nil {
		t.Fatalf("decode report json: %v\n%s", err, stdout.String())
	}
	if rep.Mode != plan.ModeFix || rep.Passed != 2 || rep.Failed != 0 {
		t.Fatalf("unexpected fix report: %+v", rep)
	}

	// Verify --max-issues and --all flags are accepted on check.
	capMock := executor.NewMockExecutor()
	capMock.ExpectCommand("gofumpt").
		WillReturn(&executor.ExecutionResult{
			Command: "gofumpt", ExitCode: 0, Output: "a.go\nb.go\nc.go\n",
			StartTime: now, EndTime: now,
		}, nil).Once().Build()
	stdout.Reset()
	stderr.Reset()
	code = run(context.Background(), []string{"check", "--only", "format", "--max-issues", "1", dir}, &stdout, &stderr, capMock)
	if code != 1 || !strings.Contains(stdout.String(), "... and 2 more (pass --all or --json)") {
		t.Fatalf("check --max-issues 1: exit=%d stdout=%q stderr=%q", code, stdout.String(), stderr.String())
	}

	allMock := executor.NewMockExecutor()
	allMock.ExpectCommand("gofumpt").
		WillReturn(&executor.ExecutionResult{
			Command: "gofumpt", ExitCode: 0, Output: "a.go\nb.go\nc.go\n",
			StartTime: now, EndTime: now,
		}, nil).Once().Build()
	stdout.Reset()
	stderr.Reset()
	code = run(context.Background(), []string{"check", "--only", "format", "--all", dir}, &stdout, &stderr, allMock)
	if code != 1 || !strings.Contains(stdout.String(), "c.go") || strings.Contains(stdout.String(), "pass --all or --json") {
		t.Fatalf("check --all: exit=%d stdout=%q stderr=%q", code, stdout.String(), stderr.String())
	}
}

func TestDoctorRepoAwareHealthyAndMissing(t *testing.T) {
	// Healthy Go repo without optional alternatives (no gofumpt, no unnecessary-interface-assertion-linter).
	withBinsOnPath(t, "go", "gofmt")
	healthyDir := t.TempDir()
	writeTestFile(t, healthyDir, "go.mod", "module example.com/ok\n")
	writeTestFile(t, healthyDir, "main.go", "package main\nfunc main() {}\n")

	var stdout, stderr bytes.Buffer
	code := run(context.Background(), []string{"doctor", "--offline", "--json", healthyDir}, &stdout, &stderr, executor.NewMockExecutor())
	if code != 0 {
		t.Fatalf("healthy doctor exit=%d stdout=%q stderr=%q", code, stdout.String(), stderr.String())
	}
	var okDoc render.DoctorReport
	if err := json.Unmarshal(stdout.Bytes(), &okDoc); err != nil {
		t.Fatalf("decode doctor json: %v\n%s", err, stdout.String())
	}
	if okDoc.Tool != "devcheck" || okDoc.Status != render.DoctorStatusOK || !okDoc.Offline || len(okDoc.Missing) != 0 {
		t.Fatalf("unexpected healthy doctor: %+v", okDoc)
	}

	// Config-required golangci-lint missing -> exit 1.
	writeTestFile(t, healthyDir, ".golangci.yml", "version: \"2\"\n")
	stdout.Reset()
	stderr.Reset()
	code = run(context.Background(), []string{"doctor", healthyDir}, &stdout, &stderr, executor.NewMockExecutor())
	if code != 1 {
		t.Fatalf("missing required tool doctor exit=%d stdout=%q stderr=%q", code, stdout.String(), stderr.String())
	}
	if !strings.Contains(stdout.String(), "MISSING  golangci-lint") {
		t.Fatalf("doctor output missing golangci-lint:\n%s", stdout.String())
	}
}

func TestConfigFlagAcrossPlanCheckFixAndDoctor(t *testing.T) {
	withBinsOnPath(t, "go", "gofmt")
	dir := t.TempDir()
	writeTestFile(t, dir, "go.mod", "module example.com/cfgcli\n")
	writeTestFile(t, dir, "main.go", "package main\nfunc main() {}\n")
	writeTestFile(t, dir, ".golangci.yml", "version: \"2\"\n")

	cfgFile := filepath.Join(t.TempDir(), "custom.yaml")
	writeTestFile(t, filepath.Dir(cfgFile), filepath.Base(cfgFile), `version: 1
disable_tools:
  - golangci-lint
phases:
  lint:
    check: ["go", "vet", "./..."]
    fix: ["gofmt", "-w", "."]
`)

	mock := executor.NewMockExecutor()
	var stdout, stderr bytes.Buffer

	// plan --config uses custom lint command.
	code := run(context.Background(), []string{"plan", "--config", cfgFile, dir}, &stdout, &stderr, mock)
	if code != 0 || !strings.Contains(stdout.String(), "go vet ./...") {
		t.Fatalf("plan --config exit=%d stdout=%q stderr=%q", code, stdout.String(), stderr.String())
	}

	// check --config executes configured command.
	now := time.Now()
	execMock := executor.NewMockExecutor()
	execMock.ExpectCommand("go").WillReturn(&executor.ExecutionResult{
		Command: "go", ExitCode: 0, StartTime: now, EndTime: now,
	}, nil).Once().Build()
	stdout.Reset()
	stderr.Reset()
	code = run(context.Background(), []string{"check", "--only", "lint", "--config", cfgFile, dir}, &stdout, &stderr, execMock)
	if code != 0 {
		t.Fatalf("check --config exit=%d stdout=%q stderr=%q", code, stdout.String(), stderr.String())
	}

	// fix --config executes configured fix command.
	fixMock := executor.NewMockExecutor()
	fixMock.ExpectCommand("gofmt").WillReturn(&executor.ExecutionResult{
		Command: "gofmt", ExitCode: 0, StartTime: now, EndTime: now,
	}, nil).Once().Build()
	stdout.Reset()
	stderr.Reset()
	code = run(context.Background(), []string{"fix", "--only", "lint", "--config", cfgFile, dir}, &stdout, &stderr, fixMock)
	if code != 0 {
		t.Fatalf("fix --config exit=%d stdout=%q stderr=%q", code, stdout.String(), stderr.String())
	}

	// doctor --config passes even though golangci-lint is missing on PATH because disable_tools suppresses it.
	stdout.Reset()
	stderr.Reset()
	code = run(context.Background(), []string{"doctor", "--config", cfgFile, dir}, &stdout, &stderr, mock)
	if code != 0 {
		t.Fatalf("doctor --config healthy exit=%d stdout=%q stderr=%q", code, stdout.String(), stderr.String())
	}
	if !strings.Contains(stdout.String(), "configs: ") || !strings.Contains(stdout.String(), "devcheck=") {
		t.Fatalf("doctor --config missing devcheck config entry:\n%s", stdout.String())
	}

	// Invalid .devcheck.yaml is caught cleanly by doctor with exit 1.
	writeTestFile(t, dir, ".devcheck.yaml", "version: 99\nunknown_field: true\n")
	stdout.Reset()
	stderr.Reset()
	code = run(context.Background(), []string{"doctor", "--json", dir}, &stdout, &stderr, mock)
	if code != 1 {
		t.Fatalf("doctor invalid config exit=%d stdout=%q stderr=%q", code, stdout.String(), stderr.String())
	}
	var doc render.DoctorReport
	if err := json.Unmarshal(stdout.Bytes(), &doc); err != nil {
		t.Fatalf("decode doctor json: %v\n%s", err, stdout.String())
	}
	if doc.Status != render.DoctorStatusFail {
		t.Fatalf("expected fail status, got %q", doc.Status)
	}
	foundCfgFail := false
	for _, c := range doc.Checks {
		if c.Name == "config" && c.Status == render.DoctorStatusFail {
			foundCfgFail = true
		}
	}
	if !foundCfgFail {
		t.Fatalf("expected failing config check in %+v", doc.Checks)
	}
}

func withBinsOnPath(t *testing.T, names ...string) {
	t.Helper()
	binDir := t.TempDir()
	for _, name := range names {
		path := filepath.Join(binDir, name)
		if err := os.WriteFile(path, []byte("#!/bin/sh\n"), 0o600); err != nil {
			t.Fatal(err)
		}
		if err := os.Chmod(path, 0o755); err != nil {
			t.Fatal(err)
		}
	}
	t.Setenv("PATH", binDir)
}
