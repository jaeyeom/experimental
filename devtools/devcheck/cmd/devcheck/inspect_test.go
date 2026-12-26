package main

import (
	"bytes"
	"context"
	"encoding/json"
	"os"
	"path/filepath"
	"strings"
	"testing"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
	executor "github.com/jaeyeom/go-cmdexec"
)

func TestInspectSubcommandCompactJSONAndFilters(t *testing.T) {
	dir := t.TempDir()
	writeTestFile(t, dir, "AGENTS.md", "# agents\n")
	writeTestFile(t, dir, "go.mod", "module example.com/inspect\n\ngo 1.26.0\n")
	writeTestFile(t, dir, "main.go", "package main\nfunc main() {}\n")
	writeTestFile(t, dir, "Makefile", "check:\n\tgo test ./...\n")
	writeTestFile(t, dir, ".github/workflows/ci.yml", "name: CI\njobs:\n  test:\n    steps:\n      - run: make check\n")
	writeTestFile(t, dir, ".github/workflows/broken.yml", "jobs: [invalid\n")

	mock := executor.NewMockExecutor()
	var stdout, stderr bytes.Buffer
	code := run(context.Background(), []string{"inspect", dir}, &stdout, &stderr, mock)
	if code != 0 || stderr.Len() != 0 {
		t.Fatalf("inspect exit=%d stderr=%q", code, stderr.String())
	}
	if len(mock.CallHistory) != 0 {
		t.Fatalf("inspect must not execute commands, got %d", len(mock.CallHistory))
	}
	out := stdout.String()
	for _, want := range []string{"repo:", "guides: AGENTS.md", "build: make", "go 1.26.0 (1 files)", "check: make check", "CI / test: make check"} {
		if !strings.Contains(out, want) {
			t.Errorf("compact inspect missing %q:\n%s", want, out)
		}
	}

	stdout.Reset()
	code = run(context.Background(), []string{"inspect", "--json", dir}, &stdout, &stderr, mock)
	if code != 0 {
		t.Fatalf("inspect --json exit=%d stderr=%q", code, stderr.String())
	}
	var prof profile.RepoProfile
	if err := json.Unmarshal(stdout.Bytes(), &prof); err != nil {
		t.Fatalf("invalid json: %v\n%s", err, stdout.String())
	}
	if prof.Root != dir || len(prof.CI) != 1 {
		t.Fatalf("unexpected profile json: %+v", prof)
	}

	stdout.Reset()
	code = run(context.Background(), []string{"inspect", "--sections", "ci,guides", "--depth", "full", dir}, &stdout, &stderr, mock)
	if code != 0 {
		t.Fatalf("inspect filtered exit=%d stderr=%q", code, stderr.String())
	}
	if !strings.Contains(stdout.String(), "guides: AGENTS.md") || strings.Contains(stdout.String(), "build:") {
		t.Fatalf("unexpected filtered output:\n%s", stdout.String())
	}

	t.Setenv("BUILD_WORKING_DIRECTORY", dir)
	stdout.Reset()
	code = run(context.Background(), []string{"inspect", "."}, &stdout, &stderr, mock)
	if code != 0 || !strings.Contains(stdout.String(), "repo: "+filepath.Base(dir)+" ") {
		t.Fatalf("inspect '.' with BUILD_WORKING_DIRECTORY exit=%d stdout=%q stderr=%q", code, stdout.String(), stderr.String())
	}
}

func TestInspectSubcommandExitCodes(t *testing.T) {
	mock := executor.NewMockExecutor()
	tests := []struct {
		name string
		args []string
		want int
	}{
		{name: "help", args: []string{"inspect", "-h"}, want: 0},
		{name: "unknown flag", args: []string{"inspect", "--bogus"}, want: 2},
		{name: "invalid section", args: []string{"inspect", "--sections", "nope"}, want: 2},
		{name: "invalid depth", args: []string{"inspect", "--depth", "huge"}, want: 2},
		{name: "extra args", args: []string{"inspect", "a", "b"}, want: 2},
		{name: "missing path", args: []string{"inspect", filepath.Join(t.TempDir(), "missing")}, want: 1},
		{name: "missing config flag", args: []string{"inspect", "--config", filepath.Join(t.TempDir(), "nope.yaml")}, want: 1},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			var stdout, stderr bytes.Buffer
			got := run(context.Background(), tt.args, &stdout, &stderr, mock)
			if got != tt.want {
				t.Fatalf("args %v: exit = %d, want %d (stderr=%q)", tt.args, got, tt.want, stderr.String())
			}
		})
	}
}

func TestInspectSubcommandWithDevcheckConfig(t *testing.T) {
	dir := t.TempDir()
	writeTestFile(t, dir, "go.mod", "module example.com/cfg\n\ngo 1.26.0\n")
	writeTestFile(t, dir, "main.go", "package main\nfunc main() {}\n")
	writeTestFile(t, dir, "testdata/bad.py", "print(1)\n")
	writeTestFile(t, dir, "Makefile", "test:\n\tgo test ./...\ninternal-prep:\n\techo prep\n")
	writeTestFile(t, dir, ".devcheck.yaml", `version: 1
ignore:
  - "testdata/**"
inspect:
  hide_tasks:
    - "internal-*"
  notes:
    - "Run make generate after editing data"
`)

	mock := executor.NewMockExecutor()
	var stdout, stderr bytes.Buffer
	code := run(context.Background(), []string{"inspect", dir}, &stdout, &stderr, mock)
	if code != 0 || stderr.Len() != 0 {
		t.Fatalf("inspect exit=%d stderr=%q", code, stderr.String())
	}
	out := stdout.String()
	for _, want := range []string{
		"guides: .devcheck.yaml",
		"configs: devcheck=.devcheck.yaml",
		"notes:",
		"Run make generate after editing data",
	} {
		if !strings.Contains(out, want) {
			t.Errorf("inspect output missing %q:\n%s", want, out)
		}
	}
	for _, bad := range []string{"python", "internal-prep"} {
		if strings.Contains(out, bad) {
			t.Errorf("inspect output unexpectedly contained %q:\n%s", bad, out)
		}
	}
}

func writeTestFile(t *testing.T, root, rel, content string) {
	t.Helper()
	abs := filepath.Join(root, filepath.FromSlash(rel))
	if err := os.MkdirAll(filepath.Dir(abs), 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(abs, []byte(content), 0o600); err != nil {
		t.Fatal(err)
	}
}
