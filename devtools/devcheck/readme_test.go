package devcheck_test

import (
	"os"
	"path/filepath"
	"regexp"
	"runtime"
	"strings"
	"testing"
)

func TestDevcheckReadme(t *testing.T) {
	doc := readDevcheckReadme(t)

	overview := section(t, doc, "* Overview")
	for _, want := range []string{"inspect", "plan", "check", "fix", "doctor", "--json"} {
		if !strings.Contains(overview, want) {
			t.Errorf("overview lacks %q", want)
		}
	}

	if strings.Contains(doc, "PRD") || regexp.MustCompile(`#\d+`).MatchString(doc) {
		t.Error("README still has a PRD note or an unlinked issue number")
	}
	if strings.Contains(doc, "BUILD_WORKING_DIRECTORY") {
		t.Error("README still names BUILD_WORKING_DIRECTORY")
	}

	commands := section(t, doc, "* Commands and Usage")
	for _, want := range []string{
		"** inspect",
		"** plan",
		"** check and fix",
		"** doctor",
		"version",
		"update",
		"skill",
		"--json",
		"--sections",
		"--depth",
		"--only",
		"--lang",
		"--unit",
		"--direct",
		"--changed",
		"--staged",
		"--base",
		"--fail-fast",
		"--max-issues",
		"--all",
		"--config",
		"--verbose",
		"--fix",
		"--offline",
		"repo: experimental (git: main, monorepo)",
		"plan: experimental (mode: check)",
		"plan: experimental (mode: fix)",
	} {
		if !strings.Contains(commands, want) {
			t.Errorf("commands section lacks %q", want)
		}
	}

	detection := section(t, doc, "* Detection and Language Support")
	const link = "[[file:../linters/README.org][unnecessary-interface-assertion-linter]]"
	if !strings.Contains(detection, link) {
		t.Error("Go lint fallback does not link the linters README")
	}
	for _, want := range []string{"Go", "Python", "JS/TS", "Rust", "Shell", "Protobuf", "Bazel", "Make", "Just", "Task", "mise"} {
		if !strings.Contains(detection, want) {
			t.Errorf("detection section lacks %q", want)
		}
	}

	for _, heading := range []string{
		"* Structured Output and Diagnostics",
		"* Configuration (.devcheck.yaml)",
		"* Fit with factory, docsync, and genfiles",
		"* Exit codes",
		"* Standard CLI protocol",
	} {
		_ = section(t, doc, heading)
	}
}

func section(t *testing.T, doc, heading string) string {
	t.Helper()
	start := strings.Index(doc, "\n"+heading+"\n")
	if start < 0 {
		t.Fatalf("missing heading %s", heading)
	}
	start += len("\n" + heading + "\n")
	rest := doc[start:]
	if next := strings.Index(rest, "\n* "); next >= 0 {
		return rest[:next]
	}
	return rest
}

func readDevcheckReadme(t *testing.T) string {
	t.Helper()
	var candidates []string
	if _, file, _, ok := runtime.Caller(0); ok {
		candidates = append(candidates, filepath.Join(filepath.Dir(file), "README.org"))
	}
	if src := os.Getenv("TEST_SRCDIR"); src != "" {
		ws := os.Getenv("TEST_WORKSPACE")
		if ws == "" {
			ws = "_main"
		}
		candidates = append(candidates, filepath.Join(src, ws, "devtools", "devcheck", "README.org"))
	}
	for _, path := range candidates {
		body, err := os.ReadFile(path)
		if err != nil {
			continue
		}
		return string(body)
	}
	t.Fatal("README.org not found")
	return ""
}
