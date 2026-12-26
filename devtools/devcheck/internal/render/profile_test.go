package render

import (
	"bytes"
	"encoding/json"
	"reflect"
	"strings"
	"testing"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
)

func sampleProfile() *profile.RepoProfile {
	return &profile.RepoProfile{
		Root:          "/tmp/demo",
		Name:          "demo",
		HasGit:        true,
		DefaultBranch: "main",
		Guides:        []string{"AGENTS.md", "CLAUDE.md", ".editorconfig"},
		Infra:         []string{"ansible:ansible", "docker:."},
		ConfigFiles: map[string]string{
			"golangci-lint": ".golangci.yml",
			"ruff":          "pyproject.toml",
		},
		BuildSystems: []profile.BuildSystemInfo{
			{
				Name: "make",
				Kind: "make",
				Root: ".",
				Targets: []profile.Task{
					{Name: "check", Kind: profile.TaskKindCheck, Command: "make", Args: []string{"check"}},
					{Name: "lint", Kind: profile.TaskKindLint, Command: "make", Args: []string{"lint"}},
					{Name: "test", Kind: profile.TaskKindTest, Command: "make", Args: []string{"test"}},
				},
			},
			{
				Name: "bazel",
				Kind: "bazel",
				Root: ".",
				Targets: []profile.Task{
					{Name: "//...", Kind: profile.TaskKindTest, Command: "bazel", Args: []string{"test", "//..."}},
					{Name: "//...", Kind: profile.TaskKindBuild, Command: "bazel", Args: []string{"build", "//..."}},
				},
			},
			{
				Name: "mise",
				Kind: "mise",
				Root: ".",
				Configs: map[string]string{
					"mise.toml": "mise.toml",
					"tool.go":   "1.26.0",
					"tool.node": "22.0.0",
				},
			},
		},
		Units: []profile.Unit{
			{
				Path: ".",
				Languages: []profile.LanguageStat{
					{Name: "go", Version: "1.26.0", FileCount: 12},
				},
				Frameworks: []string{"cobra", "grpc"},
				Configs:    map[string]string{"go.mod": "go.mod", "golangci-lint": ".golangci.yml"},
			},
			{
				Path: "web/app",
				Languages: []profile.LanguageStat{
					{Name: "typescript", Version: "^5.7", FileCount: 8},
				},
				PackageManager: "pnpm",
				Frameworks:     []string{"next", "react"},
				Tasks: []profile.Task{
					{Name: "lint", Kind: profile.TaskKindLint, Command: "pnpm", Args: []string{"run", "lint"}, Dir: "web/app"},
					{Name: "lint-a", Kind: profile.TaskKindLint, Command: "pnpm", Args: []string{"run", "lint-a"}, Dir: "web/app"},
					{Name: "lint-b", Kind: profile.TaskKindLint, Command: "pnpm", Args: []string{"run", "lint-b"}, Dir: "web/app"},
					{Name: "lint-c", Kind: profile.TaskKindLint, Command: "pnpm", Args: []string{"run", "lint-c"}, Dir: "web/app"},
					{Name: "lint-d", Kind: profile.TaskKindLint, Command: "pnpm", Args: []string{"run", "lint-d"}, Dir: "web/app"},
				},
			},
		},
		CI: []profile.CIJob{
			{
				Workflow: "CI",
				Name:     "Verify",
				File:     ".github/workflows/ci.yml",
				Commands: []string{"make check", "bazel test //...", "go vet ./...", "ruff check", "mypy ."},
			},
			{
				Workflow: "CI",
				Name:     "Upload",
				File:     ".github/workflows/ci.yml",
			},
		},
		ToolHealth: []profile.ToolStatus{
			{Name: "go", Available: true, Path: "/usr/bin/go"},
			{Name: "golangci-lint", Available: false, RequiredBy: []string{"go", ".golangci.yml"}},
		},
		Notes: []string{"Run make generate-ansible after editing packages_data.go"},
	}
}

func TestWriteProfileCompactSummaryAndFull(t *testing.T) {
	prof := sampleProfile()

	var summaryBuf bytes.Buffer
	if err := WriteProfile(&summaryBuf, prof, Options{Depth: DepthSummary}); err != nil {
		t.Fatalf("summary render failed: %v", err)
	}
	out := summaryBuf.String()
	for _, want := range []string{
		"repo: demo (git: main, monorepo)",
		"guides: .editorconfig, AGENTS.md, CLAUDE.md",
		"build: bazel (primary), make, mise (tools: go=1.26.0, node=22.0.0)",
		"stacks:",
		".: go 1.26.0 (12 files) | deps: cobra, grpc | cfg: go.mod, golangci-lint",
		"web/app: typescript ^5.7 (8 files) | pm: pnpm | deps: next, react",
		"infra: ansible:ansible, docker:.",
		"configs: golangci-lint=.golangci.yml, ruff=pyproject.toml",
		"tasks:",
		"check: make check",
		"lint: make lint",
		"+1 more",
		"ci:",
		"CI / Verify: make check; bazel test //...; go vet ./...; ruff check; +1 more",
		"layout:",
		"web (typescript)",
		"notes:",
		"Run make generate-ansible after editing packages_data.go",
		"missing_tools:",
		"golangci-lint (.golangci.yml, go)",
	} {
		if !strings.Contains(out, want) {
			t.Errorf("summary output missing %q:\n%s", want, out)
		}
	}
	if strings.Contains(out, "CI / Upload") {
		t.Errorf("summary should omit command-less CI job when others have commands:\n%s", out)
	}

	var fullBuf bytes.Buffer
	if err := WriteProfile(&fullBuf, prof, Options{Depth: DepthFull}); err != nil {
		t.Fatalf("full render failed: %v", err)
	}
	fullOut := fullBuf.String()
	for _, want := range []string{
		"mypy .",
		"CI / Upload: (no run checks)",
		"web/app (typescript)",
	} {
		if !strings.Contains(fullOut, want) {
			t.Errorf("full output missing %q:\n%s", want, fullOut)
		}
	}
}

func TestSingleRootOmitsLayoutAndMissingToolsWhenHealthy(t *testing.T) {
	prof := &profile.RepoProfile{
		Root:   "/tmp/solo",
		Name:   "solo",
		HasGit: false,
		Units: []profile.Unit{
			{Path: ".", Languages: []profile.LanguageStat{{Name: "go", FileCount: 3}}},
		},
		ToolHealth: []profile.ToolStatus{
			{Name: "go", Available: true, Path: "/usr/bin/go"},
		},
	}

	var buf bytes.Buffer
	if err := WriteProfile(&buf, prof, Options{Depth: DepthSummary}); err != nil {
		t.Fatal(err)
	}
	out := buf.String()
	if !strings.Contains(out, "repo: solo (no-vcs)") {
		t.Fatalf("unexpected header:\n%s", out)
	}
	if strings.Contains(out, "layout:") {
		t.Fatalf("single-root summary should omit layout:\n%s", out)
	}
	if strings.Contains(out, "missing_tools:") {
		t.Fatalf("healthy repo should omit missing_tools:\n%s", out)
	}

	buf.Reset()
	if err := WriteProfile(&buf, prof, Options{Depth: DepthFull}); err != nil {
		t.Fatal(err)
	}
	if !strings.Contains(buf.String(), "layout:") {
		t.Fatalf("full depth should include layout on single-root repo:\n%s", buf.String())
	}
}

func TestSectionsFilterCompactAndJSON(t *testing.T) {
	prof := sampleProfile()

	var compactBuf bytes.Buffer
	if err := WriteProfile(&compactBuf, prof, Options{Sections: []Section{SectionCI, SectionGuides}}); err != nil {
		t.Fatal(err)
	}
	compactOut := compactBuf.String()
	if !strings.Contains(compactOut, "guides:") || !strings.Contains(compactOut, "ci:") {
		t.Fatalf("missing requested sections:\n%s", compactOut)
	}
	for _, unexpected := range []string{"repo:", "stacks:", "tasks:", "layout:", "configs:", "missing_tools:"} {
		if strings.Contains(compactOut, unexpected) {
			t.Errorf("unexpected section %q in filtered output:\n%s", unexpected, compactOut)
		}
	}

	var jsonBuf1, jsonBuf2 bytes.Buffer
	if err := WriteProfile(&jsonBuf1, prof, Options{JSON: true}); err != nil {
		t.Fatal(err)
	}
	if err := WriteProfile(&jsonBuf2, prof, Options{JSON: true}); err != nil {
		t.Fatal(err)
	}
	if jsonBuf1.String() != jsonBuf2.String() {
		t.Fatal("JSON rendering is not deterministic")
	}
	var decoded profile.RepoProfile
	if err := json.Unmarshal(jsonBuf1.Bytes(), &decoded); err != nil {
		t.Fatalf("invalid JSON: %v", err)
	}
	if decoded.Name != "demo" || len(decoded.Units) != 2 || len(decoded.CI) != 2 {
		t.Fatalf("unexpected decoded profile: %+v", decoded)
	}

	var filteredJSON bytes.Buffer
	if err := WriteProfile(&filteredJSON, prof, Options{JSON: true, Sections: []Section{SectionTasks}}); err != nil {
		t.Fatal(err)
	}
	var filtered profile.RepoProfile
	if err := json.Unmarshal(filteredJSON.Bytes(), &filtered); err != nil {
		t.Fatal(err)
	}
	if len(filtered.CI) != 0 || len(filtered.Guides) != 0 || len(filtered.ToolHealth) != 0 {
		t.Fatalf("filtered JSON leaked unselected sections: %+v", filtered)
	}
	if len(filtered.BuildSystems) == 0 || len(filtered.Units) != 1 {
		t.Fatalf("filtered JSON missing task containers: %+v", filtered)
	}
}

func TestParseDepthAndSections(t *testing.T) {
	d, err := ParseDepth("")
	if err != nil || d != DepthSummary {
		t.Fatalf("ParseDepth(\"\") = %q, %v", d, err)
	}
	if _, err := ParseDepth("verbose"); err == nil {
		t.Fatal("expected error for invalid depth")
	}

	secs, err := ParseSections("stack, tasks, stack, ci")
	if err != nil {
		t.Fatal(err)
	}
	want := []Section{SectionStack, SectionTasks, SectionCI}
	if !reflect.DeepEqual(secs, want) {
		t.Fatalf("ParseSections = %v, want %v", secs, want)
	}
	if _, err := ParseSections("bogus"); err == nil {
		t.Fatal("expected error for invalid section")
	}
}
