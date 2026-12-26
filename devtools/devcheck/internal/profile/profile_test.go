package profile

import (
	"encoding/json"
	"path/filepath"
	"reflect"
	"strings"
	"testing"
)

func TestEnumsValid(t *testing.T) {
	for _, p := range Phases() {
		if !p.Valid() {
			t.Errorf("Phase %q should be valid", p)
		}
	}
	if Phase("unknown").Valid() {
		t.Error("unknown Phase should be invalid")
	}

	validKinds := []TaskKind{
		TaskKindFormat, TaskKindLint, TaskKindTypecheck, TaskKindTest,
		TaskKindBuild, TaskKindGenerate, TaskKindCheck, TaskKindOther,
	}
	for _, k := range validKinds {
		if !k.Valid() {
			t.Errorf("TaskKind %q should be valid", k)
		}
	}
	if TaskKind("deploy").Valid() {
		t.Error("unknown TaskKind should be invalid")
	}

	validDiagKinds := []DiagnosticKind{
		DiagnosticFormat, DiagnosticLint, DiagnosticTypecheck, DiagnosticTest, DiagnosticBuild,
	}
	for _, k := range validDiagKinds {
		if !k.Valid() {
			t.Errorf("DiagnosticKind %q should be valid", k)
		}
	}
	if DiagnosticKind("other").Valid() {
		t.Error("unknown DiagnosticKind should be invalid")
	}

	validSeverities := []Severity{SeverityError, SeverityWarning, SeverityInfo, SeverityHint}
	for _, s := range validSeverities {
		if !s.Valid() {
			t.Errorf("Severity %q should be valid", s)
		}
	}
	if Severity("fatal").Valid() {
		t.Error("unknown Severity should be invalid")
	}
}

func TestRepoProfileValidate(t *testing.T) {
	absRoot := t.TempDir()
	valid := &RepoProfile{
		Root:   absRoot,
		Name:   filepath.Base(absRoot),
		HasGit: true,
		BuildSystems: []BuildSystemInfo{
			{
				Name: "make",
				Root: ".",
				Targets: []Task{
					{Name: "test", Kind: TaskKindTest, Command: "make", Args: []string{"test"}},
				},
			},
		},
		Units: []Unit{
			{
				Path:      ".",
				Languages: []LanguageStat{{Name: "go", Version: "1.26.0", FileCount: 3}},
				Tasks:     []Task{{Name: "test", Kind: TaskKindTest, Command: "go", Args: []string{"test", "./..."}}},
			},
		},
		CI:         []CIJob{{Workflow: "ci", Name: "test", File: ".github/workflows/ci.yml"}},
		ToolHealth: []ToolStatus{{Name: "go", Available: true, Path: "/usr/bin/go"}},
	}
	if err := valid.Validate(); err != nil {
		t.Fatalf("expected valid profile, got error: %v", err)
	}

	cases := []struct {
		name string
		prof *RepoProfile
		want string
	}{
		{name: "nil", prof: nil, want: "nil"},
		{name: "empty root", prof: &RepoProfile{}, want: "root cannot be empty"},
		{name: "relative root", prof: &RepoProfile{Root: "rel/path"}, want: "absolute"},
		{
			name: "bad build system",
			prof: &RepoProfile{Root: absRoot, BuildSystems: []BuildSystemInfo{{Root: "."}}},
			want: "buildSystems[0]",
		},
		{
			name: "bad unit file count",
			prof: &RepoProfile{Root: absRoot, Units: []Unit{{Path: ".", Languages: []LanguageStat{{Name: "go", FileCount: -1}}}}},
			want: "fileCount",
		},
		{
			name: "bad task kind",
			prof: &RepoProfile{Root: absRoot, Units: []Unit{{Path: ".", Tasks: []Task{{Name: "t", Kind: "bogus", Command: "x"}}}}},
			want: "invalid task kind",
		},
		{
			name: "bad ci job",
			prof: &RepoProfile{Root: absRoot, CI: []CIJob{{Name: "build"}}},
			want: "ci[0]",
		},
		{
			name: "bad tool health",
			prof: &RepoProfile{Root: absRoot, ToolHealth: []ToolStatus{{Available: false}}},
			want: "toolHealth[0]",
		},
	}

	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			err := tc.prof.Validate()
			if err == nil {
				t.Fatalf("expected error containing %q, got nil", tc.want)
			}
			if !strings.Contains(err.Error(), tc.want) {
				t.Fatalf("expected error containing %q, got %q", tc.want, err.Error())
			}
		})
	}
}

func TestDiagnosticValidateAndString(t *testing.T) {
	valid := &Diagnostic{
		Kind:     DiagnosticLint,
		Tool:     "ruff",
		File:     "app.py",
		Line:     10,
		Col:      4,
		EndLine:  10,
		EndCol:   12,
		Severity: SeverityWarning,
		Message:  "unused import",
	}
	if err := valid.Validate(); err != nil {
		t.Fatalf("unexpected error: %v", err)
	}
	if got := valid.String(); got != "app.py:10:4: warning: unused import [ruff]" {
		t.Fatalf("unexpected String(): %q", got)
	}

	testOnly := &Diagnostic{
		Kind:     DiagnosticTest,
		Tool:     "go-test",
		TestName: "TestAdd",
		Severity: SeverityError,
		Message:  "expected 3 got 4",
	}
	if err := testOnly.Validate(); err != nil {
		t.Fatalf("expected test-only diagnostic to be valid, got: %v", err)
	}
	if got := testOnly.String(); got != "TestAdd: error: expected 3 got 4 [go-test]" {
		t.Fatalf("unexpected String(): %q", got)
	}

	cases := []struct {
		name string
		diag *Diagnostic
	}{
		{name: "nil", diag: nil},
		{name: "bad kind", diag: &Diagnostic{Kind: "bad", Tool: "x", File: "a", Severity: SeverityError, Message: "m"}},
		{name: "bad severity", diag: &Diagnostic{Kind: DiagnosticLint, Tool: "x", File: "a", Severity: "bad", Message: "m"}},
		{name: "missing tool", diag: &Diagnostic{Kind: DiagnosticLint, File: "a", Severity: SeverityError, Message: "m"}},
		{name: "missing file and test", diag: &Diagnostic{Kind: DiagnosticLint, Tool: "x", Severity: SeverityError, Message: "m"}},
		{name: "missing message", diag: &Diagnostic{Kind: DiagnosticLint, Tool: "x", File: "a", Severity: SeverityError}},
		{name: "negative line", diag: &Diagnostic{Kind: DiagnosticLint, Tool: "x", File: "a", Line: -1, Severity: SeverityError, Message: "m"}},
		{name: "endLine before line", diag: &Diagnostic{Kind: DiagnosticLint, Tool: "x", File: "a", Line: 5, EndLine: 3, Severity: SeverityError, Message: "m"}},
		{name: "endCol before col", diag: &Diagnostic{Kind: DiagnosticLint, Tool: "x", File: "a", Line: 5, Col: 8, EndLine: 5, EndCol: 2, Severity: SeverityError, Message: "m"}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			if err := tc.diag.Validate(); err == nil {
				t.Fatal("expected error, got nil")
			}
		})
	}
}

func TestNormalizeDeterministicOrdering(t *testing.T) {
	absRoot := t.TempDir()
	prof := &RepoProfile{
		Root:   absRoot,
		Name:   "demo",
		Guides: []string{"./docs/AGENTS.md", "CLAUDE.md", "AGENTS.md", "CLAUDE.md"},
		Infra:  []string{"terraform", "docker", "terraform"},
		BuildSystems: []BuildSystemInfo{
			{Name: "make", Root: "web"},
			{
				Name: "bazel",
				Root: ".",
				Targets: []Task{
					{Name: "test", Kind: TaskKindTest, Command: "bazel", SourceFile: "./BUILD.bazel"},
					{Name: "format", Kind: TaskKindFormat, Command: "bazel", SourceFile: "tools/BUILD.bazel"},
				},
			},
		},
		Units: []Unit{
			{
				Path:       "./web/",
				Frameworks: []string{"vitest", "react", "react"},
				Languages: []LanguageStat{
					{Name: "typescript", FileCount: 2},
					{Name: "javascript", FileCount: 1},
				},
				Tasks: []Task{
					{Name: "test", Kind: TaskKindTest, Command: "pnpm"},
					{Name: "build", Kind: TaskKindBuild, Command: "pnpm"},
				},
			},
			{Path: ""},
		},
		CI: []CIJob{
			{Workflow: "release", Name: "pub", File: ".github/workflows/release.yml"},
			{Workflow: "ci", Name: "lint", File: ".github/workflows/ci.yml"},
		},
		ToolHealth: []ToolStatus{
			{Name: "ruff", RequiredBy: []string{"python", "ruff.toml", "python"}, NeededBy: []string{"lint", "format", "lint"}},
			{Name: "go", Available: true},
		},
		Notes: []string{"  Run make generate  ", "Second note", "Run make generate", ""},
	}

	prof.Normalize()

	wantNotes := []string{"Run make generate", "Second note"}
	if !reflect.DeepEqual(prof.Notes, wantNotes) {
		t.Fatalf("Notes = %v, want %v", prof.Notes, wantNotes)
	}

	wantGuides := []string{"AGENTS.md", "CLAUDE.md", "docs/AGENTS.md"}
	if !reflect.DeepEqual(prof.Guides, wantGuides) {
		t.Fatalf("Guides = %v, want %v", prof.Guides, wantGuides)
	}
	wantInfra := []string{"docker", "terraform"}
	if !reflect.DeepEqual(prof.Infra, wantInfra) {
		t.Fatalf("Infra = %v, want %v", prof.Infra, wantInfra)
	}
	if prof.BuildSystems[0].Name != "bazel" || prof.BuildSystems[1].Root != "web" {
		t.Fatalf("BuildSystems order wrong: %+v", prof.BuildSystems)
	}
	if prof.BuildSystems[0].Targets[0].Name != "format" || prof.BuildSystems[0].Targets[0].SourceFile != "tools/BUILD.bazel" {
		t.Fatalf("Targets order wrong: %+v", prof.BuildSystems[0].Targets)
	}
	if prof.Units[0].Path != "." || prof.Units[1].Path != "web" {
		t.Fatalf("Units order wrong: %+v", prof.Units)
	}
	if prof.Units[1].Languages[0].Name != "javascript" || prof.Units[1].Languages[1].Name != "typescript" {
		t.Fatalf("Languages order wrong: %+v", prof.Units[1].Languages)
	}
	if !reflect.DeepEqual(prof.Units[1].Frameworks, []string{"react", "vitest"}) {
		t.Fatalf("Frameworks = %v", prof.Units[1].Frameworks)
	}
	if prof.Units[1].Tasks[0].Name != "build" || prof.Units[1].Tasks[1].Name != "test" {
		t.Fatalf("Tasks order wrong: %+v", prof.Units[1].Tasks)
	}
	if prof.CI[0].Workflow != "ci" || prof.CI[1].Workflow != "release" {
		t.Fatalf("CI order wrong: %+v", prof.CI)
	}
	if prof.ToolHealth[0].Name != "go" || prof.ToolHealth[1].Name != "ruff" {
		t.Fatalf("ToolHealth order wrong: %+v", prof.ToolHealth)
	}
	if !reflect.DeepEqual(prof.ToolHealth[1].RequiredBy, []string{"python", "ruff.toml"}) {
		t.Fatalf("RequiredBy = %v", prof.ToolHealth[1].RequiredBy)
	}
	if !reflect.DeepEqual(prof.ToolHealth[1].NeededBy, []string{"format", "lint"}) {
		t.Fatalf("NeededBy = %v", prof.ToolHealth[1].NeededBy)
	}

	raw, err := json.Marshal(prof)
	if err != nil {
		t.Fatalf("json.Marshal failed: %v", err)
	}
	var roundTrip RepoProfile
	if err := json.Unmarshal(raw, &roundTrip); err != nil {
		t.Fatalf("json.Unmarshal failed: %v", err)
	}
	if !reflect.DeepEqual(prof, &roundTrip) {
		t.Fatalf("JSON round-trip mismatch:\ngot:  %+v\nwant: %+v", roundTrip, *prof)
	}
}
