package plan

import (
	"context"
	"fmt"
	"reflect"
	"slices"
	"strings"
	"testing"
	"time"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/stack"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/usercfg"
)

type fakeProber map[string]bool

func (f fakeProber) LookPath(file string) (string, error) {
	if f[file] {
		return "/bin/" + file, nil
	}
	return "", fmt.Errorf("not found: %s", file)
}

type fakeGitRunner struct {
	outputs map[string][]byte
	errs    map[string]error
}

func (f *fakeGitRunner) Run(_ context.Context, _ string, args ...string) ([]byte, error) {
	key := strings.Join(args, " ")
	if err, ok := f.errs[key]; ok {
		return nil, err
	}
	if out, ok := f.outputs[key]; ok {
		return out, nil
	}
	return nil, fmt.Errorf("unexpected git call: %s", key)
}

func polyglotProfileAndSpecs() (*profile.RepoProfile, []stack.ToolSpec) {
	prof := &profile.RepoProfile{
		Root:   "/repo",
		Name:   "poly",
		HasGit: true,
		Units: []profile.Unit{
			{Path: ".", Languages: []profile.LanguageStat{{Name: "go"}, {Name: "python"}, {Name: "typescript"}, {Name: "rust"}}},
		},
	}
	specs := []stack.ToolSpec{
		{Name: "gofumpt", Phase: profile.PhaseFormat, Language: "go", Command: "gofumpt", CheckArgs: []string{"-l", "."}, FixArgs: []string{"-w", "."}, ChangedMode: stack.ChangedFiles, Extensions: []string{".go"}, Dir: "."},
		{Name: "gofmt", Phase: profile.PhaseFormat, Language: "go", Command: "gofmt", CheckArgs: []string{"-l", "."}, FixArgs: []string{"-w", "."}, ChangedMode: stack.ChangedFiles, Extensions: []string{".go"}, Dir: "."},
		{Name: "golangci-lint", Phase: profile.PhaseLint, Language: "go", Command: "golangci-lint", CheckArgs: []string{"run", "--output.json.path=stdout"}, FixArgs: []string{"run", "--fix"}, ChangedMode: stack.ChangedGoPkgs, Extensions: []string{".go"}, Dir: "."},
		{Name: "go-vet", Phase: profile.PhaseLint, Language: "go", Command: "go", CheckArgs: []string{"vet", "./..."}, ChangedMode: stack.ChangedGoPkgs, Extensions: []string{".go"}, Dir: "."},
		{Name: "go-build", Phase: profile.PhaseTypecheck, Language: "go", Command: "go", CheckArgs: []string{"build", "./..."}, ChangedMode: stack.ChangedGoPkgs, Extensions: []string{".go"}, Dir: "."},
		{Name: "go-test", Phase: profile.PhaseTest, Language: "go", Command: "go", CheckArgs: []string{"test", "./..."}, ChangedMode: stack.ChangedGoPkgs, Extensions: []string{".go"}, Dir: "."},
		{Name: "ruff-format", Phase: profile.PhaseFormat, Language: "python", Command: "ruff", CheckArgs: []string{"format", "--check"}, FixArgs: []string{"format"}, ChangedMode: stack.ChangedFiles, Extensions: []string{".py"}, Dir: "."},
		{Name: "black", Phase: profile.PhaseFormat, Language: "python", Command: "black", CheckArgs: []string{"--check", "."}, FixArgs: []string{"."}, ChangedMode: stack.ChangedFiles, Extensions: []string{".py"}, Dir: "."},
		{Name: "ruff-check", Phase: profile.PhaseLint, Language: "python", Command: "ruff", CheckArgs: []string{"check", "--output-format", "json"}, FixArgs: []string{"check", "--fix", "--output-format", "json"}, ChangedMode: stack.ChangedFiles, Extensions: []string{".py"}, Dir: "."},
		{Name: "mypy", Phase: profile.PhaseTypecheck, Language: "python", Command: "mypy", CheckArgs: []string{"."}, ChangedMode: stack.ChangedFiles, Extensions: []string{".py"}, Dir: "."},
		{Name: "pytest", Phase: profile.PhaseTest, Language: "python", Command: "pytest", ChangedMode: stack.ChangedPyTests, Extensions: []string{".py"}, Dir: "."},
		{Name: "biome-format", Phase: profile.PhaseFormat, Language: "typescript", Command: "biome", CheckArgs: []string{"format", "."}, FixArgs: []string{"format", "--write", "."}, ChangedMode: stack.ChangedFiles, Extensions: []string{".ts", ".tsx"}, Dir: "."},
		{Name: "biome-lint", Phase: profile.PhaseLint, Language: "typescript", Command: "biome", CheckArgs: []string{"lint", "--reporter=json", "."}, FixArgs: []string{"check", "--write", "."}, ChangedMode: stack.ChangedFiles, Extensions: []string{".ts", ".tsx"}, Dir: "."},
		{Name: "prettier", Phase: profile.PhaseFormat, Language: "typescript", Command: "prettier", CheckArgs: []string{"--check", "."}, FixArgs: []string{"--write", "."}, ChangedMode: stack.ChangedFiles, Extensions: []string{".ts", ".tsx"}, Dir: "."},
		{Name: "eslint", Phase: profile.PhaseLint, Language: "typescript", Command: "eslint", CheckArgs: []string{"--format", "json", "."}, FixArgs: []string{"--fix", "--format", "json", "."}, ChangedMode: stack.ChangedFiles, Extensions: []string{".ts", ".tsx"}, Dir: "."},
		{Name: "tsc", Phase: profile.PhaseTypecheck, Language: "typescript", Command: "tsc", CheckArgs: []string{"--noEmit"}, ChangedMode: stack.ChangedNone, Extensions: []string{".ts", ".tsx"}, Dir: "."},
		{Name: "pnpm-format", Phase: profile.PhaseFormat, Language: "typescript", Command: "pnpm", CheckArgs: []string{"run", "format"}, ChangedMode: stack.ChangedNone, Extensions: []string{".ts", ".tsx"}, Dir: "."},
		{Name: "pnpm-lint", Phase: profile.PhaseLint, Language: "typescript", Command: "pnpm", CheckArgs: []string{"run", "lint"}, ChangedMode: stack.ChangedNone, Extensions: []string{".ts", ".tsx"}, Dir: "."},
		{Name: "pnpm-test", Phase: profile.PhaseTest, Language: "typescript", Command: "pnpm", CheckArgs: []string{"test"}, ChangedMode: stack.ChangedNone, Extensions: []string{".ts", ".tsx"}, Dir: "."},
		{Name: "cargo-fmt", Phase: profile.PhaseFormat, Language: "rust", Command: "cargo", CheckArgs: []string{"fmt", "--check"}, FixArgs: []string{"fmt"}, ChangedMode: stack.ChangedNone, Extensions: []string{".rs"}, LockGroup: "cargo", Dir: "."},
		{Name: "cargo-clippy", Phase: profile.PhaseLint, Language: "rust", Command: "cargo", CheckArgs: []string{"clippy", "--all-targets"}, ChangedMode: stack.ChangedNone, Extensions: []string{".rs"}, LockGroup: "cargo", Dir: "."},
		{Name: "cargo-check", Phase: profile.PhaseTypecheck, Language: "rust", Command: "cargo", CheckArgs: []string{"check", "--all-targets"}, ChangedMode: stack.ChangedNone, Extensions: []string{".rs"}, LockGroup: "cargo", Dir: "."},
		{Name: "cargo-test", Phase: profile.PhaseTest, Language: "rust", Command: "cargo", CheckArgs: []string{"test"}, ChangedMode: stack.ChangedNone, Extensions: []string{".rs"}, LockGroup: "cargo", Dir: "."},
		{Name: "shfmt", Phase: profile.PhaseFormat, Language: "shell", Command: "shfmt", CheckArgs: []string{"-d"}, FixArgs: []string{"-w"}, ChangedMode: stack.ChangedFiles, Extensions: []string{".sh"}, Dir: "."},
		{Name: "buf-format", Phase: profile.PhaseFormat, Language: "protobuf", Command: "buf", CheckArgs: []string{"format", "--diff", "--exit-code"}, FixArgs: []string{"format", "-w"}, ChangedMode: stack.ChangedFiles, Extensions: []string{".proto"}, Dir: "."},
	}
	return prof, specs
}

func TestBuildPolyglotStagesCheckAndFix(t *testing.T) {
	prof, specs := polyglotProfileAndSpecs()
	prober := fakeProber{
		"gofumpt": true, "golangci-lint": true, "go": true,
		"ruff": true, "mypy": true, "pytest": true,
		"biome": true, "tsc": true, "pnpm": true,
		"cargo": true, "shfmt": true, "buf": true,
	}

	checkPlan, err := Build(prof, specs, Options{Mode: ModeCheck, Prober: prober})
	if err != nil {
		t.Fatalf("Build(check) failed: %v", err)
	}
	if len(checkPlan.Stages) != 3 {
		t.Fatalf("stages = %d, want 3", len(checkPlan.Stages))
	}
	if checkPlan.Stages[0].Name != "format" || checkPlan.Stages[1].Name != "lint+typecheck" || checkPlan.Stages[2].Name != "test" {
		t.Fatalf("unexpected stage names: %+v", checkPlan.Stages)
	}
	gotCheck := collectCommands(checkPlan)
	for _, want := range []string{
		"gofumpt -l .",
		"ruff format --check",
		"biome format .",
		"cargo fmt --check",
		"shfmt -d",
		"buf format --diff --exit-code",
		"golangci-lint run --output.json.path=stdout",
		"go build ./...",
		"ruff check --output-format json",
		"mypy .",
		"biome lint --reporter=json .",
		"tsc --noEmit",
		"cargo clippy --all-targets",
		"cargo check --all-targets",
		"go test ./...",
		"pytest",
		"pnpm test",
		"cargo test",
	} {
		if !slices.Contains(gotCheck, want) {
			t.Errorf("check plan missing %q; got %v", want, gotCheck)
		}
	}
	for _, bad := range []string{"pnpm run format", "pnpm run lint"} {
		if slices.Contains(gotCheck, bad) {
			t.Errorf("read-only check plan unexpectedly included %q", bad)
		}
	}

	fixPlan, err := Build(prof, specs, Options{Mode: ModeFix, Prober: prober})
	if err != nil {
		t.Fatalf("Build(fix) failed: %v", err)
	}
	gotFix := collectCommands(fixPlan)
	for _, want := range []string{
		"gofumpt -w .",
		"ruff format",
		"ruff check --fix --output-format json",
		"biome format --write .",
		"biome check --write .",
		"golangci-lint run --fix",
		"shfmt -w",
		"cargo fmt",
		"buf format -w",
	} {
		if !slices.Contains(gotFix, want) {
			t.Errorf("fix plan missing %q; got %v", want, gotFix)
		}
	}
}

func TestBuildWrapperHonorsMakeCheckAndDirectFlag(t *testing.T) {
	prof, specs := polyglotProfileAndSpecs()
	prof.BuildSystems = []profile.BuildSystemInfo{
		{
			Name: "make",
			Root: ".",
			Targets: []profile.Task{
				{Name: "check", Kind: profile.TaskKindCheck, Command: "make", Args: []string{"check"}},
				{Name: "check-format", Kind: profile.TaskKindCheck, Command: "make", Args: []string{"check-format"}},
				{Name: "format", Kind: profile.TaskKindFormat, Command: "make", Args: []string{"format"}},
				{Name: "fix", Kind: profile.TaskKindOther, Command: "make", Args: []string{"fix"}},
				{Name: "lint", Kind: profile.TaskKindLint, Command: "make", Args: []string{"lint"}},
				{Name: "test", Kind: profile.TaskKindTest, Command: "make", Args: []string{"test"}},
			},
		},
		{
			Name: "bazel",
			Root: ".",
			Targets: []profile.Task{
				{Name: "//tools:lint", Kind: profile.TaskKindLint, Command: "bazel", Args: []string{"run", "//tools:lint"}},
				{Name: "//...", Kind: profile.TaskKindTest, Command: "bazel", Args: []string{"test", "//..."}},
			},
		},
	}
	specs = append(specs,
		stack.ToolSpec{Name: "bazel-lint-tools-lint", Phase: profile.PhaseLint, Command: "bazel", CheckArgs: []string{"run", "//tools:lint"}, LockGroup: "bazel", Dir: "."},
		stack.ToolSpec{Name: "bazel-test", Phase: profile.PhaseTest, Command: "bazel", CheckArgs: []string{"test", "//..."}, ChangedMode: stack.ChangedBazelPkgs, LockGroup: "bazel", Dir: "."},
	)
	prober := fakeProber{"make": true, "bazel": true, "gofumpt": true, "go": true, "ruff": true}

	// Unified make check when unfiltered in check mode.
	unified, err := Build(prof, specs, Options{Mode: ModeCheck, Prober: prober})
	if err != nil {
		t.Fatal(err)
	}
	cmds := collectCommands(unified)
	if !reflect.DeepEqual(cmds, []string{"make check"}) {
		t.Fatalf("unified check = %v, want [make check]", cmds)
	}
	if !unified.Stages[0].Steps[0].IsWrapper || unified.Stages[0].Steps[0].Scope != ScopeWrapper {
		t.Fatalf("expected wrapper scope: %+v", unified.Stages[0].Steps[0])
	}

	// Filtered check prefers read-only check-format over mutating format.
	fmtOnly, err := Build(prof, specs, Options{Mode: ModeCheck, Only: []profile.Phase{profile.PhaseFormat}, Prober: prober})
	if err != nil {
		t.Fatal(err)
	}
	if got := collectCommands(fmtOnly); !reflect.DeepEqual(got, []string{"make check-format"}) {
		t.Fatalf("check --only format = %v, want [make check-format]", got)
	}

	// Fix mode uses make format and make fix.
	fixPlan, err := Build(prof, specs, Options{Mode: ModeFix, Prober: prober})
	if err != nil {
		t.Fatal(err)
	}
	if got := collectCommands(fixPlan); !reflect.DeepEqual(got, []string{"make format", "make fix"}) {
		t.Fatalf("fix wrapper = %v, want [make format make fix]", got)
	}

	// Direct skips all wrappers.
	direct, err := Build(prof, specs, Options{Mode: ModeCheck, Direct: true, Only: []profile.Phase{profile.PhaseFormat}, Prober: prober})
	if err != nil {
		t.Fatal(err)
	}
	for _, cmd := range collectCommands(direct) {
		if strings.HasPrefix(cmd, "make ") || strings.HasPrefix(cmd, "bazel ") {
			t.Fatalf("--direct included wrapper %q", cmd)
		}
	}
}

func TestBuildPartialWrapperAndJustFallback(t *testing.T) {
	prof := &profile.RepoProfile{
		Root:   "/repo",
		Name:   "partial",
		HasGit: true,
		BuildSystems: []profile.BuildSystemInfo{
			{
				Name: "just",
				Root: ".",
				Targets: []profile.Task{
					{Name: "test", Kind: profile.TaskKindTest, Command: "just", Args: []string{"test"}},
				},
			},
		},
	}
	specs := []stack.ToolSpec{
		{Name: "gofmt", Phase: profile.PhaseFormat, Language: "go", Command: "gofmt", CheckArgs: []string{"-l", "."}, Dir: "."},
		{Name: "go-test", Phase: profile.PhaseTest, Language: "go", Command: "go", CheckArgs: []string{"test", "./..."}, Dir: "."},
	}
	prober := fakeProber{"just": true, "gofmt": true, "go": true}

	p, err := Build(prof, specs, Options{Mode: ModeCheck, Prober: prober})
	if err != nil {
		t.Fatal(err)
	}
	if got := collectCommands(p); !reflect.DeepEqual(got, []string{"gofmt -l .", "just test"}) {
		t.Fatalf("partial wrapper plan = %v, want [gofmt -l . just test]", got)
	}
}

func TestBuildGitScopingAndBazelPackages(t *testing.T) {
	prof, specs := polyglotProfileAndSpecs()
	specs = append(specs, stack.ToolSpec{
		Name:        "bazel-test",
		Phase:       profile.PhaseTest,
		Command:     "bazel",
		CheckArgs:   []string{"test", "//..."},
		ChangedMode: stack.ChangedBazelPkgs,
		LockGroup:   "bazel",
		Timeout:     5 * time.Minute,
		Dir:         ".",
	})
	prober := fakeProber{"bazel": true, "gofumpt": true, "golangci-lint": true, "go": true, "ruff": true, "pytest": true, "buf": true}
	repoFiles := []string{
		"MODULE.bazel",
		"pkg/a/BUILD.bazel",
		"pkg/a/file.go",
		"py/test_mod.py",
		"proto/api.proto",
	}

	p, err := Build(prof, specs, Options{
		Mode:         ModeCheck,
		GitScope:     GitScopeChanged,
		ChangedFiles: []string{"pkg/a/file.go", "py/test_mod.py", "proto/api.proto"},
		RepoFiles:    repoFiles,
		Prober:       prober,
	})
	if err != nil {
		t.Fatal(err)
	}
	cmds := collectCommands(p)
	for _, want := range []string{
		"gofumpt -l pkg/a/file.go",
		"golangci-lint run --output.json.path=stdout ./pkg/a",
		"ruff format --check py/test_mod.py",
		"ruff check --output-format json py/test_mod.py",
		"buf format --diff --exit-code --path proto/api.proto",
		"bazel test //pkg/a/...",
		"pytest py/test_mod.py",
	} {
		if !slices.Contains(cmds, want) {
			t.Errorf("scoped plan missing %q; got %v", want, cmds)
		}
	}

	// Verify Rust and Shell steps were skipped cleanly with reason.
	skipped := make(map[string]string)
	for _, st := range p.Stages {
		for _, step := range st.Steps {
			if step.Skipped {
				skipped[step.Name] = step.SkipReason
			}
		}
	}
	if skipped["cargo-fmt"] != "no matching changed files" {
		t.Errorf("expected cargo-fmt skip reason, got %q", skipped["cargo-fmt"])
	}

	// Non-git repo errors when git scope requested.
	profNoGit := *prof
	profNoGit.HasGit = false
	if _, err := Build(&profNoGit, specs, Options{GitScope: GitScopeChanged, Prober: prober}); err == nil {
		t.Fatal("expected error for --changed without git")
	}
}

func TestBuildFiltersLangUnitAndMissingTool(t *testing.T) {
	prof := &profile.RepoProfile{Root: "/repo", Name: "mono", HasGit: true}
	specs := []stack.ToolSpec{
		{Name: "go-test", Phase: profile.PhaseTest, Language: "go", Command: "go", CheckArgs: []string{"test", "./..."}, Dir: "svc/a"},
		{Name: "pytest", Phase: profile.PhaseTest, Language: "python", Command: "pytest", Dir: "svc/b"},
		{Name: "eslint", Phase: profile.PhaseLint, Language: "typescript", Command: "eslint", CheckArgs: []string{"."}, Dir: "web"},
	}
	prober := fakeProber{"go": true, "pytest": true}

	p, err := Build(prof, specs, Options{
		Languages: []string{"py"},
		Units:     []string{"svc/b"},
		Prober:    prober,
	})
	if err != nil {
		t.Fatal(err)
	}
	if got := collectCommands(p); !reflect.DeepEqual(got, []string{"pytest"}) {
		t.Fatalf("filtered plan = %v, want [pytest]", got)
	}

	missing, err := Build(prof, specs, Options{Languages: []string{"ts"}, Prober: prober})
	if err != nil {
		t.Fatal(err)
	}
	step := missing.Stages[0].Steps[0]
	if !step.Skipped || !reflect.DeepEqual(step.MissingTools, []string{"eslint"}) {
		t.Fatalf("expected missing eslint skipped step, got %+v", step)
	}
}

func TestResolveChangedFiles(t *testing.T) {
	ctx := context.Background()

	// --changed with unborn HEAD fallback and NUL-separated filename containing space.
	changedRunner := &fakeGitRunner{
		errs: map[string]error{
			"diff --name-only -z --relative --diff-filter=ACMR HEAD": fmt.Errorf("bad revision HEAD"),
			"rev-parse --verify HEAD":                                fmt.Errorf("not found"),
		},
		outputs: map[string][]byte{
			"diff --name-only -z --relative --diff-filter=ACMR --cached": []byte("a/file one.go\x00"),
			"ls-files --others --exclude-standard -z":                    []byte("b/new.py\x00a/file one.go\x00"),
		},
	}
	got, err := ResolveChangedFiles(ctx, "/repo", GitScopeChanged, "", changedRunner)
	if err != nil {
		t.Fatal(err)
	}
	if !reflect.DeepEqual(got, []string{"a/file one.go", "b/new.py"}) {
		t.Fatalf("changed = %v", got)
	}

	// --staged.
	stagedRunner := &fakeGitRunner{
		outputs: map[string][]byte{
			"diff --name-only -z --relative --diff-filter=ACMR --cached": []byte("x.go\x00"),
		},
	}
	got, err = ResolveChangedFiles(ctx, "/repo", GitScopeStaged, "", stagedRunner)
	if err != nil || !reflect.DeepEqual(got, []string{"x.go"}) {
		t.Fatalf("staged = %v, err=%v", got, err)
	}

	// --base.
	baseRunner := &fakeGitRunner{
		outputs: map[string][]byte{
			"merge-base origin/main HEAD":                              []byte("abc123\n"),
			"diff --name-only -z --relative --diff-filter=ACMR abc123": []byte("pkg/z.go\x00"),
		},
	}
	got, err = ResolveChangedFiles(ctx, "/repo", GitScopeBase, "origin/main", baseRunner)
	if err != nil || !reflect.DeepEqual(got, []string{"pkg/z.go"}) {
		t.Fatalf("base = %v, err=%v", got, err)
	}
	if _, err := ResolveChangedFiles(ctx, "/repo", GitScopeBase, "   ", baseRunner); err == nil {
		t.Fatal("expected error for empty --base ref")
	}
}

func collectCommands(p *ExecutionPlan) []string {
	var out []string
	for _, st := range p.Stages {
		for _, step := range st.Steps {
			if !step.Skipped {
				out = append(out, step.Display())
			}
		}
	}
	return out
}

func TestBuildUserConfigPhaseOverridesAndDisableTools(t *testing.T) {
	prof, specs := polyglotProfileAndSpecs()
	prof.BuildSystems = []profile.BuildSystemInfo{
		{
			Name: "make",
			Root: ".",
			Targets: []profile.Task{
				{Name: "check", Kind: profile.TaskKindCheck, Command: "make", Args: []string{"check"}},
				{Name: "lint", Kind: profile.TaskKindLint, Command: "make", Args: []string{"lint"}},
			},
		},
	}
	prober := fakeProber{
		"make": true, "gofumpt": true, "gofmt": true, "golangci-lint": true, "go": true,
		"ruff": true, "mypy": true, "pytest": true,
		"biome": true, "tsc": true, "pnpm": true,
		"cargo": true, "shfmt": true, "buf": true,
	}

	cfg, err := usercfg.Parse([]byte(`
version: 1
disable_tools:
  - golangci-lint
  - shfmt
phases:
  format:
    check: ["custom-fmt", "--check"]
    fix: ["custom-fmt", "--write"]
  lint:
    check: ["make", "lint-all"]
    fix: ["make", "fix-all"]
`), ".devcheck.yaml")
	if err != nil {
		t.Fatal(err)
	}

	// Configured repo-level phases override make check and auto-detected defaults.
	checkPlan, err := Build(prof, specs, Options{Mode: ModeCheck, Prober: prober, Config: cfg})
	if err != nil {
		t.Fatal(err)
	}
	checkCmds := collectCommands(checkPlan)
	for _, want := range []string{"custom-fmt --check", "make lint-all"} {
		if !slices.Contains(checkCmds, want) {
			t.Errorf("check plan missing %q; got %v", want, checkCmds)
		}
	}
	if slices.Contains(checkCmds, "make check") {
		t.Errorf("check plan should not collapse into make check when phases are overridden: %v", checkCmds)
	}

	// Fix mode uses configured fix commands.
	fixPlan, err := Build(prof, specs, Options{Mode: ModeFix, Prober: prober, Config: cfg})
	if err != nil {
		t.Fatal(err)
	}
	fixCmds := collectCommands(fixPlan)
	for _, want := range []string{"custom-fmt --write", "make fix-all"} {
		if !slices.Contains(fixCmds, want) {
			t.Errorf("fix plan missing %q; got %v", want, fixCmds)
		}
	}

	// --direct bypasses configured phase overrides and respects disable_tools.
	directPlan, err := Build(prof, specs, Options{Mode: ModeCheck, Direct: true, Prober: prober, Config: cfg})
	if err != nil {
		t.Fatal(err)
	}
	directCmds := collectCommands(directPlan)
	if slices.Contains(directCmds, "custom-fmt --check") || slices.Contains(directCmds, "make lint-all") {
		t.Errorf("--direct should skip configured phase overrides; got %v", directCmds)
	}
	if slices.Contains(directCmds, "golangci-lint run --output.json.path=stdout") {
		t.Errorf("disabled golangci-lint should not run; got %v", directCmds)
	}
	if !slices.Contains(directCmds, "go vet ./...") {
		t.Errorf("expected fallback to go vet ./... after disabling golangci-lint; got %v", directCmds)
	}
	if slices.Contains(directCmds, "shfmt -d") {
		t.Errorf("disabled shfmt should not run; got %v", directCmds)
	}
}

func TestBuildUserConfigUnitOverridesAndDisabledUnits(t *testing.T) {
	prof := &profile.RepoProfile{
		Root:   "/repo",
		Name:   "mono",
		HasGit: true,
		BuildSystems: []profile.BuildSystemInfo{
			{
				Name:    "make",
				Root:    ".",
				Targets: []profile.Task{{Name: "test", Kind: profile.TaskKindTest, Command: "make", Args: []string{"test"}}},
			},
		},
		Units: []profile.Unit{
			{Path: ".", Languages: []profile.LanguageStat{{Name: "go"}}},
			{Path: "web", Languages: []profile.LanguageStat{{Name: "typescript"}}},
			{Path: "legacy", Languages: []profile.LanguageStat{{Name: "python"}}},
		},
	}
	specs := []stack.ToolSpec{
		{Name: "go-test", Phase: profile.PhaseTest, Language: "go", Command: "go", CheckArgs: []string{"test", "./..."}, Dir: "."},
		{Name: "tsc", Phase: profile.PhaseTypecheck, Language: "typescript", Command: "tsc", CheckArgs: []string{"--noEmit"}, Dir: "web"},
		{Name: "pnpm-test", Phase: profile.PhaseTest, Language: "typescript", Command: "pnpm", CheckArgs: []string{"test"}, Dir: "web"},
		{Name: "pytest", Phase: profile.PhaseTest, Language: "python", Command: "pytest", Dir: "legacy"},
	}
	prober := fakeProber{"make": true, "go": true, "tsc": true, "pnpm": true, "pytest": true}

	cfg, err := usercfg.Parse([]byte(`
version: 1
units:
  - path: web
    languages: [typescript]
    phases:
      typecheck:
        check: ["pnpm", "--filter", "web", "typecheck"]
      test:
        check: ["vitest", "run"]
  - path: legacy
    disable: true
`), ".devcheck.yaml")
	if err != nil {
		t.Fatal(err)
	}

	p, err := Build(prof, specs, Options{Mode: ModeCheck, Prober: prober, Config: cfg})
	if err != nil {
		t.Fatal(err)
	}
	cmds := collectCommands(p)
	for _, want := range []string{"go test ./...", "pnpm --filter web typecheck", "vitest run"} {
		if !slices.Contains(cmds, want) {
			t.Errorf("plan missing %q; got %v", want, cmds)
		}
	}
	for _, bad := range []string{"tsc --noEmit", "pnpm test", "pytest", "make test"} {
		if slices.Contains(cmds, bad) {
			t.Errorf("plan unexpectedly included %q; got %v", bad, cmds)
		}
	}

	// Unit filter selects only web's configured phases.
	webOnly, err := Build(prof, specs, Options{Mode: ModeCheck, Units: []string{"web"}, Prober: prober, Config: cfg})
	if err != nil {
		t.Fatal(err)
	}
	if got := collectCommands(webOnly); !reflect.DeepEqual(got, []string{"pnpm --filter web typecheck", "vitest run"}) {
		t.Errorf("webOnly = %v", got)
	}
}
