package stack

import (
	"context"
	"errors"
	"os"
	"path/filepath"
	"reflect"
	"slices"
	"testing"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/repo"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/usercfg"
)

type fakeProber struct {
	available map[string]string
}

func (f fakeProber) LookPath(file string) (string, error) {
	if p, ok := f.available[file]; ok {
		return p, nil
	}
	return "", errors.New("not found: " + file)
}

func writeFixtureFile(t *testing.T, root, rel, content string) {
	t.Helper()
	abs := filepath.Join(root, filepath.FromSlash(rel))
	if err := os.MkdirAll(filepath.Dir(abs), 0o755); err != nil {
		t.Fatalf("mkdir %s: %v", abs, err)
	}
	if err := os.WriteFile(abs, []byte(content), 0o600); err != nil {
		t.Fatalf("write %s: %v", abs, err)
	}
}

func findUnit(t *testing.T, prof *profile.RepoProfile, unitPath string) profile.Unit {
	t.Helper()
	for _, u := range prof.Units {
		if u.Path == unitPath {
			return u
		}
	}
	t.Fatalf("unit %q not found in %+v", unitPath, prof.Units)
	return profile.Unit{}
}

func findToolHealth(t *testing.T, prof *profile.RepoProfile, name string) profile.ToolStatus {
	t.Helper()
	for _, ts := range prof.ToolHealth {
		if ts.Name == name {
			return ts
		}
	}
	t.Fatalf("toolHealth %q not found in %+v", name, prof.ToolHealth)
	return profile.ToolStatus{}
}

func findBuildSystem(t *testing.T, prof *profile.RepoProfile, name, root string) profile.BuildSystemInfo {
	t.Helper()
	for _, bs := range prof.BuildSystems {
		if bs.Name == name && bs.Root == root {
			return bs
		}
	}
	t.Fatalf("buildSystem %s@%s not found in %+v", name, root, prof.BuildSystems)
	return profile.BuildSystemInfo{}
}

func TestInspectMonorepoMultiUnitAndToolHealth(t *testing.T) {
	root := t.TempDir()
	writeFixtureFile(t, root, "AGENTS.md", "# agents\n")
	writeFixtureFile(t, root, ".editorconfig", "root = true\n")
	writeFixtureFile(t, root, ".golangci.yml", "version: \"2\"\n")
	writeFixtureFile(t, root, "go.mod", `module example.com/mono

go 1.26.0

require (
	github.com/spf13/cobra v1.10.2
	google.golang.org/grpc v1.70.0
	modernc.org/sqlite v1.30.0
	github.com/gin-gonic/gin v1.10.0 // indirect
)
`)
	writeFixtureFile(t, root, "cmd/app/main.go", "package main\n")

	// Nested JS/TS unit using pnpm workspace and biome.
	writeFixtureFile(t, root, "web/pnpm-workspace.yaml", "packages:\n  - \"packages/*\"\n")
	writeFixtureFile(t, root, "web/pnpm-lock.yaml", "lockfileVersion: 9.0\n")
	writeFixtureFile(t, root, "web/biome.json", "{}\n")
	writeFixtureFile(t, root, "web/tsconfig.json", "{}\n")
	writeFixtureFile(t, root, "web/package.json", `{
  "packageManager": "pnpm@9.5.0",
  "engines": {"node": ">=22"},
  "dependencies": {
    "next": "15.0.0",
    "react": "19.0.0",
    "@prisma/client": "6.0.0"
  },
  "devDependencies": {
    "typescript": "^5.7.0",
    "vitest": "^2.1.0",
    "tailwindcss": "^4.0.0"
  },
  "scripts": {
    "format": "biome format --write .",
    "lint": "biome lint .",
    "typecheck": "tsc --noEmit",
    "test": "vitest run",
    "build": "next build"
  }
}`)
	writeFixtureFile(t, root, "web/src/app.tsx", "export const ok = true;\n")
	writeFixtureFile(t, root, "web/packages/ui/tsconfig.json", "{}\n")
	writeFixtureFile(t, root, "web/packages/ui/index.ts", "export const ui = 1;\n")

	// Nested Python unit with uv.lock, pyproject.toml, and ruff.toml.
	writeFixtureFile(t, root, "scripts/uv.lock", "version = 1\n")
	writeFixtureFile(t, root, "scripts/ruff.toml", "line-length = 100\n")
	writeFixtureFile(t, root, "scripts/pyproject.toml", `[project]
name = "scripts"
requires-python = ">=3.12"
dependencies = [
  "fastapi>=0.115",
  "pydantic>=2.0",
  "sqlalchemy>=2.0",
]

[dependency-groups]
dev = ["pytest>=8.0", "ruff>=0.8", "mypy>=1.13"]

[tool.ruff]
line-length = 100
`)
	writeFixtureFile(t, root, "scripts/main.py", "print('hi')\n")

	// Make with included .mk file, ## comments, and variable assignments.
	writeFixtureFile(t, root, "Makefile", `FOO := bar
BAR ::= baz
include mk/extra.mk

## Run verification suite
check: lint test

format: ## Format code
	@echo format
`)
	writeFixtureFile(t, root, "mk/extra.mk", `lint: ## Run linters
	@echo lint

test-unit: ## Run unit tests
	@echo test
`)

	// Bazel root with //tools:format and //:lint.
	writeFixtureFile(t, root, "MODULE.bazel", `module(name = "demo")`)
	writeFixtureFile(t, root, "BUILD.bazel", `sh_binary(name = "lint", srcs = ["lint.sh"])`)
	writeFixtureFile(t, root, "tools/BUILD.bazel", `sh_binary(name = "format", srcs = ["fmt.sh"])`)

	idx, err := repo.Open(context.Background(), root, repo.Options{})
	if err != nil {
		t.Fatalf("repo.Open failed: %v", err)
	}
	prober := fakeProber{
		available: map[string]string{
			"go":       "/usr/bin/go",
			"gofmt":    "/usr/bin/gofmt",
			"bazelisk": "/usr/local/bin/bazelisk",
			"pnpm":     "/usr/local/bin/pnpm",
			"uv":       "/usr/local/bin/uv",
			"make":     "/usr/bin/make",
		},
	}

	prof, specs, err := DefaultRegistry().Inspect(idx, prober)
	if err != nil {
		t.Fatalf("Inspect failed: %v", err)
	}
	if len(specs) == 0 {
		t.Fatal("expected tool specs")
	}

	wantGuides := []string{".editorconfig", "AGENTS.md"}
	if !reflect.DeepEqual(prof.Guides, wantGuides) {
		t.Fatalf("Guides = %v, want %v", prof.Guides, wantGuides)
	}

	goUnit := findUnit(t, prof, ".")
	if len(goUnit.Languages) != 1 || goUnit.Languages[0].Name != "go" || goUnit.Languages[0].Version != "1.26.0" || goUnit.Languages[0].FileCount != 1 {
		t.Fatalf("unexpected Go unit languages: %+v", goUnit.Languages)
	}
	wantGoFrameworks := []string{"cobra", "grpc", "sqlite"}
	if !reflect.DeepEqual(goUnit.Frameworks, wantGoFrameworks) {
		t.Fatalf("Go frameworks = %v, want %v", goUnit.Frameworks, wantGoFrameworks)
	}
	if goUnit.Configs["golangci-lint"] != ".golangci.yml" {
		t.Fatalf("expected golangci-lint config, got %v", goUnit.Configs)
	}

	webUnit := findUnit(t, prof, "web")
	if webUnit.PackageManager != "pnpm" {
		t.Fatalf("web PackageManager = %q, want pnpm", webUnit.PackageManager)
	}
	wantWebFrameworks := []string{"next", "prisma", "react", "tailwindcss", "vitest"}
	if !reflect.DeepEqual(webUnit.Frameworks, wantWebFrameworks) {
		t.Fatalf("web frameworks = %v, want %v", webUnit.Frameworks, wantWebFrameworks)
	}
	if webUnit.Configs["biome"] != "web/biome.json" || webUnit.Configs["typescript"] != "web/tsconfig.json" {
		t.Fatalf("unexpected web configs: %v", webUnit.Configs)
	}
	if len(webUnit.Tasks) != 5 {
		t.Fatalf("expected 5 web tasks, got %+v", webUnit.Tasks)
	}

	uiUnit := findUnit(t, prof, "web/packages/ui")
	if len(uiUnit.Languages) != 1 || uiUnit.Languages[0].Name != "typescript" || uiUnit.Languages[0].FileCount != 1 {
		t.Fatalf("unexpected ui unit: %+v", uiUnit)
	}

	pyUnit := findUnit(t, prof, "scripts")
	if pyUnit.PackageManager != "uv" {
		t.Fatalf("scripts PackageManager = %q, want uv", pyUnit.PackageManager)
	}
	if len(pyUnit.Languages) != 1 || pyUnit.Languages[0].Version != ">=3.12" || pyUnit.Languages[0].FileCount != 1 {
		t.Fatalf("unexpected py languages: %+v", pyUnit.Languages)
	}
	wantPyFrameworks := []string{"fastapi", "mypy", "pydantic", "pytest", "ruff", "sqlalchemy"}
	if !reflect.DeepEqual(pyUnit.Frameworks, wantPyFrameworks) {
		t.Fatalf("py frameworks = %v, want %v", pyUnit.Frameworks, wantPyFrameworks)
	}
	if pyUnit.Configs["ruff"] != "scripts/ruff.toml" {
		t.Fatalf("unexpected py configs: %v", pyUnit.Configs)
	}

	makeBS := findBuildSystem(t, prof, "make", ".")
	targetByName := make(map[string]profile.Task)
	for _, tgt := range makeBS.Targets {
		targetByName[tgt.Name] = tgt
	}
	if _, bad := targetByName["FOO"]; bad {
		t.Fatal("Make variable FOO := bar must not be parsed as target")
	}
	if _, bad := targetByName["BAR"]; bad {
		t.Fatal("Make variable BAR ::= baz must not be parsed as target")
	}
	if tgt := targetByName["check"]; tgt.Kind != profile.TaskKindCheck || tgt.Description != "Run verification suite" {
		t.Fatalf("unexpected make check target: %+v", tgt)
	}
	if tgt := targetByName["format"]; tgt.Kind != profile.TaskKindFormat || tgt.Description != "Format code" {
		t.Fatalf("unexpected make format target: %+v", tgt)
	}
	if tgt := targetByName["lint"]; tgt.Kind != profile.TaskKindLint || tgt.SourceFile != "mk/extra.mk" || tgt.Description != "Run linters" {
		t.Fatalf("unexpected make lint target: %+v", tgt)
	}
	if tgt := targetByName["test-unit"]; tgt.Kind != profile.TaskKindTest || tgt.SourceFile != "mk/extra.mk" {
		t.Fatalf("unexpected make test-unit target: %+v", tgt)
	}

	bazelBS := findBuildSystem(t, prof, "bazel", ".")
	if bazelBS.Kind != "bazelisk" {
		t.Fatalf("expected bazelisk fallback, got %q", bazelBS.Kind)
	}
	var bazelTargetNames []string
	for _, tgt := range bazelBS.Targets {
		bazelTargetNames = append(bazelTargetNames, tgt.Name)
	}
	if !slices.Contains(bazelTargetNames, "//tools:format") || !slices.Contains(bazelTargetNames, "//:lint") {
		t.Fatalf("missing expected bazel targets: %v", bazelTargetNames)
	}

	if goHealth := findToolHealth(t, prof, "go"); !goHealth.Available || goHealth.Path != "/usr/bin/go" {
		t.Fatalf("unexpected go ToolHealth: %+v", goHealth)
	}
	if ruffHealth := findToolHealth(t, prof, "ruff"); ruffHealth.Available {
		t.Fatalf("expected ruff to be missing: %+v", ruffHealth)
	}
	if gcHealth := findToolHealth(t, prof, "golangci-lint"); gcHealth.Available || !slices.Contains(gcHealth.RequiredBy, ".golangci.yml") {
		t.Fatalf("unexpected golangci-lint ToolHealth: %+v", gcHealth)
	}
	if bazeliskHealth := findToolHealth(t, prof, "bazelisk"); !bazeliskHealth.Available {
		t.Fatalf("expected bazelisk available: %+v", bazeliskHealth)
	}

	hasUVRuff := false
	for _, s := range specs {
		if s.Command == "uv" && slices.Equal(s.CheckArgs, []string{"run", "--no-sync", "ruff", "check", "--output-format", "json"}) {
			hasUVRuff = true
		}
	}
	if !hasUVRuff {
		t.Fatal("expected uv run --no-sync ruff check tool spec when uv.lock exists")
	}
}

func TestInspectJSWorkspacesAndNodeVersionFallback(t *testing.T) {
	root := t.TempDir()
	writeFixtureFile(t, root, ".nvmrc", "20.18.0\n")
	writeFixtureFile(t, root, "package.json", `{
  "workspaces": {"packages": ["apps/*"]},
  "dependencies": {"express": "5.0.0"}
}`)
	writeFixtureFile(t, root, "apps/api/package.json", `{"devDependencies": {"jest": "29.0.0"}}`)
	writeFixtureFile(t, root, "apps/api/index.js", "module.exports = {};\n")

	idx, err := repo.Open(context.Background(), root, repo.Options{})
	if err != nil {
		t.Fatal(err)
	}
	prof, _, err := DefaultRegistry().Inspect(idx, fakeProber{})
	if err != nil {
		t.Fatal(err)
	}

	rootUnit := findUnit(t, prof, ".")
	if rootUnit.PackageManager != "npm" {
		t.Fatalf("root pm = %q, want npm", rootUnit.PackageManager)
	}
	if len(rootUnit.Languages) != 1 || rootUnit.Languages[0].Version != "20.18.0" {
		t.Fatalf("unexpected root languages: %+v", rootUnit.Languages)
	}
	apiUnit := findUnit(t, prof, "apps/api")
	if !slices.Contains(apiUnit.Frameworks, "jest") {
		t.Fatalf("expected jest in apps/api frameworks: %v", apiUnit.Frameworks)
	}
}

func TestInspectPythonVersionFallbackAndRequirements(t *testing.T) {
	root := t.TempDir()
	writeFixtureFile(t, root, ".python-version", "3.13.1\n")
	writeFixtureFile(t, root, "requirements.txt", "# comment\nFlask==3.0.0\nclick>=8.1\n-r extra.txt\n")
	writeFixtureFile(t, root, "app.py", "print(1)\n")

	idx, err := repo.Open(context.Background(), root, repo.Options{})
	if err != nil {
		t.Fatal(err)
	}
	prof, _, err := DefaultRegistry().Inspect(idx, fakeProber{available: map[string]string{"python3": "/usr/bin/python3"}})
	if err != nil {
		t.Fatal(err)
	}

	u := findUnit(t, prof, ".")
	if u.PackageManager != "pip" {
		t.Fatalf("pm = %q, want pip", u.PackageManager)
	}
	if len(u.Languages) != 1 || u.Languages[0].Version != "3.13.1" || u.Languages[0].FileCount != 1 {
		t.Fatalf("unexpected languages: %+v", u.Languages)
	}
	if !reflect.DeepEqual(u.Frameworks, []string{"click", "flask"}) {
		t.Fatalf("frameworks = %v, want [click flask]", u.Frameworks)
	}
	if th := findToolHealth(t, prof, "python3"); !th.Available {
		t.Fatalf("expected python3 available: %+v", th)
	}
}

func TestInspectWithConfigOverrides(t *testing.T) {
	root := t.TempDir()
	writeFixtureFile(t, root, "go.mod", "module example.com/cfg\n\ngo 1.26.0\n")
	writeFixtureFile(t, root, "main.go", "package main\nfunc main() {}\n")
	writeFixtureFile(t, root, "Makefile", "test:\n\tgo test ./...\ninternal-gen:\n\techo gen\n")
	writeFixtureFile(t, root, "legacy/package.json", `{"scripts":{"lint":"eslint ."}}`)
	writeFixtureFile(t, root, "legacy/old.js", "console.log(1);\n")
	writeFixtureFile(t, root, "web/app.ts", "export const x = 1;\n")
	cfgContent := `
version: 1
units:
  - path: legacy
    disable: true
  - path: web
    languages: [typescript]
disable_tools:
  - golangci-lint
inspect:
  hide_tasks:
    - "internal-*"
  notes:
    - "Run make generate after editing schema"
`
	writeFixtureFile(t, root, ".devcheck.yaml", cfgContent)

	cfg, err := usercfg.Load(root, "")
	if err != nil {
		t.Fatalf("usercfg.Load failed: %v", err)
	}
	idx, err := repo.Open(context.Background(), root, repo.Options{IgnorePatterns: cfg.Ignore})
	if err != nil {
		t.Fatal(err)
	}
	prof, specs, err := DefaultRegistry().InspectWithConfig(idx, fakeProber{available: map[string]string{"go": "/bin/go"}}, cfg)
	if err != nil {
		t.Fatal(err)
	}

	if prof.ConfigFiles["devcheck"] != ".devcheck.yaml" {
		t.Fatalf("ConfigFiles = %+v, want devcheck=.devcheck.yaml", prof.ConfigFiles)
	}
	if !slices.Contains(prof.Guides, ".devcheck.yaml") {
		t.Fatalf("Guides = %v, want .devcheck.yaml", prof.Guides)
	}
	if !reflect.DeepEqual(prof.Notes, []string{"Run make generate after editing schema"}) {
		t.Fatalf("Notes = %v", prof.Notes)
	}
	for _, u := range prof.Units {
		if u.Path == "legacy" {
			t.Fatalf("expected legacy unit to be disabled: %+v", prof.Units)
		}
	}
	web := findUnit(t, prof, "web")
	if len(web.Languages) != 1 || web.Languages[0].Name != "typescript" || web.Languages[0].FileCount != 1 {
		t.Fatalf("unexpected custom web unit: %+v", web)
	}
	makeBS := findBuildSystem(t, prof, "make", ".")
	for _, target := range makeBS.Targets {
		if target.Name == "internal-gen" {
			t.Fatalf("expected internal-gen target to be hidden: %+v", makeBS.Targets)
		}
	}
	for _, spec := range specs {
		if spec.Name == "golangci-lint" || spec.Dir == "legacy" {
			t.Fatalf("unexpected spec survived filtering: %+v", spec)
		}
	}
	for _, ts := range prof.ToolHealth {
		if ts.Name == "golangci-lint" {
			t.Fatalf("expected disabled tool excluded from ToolHealth: %+v", prof.ToolHealth)
		}
	}
}
