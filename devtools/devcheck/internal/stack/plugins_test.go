package stack

import (
	"context"
	"reflect"
	"slices"
	"testing"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/repo"
)

func TestRustWorkspaceToolchainAndCrates(t *testing.T) {
	root := t.TempDir()
	writeFixtureFile(t, root, "rust-toolchain.toml", "[toolchain]\nchannel = \"1.85.0\"\n")
	writeFixtureFile(t, root, "Cargo.toml", `[workspace]
members = ["crates/*"]
exclude = ["crates/ignored"]

[workspace.package]
edition = "2024"

[workspace.dependencies]
tokio = { version = "1", features = ["full"] }
serde = "1"
`)
	writeFixtureFile(t, root, "crates/api/Cargo.toml", `[package]
name = "api"
edition.workspace = true

[dependencies]
tokio.workspace = true
axum = "0.8"
sqlx = "0.8"
my_clap = { package = "clap", version = "4" }
`)
	writeFixtureFile(t, root, "crates/api/src/main.rs", "fn main() {}\n")
	writeFixtureFile(t, root, "crates/web/Cargo.toml", `[package]
name = "web"
edition = "2021"

[dependencies]
actix-web = "4"
wasm-bindgen = "0.2"
`)
	writeFixtureFile(t, root, "crates/web/src/lib.rs", "")
	writeFixtureFile(t, root, "crates/bad/Cargo.toml", "[package\nbroken = ")
	writeFixtureFile(t, root, "rustfmt.toml", "edition = \"2024\"\n")
	writeFixtureFile(t, root, "clippy.toml", "")

	idx, err := repo.Open(context.Background(), root, repo.Options{})
	if err != nil {
		t.Fatal(err)
	}
	prof, specs, err := DefaultRegistry().Inspect(idx, fakeProber{})
	if err != nil {
		t.Fatalf("Inspect failed: %v", err)
	}

	api := findUnit(t, prof, "crates/api")
	if api.PackageManager != "cargo" {
		t.Fatalf("api PackageManager = %q, want cargo", api.PackageManager)
	}
	if len(api.Languages) != 1 || api.Languages[0].Name != "rust" || api.Languages[0].Version != "1.85.0 (edition 2024)" || api.Languages[0].FileCount != 1 {
		t.Fatalf("unexpected api languages: %+v", api.Languages)
	}
	wantAPICrates := []string{"axum", "clap", "sqlx", "tokio"}
	if !reflect.DeepEqual(api.Frameworks, wantAPICrates) {
		t.Fatalf("api crates = %v, want %v", api.Frameworks, wantAPICrates)
	}

	web := findUnit(t, prof, "crates/web")
	wantWebCrates := []string{"actix-web", "wasm-bindgen"}
	if !reflect.DeepEqual(web.Frameworks, wantWebCrates) {
		t.Fatalf("web crates = %v, want %v", web.Frameworks, wantWebCrates)
	}
	if len(web.Languages) != 1 || web.Languages[0].Version != "1.85.0 (edition 2021)" {
		t.Fatalf("unexpected web languages: %+v", web.Languages)
	}

	rootUnit := findUnit(t, prof, ".")
	if !reflect.DeepEqual(rootUnit.Frameworks, []string{"serde", "tokio"}) {
		t.Fatalf("root crates = %v, want [serde tokio]", rootUnit.Frameworks)
	}
	if prof.ConfigFiles["rust-toolchain"] != "rust-toolchain.toml" || prof.ConfigFiles["rustfmt"] != "rustfmt.toml" || prof.ConfigFiles["clippy"] != "clippy.toml" {
		t.Fatalf("unexpected rust ConfigFiles: %v", prof.ConfigFiles)
	}

	cargoSpecs := 0
	for _, s := range specs {
		if s.Command == "cargo" && s.Dir == "crates/api" {
			if s.LockGroup != "cargo" {
				t.Fatalf("cargo spec %s missing LockGroup cargo: %+v", s.Name, s)
			}
			cargoSpecs++
		}
	}
	if cargoSpecs != 4 {
		t.Fatalf("expected 4 cargo tool specs for crates/api, got %d", cargoSpecs)
	}
}

func TestShellAndProtoPlugins(t *testing.T) {
	root := t.TempDir()
	writeFixtureFile(t, root, ".shellcheckrc", "shell=bash\n")
	writeFixtureFile(t, root, "scripts/lint.sh", "#!/bin/sh\necho ok\n")
	writeFixtureFile(t, root, "scripts/deploy.bash", "#!/usr/bin/env bash\n")
	writeFixtureFile(t, root, "bin/helper", "#!/usr/bin/env -S zsh -e\necho hi\n")
	writeFixtureFile(t, root, "LICENSE", "MIT\n")
	writeFixtureFile(t, root, "notes", "plain text file\n")

	writeFixtureFile(t, root, "proto/buf.yaml", "version: v2\n")
	writeFixtureFile(t, root, "proto/buf.gen.yaml", "version: v2\n")
	writeFixtureFile(t, root, "proto/api/v1/service.proto", "syntax = \"proto3\";\n")
	writeFixtureFile(t, root, "misc/extra.proto", "syntax = \"proto3\";\n")

	idx, err := repo.Open(context.Background(), root, repo.Options{})
	if err != nil {
		t.Fatal(err)
	}
	prof, specs, err := DefaultRegistry().Inspect(idx, fakeProber{
		available: map[string]string{"shfmt": "/usr/bin/shfmt", "buf": "/usr/bin/buf"},
	})
	if err != nil {
		t.Fatalf("Inspect failed: %v", err)
	}

	rootUnit := findUnit(t, prof, ".")
	langCounts := make(map[string]int)
	for _, l := range rootUnit.Languages {
		langCounts[l.Name] = l.FileCount
	}
	if langCounts["shell"] != 3 {
		t.Fatalf("shell file count = %d, want 3 (languages=%+v)", langCounts["shell"], rootUnit.Languages)
	}
	if langCounts["protobuf"] != 1 {
		t.Fatalf("root protobuf file count = %d, want 1", langCounts["protobuf"])
	}

	protoUnit := findUnit(t, prof, "proto")
	if len(protoUnit.Languages) != 1 || protoUnit.Languages[0].Name != "protobuf" || protoUnit.Languages[0].FileCount != 1 {
		t.Fatalf("unexpected proto unit: %+v", protoUnit)
	}
	if protoUnit.Configs["buf.yaml"] != "proto/buf.yaml" || protoUnit.Configs["buf.gen.yaml"] != "proto/buf.gen.yaml" {
		t.Fatalf("unexpected proto configs: %v", protoUnit.Configs)
	}
	if prof.ConfigFiles["shellcheck"] != ".shellcheckrc" || prof.ConfigFiles["buf"] != "proto/buf.yaml" {
		t.Fatalf("unexpected ConfigFiles: %v", prof.ConfigFiles)
	}

	var specNames []string
	for _, s := range specs {
		specNames = append(specNames, s.Name)
	}
	for _, want := range []string{"shfmt", "shellcheck", "buf-format", "buf-lint"} {
		if !slices.Contains(specNames, want) {
			t.Fatalf("missing tool spec %q in %v", want, specNames)
		}
	}
	if th := findToolHealth(t, prof, "shellcheck"); th.Available {
		t.Fatalf("expected shellcheck unavailable: %+v", th)
	}
}

func TestTasksPluginAllRunnersAndMalformed(t *testing.T) {
	root := t.TempDir()
	writeFixtureFile(t, root, "justfile", `set shell := ["bash", "-cu"]
alias t := test
version := "1.0"

# Run full verification
check: lint test

build target="all":
    echo build

_private:
    echo skip
`)
	writeFixtureFile(t, root, "Taskfile.yml", `version: "3"
tasks:
  lint:
    desc: Run linters
    cmds:
      - golangci-lint run
  test: go test ./...
  _helper:
    internal: true
    cmds:
      - echo hidden
`)
	writeFixtureFile(t, root, "mise.toml", `[tools]
go = "1.26.0"
node = { version = "22.11.0" }

[tasks]
fmt = "gofumpt -w ."

[tasks.verify]
description = "Run all checks"
run = "make check"
`)
	writeFixtureFile(t, root, ".pre-commit-config.yaml", `repos:
  - repo: https://github.com/astral-sh/ruff-pre-commit
    hooks:
      - id: ruff
        name: Ruff linter
      - id: format
        name: Formatter
`)
	writeFixtureFile(t, root, "lefthook.yml", `colors: false
pre-commit:
  commands:
    lint:
      run: golangci-lint run
  scripts:
    "test-fast":
      runner: sh
`)
	writeFixtureFile(t, root, "sub/Taskfile.yaml", "tasks: [broken")

	idx, err := repo.Open(context.Background(), root, repo.Options{})
	if err != nil {
		t.Fatal(err)
	}
	prof, _, err := DefaultRegistry().Inspect(idx, fakeProber{})
	if err != nil {
		t.Fatalf("Inspect failed: %v", err)
	}

	justBS := findBuildSystem(t, prof, "just", ".")
	justNames := taskNames(justBS.Targets)
	if !reflect.DeepEqual(justNames, []string{"build", "check"}) {
		t.Fatalf("just targets = %v, want [build check]", justNames)
	}

	taskBS := findBuildSystem(t, prof, "task", ".")
	taskNamesGot := taskNames(taskBS.Targets)
	if !reflect.DeepEqual(taskNamesGot, []string{"lint", "test"}) {
		t.Fatalf("task targets = %v, want [lint test]", taskNamesGot)
	}

	miseBS := findBuildSystem(t, prof, "mise", ".")
	if miseBS.Configs["tool.go"] != "1.26.0" || miseBS.Configs["tool.node"] != "22.11.0" {
		t.Fatalf("unexpected mise tool configs: %v", miseBS.Configs)
	}
	miseNames := taskNames(miseBS.Targets)
	if !reflect.DeepEqual(miseNames, []string{"verify", "fmt"}) {
		t.Fatalf("mise targets = %v, want [verify fmt]", miseNames)
	}

	pcBS := findBuildSystem(t, prof, "pre-commit", ".")
	if !reflect.DeepEqual(taskNames(pcBS.Targets), []string{"format", "ruff"}) {
		t.Fatalf("pre-commit targets = %v, want [format ruff]", taskNames(pcBS.Targets))
	}

	lhBS := findBuildSystem(t, prof, "lefthook", ".")
	if !reflect.DeepEqual(taskNames(lhBS.Targets), []string{"pre-commit:lint", "pre-commit:test-fast"}) {
		t.Fatalf("lefthook targets = %v", taskNames(lhBS.Targets))
	}

	badTaskBS := findBuildSystem(t, prof, "task", "sub")
	if len(badTaskBS.Targets) != 0 {
		t.Fatalf("malformed Taskfile should degrade cleanly, got %+v", badTaskBS.Targets)
	}
}

func TestCIPluginParsingFilteringAndMalformed(t *testing.T) {
	root := t.TempDir()
	writeFixtureFile(t, root, ".github/workflows/ci.yml", `name: CI
jobs:
  verify:
    name: Verify
    steps:
      - uses: actions/checkout@v4
      - run: |
          # Install and inspect
          npm ci
          echo "starting"
          go test ./...
          golangci-lint run
          bazel test \
            //...
      - run: make check
  release:
    steps:
      - uses: actions/upload-artifact@v4
`)
	writeFixtureFile(t, root, ".github/workflows/broken.yaml", "name: Broken\njobs: [unclosed\n")
	writeFixtureFile(t, root, ".github/workflows/nested/ignored.yml", "name: Nested\njobs:\n  x:\n    steps:\n      - run: make test\n")

	idx, err := repo.Open(context.Background(), root, repo.Options{})
	if err != nil {
		t.Fatal(err)
	}
	prof, _, err := DefaultRegistry().Inspect(idx, fakeProber{})
	if err != nil {
		t.Fatalf("Inspect failed: %v", err)
	}

	if len(prof.CI) != 2 {
		t.Fatalf("CI jobs = %+v, want 2", prof.CI)
	}
	verify := prof.CI[0]
	if verify.Workflow != "CI" || verify.Name != "Verify" {
		t.Fatalf("unexpected verify job: %+v", verify)
	}
	wantCmds := []string{"go test ./...", "golangci-lint run", "bazel test //...", "make check"}
	if !reflect.DeepEqual(verify.Commands, wantCmds) {
		t.Fatalf("verify commands = %v, want %v", verify.Commands, wantCmds)
	}
}

func TestInfraPluginDetection(t *testing.T) {
	root := t.TempDir()
	writeFixtureFile(t, root, "Dockerfile", "FROM alpine\n")
	writeFixtureFile(t, root, "deploy/Dockerfile.api", "FROM alpine\n")
	writeFixtureFile(t, root, "ansible/ansible.cfg", "[defaults]\n")
	writeFixtureFile(t, root, "infra/main.tf", "terraform {}\n")
	writeFixtureFile(t, root, "charts/app/Chart.yaml", "apiVersion: v2\nname: app\n")
	writeFixtureFile(t, root, "k8s/deployment.yaml", "apiVersion: apps/v1\nkind: Deployment\n")
	writeFixtureFile(t, root, "k8s/values.yaml", "replicas: 2\n")
	writeFixtureFile(t, root, "flake.nix", "{}\n")
	writeFixtureFile(t, root, "config/app.pkl", "name = \"app\"\n")

	idx, err := repo.Open(context.Background(), root, repo.Options{})
	if err != nil {
		t.Fatal(err)
	}
	prof, _, err := DefaultRegistry().Inspect(idx, fakeProber{})
	if err != nil {
		t.Fatalf("Inspect failed: %v", err)
	}

	want := []string{
		"ansible:ansible",
		"docker:.",
		"docker:deploy",
		"helm:charts/app",
		"kubernetes:k8s",
		"nix:.",
		"pkl:config",
		"terraform:infra",
	}
	if !reflect.DeepEqual(prof.Infra, want) {
		t.Fatalf("Infra = %v, want %v", prof.Infra, want)
	}
}

func taskNames(tasks []profile.Task) []string {
	names := make([]string, len(tasks))
	for i, t := range tasks {
		names[i] = t.Name
	}
	return names
}

func TestToolSpecsWireMachineReadableFlagsAndParsers(t *testing.T) {
	root := t.TempDir()
	writeFixtureFile(t, root, "go.mod", "module example.com/all\n")
	writeFixtureFile(t, root, "main.go", "package main\n")
	writeFixtureFile(t, root, "uv.lock", "version = 1\n")
	writeFixtureFile(t, root, "pyproject.toml", "[project]\nname = \"py\"\n")
	writeFixtureFile(t, root, "app.py", "x = 1\n")
	writeFixtureFile(t, root, "bun.lock", "")
	writeFixtureFile(t, root, "package.json", `{"devDependencies":{"vitest":"2.0.0","jest":"29.0.0"}}`)
	writeFixtureFile(t, root, "index.ts", "export const x = 1;\n")
	writeFixtureFile(t, root, "Cargo.toml", "[package]\nname = \"rs\"\n")
	writeFixtureFile(t, root, "src/lib.rs", "")
	writeFixtureFile(t, root, "run.sh", "#!/bin/sh\n")
	writeFixtureFile(t, root, "buf.yaml", "version: v2\n")
	writeFixtureFile(t, root, "api.proto", "syntax = \"proto3\";\n")

	idx, err := repo.Open(context.Background(), root, repo.Options{})
	if err != nil {
		t.Fatal(err)
	}
	_, specs, err := DefaultRegistry().Inspect(idx, fakeProber{})
	if err != nil {
		t.Fatal(err)
	}
	byName := make(map[string]ToolSpec, len(specs))
	for _, s := range specs {
		byName[s.Name] = s
	}

	checks := []struct {
		name   string
		parser string
		args   []string
	}{
		{"gofumpt", "format-files", []string{"-l", "."}},
		{"gofmt", "format-files", []string{"-l", "."}},
		{"shfmt", "format-files", []string{"-l"}},
		{"golangci-lint", "golangci-lint", []string{"run", "--timeout=30s", "--output.json.path=stdout", "--show-stats=false"}},
		{"go-test", "go-test", []string{"test", "-json", "./..."}},
		{"ruff-check", "ruff", []string{"check", "--output-format", "json"}},
		{"pytest", "pytest", []string{"--tb=short", "-q"}},
		{"uv-pytest", "pytest", []string{"run", "--no-sync", "pytest", "--tb=short", "-q"}},
		{"eslint", "eslint", []string{"--format", "json", "."}},
		{"bun-test", "js-test", []string{"test"}},
		{"vitest", "js-test", []string{"run"}},
		{"jest", "js-test", nil},
		{"cargo-clippy", "cargo-clippy", []string{"clippy", "--all-targets", "--message-format=json"}},
		{"cargo-test", "cargo-test", []string{"test"}},
		{"shellcheck", "shellcheck", []string{"-f", "json"}},
		{"buf-lint", "buf", []string{"lint", "--error-format=json"}},
	}
	for _, want := range checks {
		spec, ok := byName[want.name]
		if !ok {
			t.Errorf("missing spec %q", want.name)
			continue
		}
		if spec.ParserName != want.parser {
			t.Errorf("%s: ParserName = %q, want %q", want.name, spec.ParserName, want.parser)
		}
		if !slices.Equal(spec.CheckArgs, want.args) {
			t.Errorf("%s: CheckArgs = %v, want %v", want.name, spec.CheckArgs, want.args)
		}
	}
}
