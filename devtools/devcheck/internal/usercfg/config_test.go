package usercfg

import (
	"os"
	"path/filepath"
	"reflect"
	"strings"
	"testing"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
)

func TestLoadOptionalAndExplicitConfig(t *testing.T) {
	dir := t.TempDir()

	// Zero-config returns (nil, nil).
	cfg, err := Load(dir, "")
	if err != nil || cfg != nil {
		t.Fatalf("missing default config: got (%+v, %v), want (nil, nil)", cfg, err)
	}

	// Explicit missing path errors.
	if _, err := Load(dir, filepath.Join(dir, "missing.yaml")); err == nil {
		t.Fatal("expected error for missing explicit --config path")
	}

	// .devcheck.yml fallback works.
	ymlPath := filepath.Join(dir, ".devcheck.yml")
	if err := os.WriteFile(ymlPath, []byte("version: 1\nignore:\n  - \"tmp/**\"\n"), 0o600); err != nil {
		t.Fatal(err)
	}
	cfg, err = Load(dir, "")
	if err != nil || cfg == nil {
		t.Fatalf("load .devcheck.yml failed: %v", err)
	}
	if cfg.DisplayPath(dir) != ".devcheck.yml" || !cfg.IsInsideRepo(dir) {
		t.Fatalf("unexpected display path %q inside=%v", cfg.DisplayPath(dir), cfg.IsInsideRepo(dir))
	}

	// .devcheck.yaml takes precedence over .devcheck.yml.
	yamlPath := filepath.Join(dir, ".devcheck.yaml")
	if err := os.WriteFile(yamlPath, []byte("version: 1\ndisable_tools:\n  - ruff\n"), 0o600); err != nil {
		t.Fatal(err)
	}
	cfg, err = Load(dir, "")
	if err != nil || cfg == nil {
		t.Fatalf("load .devcheck.yaml failed: %v", err)
	}
	if cfg.DisplayPath(dir) != ".devcheck.yaml" || !cfg.IsToolDisabled("ruff") {
		t.Fatalf("expected .devcheck.yaml precedence, got %+v", cfg)
	}

	// Explicit config outside repo reports absolute path and IsInsideRepo == false.
	extDir := t.TempDir()
	extPath := filepath.Join(extDir, "custom.yaml")
	if err := os.WriteFile(extPath, []byte("version: 1\ninspect:\n  notes:\n    - \"external note\"\n"), 0o600); err != nil {
		t.Fatal(err)
	}
	cfg, err = Load(dir, extPath)
	if err != nil || cfg == nil {
		t.Fatalf("load explicit config failed: %v", err)
	}
	if cfg.IsInsideRepo(dir) || cfg.DisplayPath(dir) != filepath.ToSlash(extPath) {
		t.Fatalf("unexpected external display path: %q inside=%v", cfg.DisplayPath(dir), cfg.IsInsideRepo(dir))
	}
}

func TestParseFullValidSchema(t *testing.T) {
	raw := `
version: 1
ignore:
  - "testdata/**"
  - "generated/**"
units:
  - path: ./web/
    languages: [ts]
    disable: false
    phases:
      typecheck:
        check: ["pnpm", "typecheck"]
  - path: legacy
    disable: true
phases:
  format:
    check: ["make", "check-format"]
    fix: ["make", "format"]
  lint:
    check: ["make", "lint"]
    fix: ["make", "fix"]
  typecheck:
    check: ["tsc", "--noEmit"]
  test:
    check: ["make", "test"]
disable_tools:
  - golangci-lint
inspect:
  hide_tasks:
    - "internal-*"
  notes:
    - "Run make generate-ansible after editing packages_data.go"
`
	cfg, err := Parse([]byte(raw), ".devcheck.yaml")
	if err != nil {
		t.Fatalf("Parse failed: %v", err)
	}
	if cfg.Version != 1 {
		t.Fatalf("Version = %d, want 1", cfg.Version)
	}
	if !reflect.DeepEqual(cfg.Ignore, []string{"testdata/**", "generated/**"}) {
		t.Fatalf("Ignore = %v", cfg.Ignore)
	}
	web, ok := cfg.UnitByPath("web")
	if !ok || !reflect.DeepEqual(web.Languages, []string{"typescript"}) {
		t.Fatalf("unexpected web unit: %+v ok=%v", web, ok)
	}
	if !cfg.IsUnitDisabled("legacy") {
		t.Fatal("expected legacy unit disabled")
	}
	if cmd, ok := cfg.RepoPhaseCommand(profile.PhaseFormat, false); !ok || !reflect.DeepEqual(cmd, []string{"make", "check-format"}) {
		t.Fatalf("format check cmd = %v ok=%v", cmd, ok)
	}
	if cmd, ok := cfg.RepoPhaseCommand(profile.PhaseFormat, true); !ok || !reflect.DeepEqual(cmd, []string{"make", "format"}) {
		t.Fatalf("format fix cmd = %v ok=%v", cmd, ok)
	}
	if cmd, ok := cfg.UnitPhaseCommand("web", profile.PhaseTypecheck, false); !ok || !reflect.DeepEqual(cmd, []string{"pnpm", "typecheck"}) {
		t.Fatalf("web typecheck cmd = %v ok=%v", cmd, ok)
	}
	if !cfg.IsToolDisabled("golangci-lint", "go") || cfg.IsToolDisabled("gofmt") {
		t.Fatal("unexpected IsToolDisabled behavior")
	}
	if !cfg.MatchesHiddenTask("internal-gen") || cfg.MatchesHiddenTask("test") {
		t.Fatal("unexpected MatchesHiddenTask behavior")
	}
}

func TestParseValidationErrors(t *testing.T) {
	cases := []struct {
		name    string
		yaml    string
		wantErr string
	}{
		{
			name:    "unknown top-level field",
			yaml:    "version: 1\nbogus_key: true\n",
			wantErr: "bogus_key",
		},
		{
			name:    "unknown nested unit field",
			yaml:    "version: 1\nunits:\n  - path: web\n    unknown: 1\n",
			wantErr: "unknown",
		},
		{
			name:    "unsupported version 2",
			yaml:    "version: 2\n",
			wantErr: "unsupported version 2",
		},
		{
			name:    "unsupported version 0",
			yaml:    "version: 0\n",
			wantErr: "unsupported version 0",
		},
		{
			name:    "invalid phase name",
			yaml:    "version: 1\nphases:\n  deploy:\n    check: [\"echo\", \"hi\"]\n",
			wantErr: "invalid phase",
		},
		{
			name:    "invalid unit phase name",
			yaml:    "version: 1\nunits:\n  - path: web\n    phases:\n      build:\n        check: [\"pnpm\", \"build\"]\n",
			wantErr: "invalid phase",
		},
		{
			name:    "empty check command array",
			yaml:    "version: 1\nphases:\n  lint:\n    check: []\n",
			wantErr: "cannot be empty",
		},
		{
			name:    "null fix command array",
			yaml:    "version: 1\nphases:\n  lint:\n    fix: null\n",
			wantErr: "cannot be empty",
		},
		{
			name:    "empty executable in command",
			yaml:    "version: 1\nphases:\n  test:\n    check: [\"   \", \"test\"]\n",
			wantErr: "executable cannot be empty",
		},
		{
			name:    "empty phase object",
			yaml:    "version: 1\nphases:\n  test: {}\n",
			wantErr: "at least one of check or fix",
		},
		{
			name:    "empty unit path",
			yaml:    "version: 1\nunits:\n  - path: \"\"\n",
			wantErr: "cannot be empty",
		},
		{
			name:    "escaping unit path",
			yaml:    "version: 1\nunits:\n  - path: \"../outside\"\n",
			wantErr: "escapes repository root",
		},
		{
			name:    "duplicate unit path",
			yaml:    "version: 1\nunits:\n  - path: web\n  - path: ./web/\n",
			wantErr: "duplicate unit",
		},
		{
			name:    "invalid ignore glob",
			yaml:    "version: 1\nignore:\n  - \"[unclosed\"\n",
			wantErr: "invalid glob pattern",
		},
		{
			name:    "empty disable_tools entry",
			yaml:    "version: 1\ndisable_tools:\n  - \"\"\n",
			wantErr: "disable_tools[0]",
		},
		{
			name:    "empty note",
			yaml:    "version: 1\ninspect:\n  notes:\n    - \"  \"\n",
			wantErr: "inspect.notes[0]",
		},
		{
			name:    "multi document yaml",
			yaml:    "version: 1\n---\nversion: 1\n",
			wantErr: "multiple YAML documents",
		},
	}

	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			_, err := Parse([]byte(tc.yaml), ".devcheck.yaml")
			if err == nil {
				t.Fatalf("expected error containing %q, got nil", tc.wantErr)
			}
			if !strings.Contains(err.Error(), tc.wantErr) {
				t.Fatalf("error = %q, want substring %q", err.Error(), tc.wantErr)
			}
		})
	}
}
