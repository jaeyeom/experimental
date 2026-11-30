package main

import (
	"context"
	"errors"
	"os"
	"path/filepath"
	"strings"
	"testing"

	"github.com/chorong-sh/chorong/pkg/toolcli"
	forkkeeper "github.com/jaeyeom/experimental/devtools/fork-keeper"
)

func TestForkKeeperToolCLIConformance(t *testing.T) {
	toolcli.RunConformance(t, toolcli.ConformanceConfig{
		NewTool: func(homeDir, workDir string, inst toolcli.Installer) toolcli.Tool {
			cfgDir := filepath.Join(homeDir, ".config", "fork-keeper")
			if err := os.MkdirAll(cfgDir, 0o750); err != nil {
				t.Fatal(err)
			}
			cfgFile := filepath.Join(cfgDir, "forks.json")
			if err := os.WriteFile(cfgFile, []byte(`{"forks":[]}`), 0o600); err != nil {
				t.Fatal(err)
			}
			t.Setenv("FORK_KEEPER_CONFIG", cfgFile)
			t.Setenv("FORK_KEEPER_SCRIPTS", "")
			t.Setenv("FORK_KEEPER_REVIEWER_CMD", "")

			exe := filepath.Join(t.TempDir(), "fork-keeper")
			if err := os.WriteFile(exe, []byte("bin"), 0o600); err != nil {
				t.Fatal(err)
			}
			tool := newForkKeeperToolWith([]string{
				"HOME=" + homeDir,
				"FORK_KEEPER_CONFIG=" + cfgFile,
			}, func(file string) (string, error) {
				if file == "fork-keeper" {
					return exe, nil
				}
				return "/bin/" + file, nil
			})
			tool.Installer = inst
			tool.HomeDir = func() (string, error) { return homeDir, nil }
			tool.WorkDir = func() (string, error) { return workDir, nil }
			tool.Executable = func() (string, error) { return exe, nil }
			return tool
		},
	})
}

func TestForkKeeperExtraDoctorChecks(t *testing.T) {
	lookPathFound := func(allowed ...string) func(string) (string, error) {
		set := make(map[string]bool, len(allowed))
		for _, a := range allowed {
			set[a] = true
		}
		return func(name string) (string, error) {
			if set[name] {
				return "/usr/local/bin/" + name, nil
			}
			return "", errors.New("not found")
		}
	}

	runCmdOK := func(_ context.Context, _ string, _ []string, _ []string) ([]byte, error) {
		return nil, nil
	}

	t.Run("standalone-no-reviewer-ok", func(t *testing.T) {
		res := extraDoctorChecks(
			context.Background(),
			[]string{"HOME=/tmp/h", "FORK_KEEPER_SANDBOX=none"},
			lookPathFound("gh-throttle"),
			runCmdOK,
			func() (string, bool) { return "", false },
		)
		if len(res) != 3 {
			t.Fatalf("got %d checks, want 3", len(res))
		}
		// Without config, gh resolves to "gh" which is missing here -> fail.
		if res[0].Name != "gh-bin" || res[0].Status != toolcli.StatusFail {
			t.Fatalf("expected gh-bin fail, got %+v", res[0])
		}
		if res[1].Name != "sandbox" || res[1].Status != toolcli.StatusOK {
			t.Fatalf("expected sandbox ok, got %+v", res[1])
		}
		if res[2].Name != "reviewer" || res[2].Status != toolcli.StatusOK || !strings.Contains(res[2].Detail, "standalone") {
			t.Fatalf("expected standalone reviewer ok, got %+v", res[2])
		}
	})

	t.Run("configured-gh-bin-and-reviewer", func(t *testing.T) {
		dir := t.TempDir()
		cfgPath := filepath.Join(dir, "forks.json")
		cfgBody := `{"gh_bin":"gh-throttle","forks":[{"name":"demo","repo":"me/demo","upstream_url":"https://github.com/up/demo.git","reviewer_cmd":["codex","exec"]}]}`
		if err := os.WriteFile(cfgPath, []byte(cfgBody), 0o600); err != nil {
			t.Fatal(err)
		}

		res := extraDoctorChecks(
			context.Background(),
			[]string{"HOME=" + dir, "FORK_KEEPER_SANDBOX=none"},
			lookPathFound("gh-throttle", "codex"),
			runCmdOK,
			func() (string, bool) { return cfgPath, true },
		)
		for _, r := range res {
			if r.Status != toolcli.StatusOK {
				t.Errorf("check %s = %+v, want ok", r.Name, r)
			}
		}
		if !strings.Contains(res[2].Detail, "logged in") {
			t.Errorf("expected reviewer detail to include logged in, got %q", res[2].Detail)
		}

		resMissing := extraDoctorChecks(
			context.Background(),
			[]string{"HOME=" + dir, "FORK_KEEPER_SANDBOX=bogus"},
			lookPathFound("gh-throttle"),
			runCmdOK,
			func() (string, bool) { return cfgPath, true },
		)
		if resMissing[1].Status != toolcli.StatusFail {
			t.Errorf("expected sandbox fail for bogus mode, got %+v", resMissing[1])
		}
		if resMissing[2].Status != toolcli.StatusFail || !strings.Contains(resMissing[2].Detail, "codex") {
			t.Errorf("expected reviewer fail for missing codex, got %+v", resMissing[2])
		}
	})

	t.Run("reviewer-auth-status", func(t *testing.T) {
		dir := t.TempDir()
		cfgPath := filepath.Join(dir, "forks.json")

		t.Run("codex-not-logged-in", func(t *testing.T) {
			cfgBody := `{"gh_bin":"gh-throttle","reviewer_cmd":["codex","exec"],"forks":[]}`
			if err := os.WriteFile(cfgPath, []byte(cfgBody), 0o600); err != nil {
				t.Fatal(err)
			}
			res := extraDoctorChecks(
				context.Background(),
				[]string{"HOME=" + dir, "FORK_KEEPER_SANDBOX=none"},
				lookPathFound("gh-throttle", "codex"),
				func(_ context.Context, bin string, args []string, _ []string) ([]byte, error) {
					if bin != "/usr/local/bin/codex" || strings.Join(args, " ") != "login status" {
						t.Fatalf("unexpected auth check call: %s %v", bin, args)
					}
					return []byte("Not logged in"), errors.New("exit status 1")
				},
				func() (string, bool) { return cfgPath, true },
			)
			if res[2].Status != toolcli.StatusWarn {
				t.Fatalf("expected reviewer warn, got %+v", res[2])
			}
			if !strings.Contains(res[2].Detail, "not logged in") || !strings.Contains(res[2].Hint, "codex login") {
				t.Errorf("unexpected reviewer warn detail/hint: %+v", res[2])
			}
		})

		t.Run("claude-logged-in-and-logged-out", func(t *testing.T) {
			cfgBody := `{"gh_bin":"gh-throttle","reviewer_cmd":["claude","-p"],"forks":[]}`
			if err := os.WriteFile(cfgPath, []byte(cfgBody), 0o600); err != nil {
				t.Fatal(err)
			}
			resOK := extraDoctorChecks(
				context.Background(),
				[]string{"HOME=" + dir, "FORK_KEEPER_SANDBOX=none"},
				lookPathFound("gh-throttle", "claude"),
				func(_ context.Context, bin string, args []string, _ []string) ([]byte, error) {
					if bin != "/usr/local/bin/claude" || strings.Join(args, " ") != "auth status" {
						t.Fatalf("unexpected auth check call: %s %v", bin, args)
					}
					return []byte(`{"loggedIn":true}`), nil
				},
				func() (string, bool) { return cfgPath, true },
			)
			if resOK[2].Status != toolcli.StatusOK || !strings.Contains(resOK[2].Detail, "logged in") {
				t.Fatalf("expected claude ok logged in, got %+v", resOK[2])
			}

			resOut := extraDoctorChecks(
				context.Background(),
				[]string{"HOME=" + dir, "FORK_KEEPER_SANDBOX=none"},
				lookPathFound("gh-throttle", "claude"),
				func(_ context.Context, _ string, _ []string, _ []string) ([]byte, error) {
					return []byte(`{"loggedIn":false}`), nil
				},
				func() (string, bool) { return cfgPath, true },
			)
			if resOut[2].Status != toolcli.StatusWarn || !strings.Contains(resOut[2].Detail, "not logged in") || !strings.Contains(resOut[2].Hint, "claude auth login") {
				t.Fatalf("expected claude warn not logged in, got %+v", resOut[2])
			}
		})

		t.Run("custom-reviewer-available", func(t *testing.T) {
			cfgBody := `{"gh_bin":"gh-throttle","reviewer_cmd":["my-reviewer"],"forks":[]}`
			if err := os.WriteFile(cfgPath, []byte(cfgBody), 0o600); err != nil {
				t.Fatal(err)
			}
			called := false
			res := extraDoctorChecks(
				context.Background(),
				[]string{"HOME=" + dir, "FORK_KEEPER_SANDBOX=none"},
				lookPathFound("gh-throttle", "my-reviewer"),
				func(_ context.Context, _ string, _ []string, _ []string) ([]byte, error) {
					called = true
					return nil, nil
				},
				func() (string, bool) { return cfgPath, true },
			)
			if called {
				t.Fatal("did not expect auth command to be run for unknown reviewer")
			}
			if res[2].Status != toolcli.StatusOK || !strings.Contains(res[2].Detail, "available") {
				t.Fatalf("expected custom reviewer available ok, got %+v", res[2])
			}
		})
	})

	t.Run("missing-default-config-is-ok", func(t *testing.T) {
		dir := t.TempDir()
		missingCfg := filepath.Join(dir, "forks.json")
		tool := newForkKeeperToolWith(
			[]string{"HOME=" + dir, "FORK_KEEPER_CONFIG=" + missingCfg, "FORK_KEEPER_SANDBOX=none"},
			lookPathFound("git", "gh", "fork-keeper"),
		)
		if err := tool.CheckConfig(); err != nil {
			t.Fatalf("CheckConfig on missing default path returned error: %v", err)
		}
	})
}

func TestForkKeeperToolModulePath(t *testing.T) {
	tool := newForkKeeperTool()
	const want = "github.com/jaeyeom/experimental"
	if tool.ModulePath != want {
		t.Fatalf("ModulePath = %q, want %q", tool.ModulePath, want)
	}
}

func TestCheckReviewerSkill(t *testing.T) {
	entries := func(agent toolcli.Agent, status string) func() ([]toolcli.SkillStatusEntry, error) {
		return func() ([]toolcli.SkillStatusEntry, error) {
			return []toolcli.SkillStatusEntry{{Agent: agent, Scope: toolcli.ScopeUser, Status: status}}, nil
		}
	}
	cfg := func(cmd ...string) forkkeeper.Config { return forkkeeper.Config{ReviewerCmd: cmd} }

	t.Run("no-reviewer-or-unknown-reviewer", func(t *testing.T) {
		for _, c := range []forkkeeper.Config{{}, cfg("my-reviewer")} {
			res := checkReviewerSkill(c, true, nil, entries(toolcli.AgentClaude, "missing"))
			if res.Status != toolcli.StatusOK {
				t.Fatalf("expected ok, got %+v", res)
			}
		}
	})
	t.Run("missing-warns-with-hint", func(t *testing.T) {
		res := checkReviewerSkill(cfg("agy", "-p", "/fork-keeper sync"), true, nil, entries(toolcli.AgentAntigravity, "missing"))
		if res.Status != toolcli.StatusWarn || !strings.Contains(res.Hint, "fork-keeper skill install --agent antigravity") {
			t.Fatalf("expected warn with install hint, got %+v", res)
		}
	})
	t.Run("stale-warns", func(t *testing.T) {
		res := checkReviewerSkill(cfg("claude", "-p"), true, nil, entries(toolcli.AgentClaude, "stale"))
		if res.Status != toolcli.StatusWarn || !strings.Contains(res.Detail, "stale") {
			t.Fatalf("expected stale warn, got %+v", res)
		}
	})
	t.Run("current-ok", func(t *testing.T) {
		res := checkReviewerSkill(cfg("/usr/bin/codex", "exec"), true, nil, entries(toolcli.AgentCodex, "current"))
		if res.Status != toolcli.StatusOK || !strings.Contains(res.Detail, "codex") {
			t.Fatalf("expected ok, got %+v", res)
		}
	})
	t.Run("status-error-warns", func(t *testing.T) {
		res := checkReviewerSkill(cfg("grok"), true, nil, func() ([]toolcli.SkillStatusEntry, error) {
			return nil, errors.New("boom")
		})
		if res.Status != toolcli.StatusWarn {
			t.Fatalf("expected warn, got %+v", res)
		}
	})
}

func TestForkKeeperSkillBundlesChecklist(t *testing.T) {
	tool := newForkKeeperToolWith(nil, func(f string) (string, error) { return "/bin/" + f, nil })
	if len(tool.SkillFiles) != 1 || tool.SkillFiles[0].Path != "references/threat-checklist.md" || tool.SkillFiles[0].Content == "" {
		t.Fatalf("unexpected SkillFiles: %+v", tool.SkillFiles)
	}
	if !strings.Contains(tool.SkillText, "FORK_KEEPER_RANGE_FILE") || !strings.Contains(tool.SkillText, "threat-checklist.md") {
		t.Fatal("skill text lacks full review procedure")
	}
}
