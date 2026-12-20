package diskreclaim

import (
	"context"
	"errors"
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"testing"
	"time"
)

func makeFakeOutputBase(t *testing.T, root, name, workspace string) string {
	t.Helper()
	ob := filepath.Join(root, name)
	if err := os.MkdirAll(ob, 0o750); err != nil {
		t.Fatal(err)
	}
	if workspace != "" {
		if err := os.WriteFile(filepath.Join(ob, "DO_NOT_BUILD_HERE"), []byte(workspace+"\n"), 0o600); err != nil {
			t.Fatal(err)
		}
	}
	return ob
}

func TestDiscoverOutputBasesSkipsSharedAndSymlinks(t *testing.T) {
	root := t.TempDir()
	makeFakeOutputBase(t, root, "install", "/ws/should-skip")
	makeFakeOutputBase(t, root, "cache", "/ws/should-skip")
	ob := makeFakeOutputBase(t, root, "abc123", "/ws/ok")
	if err := os.WriteFile(filepath.Join(root, "plainfile"), []byte("x"), 0o600); err != nil {
		t.Fatal(err)
	}
	if err := os.Symlink(ob, filepath.Join(root, "symlink-ob")); err != nil {
		t.Fatal(err)
	}

	dirs, skipped := DiscoverOutputBases([]string{root})
	if len(skipped) != 0 {
		t.Fatalf("unexpected skipped: %+v", skipped)
	}
	if len(dirs) != 1 || dirs[0] != ob {
		t.Fatalf("dirs = %v, want [%s]", dirs, ob)
	}
}

func TestRunCheckCommandExitCodeContract(t *testing.T) {
	ctx := context.Background()
	ws := "/tmp/ws"

	cases := []struct {
		name string
		res  CommandResult
		want CheckOutcome
	}{
		{"exit 0 is in use", CommandResult{ExitCode: 0, Exited: true}, CheckInUse},
		{"exit 1 is not in use", CommandResult{ExitCode: 1, Exited: true, Err: errors.New("exit 1")}, CheckNotInUse},
		{"exit 2 is error", CommandResult{ExitCode: 2, Exited: true, Err: errors.New("exit 2")}, CheckError},
		{"exec error is error", CommandResult{ExitCode: -1, Exited: false, Err: exec.ErrNotFound}, CheckError},
		{"signal death is error", CommandResult{ExitCode: -1, Exited: false, Err: errors.New("signal: killed")}, CheckError},
		{"timeout is error", CommandResult{ExitCode: -1, TimedOut: true, Err: context.DeadlineExceeded}, CheckError},
	}

	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			var gotArgv, gotEnv []string
			got, _ := RunCheckCommand(ctx, []string{"/bin/check", "--flag"}, ws, []string{"A=1"}, time.Second,
				func(_ context.Context, _ string, argv, env []string) CommandResult {
					gotArgv = argv
					gotEnv = env
					return tc.res
				})
			if got != tc.want {
				t.Fatalf("outcome = %v, want %v", got, tc.want)
			}
			if len(gotArgv) != 3 || gotArgv[2] != ws {
				t.Fatalf("argv = %v, want workspace appended", gotArgv)
			}
			foundEnv := false
			for _, kv := range gotEnv {
				if kv == "DISKRECLAIM_WORKSPACE="+ws {
					foundEnv = true
				}
			}
			if !foundEnv {
				t.Fatalf("DISKRECLAIM_WORKSPACE missing from env %v", gotEnv)
			}
		})
	}
}

func TestEvaluateOutputBaseRules(t *testing.T) {
	ctx := context.Background()
	now := time.Date(2026, 12, 20, 12, 0, 0, 0, time.UTC)
	root := t.TempDir()
	wsParent := t.TempDir()

	wsExisting := filepath.Join(wsParent, "wt-merged")
	wsNever := filepath.Join(wsParent, "main-repo")
	wsGone := filepath.Join(wsParent, "wt-deleted")
	for _, d := range []string{wsExisting, wsNever} {
		if err := os.MkdirAll(d, 0o750); err != nil {
			t.Fatal(err)
		}
	}

	baseCfg := DefaultConfig()
	baseCfg.Never = []string{wsNever}
	baseCfg.CheckCommands = [][]string{{"/bin/in-use-check"}}

	t.Run("missing DO_NOT_BUILD_HERE keeps", func(t *testing.T) {
		ob := makeFakeOutputBase(t, root, "no-marker", "")
		cand, _ := evaluateOutputBase(ctx, baseCfg, ob, nil, nil, now, nil, checkerDeps{
			lockCheck: func(string) (bool, error) { return false, nil },
		})
		if cand.Eligible {
			t.Fatalf("expected keep, got %+v", cand)
		}
	})

	t.Run("relative DO_NOT_BUILD_HERE keeps", func(t *testing.T) {
		ob := makeFakeOutputBase(t, root, "rel-marker", "relative/path")
		cand, _ := evaluateOutputBase(ctx, baseCfg, ob, nil, nil, now, nil, checkerDeps{
			lockCheck: func(string) (bool, error) { return false, nil },
		})
		if cand.Eligible {
			t.Fatalf("expected keep, got %+v", cand)
		}
	})

	t.Run("never list keeps", func(t *testing.T) {
		ob := makeFakeOutputBase(t, root, "never-ob", wsNever)
		cand, _ := evaluateOutputBase(ctx, baseCfg, ob, nil, nil, now, nil, checkerDeps{
			lockCheck: func(string) (bool, error) { return false, nil },
		})
		if cand.Eligible || !strings.Contains(cand.Reason, "never") {
			t.Fatalf("expected keep for never list, got %+v", cand)
		}
	})

	t.Run("live bazel process keeps", func(t *testing.T) {
		ob := makeFakeOutputBase(t, root, "proc-ob", wsExisting)
		procs := [][]string{{"java", "--output_base=" + ob, "server"}}
		cand, _ := evaluateOutputBase(ctx, baseCfg, ob, procs, nil, now, nil, checkerDeps{
			lockCheck: func(string) (bool, error) { return false, nil },
		})
		if cand.Eligible || !strings.Contains(cand.Reason, "live bazel process") {
			t.Fatalf("expected keep for live process, got %+v", cand)
		}
	})

	t.Run("lock held and lock error keep", func(t *testing.T) {
		ob := makeFakeOutputBase(t, root, "lock-ob", wsExisting)
		cand, _ := evaluateOutputBase(ctx, baseCfg, ob, nil, nil, now, nil, checkerDeps{
			lockCheck: func(string) (bool, error) { return true, nil },
		})
		if cand.Eligible || !strings.Contains(cand.Reason, "lock") {
			t.Fatalf("expected keep for held lock, got %+v", cand)
		}
		cand, _ = evaluateOutputBase(ctx, baseCfg, ob, nil, nil, now, nil, checkerDeps{
			lockCheck: func(string) (bool, error) { return false, errors.New("boom") },
		})
		if cand.Eligible || !strings.Contains(cand.Reason, "lock check error") {
			t.Fatalf("expected keep for lock error, got %+v", cand)
		}
	})

	t.Run("orphaned workspace eligible without calling gh", func(t *testing.T) {
		ob := makeFakeOutputBase(t, root, "orphan-ob", wsGone)
		ghCalled := false
		cand, _ := evaluateOutputBase(ctx, baseCfg, ob, nil, nil, now, nil, checkerDeps{
			lockCheck: func(string) (bool, error) { return false, nil },
			cmd: func(_ context.Context, _ string, argv, _ []string) CommandResult {
				if argv[0] == "/bin/in-use-check" {
					return CommandResult{ExitCode: 1, Exited: true}
				}
				ghCalled = true
				return CommandResult{ExitCode: 0, Exited: true}
			},
		})
		if !cand.Eligible || !cand.Orphaned || ghCalled {
			t.Fatalf("expected orphaned eligible without gh, got cand=%+v ghCalled=%t", cand, ghCalled)
		}
	})

	t.Run("orphaned workspace still kept when check command says in use", func(t *testing.T) {
		ob := makeFakeOutputBase(t, root, "orphan-inuse-ob", wsGone)
		cand, _ := evaluateOutputBase(ctx, baseCfg, ob, nil, nil, now, nil, checkerDeps{
			lockCheck: func(string) (bool, error) { return false, nil },
			cmd: func(_ context.Context, _ string, _ []string, _ []string) CommandResult {
				return CommandResult{ExitCode: 0, Exited: true}
			},
		})
		if cand.Eligible {
			t.Fatalf("expected keep when check reports in use, got %+v", cand)
		}
	})

	t.Run("PR states and caching", func(t *testing.T) {
		ob := makeFakeOutputBase(t, root, "pr-ob", wsExisting)
		cases := []struct {
			name     string
			ghStdout string
			ghRes    *CommandResult
			want     bool
		}{
			{"merged PR eligible", `[{"number":10,"state":"MERGED","updatedAt":"2026-12-20T10:00:00Z"}]`, nil, true},
			{"closed PR eligible", `[{"number":11,"state":"CLOSED","updatedAt":"2026-12-20T10:00:00Z"}]`, nil, true},
			{"open PR keeps", `[{"number":12,"state":"OPEN","updatedAt":"2026-12-20T10:00:00Z"}]`, nil, false},
			{"mixed open and merged keeps", `[{"number":13,"state":"MERGED","updatedAt":"2026-12-20T11:00:00Z"},{"number":14,"state":"OPEN","updatedAt":"2026-12-20T09:00:00Z"}]`, nil, false},
			{"no PR keeps", `[]`, nil, false},
			{"gh error keeps", "", &CommandResult{ExitCode: 1, Exited: true, Err: errors.New("offline")}, false},
		}
		for _, tc := range cases {
			t.Run(tc.name, func(t *testing.T) {
				ghCalls := 0
				cache := make(map[string]PRCacheEntry)
				deps := checkerDeps{
					lockCheck: func(string) (bool, error) { return false, nil },
					cmd: func(_ context.Context, _ string, argv, _ []string) CommandResult {
						switch argv[0] {
						case "/bin/in-use-check":
							return CommandResult{ExitCode: 1, Exited: true}
						case "git":
							if len(argv) >= 4 && argv[3] == "symbolic-ref" {
								return CommandResult{Stdout: []byte("feat/test\n"), Exited: true}
							}
							return CommandResult{Stdout: []byte("git@github.com:org/repo.git\n"), Exited: true}
						case "gh":
							ghCalls++
							if tc.ghRes != nil {
								return *tc.ghRes
							}
							return CommandResult{Stdout: []byte(tc.ghStdout), Exited: true}
						default:
							return CommandResult{ExitCode: 1, Err: errors.New("unexpected command")}
						}
					},
				}
				cand, delta := evaluateOutputBase(ctx, baseCfg, ob, nil, nil, now, cache, deps)
				if cand.Eligible != tc.want {
					t.Fatalf("Eligible = %t, want %t (reason=%q)", cand.Eligible, tc.want, cand.Reason)
				}
				for k, v := range delta {
					cache[k] = v
				}
				if tc.ghRes != nil {
					if len(delta) != 0 {
						t.Fatalf("gh errors must not be cached, got %+v", delta)
					}
					return
				}
				// Re-check 5 minutes later: must hit cache without calling gh again.
				cand2, _ := evaluateOutputBase(ctx, baseCfg, ob, nil, nil, now.Add(5*time.Minute), cache, deps)
				if cand2.Eligible != tc.want || ghCalls != 1 {
					t.Fatalf("cached check: eligible=%t ghCalls=%d reason=%q", cand2.Eligible, ghCalls, cand2.Reason)
				}
				// Re-check 11 minutes later: cache expired, must call gh again.
				_, _ = evaluateOutputBase(ctx, baseCfg, ob, nil, nil, now.Add(11*time.Minute), cache, deps)
				if ghCalls != 2 {
					t.Fatalf("expected cache expiry after 10m, ghCalls=%d want 2", ghCalls)
				}
			})
		}
	})

	t.Run("detached HEAD keeps", func(t *testing.T) {
		ob := makeFakeOutputBase(t, root, "detached-ob", wsExisting)
		cand, _ := evaluateOutputBase(ctx, baseCfg, ob, nil, nil, now, nil, checkerDeps{
			lockCheck: func(string) (bool, error) { return false, nil },
			cmd: func(_ context.Context, _ string, argv, _ []string) CommandResult {
				if argv[0] == "/bin/in-use-check" {
					return CommandResult{ExitCode: 1, Exited: true}
				}
				return CommandResult{ExitCode: 1, Exited: true, Err: errors.New("not a symbolic ref")}
			},
		})
		if cand.Eligible || !strings.Contains(cand.Reason, "branch") {
			t.Fatalf("expected keep on detached HEAD, got %+v", cand)
		}
	})
}
