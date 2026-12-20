package diskreclaim

import (
	"bytes"
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"os/exec"
	"path/filepath"
	"sort"
	"strings"
	"time"
)

// CheckOutcome represents the result of one pluggable workspace-use check command.
type CheckOutcome int

const (
	// CheckNotInUse corresponds to exit code 1.
	CheckNotInUse CheckOutcome = iota
	// CheckInUse corresponds to exit code 0.
	CheckInUse
	// CheckError corresponds to exec errors, signals, timeouts, or any exit code other than 0 or 1.
	CheckError
)

// OutputBaseCandidate is one evaluated Bazel output base directory.
type OutputBaseCandidate struct {
	Path      string
	Workspace string
	Size      uint64
	Orphaned  bool
	Eligible  bool
	Reason    string
}

// CommandResult captures stdout, stderr, exit code, and execution status for a subprocess.
type CommandResult struct {
	Stdout   []byte
	Stderr   []byte
	ExitCode int
	Exited   bool
	TimedOut bool
	Err      error
}

// CommandRunner executes argv directly without a shell inside dir (when non-empty).
type CommandRunner func(ctx context.Context, dir string, argv []string, env []string) CommandResult

// ExecCommand runs argv directly without a shell and captures stdout, stderr, and exit code.
func ExecCommand(ctx context.Context, dir string, argv []string, env []string) CommandResult {
	if len(argv) == 0 {
		return CommandResult{ExitCode: -1, Err: errors.New("empty command")}
	}
	// nosemgrep: go.lang.security.audit.dangerous-exec-command.dangerous-exec-command
	cmd := exec.CommandContext(ctx, argv[0], argv[1:]...) //nolint:gosec // G204: configured argv without shell
	if dir != "" {
		cmd.Dir = dir
	}
	if len(env) > 0 {
		cmd.Env = env
	}
	var stdout, stderr bytes.Buffer
	cmd.Stdout = &stdout
	cmd.Stderr = &stderr
	err := cmd.Run()
	res := CommandResult{
		Stdout:   stdout.Bytes(),
		Stderr:   stderr.Bytes(),
		ExitCode: 0,
		Err:      err,
	}
	if err == nil {
		res.Exited = true
		return res
	}
	if errors.Is(ctx.Err(), context.DeadlineExceeded) {
		res.TimedOut = true
		res.ExitCode = -1
		return res
	}
	var exitErr *exec.ExitError
	if errors.As(err, &exitErr) {
		code := exitErr.ExitCode()
		res.ExitCode = code
		res.Exited = code >= 0
		return res
	}
	res.ExitCode = -1
	return res
}

// DiscoverOutputBases scans output_base_roots for candidate output base directories.
// It always skips non-directories, symlinks, and the shared install/ and cache/ directories.
func DiscoverOutputBases(roots []string) ([]string, []OutputBaseCandidate) {
	seen := make(map[string]bool)
	var dirs []string
	var skipped []OutputBaseCandidate
	for _, root := range roots {
		entries, err := os.ReadDir(root)
		if err != nil {
			if errors.Is(err, fs.ErrNotExist) {
				continue
			}
			skipped = append(skipped, OutputBaseCandidate{
				Path:   root,
				Reason: fmt.Sprintf("unreadable output base root: %v", err),
			})
			continue
		}
		for _, entry := range entries {
			name := entry.Name()
			if name == "install" || name == "cache" {
				continue
			}
			full := filepath.Join(root, name)
			info, err := os.Lstat(full)
			if err != nil {
				skipped = append(skipped, OutputBaseCandidate{
					Path:   full,
					Reason: fmt.Sprintf("lstat failed: %v", err),
				})
				continue
			}
			if info.Mode()&fs.ModeSymlink != 0 || !info.IsDir() {
				continue
			}
			clean := filepath.Clean(full)
			if seen[clean] {
				continue
			}
			seen[clean] = true
			dirs = append(dirs, clean)
		}
	}
	sort.Strings(dirs)
	return dirs, skipped
}

// ReadWorkspacePath reads and validates <outputBase>/DO_NOT_BUILD_HERE.
func ReadWorkspacePath(outputBase string) (string, error) {
	marker := filepath.Join(outputBase, "DO_NOT_BUILD_HERE")
	info, err := os.Lstat(marker)
	if err != nil {
		return "", fmt.Errorf("read DO_NOT_BUILD_HERE: %w", err)
	}
	if !info.Mode().IsRegular() {
		return "", fmt.Errorf("DO_NOT_BUILD_HERE is not a regular file")
	}
	data, err := os.ReadFile(marker) //nolint:gosec // G304: Bazel marker file inside output base
	if err != nil {
		return "", fmt.Errorf("read DO_NOT_BUILD_HERE: %w", err)
	}
	ws := strings.TrimSpace(string(data))
	if ws == "" {
		return "", errors.New("DO_NOT_BUILD_HERE is empty")
	}
	if !filepath.IsAbs(ws) {
		return "", fmt.Errorf("DO_NOT_BUILD_HERE path %q is not absolute", ws)
	}
	return filepath.Clean(ws), nil
}

// RunCheckCommand invokes one pluggable workspace-use check command.
// Exit 0 means in use; exit 1 means not in use; exec errors, signals,
// timeouts, and any other exit code are CheckError (caller must keep).
func RunCheckCommand(ctx context.Context, cmdArgv []string, workspace string, baseEnv []string, timeout time.Duration, runner CommandRunner) (CheckOutcome, string) {
	if len(cmdArgv) == 0 {
		return CheckError, "empty check command"
	}
	argv := make([]string, 0, len(cmdArgv)+1)
	argv = append(argv, cmdArgv...)
	argv = append(argv, workspace)
	env := append([]string(nil), baseEnv...)
	env = append(env, "DISKRECLAIM_WORKSPACE="+workspace)

	cctx, cancel := context.WithTimeout(ctx, timeout)
	defer cancel()
	res := runner(cctx, "", argv, env)
	if res.TimedOut {
		return CheckError, fmt.Sprintf("check command %s timed out", cmdArgv[0])
	}
	if res.Exited && res.Err == nil && res.ExitCode == 0 {
		return CheckInUse, fmt.Sprintf("check command %s reported workspace in use", cmdArgv[0])
	}
	if res.Exited && res.ExitCode == 1 {
		return CheckNotInUse, ""
	}
	if !res.Exited || res.ExitCode == -1 {
		return CheckError, fmt.Sprintf("check command %s error: %v", cmdArgv[0], res.Err)
	}
	return CheckError, fmt.Sprintf("check command %s exited %d: %v", cmdArgv[0], res.ExitCode, res.Err)
}

type prListItem struct {
	Number    int       `json:"number"`
	State     string    `json:"state"`
	UpdatedAt time.Time `json:"updatedAt"`
}

func evaluatePRList(data []byte, branch string) (PRState, string, error) {
	var items []prListItem
	if err := json.Unmarshal(data, &items); err != nil {
		return "", "", fmt.Errorf("parse gh pr list output: %w", err)
	}
	if len(items) == 0 {
		return PRStateNotFinished, fmt.Sprintf("no PR found for branch %s", branch), nil
	}
	sort.Slice(items, func(i, j int) bool {
		if !items[i].UpdatedAt.Equal(items[j].UpdatedAt) {
			return items[i].UpdatedAt.After(items[j].UpdatedAt)
		}
		return items[i].Number > items[j].Number
	})
	for _, item := range items {
		state := strings.ToUpper(strings.TrimSpace(item.State))
		switch state {
		case "OPEN":
			return PRStateNotFinished, fmt.Sprintf("PR #%d for branch %s is open", item.Number, branch), nil
		case "MERGED", "CLOSED":
		default:
			return "", "", fmt.Errorf("unknown PR #%d state %q", item.Number, item.State)
		}
	}
	latest := items[0]
	return PRStateFinished, fmt.Sprintf("PR #%d for branch %s is %s", latest.Number, branch, strings.ToLower(latest.State)), nil
}

func currentGitBranch(ctx context.Context, workspace string, baseEnv []string, timeout time.Duration, runner CommandRunner) (string, error) {
	cctx, cancel := context.WithTimeout(ctx, timeout)
	defer cancel()
	res := runner(cctx, workspace, []string{"git", "-C", workspace, "symbolic-ref", "--quiet", "--short", "HEAD"}, baseEnv)
	if res.TimedOut {
		return "", errors.New("git branch lookup timed out")
	}
	if res.Err != nil {
		return "", fmt.Errorf("git branch lookup failed (exit %d): %w", res.ExitCode, res.Err)
	}
	branch := strings.TrimSpace(string(res.Stdout))
	if branch == "" || branch == "HEAD" {
		return "", errors.New("detached HEAD")
	}
	return branch, nil
}

func prCacheKey(ctx context.Context, workspace, branch string, baseEnv []string, timeout time.Duration, runner CommandRunner) string {
	cctx, cancel := context.WithTimeout(ctx, timeout)
	defer cancel()
	res := runner(cctx, workspace, []string{"git", "-C", workspace, "remote", "get-url", "origin"}, baseEnv)
	if res.Err == nil {
		if remote := strings.TrimSpace(string(res.Stdout)); remote != "" {
			return remote + "\x00" + branch
		}
	}
	return workspace + "\x00" + branch
}

func checkPRFinished(ctx context.Context, cfg Config, workspace string, baseEnv []string, now time.Time, cache map[string]PRCacheEntry, runner CommandRunner) (bool, string, string, PRCacheEntry, bool) {
	branch, err := currentGitBranch(ctx, workspace, baseEnv, cfg.GHTimeout, runner)
	if err != nil {
		return false, fmt.Sprintf("cannot determine branch: %v", err), "", PRCacheEntry{}, false
	}
	key := prCacheKey(ctx, workspace, branch, baseEnv, cfg.GHTimeout, runner)
	if entry, ok := cache[key]; ok && now.Sub(entry.CheckedAt) >= 0 && now.Sub(entry.CheckedAt) < cfg.PRCacheTTL {
		return entry.State == PRStateFinished, entry.Reason + " (cached)", key, entry, false
	}
	cctx, cancel := context.WithTimeout(ctx, cfg.GHTimeout)
	defer cancel()
	argv := []string{cfg.GHBin, "pr", "list", "--head", branch, "--state", "all", "--json", "number,state,updatedAt"}
	res := runner(cctx, workspace, argv, baseEnv)
	if res.TimedOut {
		return false, fmt.Sprintf("gh pr list timed out for branch %s", branch), key, PRCacheEntry{}, false
	}
	if res.Err != nil {
		return false, fmt.Sprintf("gh pr list failed for branch %s (exit %d): %v", branch, res.ExitCode, res.Err), key, PRCacheEntry{}, false
	}
	state, reason, err := evaluatePRList(res.Stdout, branch)
	if err != nil {
		return false, fmt.Sprintf("gh pr list invalid for branch %s: %v", branch, err), key, PRCacheEntry{}, false
	}
	entry := PRCacheEntry{
		State:     state,
		Reason:    reason,
		CheckedAt: now,
	}
	return state == PRStateFinished, reason, key, entry, true
}

func evaluateOutputBase(ctx context.Context, cfg Config, outputBase string, processes [][]string, env []string, now time.Time, cache map[string]PRCacheEntry, in checkerDeps) (OutputBaseCandidate, map[string]PRCacheEntry) {
	cand := OutputBaseCandidate{Path: outputBase}
	if base := filepath.Base(outputBase); base == "install" || base == "cache" {
		cand.Reason = "shared bazel directory"
		return cand, nil
	}
	ws, err := ReadWorkspacePath(outputBase)
	if err != nil {
		cand.Reason = err.Error()
		return cand, nil
	}
	cand.Workspace = ws
	if reason := isUnsafeDeleteTarget(outputBase, cfg.Mount, cfg.Never); reason != "" {
		cand.Reason = reason
		return cand, nil
	}
	if IsNever(ws, cfg.Never) {
		cand.Reason = "workspace on never list"
		return cand, nil
	}
	if HasBazelProcessForOutputBase(processes, outputBase) {
		cand.Reason = "live bazel process for output base"
		return cand, nil
	}
	locked, err := in.lockCheck(outputBase)
	if err != nil {
		cand.Reason = fmt.Sprintf("lock check error: %v", err)
		return cand, nil
	}
	if locked {
		cand.Reason = "output base lock is held"
		return cand, nil
	}
	if reason, ok := runAllCheckCommands(ctx, cfg, ws, env, in.cmd); !ok {
		cand.Reason = reason
		return cand, nil
	}
	return evaluateWorkspaceFinished(ctx, cfg, cand, env, now, cache, in.cmd)
}

func runAllCheckCommands(ctx context.Context, cfg Config, ws string, env []string, runner CommandRunner) (string, bool) {
	for _, cmdArgv := range cfg.CheckCommands {
		outcome, reason := RunCheckCommand(ctx, cmdArgv, ws, env, cfg.CheckTimeout, runner)
		if outcome != CheckNotInUse {
			return reason, false
		}
	}
	return "", true
}

func evaluateWorkspaceFinished(ctx context.Context, cfg Config, cand OutputBaseCandidate, env []string, now time.Time, cache map[string]PRCacheEntry, runner CommandRunner) (OutputBaseCandidate, map[string]PRCacheEntry) {
	_, err := os.Stat(cand.Workspace)
	if err != nil {
		if errors.Is(err, fs.ErrNotExist) {
			cand.Orphaned = true
			cand.Eligible = true
			cand.Reason = "orphaned output base (workspace gone)"
			return cand, nil
		}
		cand.Reason = fmt.Sprintf("workspace stat error: %v", err)
		return cand, nil
	}
	finished, reason, key, entry, updated := checkPRFinished(ctx, cfg, cand.Workspace, env, now, cache, runner)
	var delta map[string]PRCacheEntry
	if updated {
		delta = map[string]PRCacheEntry{key: entry}
	}
	cand.Eligible = finished
	cand.Reason = reason
	return cand, delta
}

type checkerDeps struct {
	lockCheck func(outputBase string) (bool, error)
	cmd       CommandRunner
}
