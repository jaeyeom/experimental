package plan

import (
	"bytes"
	"context"
	"fmt"
	"strings"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/repo"
)

// GitScope selects how git narrows planned files and units.
type GitScope string

const (
	// GitScopeNone disables git diff scoping.
	GitScopeNone GitScope = ""
	// GitScopeChanged selects working tree changes vs HEAD plus untracked files.
	GitScopeChanged GitScope = "changed"
	// GitScopeStaged selects staged index changes vs HEAD.
	GitScopeStaged GitScope = "staged"
	// GitScopeBase selects changes relative to the merge-base with BaseRef.
	GitScopeBase GitScope = "base"
)

// ResolveChangedFiles returns sorted, repository-relative changed file paths for scope.
func ResolveChangedFiles(ctx context.Context, root string, scope GitScope, baseRef string, runner repo.GitRunner) ([]string, error) {
	if scope == GitScopeNone {
		return nil, nil
	}
	if runner == nil {
		runner = repo.ExecGitRunner{}
	}

	switch scope {
	case GitScopeChanged:
		return resolveWorkingTreeChanges(ctx, root, runner)
	case GitScopeStaged:
		out, err := runner.Run(ctx, root, "diff", "--name-only", "-z", "--relative", "--diff-filter=ACMR", "--cached")
		if err != nil {
			return nil, fmt.Errorf("list staged files: %w", err)
		}
		return parseNullSeparatedPaths(out), nil
	case GitScopeBase:
		return resolveBaseChanges(ctx, root, baseRef, runner)
	default:
		return nil, fmt.Errorf("unknown git scope %q", scope)
	}
}

func resolveWorkingTreeChanges(ctx context.Context, root string, runner repo.GitRunner) ([]string, error) {
	diff, err := runner.Run(ctx, root, "diff", "--name-only", "-z", "--relative", "--diff-filter=ACMR", "HEAD")
	if err != nil {
		if _, headErr := runner.Run(ctx, root, "rev-parse", "--verify", "HEAD"); headErr != nil {
			cached, cachedErr := runner.Run(ctx, root, "diff", "--name-only", "-z", "--relative", "--diff-filter=ACMR", "--cached")
			if cachedErr != nil {
				return nil, fmt.Errorf("list staged files on unborn HEAD: %w", cachedErr)
			}
			diff = cached
		} else {
			return nil, fmt.Errorf("list changed files: %w", err)
		}
	}
	untracked, err := runner.Run(ctx, root, "ls-files", "--others", "--exclude-standard", "-z")
	if err != nil {
		return nil, fmt.Errorf("list untracked files: %w", err)
	}
	files := append(parseNullSeparatedPaths(diff), parseNullSeparatedPaths(untracked)...)
	return normalizeChangedFiles(files), nil
}

func resolveBaseChanges(ctx context.Context, root, baseRef string, runner repo.GitRunner) ([]string, error) {
	ref := strings.TrimSpace(baseRef)
	if ref == "" {
		return nil, fmt.Errorf("--base requires a git ref")
	}
	mbOut, err := runner.Run(ctx, root, "merge-base", ref, "HEAD")
	if err != nil {
		return nil, fmt.Errorf("resolve merge-base with %s: %w", ref, err)
	}
	mb := strings.TrimSpace(string(mbOut))
	if mb == "" {
		return nil, fmt.Errorf("empty merge-base for %s", ref)
	}
	diff, err := runner.Run(ctx, root, "diff", "--name-only", "-z", "--relative", "--diff-filter=ACMR", mb)
	if err != nil {
		return nil, fmt.Errorf("list files changed since %s: %w", ref, err)
	}
	return parseNullSeparatedPaths(diff), nil
}

func parseNullSeparatedPaths(out []byte) []string {
	if len(out) == 0 {
		return nil
	}
	parts := bytes.Split(out, []byte{0})
	files := make([]string, 0, len(parts))
	for _, part := range parts {
		if len(part) == 0 {
			continue
		}
		files = append(files, string(part))
	}
	return normalizeChangedFiles(files)
}
