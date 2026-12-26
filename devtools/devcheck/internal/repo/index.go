// Package repo provides a git-aware file index and repository metadata lookup helpers.
package repo

import (
	"bytes"
	"context"
	"errors"
	"fmt"
	"io"
	"io/fs"
	"os"
	"os/exec"
	"path"
	"path/filepath"
	"slices"
	"strings"
)

const defaultMaxReadBytes = 1 << 20

// GitRunner executes git commands inside a repository directory.
type GitRunner interface {
	Run(ctx context.Context, dir string, args ...string) ([]byte, error)
}

// ExecGitRunner executes git commands using os/exec.
type ExecGitRunner struct{}

// Run executes git with args in dir and returns stdout.
func (ExecGitRunner) Run(ctx context.Context, dir string, args ...string) ([]byte, error) {
	cmd := exec.CommandContext(ctx, "git", args...)
	cmd.Dir = dir
	var stdout, stderr bytes.Buffer
	cmd.Stdout = &stdout
	cmd.Stderr = &stderr
	if err := cmd.Run(); err != nil {
		return nil, fmt.Errorf("git %s: %w: %s", strings.Join(args, " "), err, strings.TrimSpace(stderr.String()))
	}
	return stdout.Bytes(), nil
}

// Options configures repository indexing behavior.
type Options struct {
	// GitRunner overrides git subprocess execution for tests.
	GitRunner GitRunner
	// IgnorePatterns specifies doublestar glob patterns excluded from the file index.
	IgnorePatterns []string
}

// Index holds the discovered files and metadata for a repository root.
type Index struct {
	root          string
	name          string
	hasGit        bool
	usedGit       bool
	defaultBranch string
	files         []string
	fileSet       map[string]struct{}
	extCounts     map[string]int
	guides        []string
}

// Open indexes the repository at root using git when available and falling back to a gitignore-aware walk.
func Open(ctx context.Context, root string, opts Options) (*Index, error) {
	if root == "" {
		return nil, fmt.Errorf("repository root cannot be empty")
	}
	absRoot, err := filepath.Abs(root)
	if err != nil {
		return nil, fmt.Errorf("resolve repository root: %w", err)
	}
	info, err := os.Stat(absRoot)
	if err != nil {
		return nil, fmt.Errorf("stat repository root %s: %w", absRoot, err)
	}
	if !info.IsDir() {
		return nil, fmt.Errorf("repository root %s is not a directory", absRoot)
	}

	runner := opts.GitRunner
	if runner == nil {
		runner = ExecGitRunner{}
	}

	hasGit, err := detectGitRepository(absRoot)
	if err != nil {
		return nil, err
	}

	files, usedGit, defaultBranch, err := discoverFiles(ctx, absRoot, hasGit, runner, parseUserIgnoreRules(opts.IgnorePatterns))
	if err != nil {
		return nil, err
	}

	return buildIndex(absRoot, hasGit, usedGit, defaultBranch, files), nil
}

func discoverFiles(ctx context.Context, absRoot string, hasGit bool, runner GitRunner, extraIgnore []userIgnoreRule) ([]string, bool, string, error) {
	if hasGit {
		if files, err := listGitFiles(ctx, absRoot, runner); err == nil {
			branch := detectDefaultBranch(ctx, absRoot, runner)
			return filterIgnoredFiles(files, extraIgnore), true, branch, nil
		}
	}
	files, err := walkRepoFiles(absRoot, extraIgnore)
	if err != nil {
		return nil, false, "", err
	}
	branch := ""
	if hasGit {
		branch = detectDefaultBranch(ctx, absRoot, runner)
	}
	return files, false, branch, nil
}

func listGitFiles(ctx context.Context, dir string, runner GitRunner) ([]string, error) {
	out, err := runner.Run(ctx, dir, "ls-files", "--cached", "--others", "--exclude-standard", "-z")
	if err != nil {
		return nil, fmt.Errorf("list git files: %w", err)
	}
	if len(out) == 0 {
		return nil, nil
	}
	parts := bytes.Split(out, []byte{0})
	files := make([]string, 0, len(parts))
	for _, part := range parts {
		if len(part) == 0 {
			continue
		}
		files = append(files, cleanSlash(string(part)))
	}
	return files, nil
}

func detectDefaultBranch(ctx context.Context, dir string, runner GitRunner) string {
	if out, err := runner.Run(ctx, dir, "symbolic-ref", "--short", "refs/remotes/origin/HEAD"); err == nil {
		branch := strings.TrimSpace(string(out))
		branch = strings.TrimPrefix(branch, "origin/")
		if branch != "" {
			return branch
		}
	}
	for _, candidate := range []string{"main", "master"} {
		if _, err := runner.Run(ctx, dir, "rev-parse", "--verify", "--quiet", "refs/heads/"+candidate); err == nil {
			return candidate
		}
	}
	if out, err := runner.Run(ctx, dir, "symbolic-ref", "--short", "HEAD"); err == nil {
		return strings.TrimSpace(string(out))
	}
	return ""
}

func detectGitRepository(absPath string) (bool, error) {
	dir := absPath
	for {
		_, err := os.Stat(filepath.Join(dir, ".git"))
		if err == nil {
			return true, nil
		}
		if !errors.Is(err, fs.ErrNotExist) {
			return false, fmt.Errorf("inspect git metadata: %w", err)
		}
		parent := filepath.Dir(dir)
		if parent == dir {
			return false, nil
		}
		dir = parent
	}
}

func buildIndex(absRoot string, hasGit, usedGit bool, defaultBranch string, rawFiles []string) *Index {
	files := normalizeUniqueFiles(rawFiles)
	fileSet := make(map[string]struct{}, len(files))
	extCounts := make(map[string]int)
	guideSet := guideFileNames()
	var guides []string

	for _, f := range files {
		fileSet[f] = struct{}{}
		if ext := strings.ToLower(path.Ext(f)); ext != "" {
			extCounts[ext]++
		}
		if _, ok := guideSet[path.Base(f)]; ok {
			guides = append(guides, f)
		}
	}

	return &Index{
		root:          absRoot,
		name:          filepath.Base(absRoot),
		hasGit:        hasGit,
		usedGit:       usedGit,
		defaultBranch: defaultBranch,
		files:         files,
		fileSet:       fileSet,
		extCounts:     extCounts,
		guides:        guides,
	}
}

func guideFileNames() map[string]struct{} {
	return map[string]struct{}{
		"AGENTS.md":            {},
		"CLAUDE.md":            {},
		"CONTRIBUTING.md":      {},
		"docsync.yml":          {},
		"generated_files.yaml": {},
		".editorconfig":        {},
		".devcheck.yaml":       {},
		".devcheck.yml":        {},
	}
}

func normalizeUniqueFiles(raw []string) []string {
	if len(raw) == 0 {
		return nil
	}
	out := make([]string, 0, len(raw))
	for _, f := range raw {
		cleaned := cleanSlash(f)
		if cleaned == "" || cleaned == "." {
			continue
		}
		out = append(out, cleaned)
	}
	slices.Sort(out)
	return slices.Compact(out)
}

func cleanSlash(p string) string {
	return path.Clean(filepath.ToSlash(strings.TrimSpace(p)))
}

// Root returns the absolute path to the repository root.
func (idx *Index) Root() string {
	return idx.root
}

// Name returns the directory base name of the repository root.
func (idx *Index) Name() string {
	return idx.name
}

// HasGit reports whether the repository is inside a git work tree.
func (idx *Index) HasGit() bool {
	return idx.hasGit
}

// UsedGit reports whether file discovery came from git ls-files.
func (idx *Index) UsedGit() bool {
	return idx.usedGit
}

// DefaultBranch returns the best-effort default branch name, or empty when unavailable.
func (idx *Index) DefaultBranch() string {
	return idx.defaultBranch
}

// Files returns a sorted copy of all indexed relative file paths using forward slashes.
func (idx *Index) Files() []string {
	out := make([]string, len(idx.files))
	copy(out, idx.files)
	return out
}

// Guides returns sorted relative paths of discovered guide and convention files.
func (idx *Index) Guides() []string {
	out := make([]string, len(idx.guides))
	copy(out, idx.guides)
	return out
}

// HasFile reports whether the exact relative path exists in the index.
func (idx *Index) HasFile(relPath string) bool {
	_, ok := idx.fileSet[cleanSlash(relPath)]
	return ok
}

// FilesByBase returns all indexed files whose base name matches name.
func (idx *Index) FilesByBase(name string) []string {
	var out []string
	for _, f := range idx.files {
		if path.Base(f) == name {
			out = append(out, f)
		}
	}
	return out
}

// FilesInDir returns all indexed files located under dir (or all files when dir is "" or ".").
func (idx *Index) FilesInDir(dir string) []string {
	cleaned := cleanSlash(dir)
	if cleaned == "" || cleaned == "." {
		return idx.Files()
	}
	prefix := cleaned + "/"
	var out []string
	for _, f := range idx.files {
		if strings.HasPrefix(f, prefix) {
			out = append(out, f)
		}
	}
	return out
}

// ExtCounts returns a copy of file counts keyed by lowercase extension (including the leading dot).
func (idx *Index) ExtCounts() map[string]int {
	out := make(map[string]int, len(idx.extCounts))
	for ext, count := range idx.extCounts {
		out[ext] = count
	}
	return out
}

// ReadFileLimited reads up to maxBytes from relPath inside the repository root.
// If maxBytes is non-positive, a 1 MiB limit is used.
func (idx *Index) ReadFileLimited(relPath string, maxBytes int64) ([]byte, error) {
	cleaned := cleanSlash(relPath)
	if cleaned == "" || cleaned == "." || strings.HasPrefix(cleaned, "/") || cleaned == ".." || strings.HasPrefix(cleaned, "../") {
		return nil, fmt.Errorf("invalid repository-relative path: %q", relPath)
	}
	if maxBytes <= 0 {
		maxBytes = defaultMaxReadBytes
	}
	absPath := filepath.Join(idx.root, filepath.FromSlash(cleaned))
	f, err := os.Open(absPath)
	if err != nil {
		return nil, fmt.Errorf("open %s: %w", cleaned, err)
	}
	defer func() { _ = f.Close() }()
	data, err := io.ReadAll(io.LimitReader(f, maxBytes))
	if err != nil {
		return nil, fmt.Errorf("read %s: %w", cleaned, err)
	}
	return data, nil
}
