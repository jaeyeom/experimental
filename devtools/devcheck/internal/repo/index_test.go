package repo

import (
	"context"
	"errors"
	"os"
	"os/exec"
	"path/filepath"
	"reflect"
	"strings"
	"testing"
)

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
	return nil, errors.New("unexpected git call: " + key)
}

func writeTestFile(t *testing.T, root, rel, content string) {
	t.Helper()
	abs := filepath.Join(root, filepath.FromSlash(rel))
	if err := os.MkdirAll(filepath.Dir(abs), 0o755); err != nil {
		t.Fatalf("mkdir %s: %v", abs, err)
	}
	if err := os.WriteFile(abs, []byte(content), 0o600); err != nil {
		t.Fatalf("write %s: %v", abs, err)
	}
}

func TestOpenGitRepoWithFakeRunner(t *testing.T) {
	root := t.TempDir()
	if err := os.Mkdir(filepath.Join(root, ".git"), 0o755); err != nil {
		t.Fatal(err)
	}
	writeTestFile(t, root, "go.mod", "module example.com/demo\n\ngo 1.26.0\n")

	runner := &fakeGitRunner{
		outputs: map[string][]byte{
			"ls-files --cached --others --exclude-standard -z": []byte(
				"AGENTS.md\x00go.mod\x00a/b/c/d/e/f/g/deep.go\x00sub/CLAUDE.md\x00web/package.json\x00docsync.yml\x00generated_files.yaml\x00.editorconfig\x00CONTRIBUTING.md\x00",
			),
			"symbolic-ref --short refs/remotes/origin/HEAD": []byte("origin/main\n"),
		},
	}

	idx, err := Open(context.Background(), root, Options{GitRunner: runner})
	if err != nil {
		t.Fatalf("Open failed: %v", err)
	}
	if !idx.HasGit() || !idx.UsedGit() {
		t.Fatalf("expected HasGit and UsedGit true, got %v/%v", idx.HasGit(), idx.UsedGit())
	}
	if idx.DefaultBranch() != "main" {
		t.Fatalf("DefaultBranch = %q, want main", idx.DefaultBranch())
	}
	if !idx.HasFile("a/b/c/d/e/f/g/deep.go") {
		t.Fatal("expected deeply nested file beyond depth 5 to be indexed")
	}
	if !reflect.DeepEqual(idx.FilesInDir("a/b/c"), []string{"a/b/c/d/e/f/g/deep.go"}) {
		t.Fatalf("FilesInDir unexpected: %v", idx.FilesInDir("a/b/c"))
	}
	if !reflect.DeepEqual(idx.FilesByBase("CLAUDE.md"), []string{"sub/CLAUDE.md"}) {
		t.Fatalf("FilesByBase unexpected: %v", idx.FilesByBase("CLAUDE.md"))
	}

	wantGuides := []string{
		".editorconfig",
		"AGENTS.md",
		"CONTRIBUTING.md",
		"docsync.yml",
		"generated_files.yaml",
		"sub/CLAUDE.md",
	}
	if !reflect.DeepEqual(idx.Guides(), wantGuides) {
		t.Fatalf("Guides = %v, want %v", idx.Guides(), wantGuides)
	}

	ext := idx.ExtCounts()
	if ext[".go"] != 1 || ext[".md"] != 3 || ext[".json"] != 1 {
		t.Fatalf("ExtCounts unexpected: %v", ext)
	}

	data, err := idx.ReadFileLimited("go.mod", 10)
	if err != nil {
		t.Fatalf("ReadFileLimited failed: %v", err)
	}
	if string(data) != "module exa" {
		t.Fatalf("ReadFileLimited = %q, want %q", string(data), "module exa")
	}
	if _, err := idx.ReadFileLimited("../escape", 10); err == nil {
		t.Fatal("expected error for escaping path")
	}
	if _, err := idx.ReadFileLimited("/etc/passwd", 10); err == nil {
		t.Fatal("expected error for absolute path")
	}
}

func TestOpenNonGitFallbackRespectsGitignoreAndDeepPaths(t *testing.T) {
	root := t.TempDir()
	writeTestFile(t, root, ".gitignore", "*.log\n/ignored-root/\nsecret/**/*.txt\n!keep.log\n")
	writeTestFile(t, root, "main.go", "package main\n")
	writeTestFile(t, root, "keep.log", "keep")
	writeTestFile(t, root, "drop.log", "drop")
	writeTestFile(t, root, "ignored-root/file.go", "package ignored\n")
	writeTestFile(t, root, "secret/a/b/note.txt", "secret")
	writeTestFile(t, root, "node_modules/pkg/index.js", "ignored")
	writeTestFile(t, root, "bazel-out/bin.go", "ignored")
	writeTestFile(t, root, "dist/bundle.js", "ignored")
	writeTestFile(t, root, "build/out.js", "ignored")
	writeTestFile(t, root, "target/debug/app", "ignored")
	writeTestFile(t, root, "vendor/dep/dep.go", "ignored")
	writeTestFile(t, root, ".venv/lib/site.py", "ignored")
	writeTestFile(t, root, "a/b/c/d/e/f/g/h/deep.py", "print('ok')\n")
	writeTestFile(t, root, "docs/AGENTS.md", "# rules\n")

	idx, err := Open(context.Background(), root, Options{})
	if err != nil {
		t.Fatalf("Open failed: %v", err)
	}
	if idx.HasGit() || idx.UsedGit() {
		t.Fatalf("expected non-git repo, got hasGit=%v usedGit=%v", idx.HasGit(), idx.UsedGit())
	}

	want := []string{
		".gitignore",
		"a/b/c/d/e/f/g/h/deep.py",
		"docs/AGENTS.md",
		"keep.log",
		"main.go",
	}
	if !reflect.DeepEqual(idx.Files(), want) {
		t.Fatalf("Files = %v, want %v", idx.Files(), want)
	}
	if !reflect.DeepEqual(idx.Guides(), []string{"docs/AGENTS.md"}) {
		t.Fatalf("Guides = %v", idx.Guides())
	}
}

func TestOpenRealGitRepoAndDetachedHead(t *testing.T) {
	if _, err := exec.LookPath("git"); err != nil {
		t.Skip("git not installed")
	}
	root := t.TempDir()
	runGit := func(args ...string) {
		t.Helper()
		cmd := exec.Command("git", args...)
		cmd.Dir = root
		cmd.Env = append(os.Environ(),
			"GIT_AUTHOR_NAME=Test",
			"GIT_AUTHOR_EMAIL=test@example.com",
			"GIT_COMMITTER_NAME=Test",
			"GIT_COMMITTER_EMAIL=test@example.com",
		)
		if out, err := cmd.CombinedOutput(); err != nil {
			t.Fatalf("git %v failed: %v\n%s", args, err, out)
		}
	}

	runGit("init", "-b", "main")
	writeTestFile(t, root, ".gitignore", "ignored.txt\n")
	writeTestFile(t, root, "tracked.go", "package main\n")
	writeTestFile(t, root, "untracked.py", "print(1)\n")
	writeTestFile(t, root, "ignored.txt", "nope\n")
	runGit("add", ".gitignore", "tracked.go")
	runGit("commit", "-m", "init")
	runGit("checkout", "--detach", "HEAD")

	idx, err := Open(context.Background(), root, Options{})
	if err != nil {
		t.Fatalf("Open failed: %v", err)
	}
	if !idx.HasGit() || !idx.UsedGit() {
		t.Fatalf("expected git index, got hasGit=%v usedGit=%v", idx.HasGit(), idx.UsedGit())
	}
	if idx.DefaultBranch() != "main" {
		t.Fatalf("DefaultBranch = %q, want main", idx.DefaultBranch())
	}
	want := []string{".gitignore", "tracked.go", "untracked.py"}
	if !reflect.DeepEqual(idx.Files(), want) {
		t.Fatalf("Files = %v, want %v", idx.Files(), want)
	}
}

func TestOpenGitFallbackOnLsFilesErrorAndUnbornHead(t *testing.T) {
	root := t.TempDir()
	if err := os.Mkdir(filepath.Join(root, ".git"), 0o755); err != nil {
		t.Fatal(err)
	}
	writeTestFile(t, root, "app.go", "package main\n")

	runner := &fakeGitRunner{
		errs: map[string]error{
			"ls-files --cached --others --exclude-standard -z": errors.New("broken index"),
			"symbolic-ref --short refs/remotes/origin/HEAD":    errors.New("missing"),
			"rev-parse --verify --quiet refs/heads/main":       errors.New("missing"),
			"rev-parse --verify --quiet refs/heads/master":     errors.New("missing"),
			"symbolic-ref --short HEAD":                        errors.New("detached"),
		},
	}

	idx, err := Open(context.Background(), root, Options{GitRunner: runner})
	if err != nil {
		t.Fatalf("Open failed: %v", err)
	}
	if !idx.HasGit() || idx.UsedGit() {
		t.Fatalf("expected fallback walk, got hasGit=%v usedGit=%v", idx.HasGit(), idx.UsedGit())
	}
	if idx.DefaultBranch() != "" {
		t.Fatalf("expected empty branch, got %q", idx.DefaultBranch())
	}
	if !idx.HasFile("app.go") {
		t.Fatal("expected app.go in fallback index")
	}
}

func TestOpenRespectsIgnorePatternsInGitAndWalkModes(t *testing.T) {
	patterns := []string{"testdata/**", "generated/", "*.pb.go"}

	// Non-git walk mode.
	walkRoot := t.TempDir()
	writeTestFile(t, walkRoot, "main.go", "package main\n")
	writeTestFile(t, walkRoot, ".devcheck.yaml", "version: 1\n")
	writeTestFile(t, walkRoot, "testdata/fixture.go", "package fixture\n")
	writeTestFile(t, walkRoot, "testdata/sub/deep.go", "package sub\n")
	writeTestFile(t, walkRoot, "generated/code.go", "package gen\n")
	writeTestFile(t, walkRoot, "api/v1/svc.pb.go", "package v1\n")

	walkIdx, err := Open(context.Background(), walkRoot, Options{IgnorePatterns: patterns})
	if err != nil {
		t.Fatalf("Open walk failed: %v", err)
	}
	wantFiles := []string{".devcheck.yaml", "main.go"}
	if !reflect.DeepEqual(walkIdx.Files(), wantFiles) {
		t.Fatalf("walk Files = %v, want %v", walkIdx.Files(), wantFiles)
	}
	if !reflect.DeepEqual(walkIdx.Guides(), []string{".devcheck.yaml"}) {
		t.Fatalf("walk Guides = %v", walkIdx.Guides())
	}

	// Git-indexed mode.
	gitRoot := t.TempDir()
	if err := os.Mkdir(filepath.Join(gitRoot, ".git"), 0o755); err != nil {
		t.Fatal(err)
	}
	runner := &fakeGitRunner{
		outputs: map[string][]byte{
			"ls-files --cached --others --exclude-standard -z": []byte(
				".devcheck.yaml\x00main.go\x00testdata/fixture.go\x00testdata/sub/deep.go\x00generated/code.go\x00api/v1/svc.pb.go\x00",
			),
			"symbolic-ref --short refs/remotes/origin/HEAD": []byte("origin/main\n"),
		},
	}
	gitIdx, err := Open(context.Background(), gitRoot, Options{
		GitRunner:      runner,
		IgnorePatterns: patterns,
	})
	if err != nil {
		t.Fatalf("Open git failed: %v", err)
	}
	if !reflect.DeepEqual(gitIdx.Files(), wantFiles) {
		t.Fatalf("git Files = %v, want %v", gitIdx.Files(), wantFiles)
	}
}
