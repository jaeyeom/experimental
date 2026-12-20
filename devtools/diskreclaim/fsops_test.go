package diskreclaim

import (
	"errors"
	"io/fs"
	"os"
	"path/filepath"
	"testing"
)

func TestIsNeverBoundaryAndSymlink(t *testing.T) {
	root := t.TempDir()
	mainDir := filepath.Join(root, "repo")
	siblingDir := filepath.Join(root, "repo-wt-1")
	childDir := filepath.Join(mainDir, "sub")
	linkToMain := filepath.Join(root, "repo-link")
	for _, d := range []string{mainDir, siblingDir, childDir} {
		if err := os.MkdirAll(d, 0o750); err != nil {
			t.Fatal(err)
		}
	}
	if err := os.Symlink(mainDir, linkToMain); err != nil {
		t.Fatal(err)
	}

	never := []string{mainDir}
	if !IsNever(mainDir, never) {
		t.Error("expected mainDir to match never")
	}
	if !IsNever(childDir, never) {
		t.Error("expected childDir inside mainDir to match never")
	}
	if !IsNever(linkToMain, never) {
		t.Error("expected symlink to mainDir to match never")
	}
	if IsNever(siblingDir, never) {
		t.Error("sibling repo-wt-1 must NOT match never entry repo")
	}
}

func TestRemoveWritableHandlesReadOnlyTreeAndSymlinks(t *testing.T) {
	outside := t.TempDir()
	outsideFile := filepath.Join(outside, "keep.txt")
	if err := os.WriteFile(outsideFile, []byte("precious"), 0o600); err != nil {
		t.Fatal(err)
	}

	target := filepath.Join(t.TempDir(), "ob")
	roDir := filepath.Join(target, "ro")
	if err := os.MkdirAll(roDir, 0o755); err != nil {
		t.Fatal(err)
	}
	roFile := filepath.Join(roDir, "file.txt")
	if err := os.WriteFile(roFile, []byte("bazel-output"), 0o444); err != nil {
		t.Fatal(err)
	}
	if err := os.Symlink(outside, filepath.Join(roDir, "outlink")); err != nil {
		t.Fatal(err)
	}
	if err := os.Chmod(roDir, 0o555); err != nil {
		t.Fatal(err)
	}

	if err := RemoveWritable(target); err != nil {
		t.Fatalf("RemoveWritable failed: %v", err)
	}
	if _, err := os.Lstat(target); !errors.Is(err, fs.ErrNotExist) {
		t.Fatalf("expected target removed, got err=%v", err)
	}
	if _, err := os.Stat(outsideFile); err != nil {
		t.Fatalf("symlink target must NOT be deleted: %v", err)
	}

	// Refuse symlink root.
	symRoot := filepath.Join(t.TempDir(), "symroot")
	if err := os.Symlink(outside, symRoot); err != nil {
		t.Fatal(err)
	}
	if err := RemoveWritable(symRoot); err == nil {
		t.Fatal("expected error refusing to recursively delete symlink root")
	}
}

func TestDirSizeSkipsSymlinks(t *testing.T) {
	dir := t.TempDir()
	if err := os.WriteFile(filepath.Join(dir, "a"), make([]byte, 123), 0o600); err != nil {
		t.Fatal(err)
	}
	outside := filepath.Join(t.TempDir(), "big")
	if err := os.WriteFile(outside, make([]byte, 9999), 0o600); err != nil {
		t.Fatal(err)
	}
	if err := os.Symlink(outside, filepath.Join(dir, "link")); err != nil {
		t.Fatal(err)
	}
	size, err := DirSize(dir)
	if err != nil {
		t.Fatal(err)
	}
	if size != 123 {
		t.Fatalf("DirSize = %d, want 123", size)
	}
}
