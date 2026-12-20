package diskreclaim

import (
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"strings"
)

// IsNever reports whether candidate matches any entry in never or is a
// subdirectory inside a never entry, checking both cleaned and symlink-resolved
// paths so symlinks cannot bypass the protection list.
func IsNever(candidate string, never []string) bool {
	if candidate == "" || len(never) == 0 {
		return false
	}
	candVariants := normalizedVariants(candidate)
	for _, entry := range never {
		if entry == "" {
			continue
		}
		neverVariants := normalizedVariants(entry)
		for cand := range candVariants {
			for protected := range neverVariants {
				if isSameOrInside(cand, protected) {
					return true
				}
			}
		}
	}
	return false
}

func isSameOrInside(candidate, root string) bool {
	if candidate == root {
		return true
	}
	sep := string(filepath.Separator)
	if root == sep {
		return strings.HasPrefix(candidate, sep)
	}
	return strings.HasPrefix(candidate, root+sep)
}

// isUnsafeDeleteTarget rejects empty paths, filesystem root, and the monitored mount itself.
func isUnsafeDeleteTarget(path, mount string, never []string) string {
	clean := filepath.Clean(path)
	if path == "" || clean == "." {
		return "empty path"
	}
	if clean == string(filepath.Separator) {
		return "refusing to delete filesystem root"
	}
	if mount != "" && clean == filepath.Clean(mount) {
		return "refusing to delete monitored mount path"
	}
	if IsNever(clean, never) {
		return "path is on never list"
	}
	return ""
}

// DirSize returns the apparent byte size of regular files under path without
// following symlinks. Missing entries return 0, nil.
func DirSize(path string) (uint64, error) {
	info, err := os.Lstat(path)
	if err != nil {
		if errors.Is(err, fs.ErrNotExist) {
			return 0, nil
		}
		return 0, fmt.Errorf("lstat %s: %w", path, err)
	}
	if !info.IsDir() {
		if info.Mode().IsRegular() && info.Size() > 0 {
			return uint64(info.Size()), nil //nolint:gosec // G115: guarded positive size
		}
		return 0, nil
	}
	var total uint64
	err = filepath.WalkDir(path, func(_ string, d fs.DirEntry, walkErr error) error {
		if walkErr != nil {
			if errors.Is(walkErr, fs.ErrNotExist) {
				return nil
			}
			return walkErr
		}
		if d.IsDir() || d.Type()&fs.ModeSymlink != 0 {
			return nil
		}
		fi, err := d.Info()
		if err != nil {
			if errors.Is(err, fs.ErrNotExist) {
				return nil
			}
			return fmt.Errorf("stat entry: %w", err)
		}
		if fi.Mode().IsRegular() && fi.Size() > 0 {
			total += uint64(fi.Size()) //nolint:gosec // G115: guarded positive size
		}
		return nil
	})
	if err != nil {
		return 0, fmt.Errorf("measure %s: %w", path, err)
	}
	return total, nil
}

// RemoveWritable recursively deletes path after making read-only files and
// directories writable (as Bazel marks cached outputs read-only). It refuses
// to delete a symlink root and never follows symlinks inside the tree.
func RemoveWritable(path string) error {
	info, err := os.Lstat(path)
	if err != nil {
		if errors.Is(err, fs.ErrNotExist) {
			return nil
		}
		return fmt.Errorf("lstat %s: %w", path, err)
	}
	if info.Mode()&fs.ModeSymlink != 0 {
		return fmt.Errorf("refusing to recursively delete symlink %s", path)
	}
	return removeNodeWritable(path, info)
}

func removeNodeWritable(path string, info fs.FileInfo) error {
	if !info.IsDir() {
		return removeFileWritable(path, info.Mode().Perm())
	}
	if err := os.Chmod(path, info.Mode().Perm()|0o700); err != nil {
		return fmt.Errorf("chmod dir %s: %w", path, err)
	}
	entries, err := os.ReadDir(path)
	if err != nil {
		return fmt.Errorf("readdir %s: %w", path, err)
	}
	for _, entry := range entries {
		if err := removeChildWritable(filepath.Join(path, entry.Name())); err != nil {
			return err
		}
	}
	if err := os.Remove(path); err != nil && !errors.Is(err, fs.ErrNotExist) {
		return fmt.Errorf("remove dir %s: %w", path, err)
	}
	return nil
}

func removeFileWritable(path string, perm fs.FileMode) error {
	if err := os.Chmod(path, perm|0o200); err != nil && !errors.Is(err, fs.ErrNotExist) {
		return fmt.Errorf("chmod %s: %w", path, err)
	}
	if err := os.Remove(path); err != nil && !errors.Is(err, fs.ErrNotExist) {
		return fmt.Errorf("remove %s: %w", path, err)
	}
	return nil
}

func removeChildWritable(child string) error {
	childInfo, err := os.Lstat(child)
	if err != nil {
		if errors.Is(err, fs.ErrNotExist) {
			return nil
		}
		return fmt.Errorf("lstat %s: %w", child, err)
	}
	if childInfo.Mode()&fs.ModeSymlink != 0 {
		if err := os.Remove(child); err != nil && !errors.Is(err, fs.ErrNotExist) {
			return fmt.Errorf("remove symlink %s: %w", child, err)
		}
		return nil
	}
	return removeNodeWritable(child, childInfo)
}

// FormatBytes renders bytes using binary units (GiB, MiB, KiB, B).
func FormatBytes(b uint64) string {
	const (
		kib = 1 << 10
		mib = 1 << 20
		gib = 1 << 30
		tib = 1 << 40
	)
	switch {
	case b >= tib:
		return fmt.Sprintf("%.2fTiB", float64(b)/float64(tib))
	case b >= gib:
		return fmt.Sprintf("%.2fGiB", float64(b)/float64(gib))
	case b >= mib:
		return fmt.Sprintf("%.2fMiB", float64(b)/float64(mib))
	case b >= kib:
		return fmt.Sprintf("%.2fKiB", float64(b)/float64(kib))
	default:
		return fmt.Sprintf("%dB", b)
	}
}
