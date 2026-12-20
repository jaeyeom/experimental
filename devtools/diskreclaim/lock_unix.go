//go:build linux || darwin

package diskreclaim

import (
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"

	"golang.org/x/sys/unix"
)

// IsLockHeld reports whether <outputBase>/lock is currently held by another
// process via either fcntl(F_WRLCK) (used by Bazel) or flock(LOCK_EX).
// A missing lock file reports false, nil. Any unexpected error returns an error
// so callers fail closed and keep the output base.
func IsLockHeld(outputBase string) (bool, error) {
	lockPath := filepath.Join(outputBase, "lock")
	info, err := os.Lstat(lockPath)
	if err != nil {
		if errors.Is(err, fs.ErrNotExist) {
			return false, nil
		}
		return false, fmt.Errorf("lstat lock %s: %w", lockPath, err)
	}
	if !info.Mode().IsRegular() {
		return false, fmt.Errorf("lock %s is not a regular file", lockPath)
	}
	fd, err := unix.Open(lockPath, unix.O_RDONLY|unix.O_NOFOLLOW|unix.O_CLOEXEC, 0)
	if err != nil {
		if errors.Is(err, fs.ErrNotExist) {
			return false, nil
		}
		return false, fmt.Errorf("open lock %s: %w", lockPath, err)
	}
	defer unix.Close(fd)

	held, err := checkFcntlLock(fd)
	if err != nil {
		return false, fmt.Errorf("fcntl lock %s: %w", lockPath, err)
	}
	if held {
		return true, nil
	}
	return checkFlock(fd, lockPath)
}

func checkFcntlLock(fd int) (bool, error) {
	lk := unix.Flock_t{
		Type:   unix.F_WRLCK,
		Whence: 0, // SEEK_SET
		Start:  0,
		Len:    0,
	}
	if err := unix.FcntlFlock(uintptr(fd), unix.F_GETLK, &lk); err != nil { //nolint:gosec // G115: open fd is non-negative
		return false, fmt.Errorf("F_GETLK: %w", err)
	}
	return lk.Type != unix.F_UNLCK, nil
}

func checkFlock(fd int, lockPath string) (bool, error) {
	err := unix.Flock(fd, unix.LOCK_EX|unix.LOCK_NB)
	if err == nil {
		if unlockErr := unix.Flock(fd, unix.LOCK_UN); unlockErr != nil {
			return false, fmt.Errorf("release flock %s: %w", lockPath, unlockErr)
		}
		return false, nil
	}
	if errors.Is(err, unix.EWOULDBLOCK) || errors.Is(err, unix.EAGAIN) {
		return true, nil
	}
	return false, fmt.Errorf("probe flock %s: %w", lockPath, err)
}

func withStateLock(lockPath string, fn func() error) error {
	if err := os.MkdirAll(filepath.Dir(lockPath), 0o700); err != nil {
		return fmt.Errorf("create state lock dir: %w", err)
	}
	fd, err := unix.Open(lockPath, unix.O_CREAT|unix.O_RDWR|unix.O_CLOEXEC, 0o600)
	if err != nil {
		return fmt.Errorf("open state lock %s: %w", lockPath, err)
	}
	defer unix.Close(fd)
	if err := unix.Flock(fd, unix.LOCK_EX); err != nil {
		return fmt.Errorf("lock state %s: %w", lockPath, err)
	}
	defer func() {
		_ = unix.Flock(fd, unix.LOCK_UN)
	}()
	return fn()
}
