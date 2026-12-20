//go:build linux || darwin

package diskreclaim

import (
	"bufio"
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"testing"

	"golang.org/x/sys/unix"
)

func TestIsLockHeldMissingAndUnlocked(t *testing.T) {
	dir := t.TempDir()
	held, err := IsLockHeld(dir)
	if err != nil || held {
		t.Fatalf("missing lock: held=%t err=%v, want false, nil", held, err)
	}
	lockPath := filepath.Join(dir, "lock")
	if err := os.WriteFile(lockPath, []byte("pid=1\n"), 0o600); err != nil {
		t.Fatal(err)
	}
	held, err = IsLockHeld(dir)
	if err != nil || held {
		t.Fatalf("unlocked file: held=%t err=%v, want false, nil", held, err)
	}
}

func TestIsLockHeldDetectsFlockAndFcntlFromChild(t *testing.T) {
	for _, mode := range []string{"flock", "fcntl"} {
		t.Run(mode, func(t *testing.T) {
			dir := t.TempDir()
			lockPath := filepath.Join(dir, "lock")
			if err := os.WriteFile(lockPath, []byte("lock\n"), 0o600); err != nil {
				t.Fatal(err)
			}

			exe, err := os.Executable()
			if err != nil {
				t.Fatal(err)
			}
			// #nosec G204 G702 -- re-executes the test binary itself.
			cmd := exec.Command(exe, "-test.run=TestLockHelperProcess")
			cmd.Env = append(os.Environ(), "DISKRECLAIM_LOCK_HELPER="+mode, "DISKRECLAIM_LOCK_FILE="+lockPath)
			stdout, err := cmd.StdoutPipe()
			if err != nil {
				t.Fatal(err)
			}
			stdin, err := cmd.StdinPipe()
			if err != nil {
				t.Fatal(err)
			}
			if err := cmd.Start(); err != nil {
				t.Fatal(err)
			}
			defer func() {
				_ = stdin.Close()
				_ = cmd.Wait()
			}()

			line, err := bufio.NewReader(stdout).ReadString('\n')
			if err != nil || strings.TrimSpace(line) != "LOCKED" {
				t.Fatalf("helper failed to lock: line=%q err=%v", line, err)
			}
			held, err := IsLockHeld(dir)
			if err != nil || !held {
				t.Fatalf("mode=%s held=%t err=%v, want true, nil", mode, held, err)
			}
			if err := stdin.Close(); err != nil {
				t.Fatal(err)
			}
			if err := cmd.Wait(); err != nil {
				t.Fatalf("helper wait failed: %v", err)
			}
			held, err = IsLockHeld(dir)
			if err != nil || held {
				t.Fatalf("after release mode=%s held=%t err=%v, want false, nil", mode, held, err)
			}
		})
	}
}

func TestLockHelperProcess(t *testing.T) {
	mode := os.Getenv("DISKRECLAIM_LOCK_HELPER")
	if mode == "" {
		return
	}
	lockPath := os.Getenv("DISKRECLAIM_LOCK_FILE")
	fd, err := unix.Open(lockPath, unix.O_RDWR|unix.O_CLOEXEC, 0)
	if err != nil {
		t.Fatalf("open lock: %v", err)
	}
	switch mode {
	case "flock":
		if err := unix.Flock(fd, unix.LOCK_EX); err != nil {
			_ = unix.Close(fd)
			t.Fatalf("flock: %v", err)
		}
	case "fcntl":
		lk := unix.Flock_t{Type: unix.F_WRLCK, Whence: 0, Start: 0, Len: 0}
		if err := unix.FcntlFlock(uintptr(fd), unix.F_SETLK, &lk); err != nil { //nolint:gosec // G115: open fd is non-negative
			_ = unix.Close(fd)
			t.Fatalf("fcntl: %v", err)
		}
	default:
		_ = unix.Close(fd)
		t.Fatalf("unknown mode %q", mode)
	}
	_, _ = os.Stdout.WriteString("LOCKED\n")
	_, _ = bufio.NewReader(os.Stdin).ReadByte()
	_ = unix.Close(fd)
	os.Exit(0)
}
