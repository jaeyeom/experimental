package slackwatch

import (
	"bytes"
	"encoding/json"
	"errors"
	"log/slog"
	"net"
	"os"
	"path/filepath"
	"testing"
	"time"
)

// shortSockDir returns a temp directory short enough for Unix domain
// sockets on macOS (104-byte sun_path limit).
func shortSockDir(t *testing.T) string {
	t.Helper()
	dir := t.TempDir()
	if len(ControlSocketPath(filepath.Join(dir, "slackwatch.db"))) <= 96 {
		return dir
	}
	short, err := os.MkdirTemp("/tmp", "sw-")
	if err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { os.RemoveAll(short) })
	return short
}

func TestControlServerRoundTrip(t *testing.T) {
	dir := shortSockDir(t)
	sock := ControlSocketPath(filepath.Join(dir, "slackwatch.db"))
	logger := slog.New(slog.NewTextHandler(&bytes.Buffer{}, nil))

	nextRes := ReloadResult{OK: true, Applied: []string{"excerptLimit"}, NeedsRestart: []string{"dbPath"}}
	cs, err := StartControlServer(sock, func() ReloadResult { return nextRes }, logger)
	if err != nil {
		t.Fatal(err)
	}
	defer cs.Close()

	info, err := os.Stat(sock)
	if err != nil {
		t.Fatal(err)
	}
	if perm := info.Mode().Perm(); perm != 0o600 {
		t.Errorf("socket mode = %04o, want 0600", perm)
	}

	got, err := SendReload(sock)
	if err != nil {
		t.Fatalf("SendReload: %v", err)
	}
	if !got.OK || len(got.Applied) != 1 || got.Applied[0] != "excerptLimit" || len(got.NeedsRestart) != 1 || got.NeedsRestart[0] != "dbPath" {
		t.Fatalf("got = %+v, want %+v", got, nextRes)
	}

	// Second daemon on the same socket is rejected.
	if _, err := StartControlServer(sock, func() ReloadResult { return ReloadResult{OK: true} }, logger); err == nil {
		t.Fatal("expected error when socket is already active")
	}

	// Unknown command returns an error result.
	conn, err := net.DialTimeout("unix", sock, time.Second)
	if err != nil {
		t.Fatal(err)
	}
	defer conn.Close()
	if err := json.NewEncoder(conn).Encode(controlRequest{Command: "bogus"}); err != nil {
		t.Fatal(err)
	}
	var badRes ReloadResult
	if err := json.NewDecoder(conn).Decode(&badRes); err != nil {
		t.Fatal(err)
	}
	if badRes.OK || badRes.Error == "" {
		t.Fatalf("unknown command result = %+v, want error", badRes)
	}

	// Close removes the socket file.
	if err := cs.Close(); err != nil {
		t.Fatal(err)
	}
	if _, err := os.Stat(sock); !errors.Is(err, os.ErrNotExist) {
		t.Errorf("socket still present after Close: %v", err)
	}
}

func TestControlServerReplacesStaleSocketAndReportsMissing(t *testing.T) {
	dir := shortSockDir(t)
	sock := ControlSocketPath(filepath.Join(dir, "slackwatch.db"))

	if _, err := SendReload(sock); !errors.Is(err, ErrDaemonNotRunning) {
		t.Fatalf("missing socket err = %v, want ErrDaemonNotRunning", err)
	}

	// Simulate a stale socket file left behind after a crash.
	if err := os.WriteFile(sock, nil, 0o600); err != nil {
		t.Fatal(err)
	}
	cs, err := StartControlServer(sock, func() ReloadResult { return ReloadResult{OK: true} }, slog.New(slog.NewTextHandler(&bytes.Buffer{}, nil)))
	if err != nil {
		t.Fatalf("StartControlServer on stale file failed: %v", err)
	}
	defer cs.Close()

	res, err := SendReload(sock)
	if err != nil || !res.OK {
		t.Fatalf("SendReload = (%+v, %v), want ok", res, err)
	}
}
