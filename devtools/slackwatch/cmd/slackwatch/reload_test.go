package main

import (
	"bytes"
	"context"
	"encoding/json"
	"fmt"
	"log/slog"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"sync"
	"sync/atomic"
	"testing"
	"time"

	"github.com/jaeyeom/experimental/devtools/slackwatch"
	"golang.org/x/sys/unix"
)

func shortTestDir(t *testing.T) string {
	t.Helper()
	dir := t.TempDir()
	if len(slackwatch.ControlSocketPath(filepath.Join(dir, "slackwatch.db"))) <= 96 {
		return dir
	}
	short, err := os.MkdirTemp("/tmp", "sw-")
	if err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { os.RemoveAll(short) })
	return short
}

type syncBuffer struct {
	mu  sync.Mutex
	buf bytes.Buffer
}

func (b *syncBuffer) Write(p []byte) (int, error) {
	b.mu.Lock()
	defer b.mu.Unlock()
	return b.buf.Write(p) //nolint:wrapcheck // Matches bytes.Buffer.
}

func (b *syncBuffer) String() string {
	b.mu.Lock()
	defer b.mu.Unlock()
	return b.buf.String()
}

func (b *syncBuffer) Reset() {
	b.mu.Lock()
	defer b.mu.Unlock()
	b.buf.Reset()
}

func startTestReloadDaemon(t *testing.T, cfgPath string) (*slackwatch.LiveConfig, *atomic.Pointer[slackwatch.Names], chan struct{}, *syncBuffer) {
	t.Helper()
	cfg, store, err := openStore(cfgPath)
	if err != nil {
		t.Fatal(err)
	}
	live := slackwatch.NewLiveConfig(cfg)
	var liveNames atomic.Pointer[slackwatch.Names]
	logs := &syncBuffer{}
	logger := slog.New(slog.NewTextHandler(logs, nil))
	liveNames.Store(slackwatch.NewNames(cfg.Names, store, nil, logger))
	intervalChanged := make(chan struct{}, 1)
	ctx, cancel := context.WithCancel(context.Background())
	stopReload, err := startConfigReload(ctx, cfgPath, live, &liveNames, store, nil, intervalChanged, logger)
	if err != nil {
		cancel()
		store.Close()
		t.Fatal(err)
	}
	t.Cleanup(func() {
		cancel()
		stopReload()
		store.Close()
	})
	return live, &liveNames, intervalChanged, logs
}

func TestReloadConfigCLI(t *testing.T) {
	dir := shortTestDir(t)
	dbA := filepath.Join(dir, "a.db")
	dbB := filepath.Join(dir, "b.db")
	tokA := filepath.Join(dir, "tok-a")
	tokB := filepath.Join(dir, "tok-b")
	cfgPath := filepath.Join(dir, "config.json")
	writeCfg := func(body string) {
		t.Helper()
		if err := os.WriteFile(cfgPath, []byte(body), 0o600); err != nil {
			t.Fatal(err)
		}
	}

	writeCfg(fmt.Sprintf(`{"dbPath": %q, "tokenFile": %q, "excerptLimit": 100, "fallbackTarget": "fb-a"}`, dbA, tokA))
	live, _, intervalChanged, logs := startTestReloadDaemon(t, cfgPath)

	// No-op reload.
	var stdout, stderr bytes.Buffer
	if code := run([]string{"--config", cfgPath, "reload-config"}, &stdout, &stderr); code != 0 {
		t.Fatalf("no-op exit = %d, stderr = %s", code, stderr.String())
	}
	if !strings.Contains(stdout.String(), "no changes") {
		t.Errorf("no-op stdout = %q", stdout.String())
	}

	// Reject positional args.
	stdout.Reset()
	stderr.Reset()
	if code := run([]string{"--config", cfgPath, "reload-config", "extra"}, &stdout, &stderr); code != 2 {
		t.Errorf("extra arg exit = %d, want 2", code)
	}

	// Valid live reload applies changes and signals sweep interval change.
	writeCfg(fmt.Sprintf(`{"dbPath": %q, "tokenFile": %q, "excerptLimit": 40, "sweepInterval": "10m"}`, dbA, tokA))
	stdout.Reset()
	stderr.Reset()
	if code := run([]string{"--config", cfgPath, "reload-config"}, &stdout, &stderr); code != 0 {
		t.Fatalf("valid reload exit = %d, stderr = %s", code, stderr.String())
	}
	if !strings.Contains(stdout.String(), "excerptLimit") || !strings.Contains(stdout.String(), "sweepInterval") {
		t.Errorf("stdout = %q, want applied keys", stdout.String())
	}
	if live.Get().ExcerptLimit != 40 {
		t.Errorf("live ExcerptLimit = %d, want 40", live.Get().ExcerptLimit)
	}
	select {
	case <-intervalChanged:
	default:
		t.Error("expected intervalChanged signal after sweepInterval reload")
	}

	// Invalid file keeps old config and reports error in command output and log.
	logs.Reset()
	writeCfg(fmt.Sprintf(`{"dbPath": %q, "tokenFile": %q, "excerptLimit": 5, "unknownKey": 123}`, dbA, tokA))
	stdout.Reset()
	stderr.Reset()
	if code := run([]string{"--config", cfgPath, "reload-config"}, &stdout, &stderr); code != 1 {
		t.Fatalf("invalid reload exit = %d, want 1", code)
	}
	if !strings.Contains(stderr.String(), "unknownKey") {
		t.Errorf("stderr = %q, want unknownKey", stderr.String())
	}
	if !strings.Contains(logs.String(), "unknownKey") {
		t.Errorf("daemon log = %q, want unknownKey", logs.String())
	}
	if live.Get().ExcerptLimit != 40 {
		t.Errorf("old config lost after invalid reload: %d", live.Get().ExcerptLimit)
	}

	// Invalid JSON with --json prints structured error and exits 1.
	stdout.Reset()
	stderr.Reset()
	if code := run([]string{"--config", cfgPath, "reload-config", "--json"}, &stdout, &stderr); code != 1 {
		t.Fatalf("invalid --json exit = %d, want 1", code)
	}
	var errRes slackwatch.ReloadResult
	if err := json.Unmarshal(stdout.Bytes(), &errRes); err != nil {
		t.Fatalf("decode json error %q: %v", stdout.String(), err)
	}
	if errRes.OK || !strings.Contains(errRes.Error, "unknownKey") {
		t.Errorf("errRes = %+v, want ok=false mentioning unknownKey", errRes)
	}

	// Mixed live + restart-only changes apply live keys and list restart-only keys as "needs restart".
	logs.Reset()
	writeCfg(fmt.Sprintf(`{"dbPath": %q, "tokenFile": %q, "excerptLimit": 25, "post": {"mode": "handoff", "agent": "ops", "expectUser": "U1"}}`, dbB, tokB))
	stdout.Reset()
	stderr.Reset()
	if code := run([]string{"--config", cfgPath, "reload-config"}, &stdout, &stderr); code != 0 {
		t.Fatalf("mixed reload exit = %d, stderr = %s", code, stderr.String())
	}
	if !strings.Contains(stdout.String(), "needs restart: dbPath, tokenFile, post.mode") {
		t.Errorf("stdout = %q, want needs restart list", stdout.String())
	}
	if !strings.Contains(logs.String(), "need restart") {
		t.Errorf("daemon log = %q, want restart warning", logs.String())
	}
	if got := live.Get(); got.ExcerptLimit != 25 || got.DBPath != dbA || got.TokenFile != tokA || got.Post.Mode != "" {
		t.Errorf("mixed live state = %+v", got)
	}

	// --json reports applied and needsRestart cleanly.
	stdout.Reset()
	stderr.Reset()
	if code := run([]string{"--config", cfgPath, "reload-config", "--json"}, &stdout, &stderr); code != 0 {
		t.Fatalf("mixed --json exit = %d, stderr = %s", code, stderr.String())
	}
	var okRes slackwatch.ReloadResult
	if err := json.Unmarshal(stdout.Bytes(), &okRes); err != nil {
		t.Fatalf("decode %q: %v", stdout.String(), err)
	}
	if !okRes.OK || !slices.Equal(okRes.NeedsRestart, []string{"dbPath", "tokenFile", "post.mode"}) {
		t.Errorf("okRes = %+v", okRes)
	}
}

func TestReloadConfigBrokenSyntaxUsesDefaultStateDir(t *testing.T) {
	dir := shortTestDir(t)
	stateDir := filepath.Join(dir, "st")
	t.Setenv("XDG_STATE_HOME", stateDir)
	cfgPath := filepath.Join(dir, "config.json")
	if err := os.WriteFile(cfgPath, []byte(`{"excerptLimit": 77}`), 0o600); err != nil {
		t.Fatal(err)
	}
	live, _, _, logs := startTestReloadDaemon(t, cfgPath)

	if err := os.WriteFile(cfgPath, []byte(`{broken json`), 0o600); err != nil {
		t.Fatal(err)
	}
	var stdout, stderr bytes.Buffer
	if code := run([]string{"--config", cfgPath, "reload-config"}, &stdout, &stderr); code != 1 {
		t.Fatalf("broken syntax exit = %d, want 1", code)
	}
	if !strings.Contains(stderr.String(), "parse slackwatch config") {
		t.Errorf("stderr = %q, want parse error", stderr.String())
	}
	if !strings.Contains(logs.String(), "config reload failed") {
		t.Errorf("daemon log = %q, want logged reload failure", logs.String())
	}
	if live.Get().ExcerptLimit != 77 {
		t.Errorf("old config lost: %d", live.Get().ExcerptLimit)
	}
}

func TestReloadConfigDaemonNotRunning(t *testing.T) {
	dir := shortTestDir(t)
	cfgPath := filepath.Join(dir, "config.json")
	body := fmt.Sprintf(`{"dbPath": %q}`, filepath.Join(dir, "slackwatch.db"))
	if err := os.WriteFile(cfgPath, []byte(body), 0o600); err != nil {
		t.Fatal(err)
	}
	var stdout, stderr bytes.Buffer
	if code := run([]string{"--config", cfgPath, "reload-config"}, &stdout, &stderr); code != 1 {
		t.Fatalf("exit = %d, want 1", code)
	}
	if !strings.Contains(stderr.String(), "not running") {
		t.Errorf("stderr = %q, want daemon not running message", stderr.String())
	}
}

func TestReloadConfigSIGHUP(t *testing.T) {
	dir := shortTestDir(t)
	dbPath := filepath.Join(dir, "slackwatch.db")
	cfgPath := filepath.Join(dir, "config.json")
	if err := os.WriteFile(cfgPath, []byte(fmt.Sprintf(`{"dbPath": %q, "excerptLimit": 10}`, dbPath)), 0o600); err != nil {
		t.Fatal(err)
	}
	live, _, _, logs := startTestReloadDaemon(t, cfgPath)

	if err := os.WriteFile(cfgPath, []byte(fmt.Sprintf(`{"dbPath": %q, "excerptLimit": 99}`, dbPath)), 0o600); err != nil {
		t.Fatal(err)
	}
	if err := unix.Kill(os.Getpid(), unix.SIGHUP); err != nil {
		t.Fatal(err)
	}
	deadline := time.Now().Add(5 * time.Second)
	for live.Get().ExcerptLimit != 99 {
		if time.Now().After(deadline) {
			t.Fatalf("SIGHUP did not apply excerptLimit=99 (got %d, log=%q)", live.Get().ExcerptLimit, logs.String())
		}
		time.Sleep(10 * time.Millisecond)
	}

	// Send SIGHUP with invalid config: old value stays and error is logged.
	logs.Reset()
	if err := os.WriteFile(cfgPath, []byte(`{"badField": true}`), 0o600); err != nil {
		t.Fatal(err)
	}
	if err := unix.Kill(os.Getpid(), unix.SIGHUP); err != nil {
		t.Fatal(err)
	}
	deadline = time.Now().Add(5 * time.Second)
	for !strings.Contains(logs.String(), "config reload failed") {
		if time.Now().After(deadline) {
			t.Fatalf("SIGHUP did not log invalid reload error (log=%q)", logs.String())
		}
		time.Sleep(10 * time.Millisecond)
	}
	if live.Get().ExcerptLimit != 99 {
		t.Errorf("old config lost after failed SIGHUP reload: %d", live.Get().ExcerptLimit)
	}
}

func TestRunSweepsReloadsInterval(t *testing.T) {
	ctx, cancel := context.WithCancel(context.Background())
	s := &fakeSweeper{swept: make(chan struct{})}
	intervalChanged := make(chan struct{}, 1)
	var interval atomic.Int64
	interval.Store(int64(time.Hour))
	done := make(chan struct{})
	go func() {
		runSweeps(ctx, s, nil, intervalChanged, func() time.Duration { return time.Duration(interval.Load()) }, func(bool, error) {}, discardLogger())
		close(done)
	}()

	interval.Store(int64(time.Millisecond))
	intervalChanged <- struct{}{}
	select {
	case <-s.swept:
	case <-time.After(5 * time.Second):
		t.Fatal("runSweeps did not reset ticker after intervalChanged")
	}
	cancel()
	for {
		select {
		case <-s.swept:
			continue
		case <-done:
		}
		break
	}
}

type recordingDecider struct {
	owner      string
	notifyPane string
	cmd        []string
}

func (r recordingDecider) Ask(context.Context, string, string, string) (string, error) {
	return "D-1", nil
}

func (r recordingDecider) Show(context.Context, string) (slackwatch.DecideItem, error) {
	return slackwatch.DecideItem{}, nil
}
func (r recordingDecider) Done(context.Context, string, string) error      { return nil }
func (r recordingDecider) DoneQuiet(context.Context, string, string) error { return nil }
func (r recordingDecider) Reply(context.Context, string, string) error     { return nil }
func (r recordingDecider) ReplyOptions(context.Context, string, string, string) error {
	return nil
}

func TestLiveDeciderReadsUpdatedConfig(t *testing.T) {
	orig := newDecider
	t.Cleanup(func() { newDecider = orig })
	var last recordingDecider
	newDecider = func(cfg slackwatch.Config) slackwatch.Decider {
		last = recordingDecider{
			owner:      cfg.Post.DecideOwnerOrDefault(),
			notifyPane: cfg.Post.DecideNotifyPane,
			cmd:        cfg.DecideArgv(),
		}
		return last
	}

	cfg1 := slackwatch.Config{DecideCommand: slackwatch.Command{"decide-v1"}, Post: slackwatch.PostConfig{DecideOwner: "owner-1", DecideNotifyPane: "pane-1"}}
	live := slackwatch.NewLiveConfig(cfg1)
	d := liveDecider{get: live.Get}

	if _, err := d.Ask(context.Background(), "o", "q", "v"); err != nil {
		t.Fatal(err)
	}
	if last.owner != "owner-1" || last.notifyPane != "pane-1" || !slices.Equal(last.cmd, []string{"decide-v1"}) {
		t.Fatalf("first decider = %+v", last)
	}

	cfg2 := slackwatch.Config{DecideCommand: slackwatch.Command{"decide-v2"}, Post: slackwatch.PostConfig{DecideOwner: "owner-2", DecideNotifyPane: "pane-2"}}
	live.Apply(cfg2)
	if _, err := d.Ask(context.Background(), "o", "q", "v"); err != nil {
		t.Fatal(err)
	}
	if last.owner != "owner-2" || last.notifyPane != "pane-2" || !slices.Equal(last.cmd, []string{"decide-v2"}) {
		t.Fatalf("second decider = %+v", last)
	}
}
