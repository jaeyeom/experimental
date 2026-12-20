package diskreclaim

import (
	"context"
	"encoding/json"
	"errors"
	"os"
	"path/filepath"
	"strings"
	"testing"
	"time"

	"github.com/jaeyeom/experimental/devtools/diskwatch"
)

func TestRunOrderStopsAtTargetAndDryRunDeletesNothing(t *testing.T) {
	const gib uint64 = 1 << 30
	tmp := t.TempDir()
	pipDir := filepath.Join(tmp, "pip")
	uvDir := filepath.Join(tmp, "uv")
	obRoot := filepath.Join(tmp, "obroot")
	diskCache := filepath.Join(tmp, "diskcache")
	ws1 := filepath.Join(tmp, "ws1")
	ws2 := filepath.Join(tmp, "ws2")
	for _, d := range []string{pipDir, uvDir, obRoot, diskCache, ws1, ws2} {
		if err := os.MkdirAll(d, 0o750); err != nil {
			t.Fatal(err)
		}
	}
	obSmall := makeFakeOutputBase(t, obRoot, "small", ws1)
	obBig := makeFakeOutputBase(t, obRoot, "big", ws2)
	obOrphan := makeFakeOutputBase(t, obRoot, "orphan", filepath.Join(tmp, "gone"))

	sizes := map[string]uint64{
		pipDir:    5 * gib,
		uvDir:     5 * gib,
		obSmall:   6 * gib,
		obBig:     15 * gib,
		obOrphan:  10 * gib,
		diskCache: 30 * gib,
	}

	cfg := DefaultConfig()
	cfg.Mode = ModeLive
	cfg.PipCache = pipDir
	cfg.UVCache = uvDir
	cfg.OutputBaseRoots = []string{obRoot}
	cfg.BazelDiskCache = diskCache
	cfg.Notify = []string{"/bin/notify"}

	logPath := filepath.Join(tmp, "diskreclaim.log")
	statePath := filepath.Join(tmp, "state.json")
	now := time.Date(2026, 12, 20, 12, 0, 0, 0, time.UTC)

	var removed []string
	var notifies []string
	free := 90 * gib

	deps := Dependencies{
		Stat: func(string) (diskwatch.Usage, error) {
			return diskwatch.Usage{Free: free, Total: 500 * gib}, nil
		},
		ListProcs: func(context.Context) ([][]string, error) { return nil, nil },
		LockCheck: func(string) (bool, error) { return false, nil },
		DirSize:   func(p string) (uint64, error) { return sizes[p], nil },
		Remove: func(p string) error {
			removed = append(removed, "rm:"+p)
			free += sizes[p]
			return nil
		},
		RunCmd: func(_ context.Context, _ string, argv, _ []string) CommandResult {
			switch argv[0] {
			case "git":
				if len(argv) >= 4 && argv[3] == "symbolic-ref" {
					return CommandResult{Stdout: []byte("feat/done\n"), Exited: true}
				}
				return CommandResult{Stdout: []byte("origin\n"), Exited: true}
			case "gh":
				return CommandResult{Stdout: []byte(`[{"number":1,"state":"MERGED","updatedAt":"2026-12-20T10:00:00Z"}]`), Exited: true}
			case "bazel":
				// Expect --output_base=<path> before clean --expunge.
				if len(argv) != 4 || !strings.HasPrefix(argv[1], "--output_base=") || argv[2] != "clean" || argv[3] != "--expunge" {
					t.Errorf("unexpected bazel argv: %v", argv)
				}
				ob := strings.TrimPrefix(argv[1], "--output_base=")
				removed = append(removed, "bazel:"+ob)
				free += sizes[ob]
				return CommandResult{Exited: true}
			default:
				return CommandResult{ExitCode: 1, Exited: true}
			}
		},
		RunNotify: func(_ context.Context, argv, _ []string) error {
			notifies = append(notifies, argv[len(argv)-1])
			return nil
		},
		Now: func() time.Time { return now },
	}

	// First force --dry-run even though cfg.Mode == live.
	dryReport, err := Run(context.Background(), cfg, RunOptions{ForceDryRun: true, StatePath: statePath, LogPath: logPath}, deps)
	if err != nil {
		t.Fatal(err)
	}
	if !dryReport.DryRun || len(removed) != 0 || len(notifies) != 0 {
		t.Fatalf("dry-run mutated or notified: dry=%t removed=%v notifies=%v", dryReport.DryRun, removed, notifies)
	}
	// Expected dry-run order to go from 90 -> 125 (>= 120): pip (5), uv (5), obBig (15), obOrphan (10).
	var dryPaths []string
	for _, e := range dryReport.Entries {
		if e.Decision == DecisionWouldRemove {
			dryPaths = append(dryPaths, e.Path)
		}
	}
	wantDry := []string{pipDir, uvDir, obBig, obOrphan}
	if strings.Join(dryPaths, ",") != strings.Join(wantDry, ",") {
		t.Fatalf("dry-run order = %v, want %v", dryPaths, wantDry)
	}

	// Now live mode: must execute exact same order and stop at 125 GiB (>= 120 GiB).
	liveReport, err := Run(context.Background(), cfg, RunOptions{StatePath: statePath, LogPath: logPath}, deps)
	if err != nil {
		t.Fatal(err)
	}
	wantLive := []string{"rm:" + pipDir, "rm:" + uvDir, "bazel:" + obBig, "rm:" + obOrphan}
	if strings.Join(removed, ",") != strings.Join(wantLive, ",") {
		t.Fatalf("live order = %v, want %v", removed, wantLive)
	}
	if liveReport.FreeBefore != 90*gib || liveReport.FreeAfter != 125*gib || liveReport.BytesFreed != 35*gib {
		t.Fatalf("unexpected live report sizes: %+v", liveReport)
	}
	if len(notifies) != 1 || !strings.Contains(notifies[0], "mode=live") {
		t.Fatalf("expected 1 summary notify, got %v", notifies)
	}

	// Verify append-only JSONL log has required fields.
	rawLog, err := os.ReadFile(logPath)
	if err != nil {
		t.Fatal(err)
	}
	lines := strings.Split(strings.TrimSpace(string(rawLog)), "\n")
	if len(lines) < len(wantDry)+len(wantLive) {
		t.Fatalf("expected >= %d log lines, got %d", len(wantDry)+len(wantLive), len(lines))
	}
	var entry LogEntry
	if err := json.Unmarshal([]byte(lines[len(lines)-1]), &entry); err != nil {
		t.Fatal(err)
	}
	if entry.Timestamp.IsZero() || entry.Path == "" || entry.Decision == "" || entry.Reason == "" {
		t.Fatalf("log entry missing required fields: %+v", entry)
	}
}

func TestRunBazelExpungeFailureDoesNotFallbackToRemove(t *testing.T) {
	const gib uint64 = 1 << 30
	tmp := t.TempDir()
	obRoot := filepath.Join(tmp, "obroot")
	ws := filepath.Join(tmp, "ws")
	if err := os.MkdirAll(obRoot, 0o750); err != nil {
		t.Fatal(err)
	}
	if err := os.MkdirAll(ws, 0o750); err != nil {
		t.Fatal(err)
	}
	ob := makeFakeOutputBase(t, obRoot, "existing-ws", ws)

	cfg := DefaultConfig()
	cfg.Mode = ModeLive
	cfg.OutputBaseRoots = []string{obRoot}

	rmCalled := false
	deps := Dependencies{
		Stat: func(string) (diskwatch.Usage, error) {
			return diskwatch.Usage{Free: 90 * gib, Total: 500 * gib}, nil
		},
		ListProcs: func(context.Context) ([][]string, error) { return nil, nil },
		LockCheck: func(string) (bool, error) { return false, nil },
		DirSize:   func(string) (uint64, error) { return 5 * gib, nil },
		Remove: func(string) error {
			rmCalled = true
			return nil
		},
		RunCmd: func(_ context.Context, _ string, argv, _ []string) CommandResult {
			switch argv[0] {
			case "git":
				return CommandResult{Stdout: []byte("feat/done\n"), Exited: true}
			case "gh":
				return CommandResult{Stdout: []byte(`[{"number":2,"state":"CLOSED","updatedAt":"2026-12-20T10:00:00Z"}]`), Exited: true}
			case "bazel":
				return CommandResult{ExitCode: 1, Exited: true, Err: errors.New("bazel failed"), Stderr: []byte("boom")}
			default:
				return CommandResult{ExitCode: 1, Exited: true}
			}
		},
		Now: func() time.Time { return time.Date(2026, 12, 20, 12, 0, 0, 0, time.UTC) },
	}

	report, err := Run(context.Background(), cfg, RunOptions{
		StatePath: filepath.Join(tmp, "state.json"),
		LogPath:   filepath.Join(tmp, "log.jsonl"),
	}, deps)
	if err == nil || report.ErrorCount != 1 || rmCalled {
		t.Fatalf("expected expunge error without fallback remove; err=%v errors=%d rmCalled=%t", err, report.ErrorCount, rmCalled)
	}
	if len(report.Entries) != 1 || report.Entries[0].Path != ob || report.Entries[0].Decision != DecisionError {
		t.Fatalf("unexpected entries: %+v (want error for %s)", report.Entries, ob)
	}
}

func TestRunDiskCacheRemovedLast(t *testing.T) {
	const gib uint64 = 1 << 30
	tmp := t.TempDir()
	obRoot := filepath.Join(tmp, "obroot")
	diskCache := filepath.Join(tmp, "diskcache")
	for _, d := range []string{obRoot, diskCache} {
		if err := os.MkdirAll(d, 0o750); err != nil {
			t.Fatal(err)
		}
	}
	ob := makeFakeOutputBase(t, obRoot, "orphan", filepath.Join(tmp, "gone"))

	cfg := DefaultConfig()
	cfg.Mode = ModeLive
	cfg.OutputBaseRoots = []string{obRoot}
	cfg.BazelDiskCache = diskCache
	free := 90 * gib
	var order []string
	deps := Dependencies{
		Stat: func(string) (diskwatch.Usage, error) {
			return diskwatch.Usage{Free: free, Total: 500 * gib}, nil
		},
		ListProcs: func(context.Context) ([][]string, error) { return nil, nil },
		LockCheck: func(string) (bool, error) { return false, nil },
		DirSize:   func(string) (uint64, error) { return 20 * gib, nil },
		Remove: func(p string) error {
			order = append(order, p)
			free += 20 * gib
			return nil
		},
		Now: func() time.Time { return time.Date(2026, 12, 20, 12, 0, 0, 0, time.UTC) },
	}
	_, err := Run(context.Background(), cfg, RunOptions{
		StatePath: filepath.Join(tmp, "state.json"),
		LogPath:   filepath.Join(tmp, "log.jsonl"),
	}, deps)
	if err != nil {
		t.Fatal(err)
	}
	if len(order) != 2 || order[0] != ob || order[1] != diskCache {
		t.Fatalf("order = %v, want [%s %s]", order, ob, diskCache)
	}
}

func TestRunGrowthAlarmAlwaysOnInDryRunAboveFloor(t *testing.T) {
	const gib uint64 = 1 << 30
	tmp := t.TempDir()
	cfg := DefaultConfig()
	cfg.Mode = ModeDryRun
	cfg.Notify = []string{"/bin/notify"}
	t0 := time.Date(2026, 12, 20, 12, 0, 0, 0, time.UTC)
	statePath := filepath.Join(tmp, "state.json")
	logPath := filepath.Join(tmp, "log.jsonl")

	var notified []string
	deps := Dependencies{
		Stat: func(string) (diskwatch.Usage, error) {
			return diskwatch.Usage{Free: 250 * gib, Total: 500 * gib}, nil
		},
		RunNotify: func(_ context.Context, argv, _ []string) error {
			notified = append(notified, argv[len(argv)-1])
			return nil
		},
		Now: func() time.Time { return t0 },
	}
	if _, err := Run(context.Background(), cfg, RunOptions{StatePath: statePath, LogPath: logPath}, deps); err != nil {
		t.Fatal(err)
	}
	deps.Now = func() time.Time { return t0.Add(5 * time.Minute) }
	deps.Stat = func(string) (diskwatch.Usage, error) {
		return diskwatch.Usage{Free: 235 * gib, Total: 500 * gib}, nil
	}
	rep, err := Run(context.Background(), cfg, RunOptions{StatePath: statePath, LogPath: logPath}, deps)
	if err != nil {
		t.Fatal(err)
	}
	if rep.Triggered {
		t.Fatal("should not trigger reclaim above floor")
	}
	if !rep.Alarm.Triggered || len(notified) != 1 || !strings.Contains(notified[0], "rule=growth-alarm") {
		t.Fatalf("alarm did not fire in dry-run above floor: alarm=%+v notified=%v", rep.Alarm, notified)
	}
}

func TestBuildAndFormatStatus(t *testing.T) {
	const gib uint64 = 1 << 30
	cfg := DefaultConfig()
	st := State{
		Samples:   []DiskSample{{FreeBytes: 150 * gib}},
		PRCache:   map[string]PRCacheEntry{"k": {State: PRStateFinished}},
		Alarm:     AlarmState{Active: false, LastRateBytesPerMin: float64(512 << 20)},
		LastRunAt: time.Date(2026, 12, 20, 12, 0, 0, 0, time.UTC),
	}
	rep := BuildStatus(cfg, st, func(string) (diskwatch.Usage, error) {
		return diskwatch.Usage{Free: 150 * gib, Total: 500 * gib}, nil
	})
	text, err := FormatStatus(rep, false)
	if err != nil {
		t.Fatal(err)
	}
	if !strings.Contains(text, "mode=dry-run") || !strings.Contains(text, "alarm=armed") || !strings.Contains(text, "below-floor=false") {
		t.Fatalf("unexpected status text: %q", text)
	}
	js, err := FormatStatus(rep, true)
	if err != nil {
		t.Fatal(err)
	}
	var parsed StatusReport
	if err := json.Unmarshal([]byte(js), &parsed); err != nil {
		t.Fatal(err)
	}
	if parsed.FreeBytes != 150*gib || parsed.SampleCount != 1 || parsed.PRCacheCount != 1 {
		t.Fatalf("unexpected status JSON: %+v", parsed)
	}
}
