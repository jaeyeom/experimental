package diskreclaim

import (
	"context"
	"strings"
	"testing"
	"time"

	"github.com/jaeyeom/experimental/devtools/diskwatch"
)

func TestAlarmTriggerOnceAndRearmHysteresis(t *testing.T) {
	const gib uint64 = 1 << 30
	cfg := DefaultConfig().Alarm
	t0 := time.Date(2026, 12, 20, 12, 0, 0, 0, time.UTC)
	var st State

	// Baseline sample at t=0: 200 GiB free.
	out, notify := EvaluateAlarm(&st, t0, 200*gib, cfg)
	if notify || out.HasRate {
		t.Fatalf("first sample should not compute rate or notify: %+v", out)
	}

	// At t=4m, still shorter than 5m window (minus tolerance).
	out, notify = EvaluateAlarm(&st, t0.Add(4*time.Minute), 180*gib, cfg)
	if notify || out.HasRate {
		t.Fatalf("t=4m should not trigger yet: %+v", out)
	}

	// At t=5m, drop of 15 GiB over 5m = 3 GiB/min (> 2 GiB/min).
	out, notify = EvaluateAlarm(&st, t0.Add(5*time.Minute), 185*gib, cfg)
	if !notify || !out.Triggered {
		t.Fatalf("expected trigger at 3 GiB/min, got %+v", out)
	}
	if !strings.Contains(out.NotifyArgMsg, "rule=growth-alarm") ||
		!strings.Contains(out.NotifyArgMsg, "rate=3.00GiB/min") ||
		!strings.Contains(out.NotifyArgMsg, "free=185.00GiB") {
		t.Fatalf("unexpected alarm message: %q", out.NotifyArgMsg)
	}
	if strings.Contains(out.NotifyArgMsg, "/") && strings.ReplaceAll(out.NotifyArgMsg, "/min", "") != out.NotifyArgMsg {
		// Ensure the only slash is "/min".
		cleaned := strings.ReplaceAll(out.NotifyArgMsg, "/min", "")
		if strings.Contains(cleaned, "/") {
			t.Fatalf("alarm message must not contain paths: %q", out.NotifyArgMsg)
		}
	}

	// Mark active (as SampleAlarm does after notify succeeds).
	st.Alarm.Active = true
	st.Alarm.TriggeredAt = t0.Add(5 * time.Minute)

	// Still dropping fast at t=5m30s: must NOT notify again.
	st.Samples = RecordSample(st.Samples, t0.Add(30*time.Second), 200*gib, cfg)
	out, notify = EvaluateAlarm(&st, t0.Add(5*time.Minute+30*time.Second), 182*gib, cfg)
	if notify || out.Rearmed {
		t.Fatalf("active alarm must not re-notify: %+v", out)
	}

	// Flat free space for 15 minutes must re-arm after 10 minutes below 1 GiB/min.
	var st2 State
	st2.Alarm.Active = true
	for m := 0; m <= 20; m++ {
		ts := t0.Add(time.Duration(m) * time.Minute)
		out, _ = EvaluateAlarm(&st2, ts, 180*gib, cfg)
		if m < 15 && !st2.Alarm.Active {
			t.Fatalf("re-armed too early at m=%d: %+v", m, out)
		}
	}
	if st2.Alarm.Active {
		t.Fatalf("expected alarm to re-arm after 10m below rearm rate, got %+v", st2.Alarm)
	}
}

func TestSampleAlarmNotificationContainsNoPaths(t *testing.T) {
	const gib uint64 = 1 << 30
	statePath := t.TempDir() + "/state.json"
	cfg := DefaultConfig()
	cfg.Mount = "/secret/mount/path"
	cfg.Notify = []string{"/usr/bin/notify-test"}
	t0 := time.Date(2026, 12, 20, 12, 0, 0, 0, time.UTC)

	var gotArgv, gotEnv []string
	var calls int
	deps := Dependencies{
		Stat: func(string) (diskwatch.Usage, error) {
			return diskwatch.Usage{Free: 200 * gib, Total: 500 * gib}, nil
		},
		RunNotify: func(_ context.Context, argv, env []string) error {
			calls++
			gotArgv = argv
			gotEnv = env
			return nil
		},
		Now:     func() time.Time { return t0 },
		BaseEnv: []string{"PATH=/usr/bin:/bin"},
	}

	if _, _, err := SampleAlarm(context.Background(), cfg, statePath, deps); err != nil {
		t.Fatal(err)
	}
	deps.Now = func() time.Time { return t0.Add(5 * time.Minute) }
	deps.Stat = func(string) (diskwatch.Usage, error) {
		return diskwatch.Usage{Free: 185 * gib, Total: 500 * gib}, nil
	}
	out, _, err := SampleAlarm(context.Background(), cfg, statePath, deps)
	if err != nil {
		t.Fatal(err)
	}
	if calls != 1 || !out.Triggered {
		t.Fatalf("calls=%d out=%+v, want 1 trigger", calls, out)
	}
	for _, arg := range gotArgv[1:] {
		if strings.Contains(arg, cfg.Mount) || strings.Contains(arg, statePath) {
			t.Fatalf("notify arg leaked path: %q", arg)
		}
	}
	for _, kv := range gotEnv {
		if strings.HasPrefix(kv, "DISKRECLAIM_") && strings.Contains(kv, cfg.Mount) {
			t.Fatalf("notify env leaked path: %q", kv)
		}
	}
	// Second call immediately after must NOT notify again.
	deps.Now = func() time.Time { return t0.Add(5*time.Minute + 30*time.Second) }
	deps.Stat = func(string) (diskwatch.Usage, error) {
		return diskwatch.Usage{Free: 180 * gib, Total: 500 * gib}, nil
	}
	if _, _, err := SampleAlarm(context.Background(), cfg, statePath, deps); err != nil {
		t.Fatal(err)
	}
	if calls != 1 {
		t.Fatalf("calls=%d, want 1 (fire only once per episode)", calls)
	}
}
