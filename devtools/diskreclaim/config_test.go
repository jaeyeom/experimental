package diskreclaim

import (
	"path/filepath"
	"strings"
	"testing"
	"time"
)

func TestParseConfigDefaults(t *testing.T) {
	cfg, err := ParseConfig(nil, "/home/me")
	if err != nil {
		t.Fatal(err)
	}
	if cfg.Mode != ModeDryRun {
		t.Errorf("Mode = %q, want %q", cfg.Mode, ModeDryRun)
	}
	if cfg.Mount != "/" {
		t.Errorf("Mount = %q, want /", cfg.Mount)
	}
	if cfg.FloorBytes != 100<<30 || cfg.TargetBytes != 120<<30 {
		t.Errorf("floor=%d target=%d, want 100GiB/120GiB", cfg.FloorBytes, cfg.TargetBytes)
	}
	if cfg.PRCacheTTL != 10*time.Minute {
		t.Errorf("PRCacheTTL = %v, want 10m", cfg.PRCacheTTL)
	}
	if cfg.Alarm.SampleInterval != 30*time.Second || cfg.Alarm.Window != 5*time.Minute {
		t.Errorf("alarm timing = %+v", cfg.Alarm)
	}
	if cfg.Alarm.TriggerRatePerMin != 2<<30 || cfg.Alarm.RearmRatePerMin != 1<<30 || cfg.Alarm.RearmDuration != 10*time.Minute {
		t.Errorf("alarm thresholds = %+v", cfg.Alarm)
	}
}

func TestParseConfigFull(t *testing.T) {
	raw := `
mode = "live"
mount = "/data"
floor = "50GiB"
target = "80GiB"
bazel_disk_cache = "~/cache/bazel-disk"
pip_cache = "~/cache/pip"
uv_cache = "~/cache/uv"
plain_caches = ["~/cache/pip", "~/cache/extra"]
output_base_roots = ["~/cache/bazel/_bazel_me"]
never = ["~/src/main"]
check_commands = [["/usr/local/bin/in-use"]]
notify = ["/usr/local/bin/notify"]
pr_cache_ttl = "12m"

[alarm]
sample_interval = "15s"
window = "4m"
trigger_rate = "3GiB/min"
rearm_rate = "512MiB/min"
rearm_duration = "8m"
`
	cfg, err := ParseConfig([]byte(raw), "/home/me")
	if err != nil {
		t.Fatal(err)
	}
	if cfg.Mode != ModeLive || cfg.Mount != "/data" {
		t.Fatalf("mode=%q mount=%q", cfg.Mode, cfg.Mount)
	}
	if cfg.FloorBytes != 50<<30 || cfg.TargetBytes != 80<<30 {
		t.Fatalf("floor=%d target=%d", cfg.FloorBytes, cfg.TargetBytes)
	}
	if want := filepath.Join("/home/me", "cache", "bazel-disk"); cfg.BazelDiskCache != want {
		t.Errorf("BazelDiskCache = %q, want %q", cfg.BazelDiskCache, want)
	}
	plain := cfg.PlainCachePaths()
	if len(plain) != 3 {
		t.Fatalf("PlainCachePaths len = %d (%v), want 3 deduplicated", len(plain), plain)
	}
	if cfg.Alarm.TriggerRatePerMin != 3<<30 || cfg.Alarm.RearmRatePerMin != 512<<20 {
		t.Errorf("alarm rates = %+v", cfg.Alarm)
	}
}

func TestParseConfigRejectsUnknownKeysAndInvalidValues(t *testing.T) {
	cases := []struct {
		name string
		raw  string
		want string
	}{
		{"unknown top-level key", `bogus = 1`, "parse config"},
		{"unknown alarm key", "[alarm]\nextra = true\n", "parse config"},
		{"invalid mode", `mode = "yolo"`, "mode must be"},
		{"target not above floor", "floor = \"100GiB\"\ntarget = \"100GiB\"\n", "target must be greater than floor"},
		{"percent rejected", `floor = "10%"`, "percentage"},
		{"empty notify arg", `notify = ["/bin/echo", ""]`, "notify[1] is empty"},
		{"empty check cmd", `check_commands = [[]]`, "check_commands[0] is empty"},
		{"invalid rate unit", "[alarm]\ntrigger_rate = \"2GiB/s\"\n", "per minute"},
		{"rearm not below trigger", "[alarm]\ntrigger_rate = \"2GiB/min\"\nrearm_rate = \"2GiB/min\"\n", "below alarm.trigger_rate"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			_, err := ParseConfig([]byte(tc.raw), "/home/me")
			if err == nil || !strings.Contains(err.Error(), tc.want) {
				t.Fatalf("err = %v, want substring %q", err, tc.want)
			}
		})
	}
}
