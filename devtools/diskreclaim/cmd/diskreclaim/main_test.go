package main

import (
	"bytes"
	"context"
	"io"
	"os"
	"path/filepath"
	"strings"
	"testing"
	"time"

	"github.com/jaeyeom/experimental/devtools/diskreclaim"
	"github.com/jaeyeom/experimental/devtools/diskwatch"
)

func TestCLIRunDryRunOverridesLive(t *testing.T) {
	const gib uint64 = 1 << 30
	home := t.TempDir()
	cacheDir := filepath.Join(home, "pip-cache")
	if err := os.MkdirAll(cacheDir, 0o750); err != nil {
		t.Fatal(err)
	}
	cfgPath := filepath.Join(home, "config.toml")
	cfgBody := "mode = \"live\"\npip_cache = \"" + cacheDir + "\"\n"
	if err := os.WriteFile(cfgPath, []byte(cfgBody), 0o600); err != nil {
		t.Fatal(err)
	}

	rmCalled := false
	deps := diskreclaim.Dependencies{
		Stat: func(string) (diskwatch.Usage, error) {
			return diskwatch.Usage{Free: 90 * gib, Total: 500 * gib}, nil
		},
		DirSize: func(string) (uint64, error) { return 2 * gib, nil },
		Remove: func(string) error {
			rmCalled = true
			return nil
		},
		Now: func() time.Time { return time.Date(2026, 12, 20, 12, 0, 0, 0, time.UTC) },
	}

	var stdout, stderr bytes.Buffer
	code := run(context.Background(), []string{"run", "--dry-run", "--config", cfgPath}, &stdout, &stderr, []string{"HOME=" + home}, deps)
	if code != 0 || rmCalled || !strings.Contains(stdout.String(), "would remove "+cacheDir) {
		t.Fatalf("code=%d rmCalled=%t stdout=%q stderr=%q", code, rmCalled, stdout.String(), stderr.String())
	}
}

func TestCLIUnknownConfigKeyExits2(t *testing.T) {
	home := t.TempDir()
	cfgPath := filepath.Join(home, "bad.toml")
	if err := os.WriteFile(cfgPath, []byte("unknown_key = true\n"), 0o600); err != nil {
		t.Fatal(err)
	}
	var stderr bytes.Buffer
	code := run(context.Background(), []string{"run", "--config", cfgPath}, io.Discard, &stderr, []string{"HOME=" + home}, diskreclaim.Dependencies{})
	if code != 2 {
		t.Fatalf("code = %d, want 2 (stderr=%q)", code, stderr.String())
	}
}

func TestCLIStatusJSON(t *testing.T) {
	const gib uint64 = 1 << 30
	home := t.TempDir()
	cfgPath := filepath.Join(home, "config.toml")
	if err := os.WriteFile(cfgPath, []byte("mode = \"dry-run\"\n"), 0o600); err != nil {
		t.Fatal(err)
	}
	deps := diskreclaim.Dependencies{
		Stat: func(string) (diskwatch.Usage, error) {
			return diskwatch.Usage{Free: 150 * gib, Total: 500 * gib}, nil
		},
		Now: func() time.Time { return time.Date(2026, 12, 20, 12, 0, 0, 0, time.UTC) },
	}
	var stdout, stderr bytes.Buffer
	code := run(context.Background(), []string{"status", "--json", "--config", cfgPath}, &stdout, &stderr, []string{"HOME=" + home}, deps)
	if code != 0 || !strings.Contains(stdout.String(), `"belowFloor": false`) {
		t.Fatalf("code=%d stdout=%q stderr=%q", code, stdout.String(), stderr.String())
	}
}

func TestCLIWatchCancelsCleanly(t *testing.T) {
	const gib uint64 = 1 << 30
	home := t.TempDir()
	cfgPath := filepath.Join(home, "config.toml")
	if err := os.WriteFile(cfgPath, []byte("[alarm]\nsample_interval = \"1h\"\n"), 0o600); err != nil {
		t.Fatal(err)
	}
	ctx, cancel := context.WithCancel(context.Background())
	cancel()
	deps := diskreclaim.Dependencies{
		Stat: func(string) (diskwatch.Usage, error) {
			return diskwatch.Usage{Free: 200 * gib, Total: 500 * gib}, nil
		},
		Now: func() time.Time { return time.Date(2026, 12, 20, 12, 0, 0, 0, time.UTC) },
	}
	var stdout, stderr bytes.Buffer
	code := run(ctx, []string{"watch", "--config", cfgPath}, &stdout, &stderr, []string{"HOME=" + home}, deps)
	if code != 0 {
		t.Fatalf("code=%d stderr=%q", code, stderr.String())
	}
}
