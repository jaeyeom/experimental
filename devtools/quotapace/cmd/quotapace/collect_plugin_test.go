package main

import (
	"encoding/json"
	"os"
	"path/filepath"
	"strings"
	"testing"
	"time"

	"github.com/jaeyeom/experimental/devtools/quotapace"
)

// runWithPath is run with PATH set to dir.
func (h *harness) runWithPath(dir string, args ...string) int {
	h.stdout.Reset()
	h.stderr.Reset()
	return run(args, env{
		getenv: func(k string) string {
			switch k {
			case "XDG_DATA_HOME":
				return h.data
			case "PATH":
				return dir
			}
			return ""
		},
		stdin:  strings.NewReader(""),
		stdout: &h.stdout,
		stderr: &h.stderr,
		now:    func() time.Time { return h.now },
	})
}

func writePlugin(t *testing.T, dir, name, script string) {
	t.Helper()
	p := filepath.Join(dir, pluginPrefix+name)
	if err := os.WriteFile(p, []byte("#!/bin/sh\n"+script), 0o755); err != nil { //nolint:gosec // test plugin must be executable
		t.Fatal(err)
	}
}

const pluginLines = `echo '{"window":"7d","percent":12.5,"resetsIn":"3d"}'
echo '{"window":"5h","percent":40,"resetsIn":"2h","source":"mine"}'
echo diag >&2
`

func TestCollectPluginJSONL(t *testing.T) {
	h := newHarness(t)
	dir := t.TempDir()
	writePlugin(t, dir, "codex", pluginLines)

	if code := h.runWithPath(dir, "collect", "codex", "--jsonl"); code != 0 {
		t.Fatalf("exit = %d, stderr=%q", code, h.stderr.String())
	}
	if !strings.Contains(h.stdout.String(), `"percent":12.5`) || !strings.Contains(h.stderr.String(), "diag") {
		t.Fatalf("stdout=%q stderr=%q", h.stdout.String(), h.stderr.String())
	}
	if _, err := quotapace.ParseReadingsJSONL(strings.NewReader(h.stdout.String()), "p", "", h.now); err != nil {
		t.Fatal(err)
	}
}

func TestCollectPluginHumanAndRecord(t *testing.T) {
	h := newHarness(t)
	dir := t.TempDir()
	writePlugin(t, dir, "codex", pluginLines)

	if code := h.runWithPath(dir, "collect", "codex"); code != 0 {
		t.Fatalf("exit = %d, stderr=%q", code, h.stderr.String())
	}
	if !strings.Contains(h.stdout.String(), "7d 12% resets") {
		t.Fatalf("human = %q", h.stdout.String())
	}

	if code := h.runWithPath(dir, "collect", "codex", "--profile", "work", "--auto-start"); code != 0 {
		t.Fatalf("exit = %d, stderr=%q", code, h.stderr.String())
	}
	var snap quotapace.Snapshot
	if err := json.Unmarshal([]byte(h.must(0, "", "status", "--profile", "work", "--json")), &snap); err != nil {
		t.Fatal(err)
	}
	ws := snap.Profiles[0].Windows
	if len(ws) != 2 {
		t.Fatalf("windows = %+v", ws)
	}
	for _, w := range ws {
		if w.Window == "5h" && (w.Latest.Percent != 40 || w.Latest.Source != "mine") {
			t.Fatalf("5h = %+v", w)
		}
		if w.Window == "7d" && w.Latest.Source != "plugin:codex" {
			t.Fatalf("7d = %+v", w)
		}
	}

	// --jsonl with recording keeps stdout to the readings.
	if code := h.runWithPath(dir, "collect", "codex", "--profile", "work", "--jsonl"); code != 0 {
		t.Fatalf("exit = %d", code)
	}
	if strings.Contains(h.stdout.String(), "diag") {
		t.Fatalf("stdout = %q", h.stdout.String())
	}
}

func TestCollectPluginFailures(t *testing.T) {
	h := newHarness(t)
	dir := t.TempDir()
	writePlugin(t, dir, "nodata", "echo none >&2; exit 2")
	writePlugin(t, dir, "boom", "echo bad >&2; exit 3")
	writePlugin(t, dir, "garbage", "echo notjson")
	writePlugin(t, dir, "empty", "true")
	writePlugin(t, dir, "huge", "yes | head -c 2000000")
	if err := os.WriteFile(filepath.Join(dir, pluginPrefix+"noexec"), []byte("#!/bin/sh\n"), 0o600); err != nil {
		t.Fatal(err)
	}

	for _, tt := range []struct {
		args []string
		want int
		msg  string
	}{
		{[]string{"collect", "nodata"}, exitCollectNoData, "no usage data"},
		{[]string{"collect", "boom"}, exitSoftware, "exit status 3"},
		{[]string{"collect", "garbage"}, exitSoftware, "bad plugin output"},
		{[]string{"collect", "empty"}, exitSoftware, "bad plugin output"},
		{[]string{"collect", "huge"}, exitSoftware, "output over"},
		{[]string{"collect", "missing"}, exitUsage, "unknown collector"},
		{[]string{"collect", "noexec"}, exitUsage, "unknown collector"},
		{[]string{"collect", ""}, exitUsage, "bad collector name"},
		{[]string{"collect", ".."}, exitUsage, "bad collector name"},
		{[]string{"collect", "../x"}, exitUsage, "bad collector name"},
		{[]string{"collect", "a/b"}, exitUsage, "bad collector name"},
		{[]string{"collect", "Codex"}, exitUsage, "bad collector name"},
		{[]string{"collect", "-x"}, exitUsage, "bad collector name"},
		{[]string{"collect", "boom", "--json"}, exitUsage, "--json is only"},
		{[]string{"collect", "boom", "--auto-start"}, exitUsage, "--profile is required"},
	} {
		if code := h.runWithPath(dir, tt.args...); code != tt.want {
			t.Errorf("%v: exit = %d, want %d (stderr=%q)", tt.args, code, tt.want, h.stderr.String())
		}
		if !strings.Contains(h.stderr.String(), tt.msg) {
			t.Errorf("%v: stderr = %q, want %q", tt.args, h.stderr.String(), tt.msg)
		}
	}
}

func TestCollectList(t *testing.T) {
	h := newHarness(t)
	dir := t.TempDir()
	writePlugin(t, dir, "codex", "true")
	writePlugin(t, dir, "agy", "true")
	writePlugin(t, dir, "Bad", "true")
	if err := os.WriteFile(filepath.Join(dir, pluginPrefix+"noexec"), nil, 0o600); err != nil {
		t.Fatal(err)
	}
	if code := h.runWithPath(dir, "collect", "--list"); code != 0 {
		t.Fatalf("exit = %d, stderr=%q", code, h.stderr.String())
	}
	want := "claude\tbuilt-in\nagy\t" + filepath.Join(dir, "quotapace-collect-agy") + "\ncodex\t" + filepath.Join(dir, "quotapace-collect-codex") + "\n"
	if h.stdout.String() != want {
		t.Fatalf("list = %q, want %q", h.stdout.String(), want)
	}
}
