package main

import (
	"os"
	"strconv"
	"strings"
	"testing"
	"time"
)

func noticeIDFor(t *testing.T, cfg, text string) string {
	t.Helper()
	var id int64
	if err := testStore(t, cfg).DB().QueryRow(`SELECT id FROM inbound WHERE text = ?`, text).Scan(&id); err != nil {
		t.Fatal(err)
	}
	return strconv.FormatInt(id, 10)
}

func TestDigestListsMarkedNoticesByChannel(t *testing.T) {
	cfg := noTokenConfig(t)
	store := testStore(t, cfg)
	now := time.Now()
	addInbound(t, store, "C1", now.Add(-3*time.Hour), "U1", "first", "mention")
	addInbound(t, store, "D2", now.Add(-2*time.Hour), "U2", "second", "dm")
	addInbound(t, store, "C1", now.Add(-time.Hour), "U1", "third", "mention")
	addInbound(t, store, "C1", now.Add(-30*time.Minute), "U1", "unmarked", "mention")
	addInbound(t, store, "C1", now.Add(-48*time.Hour), "U1", "old", "mention")
	for _, text := range []string{"first", "second", "third", "old"} {
		sw(t, cfg, "notice", "mark", noticeIDFor(t, cfg, text), "--no-action", "--note", "n-"+text)
	}
	out := sw(t, cfg, "digest", "--since", "12h")
	for _, want := range []string{"C1\n", "D2\n", "first", "second", "third", "note: n-first"} {
		if !strings.Contains(out, want) {
			t.Errorf("digest = %q, missing %q", out, want)
		}
	}
	for _, bad := range []string{"unmarked", "old"} {
		if strings.Contains(out, bad) {
			t.Errorf("digest = %q, must not contain %q", out, bad)
		}
	}
	if strings.Count(out, "C1\n") != 1 {
		t.Errorf("digest = %q, want C1 grouped once", out)
	}
}

func TestNoticeMarkReplacesOutcome(t *testing.T) {
	cfg := noTokenConfig(t)
	addInbound(t, testStore(t, cfg), "C1", time.Now().Add(-time.Hour), "U1", "hello", "dm")
	id := noticeIDFor(t, cfg, "hello")
	sw(t, cfg, "notice", "mark", id, "--no-action", "--note", "fyi")
	sw(t, cfg, "notice", "mark", id, "--handled")
	if out := sw(t, cfg, "digest", "--since", "12h"); out != "" {
		t.Errorf("no-action digest = %q, want empty after re-marking", out)
	}
	if out := sw(t, cfg, "digest", "--since", "12h", "--outcome", "handled"); !strings.Contains(out, "hello") || strings.Contains(out, "fyi") {
		t.Errorf("handled digest = %q, want the notice without the old note", out)
	}
}

func TestNoticeMarkErrors(t *testing.T) {
	cfg := noTokenConfig(t)
	for _, args := range [][]string{
		{"notice", "mark", "1"},
		{"notice", "mark", "1", "--no-action", "--handled"},
		{"notice", "mark", "x", "--no-action"},
		{"digest"},
		{"digest", "--since", "1h", "--outcome", "bogus"},
	} {
		if code, _, _ := runSW(cfg, args...); code != 2 {
			t.Errorf("%q code = %d, want 2", args, code)
		}
	}
	if code, _, errOut := runSW(cfg, "notice", "mark", "99", "--no-action"); code != 1 || !strings.Contains(errOut, "no notice 99") {
		t.Errorf("missing notice = %d %q", code, errOut)
	}
}

func TestDigestJSONGolden(t *testing.T) {
	cfg := noTokenConfig(t)
	store := testStore(t, cfg)
	for _, row := range []string{
		`('C1', '1700000000.000100', 'U1', 'build <@U0> finished', 'mention')`,
		`('C1', '1700000100.000100', 'U2', 'thanks', 'mention')`,
		`('D2', '1700000200.000100', 'U3', 'fyi', 'dm')`,
	} {
		if _, err := store.DB().Exec(`INSERT INTO inbound (channel, ts, author, text, kind) VALUES ` + row); err != nil {
			t.Fatal(err)
		}
	}
	if err := store.SetTeamURL("https://x.slack.com"); err != nil {
		t.Fatal(err)
	}
	for id := 1; id <= 3; id++ {
		sw(t, cfg, "notice", "mark", strconv.Itoa(id), "--no-action", "--note", "ok")
	}
	if _, err := store.DB().Exec(`UPDATE inbound SET outcome_at = 1700001000`); err != nil {
		t.Fatal(err)
	}
	got := sw(t, cfg, "digest", "--since", "2000-01-01", "--json")
	want, err := os.ReadFile("testdata/digest.golden.json")
	if err != nil {
		t.Fatal(err)
	}
	if got != string(want) {
		t.Errorf("digest --json = %s\nwant %s", got, want)
	}
}
