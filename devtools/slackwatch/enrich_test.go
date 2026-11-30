package slackwatch

import (
	"context"
	"encoding/json"
	"os"
	"path/filepath"
	"strings"
	"testing"
	"time"
)

func enrichRegexp(t *testing.T, pattern string) Regexp {
	t.Helper()
	var r Regexp
	if err := json.Unmarshal([]byte(quoteJSON(pattern)), &r); err != nil {
		t.Fatal(err)
	}
	return r
}

func quoteJSON(s string) string {
	b, _ := json.Marshal(s)
	return string(b)
}

// enrichMessage notifies note through a template that records
// SLACKWATCH_MESSAGE, and returns the recorded message.
func enrichMessage(t *testing.T, enrich []EnrichConfig, text string) string {
	t.Helper()
	f := newNotifyFixture(t)
	out := filepath.Join(f.dir, "msg")
	n := f.notifier(Config{
		NotifyTemplate: `printf %s "$SLACKWATCH_MESSAGE" > ` + out,
		Targets:        map[string]string{"agent-1": "pane-7"},
		Enrich:         enrich,
	})
	if err := n.Notify(context.Background(), f.note(text)); err != nil {
		t.Fatal(err)
	}
	n.Wait()
	b, err := os.ReadFile(out)
	if err != nil {
		t.Fatal(err)
	}
	return string(b)
}

func shEnrich(t *testing.T, pattern, script string, timeout int) EnrichConfig {
	return EnrichConfig{Match: enrichRegexp(t, pattern), Command: Command{"sh", "-c", script}, TimeoutSeconds: timeout}
}

func TestEnrichAddsOutputAndCaptures(t *testing.T) {
	e := shEnrich(t, `review/(?P<id>\d+)`, `cat | tr -d '\n' | sed 's/.*"captures":\(\[[^]]*\]\).*/\1/'`, 5)
	got := enrichMessage(t, []EnrichConfig{e}, "see https://r.example/review/42 pls")
	if !strings.Contains(got, `Enrichment`) || !strings.Contains(got, `review/42`) || !strings.Contains(got, `\"42\"`) {
		t.Fatalf("message lacks enrichment with captures: %s", got)
	}
}

func TestEnrichPassesNoticeJSONOnStdinOnly(t *testing.T) {
	f := newNotifyFixture(t)
	dump := filepath.Join(f.dir, "stdin.json")
	e := shEnrich(t, `\$\(touch pwned\)`, `cat > `+dump+`; echo "$0 $*"`, 5)
	e.Command = Command{"sh", "-c", `cat > ` + dump + `; echo ok`}
	n := f.notifier(Config{NotifyTemplate: "true", Targets: map[string]string{"agent-1": "p"}, Enrich: []EnrichConfig{e}})
	if err := n.Notify(context.Background(), f.note("run $(touch pwned) https://x.example/a")); err != nil {
		t.Fatal(err)
	}
	n.Wait()
	var in enrichInput
	b, err := os.ReadFile(dump)
	if err != nil {
		t.Fatal(err)
	}
	if err := json.Unmarshal(b, &in); err != nil {
		t.Fatal(err)
	}
	if in.Channel != "C1" || in.Author != "U9" || in.TS != "1700000009.000300" || len(in.Links) != 1 || in.Links[0] != "https://x.example/a" || in.Permalink == "" {
		t.Fatalf("unexpected input: %+v", in)
	}
	if _, err := os.Stat("pwned"); err == nil {
		t.Fatal("message text was executed")
	}
}

func TestEnrichNonMatchingUnchanged(t *testing.T) {
	e := shEnrich(t, `nomatch`, `echo hi`, 5)
	got := enrichMessage(t, []EnrichConfig{e}, "plain text")
	if strings.Contains(got, "Enrichment") || strings.Contains(got, "enrichment failed") {
		t.Fatalf("unexpected enrichment: %s", got)
	}
}

func TestEnrichFailureLines(t *testing.T) {
	for name, e := range map[string]EnrichConfig{
		"exit":    shEnrich(t, `.`, `exit 3`, 5),
		"missing": {Match: enrichRegexp(t, `.`), Command: Command{"/nonexistent/cmd"}},
	} {
		got := enrichMessage(t, []EnrichConfig{e}, "hello")
		if !strings.Contains(got, "enrichment failed:") || !strings.Contains(got, "Excerpt") {
			t.Fatalf("%s: notice not delivered with failure line: %s", name, got)
		}
	}
}

func TestEnrichTimeout(t *testing.T) {
	e := shEnrich(t, `.`, `sleep 30`, 1)
	start := time.Now()
	got := enrichMessage(t, []EnrichConfig{e}, "hello")
	if !strings.Contains(got, "enrichment failed: timed out") {
		t.Fatalf("no timeout line: %s", got)
	}
	if time.Since(start) > 10*time.Second {
		t.Fatal("timeout not enforced")
	}
}

func TestEnrichTruncatesOutput(t *testing.T) {
	e := shEnrich(t, `.`, `head -c 5000 /dev/zero | tr '\0' x`, 5)
	got := enrichMessage(t, []EnrichConfig{e}, "hello")
	if !strings.Contains(got, "[truncated]") || strings.Count(got, "x") > enrichOutputLimit+10 {
		t.Fatalf("output not capped and marked: %d x", strings.Count(got, "x"))
	}
}

func TestEnrichConfigOrder(t *testing.T) {
	slow := shEnrich(t, `.`, `sleep 1; echo FIRST`, 5)
	fast := shEnrich(t, `.`, `echo SECOND`, 5)
	got := enrichMessage(t, []EnrichConfig{slow, fast}, "hello")
	if a, b := strings.Index(got, "FIRST"), strings.Index(got, "SECOND"); a < 0 || b < 0 || a > b {
		t.Fatalf("blocks out of config order: %s", got)
	}
}

func TestEnrichHangDoesNotDelayOtherNotices(t *testing.T) {
	f := newNotifyFixture(t)
	n := f.notifier(Config{
		NotifyTemplate: "true",
		Targets:        map[string]string{"agent-1": "p"},
		Enrich:         []EnrichConfig{shEnrich(t, `hang`, `sleep 30`, 3)},
	})
	start := time.Now()
	if err := n.Notify(context.Background(), f.note("hang")); err != nil {
		t.Fatal(err)
	}
	other := f.note("other")
	other.ReplyTS = "1700000010.000400"
	if err := n.Notify(context.Background(), other); err != nil {
		t.Fatal(err)
	}
	if d := time.Since(start); d > time.Second {
		t.Fatalf("notices delayed by hook: %v", d)
	}
	if got := deliveries(t, f.store); len(got) != 1 || got[0].ReplyTS != other.ReplyTS {
		t.Fatalf("want only the unmatched notice delivered so far: %+v", got)
	}
	n.Wait()
	if got := deliveries(t, f.store); len(got) != 2 {
		t.Fatalf("hung notice never delivered: %+v", got)
	}
}

func TestLoadConfigRejectsBadEnrich(t *testing.T) {
	for _, body := range []string{
		`{"enrich":[{"command":["x"]}]}`,
		`{"enrich":[{"match":"a"}]}`,
		`{"enrich":[{"match":"a","command":["x"],"timeoutSeconds":-1}]}`,
	} {
		path := filepath.Join(t.TempDir(), "c.json")
		if err := os.WriteFile(path, []byte(body), 0o600); err != nil {
			t.Fatal(err)
		}
		if _, err := LoadConfig(path); err == nil {
			t.Fatalf("accepted %s", body)
		}
	}
}
