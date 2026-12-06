package slackwatch

import (
	"context"
	"encoding/json"
	"errors"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"testing"
)

func TestDecodeForwardedDraft(t *testing.T) {
	const rawText = "Line 1 <https://example.com?a=1&b=2>\nLine 2  \n"
	good := ForwardedDraft{
		To:             "C0123",
		Text:           rawText,
		SHA256:         TextHash(rawText),
		Owner:          "agent-1",
		OwnerUnchecked: true,
		Purpose:        "ship release",
		Refs:           []string{"#1297"},
		Supersedes:     4,
		AllowDuplicate: true,
		AllowPlainAt:   true,
	}
	encoded, err := json.Marshal(good)
	if err != nil {
		t.Fatal(err)
	}
	got, err := DecodeForwardedDraft(strings.NewReader(string(encoded)))
	if err != nil {
		t.Fatalf("DecodeForwardedDraft(valid): %v", err)
	}
	if got.Text != rawText || got.SHA256 != good.SHA256 || !got.OwnerUnchecked ||
		!got.AllowDuplicate || !got.AllowPlainAt || got.Supersedes != 4 || !slices.Equal(got.Refs, good.Refs) {
		t.Fatalf("got = %+v, want %+v", got, good)
	}

	cannedJSON := `{"to":"https://acme.slack.com/archives/C1/p1700000000000100","canned":"howto","owner":"agent-1","purpose":"help"}`
	cannedGot, err := DecodeForwardedDraft(strings.NewReader(cannedJSON))
	if err != nil {
		t.Fatalf("DecodeForwardedDraft(canned): %v", err)
	}
	if cannedGot.Canned != "howto" || cannedGot.Text != "" || cannedGot.SHA256 != "" {
		t.Fatalf("cannedGot = %+v", cannedGot)
	}

	for name, body := range map[string]string{
		"missing to":      `{"text":"hi","sha256":"` + TextHash("hi") + `","owner":"a","purpose":"p"}`,
		"missing purpose": `{"to":"C1","text":"hi","sha256":"` + TextHash("hi") + `","owner":"a"}`,
		"missing owner":   `{"to":"C1","text":"hi","sha256":"` + TextHash("hi") + `","purpose":"p"}`,
		"missing sha256":  `{"to":"C1","text":"hi","owner":"a","purpose":"p"}`,
		"sha256 mismatch": `{"to":"C1","text":"hi","sha256":"deadbeef","owner":"a","purpose":"p"}`,
		"empty text":      `{"to":"C1","text":"  \n","sha256":"` + TextHash("  \n") + `","owner":"a","purpose":"p"}`,
		"canned with txt": `{"to":"C1","canned":"howto","text":"hi","owner":"a","purpose":"p"}`,
		"unknown field":   `{"to":"C1","text":"hi","sha256":"` + TextHash("hi") + `","owner":"a","purpose":"p","extra":1}`,
		"trailing data":   `{"to":"C1","text":"hi","sha256":"` + TextHash("hi") + `","owner":"a","purpose":"p"}{"x":1}`,
	} {
		t.Run(name, func(t *testing.T) {
			if _, err := DecodeForwardedDraft(strings.NewReader(body)); err == nil {
				t.Fatalf("%s: expected error", name)
			}
		})
	}
}

func TestForwardDraftPreservesBytesAndErrors(t *testing.T) {
	dir := t.TempDir()
	capturedPayload := filepath.Join(dir, "payload.json")
	capturedArgs := filepath.Join(dir, "args.txt")
	script := filepath.Join(dir, "hub-transport.sh")
	body := `#!/bin/sh
printf '%s\n' "$@" > ` + capturedArgs + `
cat > ` + capturedPayload + `
if [ "$FAKE_EXIT" = "2" ]; then
  echo "slackwatch: duplicate draft: outbox 7 (pending) already has the same text" >&2
  exit 2
fi
printf '{"id":42,"channel":"C0123","text":"` + `hello & <world>` + `","textHash":"` + TextHash("hello & <world>\n") + `","owner":"agent-1","purpose":"sync","state":"pending","decideId":"D-42"}\n'
`
	if err := os.WriteFile(script, []byte(body), 0o700); err != nil {
		t.Fatal(err)
	}

	const exact = "hello & <world>\nLine 2  \n"
	rec, err := ForwardDraft(context.Background(), []string{script, "hub-host", "slackwatch"}, ForwardedDraft{
		To:             "https://acme.slack.com/archives/C1/p1?thread_ts=1.0&cid=C1",
		Text:           exact,
		Owner:          "agent-1",
		OwnerUnchecked: true,
		Purpose:        "sync & report",
		Refs:           []string{"#1297"},
	})
	if err != nil {
		t.Fatalf("ForwardDraft: %v", err)
	}
	if rec.ID != 42 || rec.DecideID != "D-42" {
		t.Fatalf("rec = %+v, want ID 42 / DecideID D-42", rec)
	}
	rawArgs, err := os.ReadFile(capturedArgs)
	if err != nil {
		t.Fatal(err)
	}
	wantArgs := "hub-host\nslackwatch\npost\n--forwarded\n--json\n"
	if string(rawArgs) != wantArgs {
		t.Errorf("argv = %q, want %q", string(rawArgs), wantArgs)
	}
	rawJSON, err := os.ReadFile(capturedPayload)
	if err != nil {
		t.Fatal(err)
	}
	if strings.Contains(string(rawJSON), `\u0026`) {
		t.Errorf("JSON escaped & unexpectedly: %s", rawJSON)
	}
	decoded, err := DecodeForwardedDraft(strings.NewReader(string(rawJSON)))
	if err != nil {
		t.Fatalf("DecodeForwardedDraft(captured): %v", err)
	}
	if decoded.Text != exact || decoded.SHA256 != TextHash(exact) || !decoded.OwnerUnchecked {
		t.Errorf("decoded = %+v, want exact bytes and sha256", decoded)
	}

	// Non-zero exit preserves HubError exit code and stderr.
	t.Setenv("FAKE_EXIT", "2")
	_, err = ForwardDraft(context.Background(), []string{script}, ForwardedDraft{
		To: "C1", Canned: "howto", Owner: "agent-1", Purpose: "sync",
	})
	hubErr, ok := errors.AsType[*HubError](err)
	if !ok || hubErr.ExitCode != 2 || !strings.Contains(hubErr.Stderr, "outbox 7") {
		t.Fatalf("err = %v, want *HubError exit 2 naming outbox 7", err)
	}

	// Missing transport command fails cleanly.
	_, err = ForwardDraft(context.Background(), []string{filepath.Join(dir, "missing-hub")}, ForwardedDraft{
		To: "C1", Text: exact, Owner: "agent-1", Purpose: "sync",
	})
	if err == nil {
		t.Fatal("expected error for missing hubCommand")
	}

	// Mismatched SHA-256 refuses locally before invoking hubCommand.
	_, err = ForwardDraft(context.Background(), []string{script}, ForwardedDraft{
		To: "C1", Text: exact, SHA256: "0000", Owner: "agent-1", Purpose: "sync",
	})
	if err == nil || !strings.Contains(err.Error(), "sha256 mismatch") {
		t.Fatalf("err = %v, want sha256 mismatch", err)
	}
}
