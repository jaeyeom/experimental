package main

import (
	"bytes"
	"context"
	"encoding/json"
	"errors"
	"flag"
	"fmt"
	"os"
	"path/filepath"
	"slices"
	"strconv"
	"strings"
	"testing"

	"github.com/jaeyeom/experimental/devtools/slackwatch"
)

type fakeDecideRecord struct {
	slackwatch.DecideItem
	Quiet bool `json:"quiet,omitempty"`
}

func TestMain(m *testing.M) {
	listAgents = func(context.Context) ([]string, error) {
		return nil, errors.New("agentbus down")
	}
	if dir := os.Getenv("SLACKWATCH_TEST_DECIDE_DIR"); dir != "" {
		os.Exit(runFakeDecideCLI(dir, os.Args[1:]))
	}
	if os.Getenv("SLACKWATCH_TEST_CLI") == "1" {
		if u := os.Getenv("SLACKWATCH_TEST_SLACK_URL"); u != "" {
			slackAPIURL = u
		}
		os.Exit(run(os.Args[1:], os.Stdout, os.Stderr))
	}
	os.Exit(m.Run())
}

func runFakeDecideCLI(dir string, args []string) int {
	if len(args) == 0 {
		fmt.Fprintln(os.Stderr, "fake decide: missing subcommand")
		return 2
	}
	switch args[0] {
	case "ask":
		return fakeDecideAsk(dir, args[1:])
	case "show":
		return fakeDecideShow(dir, args[1:])
	case "reply":
		return fakeDecideReply(dir, args[1:])
	case "done":
		return fakeDecideDone(dir, args[1:])
	default:
		fmt.Fprintf(os.Stderr, "fake decide: unknown command %q\n", args[0])
		return 2
	}
}

func fakeDecideAsk(dir string, args []string) int {
	fs := flag.NewFlagSet("decide ask", flag.ContinueOnError)
	var opts stringList
	var owner, recKey, verbatim string
	fs.String("class", "", "")
	fs.Bool("long-lines", false, "")
	fs.StringVar(&owner, "owner", "", "")
	fs.Bool("owner-replies-only", false, "")
	fs.String("notify-pane", "", "")
	fs.String("parent", "", "")
	fs.StringVar(&verbatim, "verbatim", "", "")
	fs.String("kind", "", "")
	fs.Var(&opts, "option", "")
	fs.StringVar(&recKey, "rec", "", "")
	fs.Bool("free-text", false, "")
	fs.Bool("json", false, "")
	if err := fs.Parse(args); err != nil {
		return 2
	}
	pos := fs.Args()
	if len(pos) != 1 {
		fmt.Fprintf(os.Stderr, "fake decide ask: expected question, got %q\n", pos)
		return 2
	}
	nextID := 1
	entries, err := os.ReadDir(dir)
	if err == nil {
		for _, ent := range entries {
			if strings.HasPrefix(ent.Name(), "D-") && strings.HasSuffix(ent.Name(), ".json") {
				if n, err := strconv.Atoi(strings.TrimSuffix(strings.TrimPrefix(ent.Name(), "D-"), ".json")); err == nil && n >= nextID {
					nextID = n + 1
				}
			}
		}
	}
	id := fmt.Sprintf("D-%d", nextID)
	rec := fakeDecideRecord{
		DecideItem: slackwatch.DecideItem{
			ID:       id,
			State:    "open",
			Verbatim: verbatim,
			Options:  parseFakeDecideOptions(opts, recKey),
			Messages: []slackwatch.DecideMessage{{Author: owner, Text: pos[0]}},
		},
	}
	if err := writeFakeDecideRecord(dir, rec); err != nil {
		fmt.Fprintln(os.Stderr, err)
		return 1
	}
	return writeJSON(os.Stdout, os.Stderr, rec.DecideItem)
}

func parseFakeDecideOptions(raw []string, recKey string) []slackwatch.DecideOption {
	var out []slackwatch.DecideOption
	for _, o := range raw {
		k, label, ok := strings.Cut(o, ":")
		if !ok {
			k, label = o, o
		}
		out = append(out, slackwatch.DecideOption{Key: k, Label: label, Recommended: k == recKey})
	}
	return out
}

func fakeDecideShow(dir string, args []string) int {
	fs := flag.NewFlagSet("decide show", flag.ContinueOnError)
	fs.Bool("json", false, "")
	if err := fs.Parse(args); err != nil {
		return 2
	}
	pos := fs.Args()
	if len(pos) != 1 {
		return 2
	}
	rec, err := readFakeDecideRecord(dir, pos[0])
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		return 1
	}
	return writeJSON(os.Stdout, os.Stderr, rec.DecideItem)
}

func fakeDecideReply(dir string, args []string) int {
	fs := flag.NewFlagSet("decide reply", flag.ContinueOnError)
	var opts stringList
	var recKey string
	fs.Bool("long-lines", false, "")
	fs.Var(&opts, "option", "")
	fs.StringVar(&recKey, "rec", "", "")
	fs.Bool("free-text", false, "")
	fs.String("verbatim", "", "")
	fs.Bool("json", false, "")
	if err := fs.Parse(args); err != nil {
		return 2
	}
	pos := fs.Args()
	if len(pos) != 2 {
		return 2
	}
	rec, err := readFakeDecideRecord(dir, pos[0])
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		return 1
	}
	if len(opts) > 0 {
		rec.Options = parseFakeDecideOptions(opts, recKey)
	}
	rec.Messages = append(rec.Messages, slackwatch.DecideMessage{Author: "slackwatch", Text: pos[1], By: "slackwatch"})
	if err := writeFakeDecideRecord(dir, rec); err != nil {
		fmt.Fprintln(os.Stderr, err)
		return 1
	}
	return writeJSON(os.Stdout, os.Stderr, rec.DecideItem)
}

func fakeDecideDone(dir string, args []string) int {
	fs := flag.NewFlagSet("decide done", flag.ContinueOnError)
	var quiet bool
	fs.BoolVar(&quiet, "quiet", false, "")
	fs.Bool("json", false, "")
	if err := fs.Parse(args); err != nil {
		return 2
	}
	pos := fs.Args()
	if len(pos) != 2 {
		return 2
	}
	rec, err := readFakeDecideRecord(dir, pos[0])
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		return 1
	}
	rec.State = "done"
	rec.Outcome = pos[1]
	rec.Quiet = quiet
	if err := writeFakeDecideRecord(dir, rec); err != nil {
		fmt.Fprintln(os.Stderr, err)
		return 1
	}
	return writeJSON(os.Stdout, os.Stderr, rec.DecideItem)
}

func readFakeDecideRecord(dir, id string) (fakeDecideRecord, error) {
	if strings.ContainsAny(id, "/\\") || id == "" {
		return fakeDecideRecord{}, fmt.Errorf("invalid decide id %q", id)
	}
	b, err := os.ReadFile(filepath.Join(dir, id+".json"))
	if err != nil {
		return fakeDecideRecord{}, fmt.Errorf("read fake decide record: %w", err)
	}
	var rec fakeDecideRecord
	if err := json.Unmarshal(b, &rec); err != nil {
		return fakeDecideRecord{}, fmt.Errorf("decode fake decide record: %w", err)
	}
	return rec, nil
}

func writeFakeDecideRecord(dir string, rec fakeDecideRecord) error {
	if err := os.MkdirAll(dir, 0o750); err != nil {
		return fmt.Errorf("create fake decide dir: %w", err)
	}
	b, err := json.MarshalIndent(rec, "", "  ")
	if err != nil {
		return fmt.Errorf("encode fake decide record: %w", err)
	}
	if err := os.WriteFile(filepath.Join(dir, rec.ID+".json"), b, 0o600); err != nil {
		return fmt.Errorf("write fake decide record: %w", err)
	}
	return nil
}

var _ = slices.Contains[[]string, string]

func writeConfig(t *testing.T, dir string, tokenMode os.FileMode) string {
	t.Helper()
	token := filepath.Join(dir, "tokens")
	if err := os.WriteFile(token, []byte("xoxp-secret"), tokenMode); err != nil {
		t.Fatal(err)
	}
	if err := os.Chmod(token, tokenMode); err != nil {
		t.Fatal(err)
	}
	cfg := filepath.Join(dir, "config.json")
	body := `{"tokenFile": "` + token + `", "dbPath": "` + filepath.Join(dir, "state", "slackwatch.db") + `", "ownerCheckCommand": ""}`
	if err := os.WriteFile(cfg, []byte(body), 0o600); err != nil {
		t.Fatal(err)
	}
	return cfg
}

func TestRunUsage(t *testing.T) {
	var stdout, stderr bytes.Buffer
	if code := run(nil, &stdout, &stderr); code != 2 {
		t.Errorf("no args code = %d, want 2", code)
	}
	if code := run([]string{"bogus"}, &stdout, &stderr); code != 2 {
		t.Errorf("unknown command code = %d, want 2", code)
	}
	stderr.Reset()
	if code := run([]string{"help"}, &stdout, &stderr); code != 0 {
		t.Errorf("help code = %d, want 0", code)
	}
	if !strings.Contains(stderr.String(), "slackwatch serve") {
		t.Errorf("usage = %q", stderr.String())
	}
}

func TestServeRejectsOpenTokenFile(t *testing.T) {
	dir := t.TempDir()
	cfg := writeConfig(t, dir, 0o644)
	var stdout, stderr bytes.Buffer
	code := run([]string{"--config", cfg, "serve"}, &stdout, &stderr)
	if code == 0 {
		t.Fatal("serve accepted a 0644 token file")
	}
	if !strings.Contains(stderr.String(), "readable by group or others") {
		t.Errorf("stderr = %q", stderr.String())
	}
	if strings.Contains(stderr.String(), "xoxp-secret") {
		t.Errorf("stderr leaks token: %q", stderr.String())
	}
	if _, err := os.Stat(filepath.Join(dir, "state", "slackwatch.db")); err == nil {
		t.Error("serve opened the db before checking the token file")
	}
}

func TestServeConfigFromEnv(t *testing.T) {
	dir := t.TempDir()
	t.Setenv("SLACKWATCH_CONFIG", writeConfig(t, dir, 0o600))
	var stdout, stderr bytes.Buffer
	run([]string{"serve"}, &stdout, &stderr)
	if strings.Contains(stderr.String(), "readable by group or others") || strings.Contains(stderr.String(), "xoxp-secret") {
		t.Errorf("0600 token file rejected: %q", stderr.String())
	}
	if _, err := os.Stat(filepath.Join(dir, "state", "slackwatch.db")); err != nil {
		t.Errorf("serve did not open the db: %v", err)
	}
}
