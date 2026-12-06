package main

import (
	"bytes"
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"net/http"
	"net/http/httptest"
	"net/url"
	"os"
	"path/filepath"
	"strings"
	"sync"
	"testing"
	"time"

	"github.com/jaeyeom/experimental/devtools/slackwatch"
)

// cmdFakeDecider is an in-memory decide ledger.
type cmdFakeDecider struct {
	items     map[string]*slackwatch.DecideItem
	questions map[string]string
	verbatims map[string]string
	outcomes  map[string]string
	replies   []string
}

func (d *cmdFakeDecider) Ask(_ context.Context, _, question, verbatim string) (string, error) {
	id := fmt.Sprintf("D-%d", len(d.items)+1)
	d.items[id] = &slackwatch.DecideItem{
		ID: id, State: "open",
		Options: []slackwatch.DecideOption{
			{Key: "yes", Label: "Post as written", Recommended: true},
			{Key: "no", Label: "Don't post"},
			{Key: "edit", Label: "Edit (redraft)"},
		},
	}
	d.questions[id] = question
	if d.verbatims == nil {
		d.verbatims = map[string]string{}
	}
	d.verbatims[id] = verbatim
	return id, nil
}

func (d *cmdFakeDecider) Show(_ context.Context, id string) (slackwatch.DecideItem, error) {
	it, ok := d.items[id]
	if !ok {
		return slackwatch.DecideItem{}, errors.New("no such item")
	}
	return *it, nil
}

func (d *cmdFakeDecider) ReplyOptions(_ context.Context, id, text, _ string) error {
	it, ok := d.items[id]
	if !ok {
		return errors.New("no such item")
	}
	it.Options = []slackwatch.DecideOption{
		{Key: "yes", Label: "Post as written", Recommended: true},
		{Key: "no", Label: "Don't post"},
		{Key: "edit", Label: "Edit (redraft)"},
	}
	it.Messages = append(it.Messages, slackwatch.DecideMessage{Text: text, By: "slackwatch"})
	d.replies = append(d.replies, text)
	return nil
}

func (d *cmdFakeDecider) Reply(_ context.Context, id, text string) error {
	it, ok := d.items[id]
	if !ok {
		return errors.New("no such item")
	}
	it.Messages = append(it.Messages, slackwatch.DecideMessage{Text: text, By: "slackwatch"})
	d.replies = append(d.replies, text)
	return nil
}

func (d *cmdFakeDecider) Done(_ context.Context, id, outcome string) error {
	d.items[id].State = "done"
	d.outcomes[id] = outcome
	return nil
}

func (d *cmdFakeDecider) DoneQuiet(_ context.Context, id, outcome string) error {
	d.items[id].State = "done"
	d.outcomes[id] = outcome
	return nil
}

func (d *cmdFakeDecider) answerPost(id string) {
	d.items[id].State = "answered"
	d.items[id].Answer = &slackwatch.DecideAnswer{Value: "yes", Key: "yes", AnsweredBy: "human", Via: "ui"}
	d.items[id].Messages = append(d.items[id].Messages, slackwatch.DecideMessage{Author: "human", Text: "yes: Post as written", OptionKey: "yes", Via: "ui"})
}

func (d *cmdFakeDecider) answerNotes(id, notes string) {
	d.items[id].State = "answered"
	d.items[id].Answer = &slackwatch.DecideAnswer{Value: notes, AnsweredBy: "human", Via: "ui"}
	d.items[id].Messages = append(d.items[id].Messages, slackwatch.DecideMessage{Author: "human", Text: notes, Via: "ui"})
}

const (
	cmdWriteToken = "xoxp-write-token" //nolint:gosec // G101: a fake token for the fake Slack server.
	cmdExpectUser = "UPOSTER"
	cmdText       = "Release is out & ready.\nNotes: <https://example.com|here>"
	cmdFooter     = "_sent by an agent_"
	cmdPostedLink = "https://acme.slack.com/archives/C0123/p1700000100000001"
)

// postEnv is a config with posting set up, a fake Slack API, and a fake
// decide.
type postEnv struct {
	t         *testing.T
	dir, cfg  string
	textFile  string
	tokenFile string
	dec       *cmdFakeDecider

	mu          sync.Mutex
	authUser    string
	readUser    string
	readText    string
	posts       []url.Values
	opens       []url.Values
	cursors     []string
	openChannel string // conversations.open returns this D… id
	openErr     string // conversations.open error code; empty means ok
	postChannel string // chat.postMessage response channel; empty uses the request
	usersBody   string // users.list body; empty means the call is unexpected
	userInfos   map[string]slackwatch.NamedUser
	userInfoErr string
	emails      map[string]string
	// history overrides conversations.history. n counts calls from 0.
	// Nil keeps the default readUser, readText, and latest ts.
	history func(n int, form url.Values) (user, text, ts string)
	histN   int
	// list answers conversations.list. code 0 means 200. It must not lock e.
	list func(cursor string) (code int, retryAfter, body string)
}

// newPostEnv writes a config whose "post" object is post(dir), or none
// when post is nil.
func newPostEnv(t *testing.T, post func(dir string) map[string]any) *postEnv {
	t.Helper()
	dir := isolateEnv(t)
	e := &postEnv{
		t: t, dir: dir, authUser: cmdExpectUser, readUser: cmdExpectUser, readText: cmdText + "\n" + cmdFooter,
		dec: &cmdFakeDecider{items: map[string]*slackwatch.DecideItem{}, questions: map[string]string{}, outcomes: map[string]string{}},
	}
	old := newDecider
	newDecider = func(slackwatch.Config) slackwatch.Decider { return e.dec }
	t.Cleanup(func() { newDecider = old })

	srv := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		if err := r.ParseForm(); err != nil {
			t.Error(err)
		}
		e.mu.Lock()
		defer e.mu.Unlock()
		w.Header().Set("Content-Type", "application/json")
		switch r.URL.Path[1:] {
		case "auth.test":
			fmt.Fprintf(w, `{"ok":true,"url":"https://acme.slack.com/","user_id":%q}`, e.authUser)
		case "chat.postMessage":
			e.posts = append(e.posts, r.Form)
			ch := r.Form.Get("channel")
			if e.postChannel != "" {
				ch = e.postChannel
			}
			fmt.Fprintf(w, `{"ok":true,"channel":%q,"ts":"1700000100.000001"}`, ch)
		case "conversations.open":
			e.opens = append(e.opens, r.Form)
			if e.openErr != "" {
				fmt.Fprintf(w, `{"ok":false,"error":%q}`, e.openErr)
				return
			}
			if e.openChannel == "" {
				t.Errorf("unexpected Slack call %s", r.URL.Path)
				fmt.Fprint(w, `{"ok":false,"error":"unknown_method"}`)
				return
			}
			fmt.Fprintf(w, `{"ok":true,"channel":{"id":%q}}`, e.openChannel)
		case "users.list":
			if e.usersBody == "" {
				t.Errorf("unexpected Slack call %s", r.URL.Path)
				fmt.Fprint(w, `{"ok":false,"error":"unknown_method"}`)
				return
			}
			fmt.Fprint(w, e.usersBody)
		case "users.info":
			if e.userInfoErr != "" {
				fmt.Fprintf(w, `{"ok":false,"error":%q}`, e.userInfoErr)
				return
			}
			uid := r.Form.Get("user")
			u, ok := e.userInfos[uid]
			if !ok {
				fmt.Fprint(w, `{"ok":false,"error":"user_not_found"}`)
				return
			}
			resp, _ := json.Marshal(map[string]any{
				"ok": true,
				"user": map[string]any{
					"id":        u.ID,
					"name":      u.Name,
					"real_name": u.RealName,
					"profile": map[string]string{
						"display_name": u.Display,
						"real_name":    u.RealName,
					},
				},
			})
			_, _ = w.Write(resp)
		case "users.lookupByEmail":
			id := e.emails[r.Form.Get("email")]
			if id == "" {
				fmt.Fprint(w, `{"ok":false,"error":"users_not_found"}`)
				return
			}
			fmt.Fprintf(w, `{"ok":true,"user":{"id":%q,"name":"ada"}}`, id)
		case "conversations.info":
			fmt.Fprint(w, `{"ok":true,"channel":{"id":"C0123","name":"general"}}`)
		case "conversations.list":
			cursor := r.Form.Get("cursor")
			e.cursors = append(e.cursors, cursor)
			if e.list == nil {
				t.Errorf("unexpected Slack call %s", r.URL.Path)
				fmt.Fprint(w, `{"ok":false,"error":"unknown_method"}`)
				return
			}
			code, retry, body := e.list(cursor)
			if code != 0 && code != http.StatusOK {
				if retry != "" {
					w.Header().Set("Retry-After", retry)
				}
				w.WriteHeader(code)
			}
			fmt.Fprint(w, body)
		case "conversations.history":
			user, text, ts := e.readUser, e.readText, r.Form.Get("latest")
			if e.history != nil {
				user, text, ts = e.history(e.histN, r.Form)
			}
			e.histN++
			msg, _ := json.Marshal(map[string]string{"type": "message", "user": user, "text": text, "ts": ts})
			fmt.Fprintf(w, `{"ok":true,"messages":[%s]}`, msg)
		default:
			t.Errorf("unexpected Slack call %s", r.URL.Path)
			fmt.Fprint(w, `{"ok":false,"error":"unknown_method"}`)
		}
	}))
	t.Cleanup(srv.Close)
	oldURL := slackAPIURL
	slackAPIURL = srv.URL + "/"
	t.Cleanup(func() { slackAPIURL = oldURL })

	e.tokenFile = filepath.Join(dir, "write-token")
	writeFile(t, e.tokenFile, cmdWriteToken+"\n")
	readTokens := filepath.Join(dir, "tokens.json")
	writeFile(t, readTokens, `{"appToken":"xapp-1","userToken":"xoxp-read"}`)
	e.textFile = filepath.Join(dir, "draft.txt")
	writeFile(t, e.textFile, cmdText)
	cfg := map[string]any{
		"dbPath":            filepath.Join(dir, "slackwatch.db"),
		"tokenFile":         readTokens,
		"notifyTemplate":    `printf '%s %s %s\n' "$SLACKWATCH_EVENT" "$SLACKWATCH_TARGET" "$SLACKWATCH_MESSAGE" >> ` + filepath.Join(dir, "notes"),
		"ownerCheckCommand": "",
		"fallbackTarget":    "fallback",
		"footerPattern":     "_sent by an agent_",
		"unownedGrace":      "0s",
	}
	if post != nil {
		cfg["post"] = post(dir)
	}
	b, err := json.Marshal(cfg)
	if err != nil {
		t.Fatal(err)
	}
	e.cfg = filepath.Join(dir, "config.json")
	writeFile(t, e.cfg, string(b))
	return e
}

func writeFile(t *testing.T, path, body string) {
	t.Helper()
	if err := os.WriteFile(path, []byte(body), 0o600); err != nil {
		t.Fatal(err)
	}
}

func handoffPost(string) map[string]any {
	return map[string]any{"mode": "handoff", "agent": "poster", "expectUser": cmdExpectUser}
}

func directPost(dir, pin string) map[string]any {
	return map[string]any{
		"mode": "direct", "expectUser": cmdExpectUser, "pinSalt": "s4lt", "tokenPin": pin,
		"writeTokenFile": filepath.Join(dir, "write-token"), "footer": cmdFooter,
	}
}

// newDirectEnv sets up direct mode with pin, or with the write token
// pinned when pin is empty.
func newDirectEnv(t *testing.T, pin string) *postEnv {
	t.Helper()
	if pin == "" {
		pin = slackwatch.Pin("s4lt", cmdWriteToken)
	}
	return newPostEnv(t, func(dir string) map[string]any { return directPost(dir, pin) })
}

func (e *postEnv) run(args ...string) (string, string, int) {
	var stdout, stderr bytes.Buffer
	code := run(append([]string{"--config", e.cfg}, args...), &stdout, &stderr)
	return stdout.String(), stderr.String(), code
}

func (e *postEnv) ok(args ...string) string {
	e.t.Helper()
	out, errOut, code := e.run(args...)
	if code != 0 {
		e.t.Fatalf("slackwatch %q = %d, stderr %q", args, code, errOut)
	}
	return out
}

func (e *postEnv) submit() {
	e.t.Helper()
	out := e.ok("post", "--to", "C0123", "--text-file", e.textFile, "--owner", "agent-1", "--purpose", "announce release", "--ref", "#7")
	if !strings.Contains(out, "outbox 1") {
		e.t.Fatalf("post printed %q, want outbox 1", out)
	}
}

func (e *postEnv) record() slackwatch.OutboxRecord {
	e.t.Helper()
	var r slackwatch.OutboxRecord
	if err := json.Unmarshal([]byte(e.ok("outbox", "show", "1", "--json")), &r); err != nil {
		e.t.Fatal(err)
	}
	return r
}

func (e *postEnv) putConfig(key string, value any) {
	e.t.Helper()
	b, err := os.ReadFile(e.cfg)
	if err != nil {
		e.t.Fatal(err)
	}
	var cfg map[string]any
	if err := json.Unmarshal(b, &cfg); err != nil {
		e.t.Fatal(err)
	}
	cfg[key] = value
	out, err := json.Marshal(cfg)
	if err != nil {
		e.t.Fatal(err)
	}
	writeFile(e.t, e.cfg, string(out))
}

func (e *postEnv) deleteConfigKey(key string) {
	e.t.Helper()
	b, err := os.ReadFile(e.cfg)
	if err != nil {
		e.t.Fatal(err)
	}
	var cfg map[string]any
	if err := json.Unmarshal(b, &cfg); err != nil {
		e.t.Fatal(err)
	}
	delete(cfg, key)
	out, err := json.Marshal(cfg)
	if err != nil {
		e.t.Fatal(err)
	}
	writeFile(e.t, e.cfg, string(out))
}

func useAgents(t *testing.T, names []string, err error) {
	t.Helper()
	old := listAgents
	listAgents = func(context.Context) ([]string, error) { return names, err }
	t.Cleanup(func() { listAgents = old })
}

func (e *postEnv) notes() string {
	b, err := os.ReadFile(filepath.Join(e.dir, "notes"))
	if err != nil && !errors.Is(err, os.ErrNotExist) {
		e.t.Fatal(err)
	}
	return string(b)
}

func TestPostRefusedWhenPostingOff(t *testing.T) {
	e := newPostEnv(t, nil)
	_, errOut, code := e.run("post", "--to", "C0123", "--text-file", e.textFile, "--owner", "a", "--purpose", "p")
	if code == 0 || !strings.Contains(errOut, "posting is disabled") || !strings.Contains(errOut, "post.mode") {
		t.Errorf("post = %d, stderr %q, want a refusal naming post.mode", code, errOut)
	}
	if len(e.dec.items) != 0 {
		t.Error("filed a decide item")
	}
}

func TestPostRequiresFlags(t *testing.T) {
	e := newPostEnv(t, handoffPost)
	for _, args := range [][]string{
		{"post", "--text-file", e.textFile, "--owner", "a", "--purpose", "p"},
		{"post", "--to", "C0123", "--owner", "a", "--purpose", "p"},
		{"post", "--to", "C0123", "--text-file", e.textFile, "--purpose", "p"},
		{"post", "--to", "C0123", "--text-file", e.textFile, "--owner", "a"},
	} {
		if _, _, code := e.run(args...); code != 2 {
			t.Errorf("%q exit = %d, want 2", args, code)
		}
	}
}

func TestPostHandoffFlow(t *testing.T) {
	e := newPostEnv(t, handoffPost)
	e.submit()
	q := e.dec.questions["D-1"]
	for _, want := range []string{"#general (C0123)", "agent-1", "announce release", slackwatch.TextHash(cmdText)[:8]} {
		if !strings.Contains(q, want) {
			t.Errorf("question missing %q:\n%s", want, q)
		}
	}
	if v := e.dec.verbatims["D-1"]; v != cmdText {
		t.Errorf("verbatim = %q, want %q", v, cmdText)
	}
	if r := e.record(); r.State != slackwatch.OutboxPending || r.Text != cmdText || r.DestName != "#general" {
		t.Fatalf("record = %+v", r)
	}

	e.dec.answerPost("D-1")
	e.ok("outbox", "poke", "D-1")
	if r := e.record(); r.State != slackwatch.OutboxAwaitingHandoff {
		t.Fatalf("state = %s", r.State)
	}
	if notes := e.notes(); !strings.Contains(notes, "outbox-ready poster approved post ready: 1\n") {
		t.Errorf("notes = %q", notes)
	}
	if show := e.ok("outbox", "show", "1"); !strings.HasSuffix(show, "\n"+cmdText+"\n") {
		t.Errorf("show does not end with the exact text:\n%s", show)
	}

	if out := e.ok("outbox", "posted", "1", cmdPostedLink); !strings.Contains(out, "posted") {
		t.Errorf("posted printed %q", out)
	}
	r := e.record()
	if r.State != slackwatch.OutboxPosted || r.WatchID == 0 {
		t.Fatalf("record = %+v", r)
	}
	wantOutcome := "Posted to #general.\n\n- " + cmdPostedLink
	if e.dec.outcomes["D-1"] != wantOutcome {
		t.Errorf("decide outcome = %q, want %q", e.dec.outcomes["D-1"], wantOutcome)
	}
	if ls := e.ok("ls", "--owner", "agent-1"); !strings.Contains(ls, "announce release") {
		t.Errorf("ls = %q", ls)
	}
	if len(e.posts) != 0 {
		t.Errorf("handoff mode posted itself: %v", e.posts)
	}
}

func TestOutboxPostedManual(t *testing.T) {
	e := newPostEnv(t, handoffPost)
	e.submit()
	if _, errOut, code := e.run("outbox", "posted", "1", cmdPostedLink); code == 0 || !strings.Contains(errOut, "pending, not awaiting-handoff") {
		t.Errorf("posted without --manual = %d, stderr %q", code, errOut)
	}
	if _, errOut, code := e.run("outbox", "posted", "--manual", "1", cmdPostedLink); code == 0 || !strings.Contains(errOut, "no ui approval found for 1") {
		t.Errorf("unapproved --manual = %d, stderr %q", code, errOut)
	}
	if r := e.record(); r.State != slackwatch.OutboxPending {
		t.Fatalf("state = %s", r.State)
	}

	e.dec.answerPost("D-1")
	if out := e.ok("outbox", "posted", "--manual", "1", cmdPostedLink); !strings.Contains(out, "outbox 1 posted") {
		t.Errorf("posted printed %q", out)
	}
	r := e.record()
	if r.State != slackwatch.OutboxPosted || r.WatchID == 0 || !r.Manual {
		t.Fatalf("record = %+v", r)
	}
	wantOutcome := "Posted to #general.\n\n- " + cmdPostedLink
	if e.dec.outcomes["D-1"] != wantOutcome {
		t.Errorf("decide outcome = %q, want %q", e.dec.outcomes["D-1"], wantOutcome)
	}
	if show := e.ok("outbox", "show", "1"); !strings.Contains(show, "\nmanual: true\n") {
		t.Errorf("show does not note manual:\n%s", show)
	}
	if ls := e.ok("ls", "--owner", "agent-1"); !strings.Contains(ls, "announce release") {
		t.Errorf("ls = %q", ls)
	}
}

func TestPostHandoffMismatchAlerts(t *testing.T) {
	e := newPostEnv(t, handoffPost)
	e.submit()
	e.dec.answerPost("D-1")
	e.ok("outbox", "poke", "D-1")
	e.readText = strings.Replace(cmdText, "https://example.com", "https://example.com/", 1)
	e.ok("outbox", "posted", "1", cmdPostedLink)
	if r := e.record(); r.State != slackwatch.OutboxMismatch {
		t.Fatalf("state = %s", r.State)
	}
	notes := e.notes()
	for _, target := range []string{"agent-1", "fallback"} {
		if !strings.Contains(notes, "outbox-mismatch "+target+" ") {
			t.Errorf("no mismatch alert to %s: %q", target, notes)
		}
	}
	if !strings.Contains(notes, "https://example.com/|here") || !strings.Contains(notes, "https://example.com|here") {
		t.Errorf("alert lacks both texts: %q", notes)
	}
	if show := e.ok("show", "1"); !strings.Contains(show, "flag: outbox 1 mismatch") {
		t.Errorf("watch not flagged:\n%s", show)
	}
}

func TestOutboxRecheck(t *testing.T) {
	var help bytes.Buffer
	usage(&help)
	if !strings.Contains(help.String(), "slackwatch outbox recheck <id>") {
		t.Fatalf("usage missing recheck:\n%s", help.String())
	}

	e := newPostEnv(t, handoffPost)
	e.submit()
	if _, errOut, code := e.run("outbox", "recheck", "1"); code == 0 || !strings.Contains(errOut, "not mismatch") {
		t.Fatalf("pending recheck = %d, stderr %q", code, errOut)
	}

	e.dec.answerPost("D-1")
	e.ok("outbox", "poke", "D-1")
	e.readText = cmdText + " *Sent using* <@U1>"
	e.ok("outbox", "posted", "1", cmdPostedLink)
	if r := e.record(); r.State != slackwatch.OutboxMismatch {
		t.Fatalf("state = %s", r.State)
	}
	_, errOut, code := e.run("outbox", "recheck", "1")
	if code == 0 || !strings.Contains(errOut, "the posted text differs from the approved text") {
		t.Fatalf("recheck = %d, stderr %q", code, errOut)
	}
	if r := e.record(); r.State != slackwatch.OutboxMismatch {
		t.Fatalf("state = %s", r.State)
	}

	body, err := os.ReadFile(e.cfg)
	if err != nil {
		t.Fatal(err)
	}
	next := strings.Replace(string(body), `"footerPattern":"_sent by an agent_"`, `"footerPattern":"Sent using"`, 1)
	if next == string(body) {
		t.Fatal("config had no footerPattern to replace")
	}
	if err := os.WriteFile(e.cfg, []byte(next), 0o600); err != nil {
		t.Fatal(err)
	}
	posts := len(e.posts)
	out := e.ok("outbox", "recheck", "1")
	if !strings.Contains(out, "outbox 1 posted") {
		t.Fatalf("recheck printed %q", out)
	}
	if r := e.record(); r.State != slackwatch.OutboxPosted {
		t.Fatalf("state = %s", r.State)
	}
	if len(e.posts) != posts {
		t.Fatalf("posts = %d, want %d", len(e.posts), posts)
	}
	wantOutcome := "Posted to #general.\n\n- " + cmdPostedLink
	if e.dec.items["D-1"].State != "done" || e.dec.outcomes["D-1"] != wantOutcome {
		t.Fatalf("decide = %+v outcome %q, want done with %q", e.dec.items["D-1"], e.dec.outcomes["D-1"], wantOutcome)
	}
	if len(e.dec.replies) != 2 {
		t.Fatalf("replies = %q, want only the two mismatch replies (no success reply)", e.dec.replies)
	}
}

// mismatchEnv is a handoff env whose record 1 is a mismatch.
func mismatchEnv(t *testing.T) *postEnv {
	t.Helper()
	e := newPostEnv(t, handoffPost)
	e.submit()
	e.dec.answerPost("D-1")
	e.ok("outbox", "poke", "D-1")
	e.readText = cmdText + " *Sent using* <@U1>"
	e.ok("outbox", "posted", "1", cmdPostedLink)
	if r := e.record(); r.State != slackwatch.OutboxMismatch {
		t.Fatalf("state = %s", r.State)
	}
	return e
}

func TestOutboxRecheckPostDeleted(t *testing.T) {
	e := mismatchEnv(t)
	e.history = func(int, url.Values) (string, string, string) { return cmdExpectUser, "other", "1.000000" }
	posts := len(e.posts)
	out := e.ok("outbox", "recheck", "1")
	if !strings.Contains(out, "outbox 1 cancelled: post deleted") {
		t.Fatalf("recheck printed %q", out)
	}
	if r := e.record(); r.State != slackwatch.OutboxCancelled || r.Reason != "post deleted" {
		t.Fatalf("record = %+v", r)
	}
	if len(e.posts) != posts {
		t.Fatalf("posts = %d, want %d", len(e.posts), posts)
	}
	if e.dec.outcomes["D-1"] != "Cancelled.\n\n- post deleted" {
		t.Fatalf("outcome = %q", e.dec.outcomes["D-1"])
	}
}

func TestOutboxCancelMismatch(t *testing.T) {
	e := mismatchEnv(t)
	out := e.ok("outbox", "cancel", "1", "post deleted")
	if !strings.Contains(out, "outbox 1 cancelled") {
		t.Fatalf("cancel printed %q", out)
	}
	if r := e.record(); r.State != slackwatch.OutboxCancelled || r.Reason != "post deleted" {
		t.Fatalf("record = %+v", r)
	}
	if e.dec.outcomes["D-1"] != "Cancelled.\n\n- post deleted" {
		t.Fatalf("outcome = %q", e.dec.outcomes["D-1"])
	}
	if _, errOut, code := e.run("outbox", "cancel", "1", "a", "--reason", "b"); code != 2 {
		t.Fatalf("two reasons exit = %d, stderr %q", code, errOut)
	}
}

func TestPostDirectPostsWithFooter(t *testing.T) {
	e := newDirectEnv(t, "")
	e.submit()
	e.dec.answerPost("D-1")
	e.ok("outbox", "poke", "D-1")
	e.ok("outbox", "poke", "D-1")
	if len(e.posts) != 1 {
		t.Fatalf("posts = %v, want one", e.posts)
	}
	p := e.posts[0]
	if p.Get("channel") != "C0123" || p.Get("text") != cmdText+"\n\n"+cmdFooter || p.Get("token") != cmdWriteToken {
		t.Errorf("chat.postMessage form = %v", p)
	}
	r := e.record()
	if r.State != slackwatch.OutboxPosted || r.Permalink != cmdPostedLink {
		t.Fatalf("record = %+v", r)
	}
	if show := e.ok("show", "1"); !strings.Contains(show, "owner: agent-1") || !strings.Contains(show, "source: outbox") {
		t.Errorf("watch:\n%s", show)
	}
}

func TestPostDirectPinMismatchDisables(t *testing.T) {
	e := newDirectEnv(t, slackwatch.Pin("s4lt", "xoxp-some-other-token"))
	e.submit()
	e.dec.answerPost("D-1")
	e.ok("outbox", "poke", "D-1")
	if len(e.posts) != 0 {
		t.Fatalf("posted with a pin mismatch: %v", e.posts)
	}
	if !strings.Contains(e.notes(), "posting-disabled fallback ") {
		t.Errorf("notes = %q, want a fallback alert", e.notes())
	}
	out, _, code := e.run("status")
	if code == 0 || !strings.Contains(out, "posting: direct (disabled: the write token does not match post.tokenPin)") {
		t.Errorf("status = %d:\n%s", code, out)
	}
}

func TestPostDirectWrongUserDisables(t *testing.T) {
	e := newDirectEnv(t, "")
	e.authUser = "USOMEONE"
	e.submit()
	e.dec.answerPost("D-1")
	e.ok("outbox", "poke", "D-1")
	if len(e.posts) != 0 {
		t.Fatalf("posted as the wrong user: %v", e.posts)
	}
	if !strings.Contains(e.notes(), "posting-disabled fallback ") {
		t.Errorf("notes = %q", e.notes())
	}
	if r := e.record(); r.State != slackwatch.OutboxApproved {
		t.Errorf("state = %s, want approved", r.State)
	}
}

func TestPostDirectFooterPatternMismatchRefuses(t *testing.T) {
	e := newPostEnv(t, func(dir string) map[string]any {
		post := directPost(dir, "x")
		post["footer"] = "posted by me"
		return post
	})
	_, errOut, code := e.run("post", "--to", "C0123", "--text-file", e.textFile, "--owner", "a", "--purpose", "p")
	if code == 0 || !strings.Contains(errOut, "footerPattern") {
		t.Errorf("post = %d, stderr %q", code, errOut)
	}
}

func TestPinWritesConfigAndReenables(t *testing.T) {
	e := newDirectEnv(t, "wrong")
	e.submit()
	e.dec.answerPost("D-1")
	e.ok("outbox", "poke", "D-1")
	if len(e.posts) != 0 {
		t.Fatal("posted before pin")
	}

	e.authUser = "USOMEONE"
	if _, errOut, code := e.run("pin"); code == 0 || !strings.Contains(errOut, "USOMEONE") {
		t.Errorf("pin with the wrong user = %d, %q", code, errOut)
	}
	e.authUser = cmdExpectUser
	if out := e.ok("pin"); !strings.Contains(out, cmdExpectUser) {
		t.Errorf("pin printed %q", out)
	}
	cfg, err := slackwatch.LoadConfig(e.cfg)
	if err != nil {
		t.Fatal(err)
	}
	if cfg.Post.TokenPin != slackwatch.Pin(cfg.Post.PinSalt, cmdWriteToken) || cfg.Post.Footer != cmdFooter {
		t.Errorf("config post = %+v", cfg.Post)
	}
	if cfg.FallbackTarget != "fallback" {
		t.Errorf("pin lost other config: %+v", cfg)
	}
	// poke posts an approved record once pin has re-enabled posting.
	e.ok("outbox", "poke", "D-1")
	e.ok("outbox", "poke", "D-1")
	if len(e.posts) != 1 || e.record().State != slackwatch.OutboxPosted {
		t.Errorf("posts = %v after pin", e.posts)
	}
}

func TestOutboxLsCancelAndStatus(t *testing.T) {
	e := newPostEnv(t, handoffPost)
	e.submit()
	if ls := e.ok("outbox", "ls"); !strings.Contains(ls, "pending") || !strings.Contains(ls, "agent-1") {
		t.Errorf("ls = %q", ls)
	}
	out, _, _ := e.run("status")
	if !strings.Contains(out, "posting: handoff") || !strings.Contains(out, "outbox: 1 pending, 0 awaiting-handoff, 0 needs-redraft") {
		t.Errorf("status:\n%s", out)
	}
	e.ok("outbox", "cancel", "1", "--reason", "wrong channel")
	if r := e.record(); r.State != slackwatch.OutboxCancelled || e.dec.items["D-1"].State != "done" {
		t.Errorf("record %+v decide %+v", r, e.dec.items["D-1"])
	}
	if ls := e.ok("outbox", "ls", "--state", "pending"); strings.Contains(ls, "agent-1") {
		t.Errorf("cancelled record listed as pending: %q", ls)
	}
	if _, _, code := e.run("outbox", "bogus"); code != 2 {
		t.Errorf("unknown outbox command exit = %d", code)
	}
}

func (e *postEnv) show(id string) (string, slackwatch.OutboxRecord) {
	e.t.Helper()
	out := e.ok("outbox", "show", id)
	var r slackwatch.OutboxRecord
	if err := json.Unmarshal([]byte(e.ok("outbox", "show", id, "--json")), &r); err != nil {
		e.t.Fatal(err)
	}
	return out, r
}

func TestCancelNeedsRedraft(t *testing.T) {
	e := newPostEnv(t, handoffPost)
	e.submit()
	e.dec.answerNotes("D-1", "say tomorrow")
	e.ok("outbox", "poke", "D-1")
	if e.record().State != slackwatch.OutboxNeedsRedraft {
		t.Fatalf("state = %s", e.record().State)
	}
	e.ok("outbox", "cancel", "1", "--reason", "drop it")
	if r := e.record(); r.State != slackwatch.OutboxCancelled || e.dec.items["D-1"].State != "done" {
		t.Errorf("record %+v decide %+v", r, e.dec.items["D-1"])
	}
	out, _, _ := e.run("status")
	if !strings.Contains(out, "outbox: 0 pending, 0 awaiting-handoff, 0 needs-redraft") {
		t.Errorf("status:\n%s", out)
	}
}

func TestPostSupersedes(t *testing.T) {
	e := newPostEnv(t, handoffPost)
	e.submit()
	e.dec.answerNotes("D-1", "say tomorrow")
	e.ok("outbox", "poke", "D-1")

	_, errOut, code := e.run("post", "--to", "nope", "--text-file", e.textFile, "--owner", "agent-1", "--purpose", "again", "--supersedes", "1")
	if code == 0 {
		t.Fatal("invalid destination succeeded")
	}
	if r := e.record(); r.State != slackwatch.OutboxNeedsRedraft || r.SupersededBy != 0 {
		t.Fatalf("old changed: %+v, stderr %q", r, errOut)
	}
	if _, _, code := e.run("outbox", "show", "2"); code == 0 {
		t.Fatal("invalid destination stored a record")
	}

	out := e.ok("post", "--to", "C0123", "--text-file", e.textFile, "--owner", "agent-1", "--purpose", "again", "--supersedes", "1")
	if !strings.Contains(out, "outbox 2") {
		t.Fatalf("post printed %q", out)
	}
	text, neu := e.show("2")
	if neu.Supersedes != 1 || !strings.Contains(text, "supersedes 1") {
		t.Fatalf("show new = %q %+v", text, neu)
	}
	text, old := e.show("1")
	want := "not posted: superseded by 2"
	if old.State != slackwatch.OutboxCancelled || old.Reason != want || old.SupersededBy != 2 || !strings.Contains(text, "superseded by 2") {
		t.Fatalf("show old = %q %+v", text, old)
	}
	if e.dec.items["D-1"].State != "done" {
		t.Errorf("decide = %+v", e.dec.items["D-1"])
	}
}

func TestPostSupersedesPostedRefused(t *testing.T) {
	e := newPostEnv(t, handoffPost)
	e.submit()
	e.dec.answerPost("D-1")
	e.ok("outbox", "poke", "D-1")
	e.ok("outbox", "posted", "1", cmdPostedLink)
	if e.record().State != slackwatch.OutboxPosted {
		t.Fatalf("state = %s", e.record().State)
	}
	_, errOut, code := e.run("post", "--to", "C0123", "--text-file", e.textFile, "--owner", "agent-1", "--purpose", "again", "--supersedes", "1")
	if code == 0 || !strings.Contains(errOut, slackwatch.OutboxPosted) {
		t.Fatalf("post = %d, stderr %q", code, errOut)
	}
	if _, _, code := e.run("outbox", "show", "2"); code == 0 {
		t.Fatal("posted record was superseded")
	}
	if e.record().State != slackwatch.OutboxPosted {
		t.Errorf("old state = %s", e.record().State)
	}
}

func TestPostNameRateLimitResumesCursor(t *testing.T) {
	e := newPostEnv(t, handoffPost)
	var calls int
	e.list = func(cursor string) (int, string, string) {
		calls++
		switch cursor {
		case "":
			return http.StatusOK, "", `{"ok":true,"channels":[{"id":"C1","name":"general"}],"response_metadata":{"next_cursor":"p2"}}`
		case "p2":
			if calls == 2 {
				return http.StatusTooManyRequests, "30", `{"ok":false,"error":"ratelimited"}`
			}
			return http.StatusOK, "", `{"ok":true,"channels":[{"id":"C9","name":"deploys"}]}`
		default:
			t.Errorf("cursor %q", cursor)
			return http.StatusInternalServerError, "", `{"ok":false,"error":"bad_cursor"}`
		}
	}
	old := waitFor
	var waits []time.Duration
	waitFor = func(_ context.Context, d time.Duration) error {
		waits = append(waits, d)
		return nil
	}
	t.Cleanup(func() { waitFor = old })

	out, errOut, code := e.run("post", "--to", "#deploys", "--text-file", e.textFile, "--owner", "agent-1", "--purpose", "announce")
	if code != 0 {
		t.Fatalf("post = %d, stderr %q", code, errOut)
	}
	if !strings.Contains(out, "outbox 1") {
		t.Fatalf("post printed %q", out)
	}
	if !strings.Contains(errOut, "rate limited, waiting 30s…") {
		t.Errorf("stderr = %q, want a 30s wait", errOut)
	}
	if len(waits) != 1 || waits[0] != 30*time.Second {
		t.Errorf("waits = %v, want [30s]", waits)
	}
	if got := strings.Join(e.cursors, ","); got != ",p2,p2" {
		t.Errorf("cursors = %q, want ,p2,p2", got)
	}
	r := e.record()
	if r.Channel != "C9" || r.DestName != "#deploys" {
		t.Errorf("record channel %q dest %q", r.Channel, r.DestName)
	}
	store, err := slackwatch.OpenStore(filepath.Join(e.dir, "slackwatch.db"))
	if err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { store.Close() })
	id, _, ok, err := store.ChannelByName("deploys")
	if err != nil || !ok || id != "C9" {
		t.Fatalf("cache deploys = %q ok %v err %v", id, ok, err)
	}
	listed := len(e.cursors)
	text2 := filepath.Join(e.dir, "draft2.txt")
	writeFile(t, text2, "second announcement")
	e.ok("post", "--to", "#deploys", "--text-file", text2, "--owner", "agent-1", "--purpose", "again")
	if len(e.cursors) != listed {
		t.Errorf("cache hit listed again: %v", e.cursors)
	}
}

func TestPostNameRateLimitPastBoundWritesNoOutbox(t *testing.T) {
	e := newPostEnv(t, handoffPost)
	e.putConfig("channelLookupWait", "0s")
	e.list = func(string) (int, string, string) {
		return http.StatusTooManyRequests, "30", `{"ok":false,"error":"ratelimited"}`
	}
	old := waitFor
	waitFor = func(context.Context, time.Duration) error {
		t.Fatal("slept past the wait bound")
		return nil
	}
	t.Cleanup(func() { waitFor = old })

	_, errOut, code := e.run("post", "--to", "#deploys", "--text-file", e.textFile, "--owner", "agent-1", "--purpose", "announce")
	if code == 0 {
		t.Fatal("post succeeded past the rate-limit bound")
	}
	if !strings.Contains(errOut, "could not resolve #deploys") || !strings.Contains(errOut, "pass the channel id (C…) to --to") {
		t.Fatalf("stderr = %q", errOut)
	}
	out := e.ok("outbox", "ls", "--json")
	if strings.TrimSpace(out) != "[]" {
		t.Fatalf("outbox = %q, want no record", out)
	}
}

func TestPostOwnerChecks(t *testing.T) {
	t.Run("unheld owner refused with exit 2 and held names", func(t *testing.T) {
		useFakeWhoami(t, 0, "alpha\nwhen: task 1\nbeta\nwhen: task 2\n", "")
		e := newPostEnv(t, handoffPost)
		e.deleteConfigKey("ownerCheckCommand")

		_, errOut, code := e.run("post", "--to", "C0123", "--text-file", e.textFile, "--owner", "nope", "--purpose", "p")
		if code != 2 {
			t.Fatalf("post = %d, want 2; stderr %q", code, errOut)
		}
		if !strings.Contains(errOut, `owner "nope" is not held`) || !strings.Contains(errOut, "held names: alpha, beta") {
			t.Fatalf("stderr = %q", errOut)
		}
		if out := strings.TrimSpace(e.ok("outbox", "ls", "--json")); out != "[]" {
			t.Fatalf("outbox = %q, want empty", out)
		}

		out := e.ok("post", "--to", "C0123", "--text-file", e.textFile, "--owner", "beta", "--purpose", "p")
		if !strings.Contains(out, "outbox 1") {
			t.Fatalf("held owner post printed %q", out)
		}
		if r := e.record(); r.Owner != "beta" || r.OwnerUnchecked {
			t.Fatalf("record = %+v, want owner=beta ownerUnchecked=false", r)
		}
	})

	t.Run("omitted owner uses single held name", func(t *testing.T) {
		useFakeWhoami(t, 0, "ops/inbox\nwhen: handling slack\n", "")
		e := newPostEnv(t, handoffPost)
		e.deleteConfigKey("ownerCheckCommand")

		out := e.ok("post", "--to", "C0123", "--text-file", e.textFile, "--purpose", "p")
		if !strings.Contains(out, "outbox 1") {
			t.Fatalf("post printed %q", out)
		}
		r := e.record()
		if r.Owner != "ops/inbox" || r.OwnerUnchecked {
			t.Fatalf("record = %+v, want owner=ops/inbox ownerUnchecked=false", r)
		}
		if q := e.dec.questions["D-1"]; !strings.Contains(q, "Requested by: ops/inbox\n") {
			t.Errorf("question = %q", q)
		}
	})

	t.Run("omitted owner with zero or multiple held names fails exit 2", func(t *testing.T) {
		useFakeWhoami(t, 0, "herdr:local/default/w1:p1\n", "")
		e := newPostEnv(t, handoffPost)
		e.deleteConfigKey("ownerCheckCommand")

		_, errOut, code := e.run("post", "--to", "C0123", "--text-file", e.textFile, "--purpose", "p")
		if code != 2 {
			t.Fatalf("zero names post = %d, want 2; stderr %q", code, errOut)
		}

		useFakeWhoami(t, 0, "alpha\nwhen: a\nbeta\nwhen: b\n", "")
		_, errOut, code = e.run("post", "--to", "C0123", "--text-file", e.textFile, "--purpose", "p")
		if code != 2 || !strings.Contains(errOut, "alpha, beta") {
			t.Fatalf("multiple names post = %d, stderr %q", code, errOut)
		}
	})

	t.Run("owner-unchecked requires owner and records on outbox", func(t *testing.T) {
		useFakeWhoami(t, 1, "", "agentbus down\n")
		e := newPostEnv(t, handoffPost)
		e.deleteConfigKey("ownerCheckCommand")

		_, errOut, code := e.run("post", "--to", "C0123", "--text-file", e.textFile, "--owner-unchecked", "--purpose", "p")
		if code != 2 {
			t.Fatalf("owner-unchecked without owner = %d, want 2; stderr %q", code, errOut)
		}

		out := e.ok("post", "--to", "C0123", "--text-file", e.textFile, "--owner", "nope", "--owner-unchecked", "--purpose", "p")
		if !strings.Contains(out, "outbox 1") {
			t.Fatalf("unchecked post printed %q", out)
		}
		r := e.record()
		if r.Owner != "nope" || !r.OwnerUnchecked {
			t.Fatalf("record = %+v, want owner=nope ownerUnchecked=true", r)
		}
		showOut := e.ok("outbox", "show", "1")
		if !strings.Contains(showOut, "owner-unchecked: true\n") {
			t.Errorf("outbox show missing owner-unchecked:\n%s", showOut)
		}
		showJSON := e.ok("outbox", "show", "1", "--json")
		if !strings.Contains(showJSON, `"ownerUnchecked": true`) {
			t.Errorf("outbox show --json missing ownerUnchecked:\n%s", showJSON)
		}
		if q := e.dec.questions["D-1"]; !strings.Contains(q, "Requested by: nope (unchecked)") {
			t.Errorf("decide question = %q, want Requested by: nope (unchecked)", q)
		}
	})

	t.Run("agentbus failure refuses post without owner-unchecked", func(t *testing.T) {
		useFakeWhoami(t, 1, "", "agentbus: outside herdr\n")
		e := newPostEnv(t, handoffPost)
		e.deleteConfigKey("ownerCheckCommand")

		_, errOut, code := e.run("post", "--to", "C0123", "--text-file", e.textFile, "--owner", "nope", "--purpose", "p")
		if code == 0 {
			t.Fatalf("post succeeded when agentbus failed; stderr %q", errOut)
		}
		if out := strings.TrimSpace(e.ok("outbox", "ls", "--json")); out != "[]" {
			t.Fatalf("outbox = %q, want empty", out)
		}
	})

	t.Run("configured ownerCheckCommand with JSON output", func(t *testing.T) {
		e := newPostEnv(t, handoffPost)
		e.putConfig("ownerCheckCommand", `printf '["custom-agent"]\n'`)

		out := e.ok("post", "--to", "C0123", "--text-file", e.textFile, "--purpose", "p")
		if !strings.Contains(out, "outbox 1") {
			t.Fatalf("post printed %q", out)
		}
		if r := e.record(); r.Owner != "custom-agent" {
			t.Fatalf("Owner = %q, want custom-agent", r.Owner)
		}
	})
}

func TestSubOwnerChecks(t *testing.T) {
	useAgents(t, []string{"alpha"}, nil)
	dir := t.TempDir()
	cfg := filepath.Join(dir, "config.json")
	writeFile(t, cfg, `{"dbPath":"`+filepath.Join(dir, "slackwatch.db")+`","targets":{"zeta":"x"}}`)
	var stdout, stderr bytes.Buffer
	if code := run([]string{"--config", cfg, "sub", "#deploys", "--owner", "nope"}, &stdout, &stderr); code == 0 || !strings.Contains(stderr.String(), "known names: alpha, zeta") {
		t.Fatalf("sub = %d, stderr %q", code, stderr.String())
	}
	if out := strings.TrimSpace(sw(t, cfg, "subs", "--json")); out != "[]" {
		t.Fatalf("subs = %q", out)
	}
	if !strings.Contains(sw(t, cfg, "sub", "C0", "--owner", "nope", "--owner-unchecked"), "created") {
		t.Fatal("owner-unchecked was refused")
	}

	useAgents(t, nil, errors.New("agentbus down"))
	stdout.Reset()
	stderr.Reset()
	if code := run([]string{"--config", cfg, "sub", "C1", "--owner", "other"}, &stdout, &stderr); code != 0 || !strings.Contains(stderr.String(), "agentbus") || !strings.Contains(stderr.String(), "accepting --owner other") {
		t.Fatalf("agentbus down sub = %d, stderr %q", code, stderr.String())
	}
}

func usersListBody(members ...string) string {
	return `{"ok":true,"members":[` + strings.Join(members, ",") + `],"response_metadata":{"next_cursor":""}}`
}

func (e *postEnv) postDraft(to string) string {
	e.t.Helper()
	return e.ok("post", "--to", to, "--text-file", e.textFile, "--owner", "agent-1", "--purpose", "announce release")
}

func (e *postEnv) approveAndPost() {
	e.t.Helper()
	e.dec.answerPost("D-1")
	e.ok("outbox", "poke", "D-1")
	e.ok("outbox", "poke", "D-1")
}

func (e *postEnv) withStore(t *testing.T, fn func(*slackwatch.Store)) {
	t.Helper()
	s, err := slackwatch.OpenStore(filepath.Join(e.dir, "slackwatch.db"))
	if err != nil {
		t.Fatal(err)
	}
	defer func() {
		if err := s.Close(); err != nil {
			t.Error(err)
		}
	}()
	fn(s)
}

type watchSnap struct {
	channel, thread, kind, state, owner string
}

func listWatches(t *testing.T, s *slackwatch.Store) []watchSnap {
	t.Helper()
	rows, err := s.DB().Query(`SELECT channel, thread_ts, kind, state, owner FROM watches ORDER BY id`)
	if err != nil {
		t.Fatal(err)
	}
	defer func() {
		if err := rows.Close(); err != nil {
			t.Error(err)
		}
	}()
	var out []watchSnap
	for rows.Next() {
		var w watchSnap
		if err := rows.Scan(&w.channel, &w.thread, &w.kind, &w.state, &w.owner); err != nil {
			t.Fatal(err)
		}
		out = append(out, w)
	}
	if err := rows.Err(); err != nil {
		t.Fatal(err)
	}
	return out
}

func TestPostUserIDStoresDMChannel(t *testing.T) {
	e := newDirectEnv(t, "")
	e.openErr = "missing_scope"
	e.postChannel = "D456"
	if out := e.postDraft("U123"); !strings.Contains(out, "outbox 1") {
		t.Fatalf("post printed %q", out)
	}
	if len(e.opens) != 0 {
		t.Fatalf("conversations.open = %v", e.opens)
	}
	e.approveAndPost()
	if len(e.posts) != 1 || e.posts[0].Get("channel") != "U123" {
		t.Fatalf("chat.postMessage = %v", e.posts)
	}
	r := e.record()
	const link = "https://acme.slack.com/archives/D456/p1700000100000001"
	if r.State != slackwatch.OutboxPosted || r.Channel != "D456" || r.RequestedTo != "U123" || r.Permalink != link || r.WatchID == 0 {
		t.Fatalf("record = %+v", r)
	}
	e.withStore(t, func(s *slackwatch.Store) {
		got := listWatches(t, s)
		if len(got) != 1 || got[0].channel != "D456" || got[0].kind != slackwatch.KindDM || got[0].owner != "agent-1" || got[0].state != slackwatch.StateOpen {
			t.Fatalf("watches = %+v", got)
		}
		cfg, err := slackwatch.LoadConfig(e.cfg)
		if err != nil {
			t.Fatal(err)
		}
		proc := &slackwatch.Processor{
			Store: s, Notifier: &slackwatch.Notifier{Store: s, Config: cfg}, Config: cfg,
			Self: cmdExpectUser, Now: time.Now,
		}
		if err := proc.HandleMessage(context.Background(), slackwatch.Message{
			Channel: "D456", TS: "1700000101.000001", User: "UOTHER", Text: "got it",
		}); err != nil {
			t.Fatal(err)
		}
		got = listWatches(t, s)
		if len(got) != 1 || got[0].state == slackwatch.StateUnowned {
			t.Fatalf("watches after reply = %+v", got)
		}
	})
	if notes := e.notes(); !strings.Contains(notes, "reply agent-1") {
		t.Fatalf("notes = %q", notes)
	}
}

func TestPostAtNameUsesCachedID(t *testing.T) {
	e := newDirectEnv(t, "")
	e.openErr = "missing_scope"
	e.postChannel = "D456"
	e.withStore(t, func(s *slackwatch.Store) {
		if err := s.PutUser("ada", "UADA", time.Now()); err != nil {
			t.Fatal(err)
		}
	})
	if out := e.postDraft("@ada"); !strings.Contains(out, "outbox 1") {
		t.Fatalf("post printed %q", out)
	}
	if len(e.opens) != 0 {
		t.Fatalf("conversations.open = %v", e.opens)
	}
	e.approveAndPost()
	r := e.record()
	if r.Channel != "D456" || r.RequestedTo != "@ada" || !strings.Contains(r.Permalink, "/archives/D456/") {
		t.Fatalf("record = %+v", r)
	}
	if len(e.posts) != 1 || e.posts[0].Get("channel") != "UADA" {
		t.Fatalf("chat.postMessage = %v", e.posts)
	}
}

func TestPostAtNameOpensDM(t *testing.T) {
	e := newDirectEnv(t, "")
	e.openChannel = "D456"
	e.postChannel = "D456"
	e.usersBody = usersListBody(`{"id":"UADA","name":"ada","profile":{"display_name":"Ada"}}`)
	if out := e.postDraft("@ada"); !strings.Contains(out, "outbox 1") {
		t.Fatalf("post printed %q", out)
	}
	if len(e.opens) != 0 {
		t.Fatalf("conversations.open = %v", e.opens)
	}
	e.approveAndPost()
	r := e.record()
	if r.Channel != "D456" || r.RequestedTo != "@ada" || r.Permalink != "https://acme.slack.com/archives/D456/p1700000100000001" {
		t.Fatalf("record = %+v", r)
	}
	if len(e.posts) != 1 || e.posts[0].Get("channel") != "UADA" {
		t.Fatalf("chat.postMessage = %v", e.posts)
	}
}

func TestPostAtNameMissingScopeRefused(t *testing.T) {
	e := newDirectEnv(t, "")
	e.usersBody = `{"ok":false,"error":"missing_scope"}`
	_, errOut, code := e.run("post", "--to", "@ada", "--text-file", e.textFile, "--owner", "agent-1", "--purpose", "announce release")
	if code == 0 || !strings.Contains(errOut, "cannot resolve @ada without the im:write/users:read scope; pass the user id (U…) instead") {
		t.Fatalf("post = %d, stderr %q", code, errOut)
	}
	if out := strings.TrimSpace(e.ok("outbox", "ls", "--json")); out != "[]" {
		t.Fatalf("outbox = %q", out)
	}
	if len(e.opens) != 0 || len(e.posts) != 0 {
		t.Fatalf("opens = %v, posts = %v", e.opens, e.posts)
	}
}

func TestPostAmbiguousNameRefused(t *testing.T) {
	e := newDirectEnv(t, "")
	e.usersBody = usersListBody(
		`{"id":"U1","name":"sam","profile":{"display_name":"Sam"}}`,
		`{"id":"U2","name":"sam2","profile":{"display_name":"Sam"}}`,
	)
	_, errOut, code := e.run("post", "--to", "@Sam", "--text-file", e.textFile, "--owner", "agent-1", "--purpose", "announce release")
	if code == 0 || !strings.Contains(errOut, "U1") || !strings.Contains(errOut, "U2") {
		t.Fatalf("post = %d, stderr %q", code, errOut)
	}
	if out := strings.TrimSpace(e.ok("outbox", "ls", "--json")); out != "[]" {
		t.Fatalf("outbox = %q", out)
	}
	if len(e.opens) != 0 || len(e.posts) != 0 {
		t.Fatalf("opens = %v, posts = %v", e.opens, e.posts)
	}
}

func TestPostEmailOpensDM(t *testing.T) {
	e := newDirectEnv(t, "")
	e.openChannel = "D456"
	e.postChannel = "D456"
	e.emails = map[string]string{"ada@example.com": "UADA"}
	const to = "@ada@example.com"
	if out := e.postDraft(to); !strings.Contains(out, "outbox 1") {
		t.Fatalf("post printed %q", out)
	}
	if len(e.opens) != 0 {
		t.Fatalf("conversations.open = %v", e.opens)
	}
	e.approveAndPost()
	r := e.record()
	if r.Channel != "D456" || r.RequestedTo != to || !strings.Contains(r.Permalink, "/archives/D456/") {
		t.Fatalf("record = %+v", r)
	}
	if len(e.posts) != 1 || e.posts[0].Get("channel") != "UADA" {
		t.Fatalf("chat.postMessage = %v", e.posts)
	}
}

func TestOutboxRepairMergesDuplicateWatch(t *testing.T) {
	e := newDirectEnv(t, "")
	e.openChannel = "D456"
	e.withStore(t, func(s *slackwatch.Store) {
		const ts = "1700000100.000001"
		link := "https://acme.slack.com/archives/U123/p1700000100000001"
		res, err := s.DB().Exec(`INSERT INTO watches
(channel, thread_ts, kind, since_ts, state, owner, source, created_at, permalink)
VALUES ('U123', ?, 'thread', ?, 'open', 'agent-1', 'outbox', 1700000100, ?)`, ts, ts, link)
		if err != nil {
			t.Fatal(err)
		}
		owned, err := res.LastInsertId()
		if err != nil {
			t.Fatal(err)
		}
		if _, err := s.DB().Exec(`INSERT INTO watches
(channel, thread_ts, kind, since_ts, state, owner, source, created_at, permalink)
VALUES ('D456', ?, 'dm', ?, 'unowned', '', 'footer', 1700000100, ?)`,
			ts, ts, "https://acme.slack.com/archives/D456/p1700000100000001"); err != nil {
			t.Fatal(err)
		}
		if _, err := s.DB().Exec(`INSERT INTO outbox
(id, channel, text, text_hash, owner, purpose, state, post_ts, permalink, watch_id, created_at, updated_at)
VALUES (27, 'U123', 'hello', ?, 'agent-1', 'announce', 'posted', ?, ?, ?, 1700000100, 1700000100)`,
			slackwatch.TextHash("hello"), ts, link, owned); err != nil {
			t.Fatal(err)
		}
	})
	if out := e.ok("outbox", "repair", "--channel", "27=D456"); !strings.Contains(out, "repaired 27 to D456") {
		t.Fatalf("repair printed %q", out)
	}
	var r slackwatch.OutboxRecord
	if err := json.Unmarshal([]byte(e.ok("outbox", "show", "27", "--json")), &r); err != nil {
		t.Fatal(err)
	}
	if r.Channel != "D456" || r.RequestedTo != "U123" || !strings.Contains(r.Permalink, "/archives/D456/") || strings.Contains(r.Permalink, "/archives/U123/") {
		t.Fatalf("record = %+v", r)
	}
	if len(e.opens) != 0 {
		t.Fatalf("conversations.open = %v", e.opens)
	}
	e.withStore(t, func(s *slackwatch.Store) {
		got := listWatches(t, s)
		if len(got) != 1 || got[0].channel != "D456" || got[0].owner != "agent-1" || got[0].state != slackwatch.StateOpen || got[0].kind != slackwatch.KindDM {
			t.Fatalf("watches = %+v", got)
		}
	})
}

func TestOutboxRepairListsAndSkipsIgnored(t *testing.T) {
	e := newDirectEnv(t, "")
	e.openErr = "missing_scope"
	e.putConfig("inbound", map[string]any{"target": "agent-in", "ignoreChannels": []string{"U9"}})
	e.withStore(t, func(s *slackwatch.Store) {
		if _, err := s.DB().Exec(`INSERT INTO outbox
(id, channel, text, text_hash, owner, purpose, state, created_at, updated_at)
VALUES
(27, 'U123', 'hello', ?, 'agent-1', 'announce', 'posted', 1700000100, 1700000100),
(28, 'U9', 'nope', ?, 'agent-1', 'announce', 'posted', 1700000100, 1700000100)`,
			slackwatch.TextHash("hello"), slackwatch.TextHash("nope")); err != nil {
			t.Fatal(err)
		}
	})
	listed := e.ok("outbox", "repair")
	if !strings.Contains(listed, "27 U123") || !strings.Contains(listed, "28 U9 skipped (ignored channel)") {
		t.Fatalf("list printed %q", listed)
	}
	if len(e.opens) != 0 || len(e.posts) != 0 {
		t.Fatalf("repair called Slack: opens %v posts %v", e.opens, e.posts)
	}
	out := e.ok("outbox", "repair", "--channel", "27=D456", "--channel", "28=D9")
	if !strings.Contains(out, "repaired 27 to D456") || !strings.Contains(out, "28 U9 skipped (ignored channel)") {
		t.Fatalf("repair printed %q", out)
	}
	var kept slackwatch.OutboxRecord
	if err := json.Unmarshal([]byte(e.ok("outbox", "show", "28", "--json")), &kept); err != nil {
		t.Fatal(err)
	}
	if kept.Channel != "U9" {
		t.Fatalf("ignored record = %+v", kept)
	}
	var moved slackwatch.OutboxRecord
	if err := json.Unmarshal([]byte(e.ok("outbox", "show", "27", "--json")), &moved); err != nil {
		t.Fatal(err)
	}
	if moved.Channel != "D456" {
		t.Fatalf("repaired record = %+v", moved)
	}
}

func TestOutboxRetryResolvesUserID(t *testing.T) {
	e := newDirectEnv(t, "")
	e.openChannel = "D456"
	e.postChannel = "D456"
	e.history = func(n int, form url.Values) (string, string, string) {
		if n == 0 {
			return "UOTHER", "not the draft", "1700000001.000001"
		}
		ts := form.Get("latest")
		if ts == "" {
			ts = "1700000100.000001"
		}
		return cmdExpectUser, cmdText + "\n" + cmdFooter, ts
	}
	e.withStore(t, func(s *slackwatch.Store) {
		if _, err := s.DB().Exec(`INSERT INTO outbox
(channel, text, text_hash, owner, purpose, state, decide_id, created_at, updated_at)
VALUES ('U123', ?, ?, 'agent-1', 'announce release', 'failed', 'D-1', 1700000100, 1700000100)`,
			cmdText, slackwatch.TextHash(cmdText)); err != nil {
			t.Fatal(err)
		}
	})
	e.dec.items["D-1"] = &slackwatch.DecideItem{
		ID: "D-1", State: "answered",
		Messages: []slackwatch.DecideMessage{
			{By: "slackwatch", Text: "Destination: U123\nPurpose: announce release"},
			{Author: "human", Text: "yes: Post as written", OptionKey: "yes", Via: "ui"},
		},
	}
	if out := e.ok("outbox", "retry", "1"); !strings.Contains(out, "posted") {
		t.Fatalf("retry printed %q", out)
	}
	r := e.record()
	if r.State != slackwatch.OutboxPosted || r.Channel != "D456" || r.RequestedTo != "U123" || !strings.Contains(r.Permalink, "/archives/D456/") {
		t.Fatalf("record = %+v", r)
	}
	if len(e.posts) != 1 || e.posts[0].Get("channel") != "U123" {
		t.Fatalf("chat.postMessage = %v", e.posts)
	}
	if len(e.opens) != 0 {
		t.Fatalf("conversations.open = %v", e.opens)
	}
}

func TestNewDeciderPassesDecideNotifyPane(t *testing.T) {
	var cfg slackwatch.Config
	cfg.Post.DecideNotifyPane = "agentbus:ops"
	d, ok := newDecider(cfg).(slackwatch.DecideCLI)
	if !ok || d.NotifyPane != "agentbus:ops" {
		t.Errorf("newDecider = %#v", newDecider(cfg))
	}
}

func addCannedConfig(t *testing.T, cfgPath string, entries []map[string]string) {
	t.Helper()
	data, err := os.ReadFile(cfgPath)
	if err != nil {
		t.Fatal(err)
	}
	var top map[string]any
	if err := json.Unmarshal(data, &top); err != nil {
		t.Fatal(err)
	}
	top["canned"] = entries
	out, err := json.Marshal(top)
	if err != nil {
		t.Fatal(err)
	}
	writeFile(t, cfgPath, string(out))
}

func TestPostCannedEndToEnd(t *testing.T) {
	e := newDirectEnv(t, "")
	const cannedText = "Please click Re-request review in GitHub."
	addCannedConfig(t, e.cfg, []map[string]string{
		{"id": "rerequest-review-howto", "scope": "thread-reply-only", "text": cannedText},
		{"id": "unused-canned", "scope": "thread-reply-only", "text": "Unused."},
	})

	// Usage error when --canned is combined with --text-file or positional args.
	if _, stderr, code := e.run("post", "--canned", "rerequest-review-howto", "--text-file", e.textFile,
		"--to", cmdPostedLink, "--owner", "agent-1", "--purpose", "help"); code != 2 || !strings.Contains(stderr, "--canned") {
		t.Fatalf("--canned + --text-file = %d, stderr %q, want exit 2", code, stderr)
	}
	if _, stderr, code := e.run("post", "--canned", "rerequest-review-howto",
		"--to", cmdPostedLink, "--owner", "agent-1", "--purpose", "help", "extra text"); code != 2 {
		t.Fatalf("--canned + positional = %d, stderr %q, want exit 2", code, stderr)
	}

	// Refusal: unknown id.
	if _, stderr, code := e.run("post", "--canned", "no-such-id",
		"--to", cmdPostedLink, "--owner", "agent-1", "--purpose", "help"); code != 1 || !strings.Contains(stderr, "no-such-id") {
		t.Fatalf("unknown id = %d, stderr %q", code, stderr)
	}

	// Refusal: channel, DM, user, DM permalink.
	for _, badTo := range []string{
		"C0123",
		"#general",
		"D0123",
		"U0123",
		"@ada",
		"https://acme.slack.com/archives/D0123/p1700000100000001",
	} {
		if _, _, code := e.run("post", "--canned", "rerequest-review-howto",
			"--to", badTo, "--owner", "agent-1", "--purpose", "help"); code == 0 {
			t.Fatalf("--canned to %q succeeded, want refusal", badTo)
		}
	}
	if len(e.posts) != 0 || len(e.dec.items) != 0 {
		t.Fatalf("refused canned posts leaked: posts=%d decide=%d", len(e.posts), len(e.dec.items))
	}

	// Valid canned post to a thread permalink posts directly with no decide item.
	out := e.ok("post", "--canned", "rerequest-review-howto", "--to", cmdPostedLink, "--owner", "agent-1", "--purpose", "review howto")
	if !strings.Contains(out, "canned rerequest-review-howto") || !strings.Contains(out, "posted") {
		t.Errorf("post output = %q", out)
	}
	if len(e.dec.items) != 0 {
		t.Fatalf("decide items = %d, want 0", len(e.dec.items))
	}
	if len(e.posts) != 1 || e.posts[0].Get("text") != cannedText+"\n\n"+cmdFooter || e.posts[0].Get("thread_ts") != "1700000100.000001" {
		t.Fatalf("chat.postMessage = %v", e.posts)
	}

	// outbox show, outbox ls, notice, and canned ls all show the canned use.
	show := e.ok("outbox", "show", "1")
	if !strings.Contains(show, "canned: rerequest-review-howto\n") || !strings.Contains(show, "sha256: "+slackwatch.TextHash(cannedText)+"\n") {
		t.Errorf("outbox show:\n%s", show)
	}
	ls := e.ok("outbox", "ls")
	if !strings.Contains(ls, "canned:rerequest-review-howto") {
		t.Errorf("outbox ls:\n%s", ls)
	}
	notes := e.notes()
	if !strings.Contains(notes, "outbox-posted") || !strings.Contains(notes, "rerequest-review-howto") {
		t.Errorf("notes:\n%s", notes)
	}
	cannedLs := e.ok("canned", "ls")
	if !strings.Contains(cannedLs, "rerequest-review-howto") || !strings.Contains(cannedLs, "thread-reply-only") || !strings.Contains(cannedLs, slackwatch.TextHash(cannedText)) {
		t.Errorf("canned ls:\n%s", cannedLs)
	}
	var listed []cannedListItem
	if err := json.Unmarshal([]byte(e.ok("canned", "ls", "--json")), &listed); err != nil {
		t.Fatal(err)
	}
	if len(listed) != 2 || listed[0].ID != "rerequest-review-howto" || listed[0].Uses != 1 || listed[0].TextHash != slackwatch.TextHash(cannedText) || listed[1].Uses != 0 {
		t.Fatalf("canned ls --json = %+v", listed)
	}

	// Free text identical to canned text still files a decide approval item.
	sameFile := filepath.Join(e.dir, "same.txt")
	writeFile(t, sameFile, cannedText)
	freeOut := e.ok("post", "--to", cmdPostedLink, "--text-file", sameFile, "--owner", "agent-1", "--purpose", "free copy", "--allow-duplicate")
	if !strings.Contains(freeOut, "pending approval in decide item") {
		t.Errorf("free post output = %q", freeOut)
	}
	if len(e.dec.items) != 1 {
		t.Fatalf("decide items = %d, want 1", len(e.dec.items))
	}

	// No self-service add command.
	if _, _, code := e.run("canned", "add"); code != 2 {
		t.Fatalf("canned add = %d, want 2", code)
	}
}

func TestPostDuplicateRefusedWithExit2AndAllowDuplicate(t *testing.T) {
	e := newDirectEnv(t, "")
	threadLink := "https://acme.slack.com/archives/C0123/p1700000050000001"

	// 1. Submit first draft to threadLink.
	out := e.ok("post", "--to", threadLink, "--text-file", e.textFile, "--owner", "agent-1", "--purpose", "first")
	if !strings.Contains(out, "outbox 1") {
		t.Fatalf("post = %q", out)
	}

	// 2. Duplicate while pending refuses with exit 2 and names id & state.
	stdout, stderr, code := e.run("post", "--to", threadLink, "--text-file", e.textFile, "--owner", "agent-1", "--purpose", "dup")
	if code != 2 || stdout != "" {
		t.Fatalf("pending dup: code=%d stdout=%q stderr=%q, want exit 2", code, stdout, stderr)
	}
	for _, want := range []string{"outbox 1", "pending", "--allow-duplicate"} {
		if !strings.Contains(stderr, want) {
			t.Errorf("pending dup stderr = %q, want %q", stderr, want)
		}
	}

	// 3. Approve and post outbox 1; duplicate while posted refuses with exit 2 and names permalink.
	e.dec.answerPost("D-1")
	e.ok("outbox", "poke", "D-1")
	e.ok("outbox", "poke", "D-1")
	r1 := e.record()
	if r1.State != slackwatch.OutboxPosted || r1.Permalink == "" {
		t.Fatalf("r1 = %+v, want posted with permalink", r1)
	}
	_, stderr, code = e.run("post", "--to", threadLink, "--text-file", e.textFile, "--owner", "agent-1", "--purpose", "dup posted")
	if code != 2 {
		t.Fatalf("posted dup: code=%d stderr=%q, want exit 2", code, stderr)
	}
	for _, want := range []string{"outbox 1", "posted", r1.Permalink} {
		if !strings.Contains(stderr, want) {
			t.Errorf("posted dup stderr = %q, want %q", stderr, want)
		}
	}

	// 4. --allow-duplicate overrides submit and pre-post check and posts cleanly.
	out = e.ok("post", "--allow-duplicate", "--to", threadLink, "--text-file", e.textFile, "--owner", "agent-1", "--purpose", "repost")
	if !strings.Contains(out, "outbox 2") {
		t.Fatalf("allow-duplicate post = %q", out)
	}
	showText, r2 := e.show("2")
	if !r2.AllowDuplicate || !strings.Contains(showText, "allow-duplicate: true") {
		t.Errorf("show 2 = %q %+v, want allow-duplicate", showText, r2)
	}
	e.dec.answerPost("D-2")
	e.ok("outbox", "poke", "D-2")
	e.ok("outbox", "poke", "D-2")
	if _, r2 = e.show("2"); r2.State != slackwatch.OutboxPosted || len(e.posts) != 2 {
		t.Fatalf("r2 = %+v posts=%d, want posted with 2 posts", r2, len(e.posts))
	}

	// 5. Cancelled record does not block resubmission.
	e.ok("post", "--to", "C0123", "--text-file", e.textFile, "--owner", "agent-1", "--purpose", "will cancel")
	e.ok("outbox", "cancel", "3", "never mind")
	out = e.ok("post", "--to", "C0123", "--text-file", e.textFile, "--owner", "agent-1", "--purpose", "after cancel")
	if !strings.Contains(out, "outbox 4") {
		t.Fatalf("after cancel post = %q", out)
	}
}

func runCLIWithStdin(cfg, stdin string, args ...string) (string, string, int) {
	var stdout, stderr bytes.Buffer
	code := runWithStdin(append([]string{"--config", cfg}, args...), strings.NewReader(stdin), &stdout, &stderr)
	return stdout.String(), stderr.String(), code
}

func writeExeScript(t *testing.T, path, content string) {
	t.Helper()
	if err := os.WriteFile(path, []byte(content), 0o700); err != nil { //nolint:gosec // G306: test helper script must be executable.
		t.Fatal(err)
	}
}

func setupSubprocessHubEnv(t *testing.T) (hubEnv *postEnv, decideDir, transportScript, ownerScript string) {
	t.Helper()
	hubEnv = newDirectEnv(t, "")
	// Restore the real DecideCLI runner so both the hub subprocess and in-process
	// hub Poll share decideDir on disk.
	newDecider = func(cfg slackwatch.Config) slackwatch.Decider {
		return slackwatch.DecideCLI{
			Run:        slackwatch.ExecDecide(cfg.DecideArgv()),
			Owner:      cfg.Post.DecideOwnerOrDefault(),
			NotifyPane: cfg.Post.DecideNotifyPane,
		}
	}
	exe, err := os.Executable()
	if err != nil {
		t.Fatal(err)
	}
	decideDir = filepath.Join(hubEnv.dir, "decide-items")
	if err := os.MkdirAll(decideDir, 0o750); err != nil {
		t.Fatal(err)
	}
	decideScript := filepath.Join(hubEnv.dir, "fake-decide.sh")
	writeExeScript(t, decideScript, fmt.Sprintf("#!/bin/sh\nunset SLACKWATCH_TEST_CLI SLACKWATCH_TEST_SLACK_URL\nexport SLACKWATCH_TEST_DECIDE_DIR=%q\nexec %q \"$@\"\n", decideDir, exe))

	hubOwnerScript := filepath.Join(hubEnv.dir, "hub-owner.sh")
	writeExeScript(t, hubOwnerScript, "#!/bin/sh\nprintf 'hub-only-agent\\n'\n")

	ownerScript = filepath.Join(hubEnv.dir, "sat-owner.sh")
	writeExeScript(t, ownerScript, "#!/bin/sh\nprintf 'sat-agent\\n'\n")

	hubEnv.putConfig("decideCommand", []string{decideScript})
	hubEnv.putConfig("ownerCheckCommand", hubOwnerScript)

	transportScript = filepath.Join(hubEnv.dir, "hub-transport.sh")
	writeExeScript(t, transportScript, fmt.Sprintf(
		"#!/bin/sh\nexport SLACKWATCH_TEST_CLI=1\nexport SLACKWATCH_TEST_SLACK_URL=%q\nexec %q --config %q \"$@\"\n",
		slackAPIURL, exe, hubEnv.cfg,
	))
	return hubEnv, decideDir, transportScript, ownerScript
}

func TestPostStdinAndSHA256Flag(t *testing.T) {
	e := newDirectEnv(t, "")
	const rawText = "Exact stdin draft &\n  with indent  \n"
	wantHash := slackwatch.TextHash(rawText)

	// Mutual exclusions and missing inputs fail with exit 2.
	for _, tc := range []struct {
		name string
		args []string
	}{
		{"text-file and stdin", []string{"post", "--to", "C0123", "--text-file", e.textFile, "--stdin", "--owner", "agent-1", "--purpose", "p"}},
		{"canned and sha256", []string{"post", "--canned", "x", "--sha256", wantHash, "--to", cmdPostedLink, "--owner", "agent-1", "--purpose", "p"}},
		{"forwarded and to", []string{"post", "--forwarded", "--to", "C0123"}},
	} {
		if _, _, code := runCLIWithStdin(e.cfg, rawText, tc.args...); code != 2 {
			t.Errorf("%s: code = %d, want 2", tc.name, code)
		}
	}

	// Mismatched --sha256 fails with exit 2 without creating a record.
	if _, errOut, code := runCLIWithStdin(e.cfg, rawText,
		"post", "--to", "C0123", "--stdin", "--sha256", "0000", "--owner", "agent-1", "--purpose", "bad hash"); code != 2 || !strings.Contains(errOut, "sha256 mismatch") {
		t.Fatalf("bad sha256 = %d stderr=%q, want exit 2 + sha256 mismatch", code, errOut)
	}
	if ls := e.ok("outbox", "ls", "--json"); ls != "[]\n" {
		t.Fatalf("bad sha256 left local records: %s", ls)
	}

	// Matching --sha256 with --stdin stores the exact bytes verbatim.
	out, errOut, code := runCLIWithStdin(e.cfg, rawText,
		"post", "--to", "C0123", "--stdin", "--sha256", strings.ToUpper(wantHash), "--owner", "agent-1", "--purpose", "exact stdin", "--json")
	if code != 0 {
		t.Fatalf("stdin post failed: code=%d stderr=%q", code, errOut)
	}
	var r slackwatch.OutboxRecord
	if err := json.Unmarshal([]byte(out), &r); err != nil {
		t.Fatalf("decode %q: %v", out, err)
	}
	if r.Text != rawText || r.TextHash != wantHash {
		t.Errorf("stored = (%q, %q), want (%q, %q)", r.Text, r.TextHash, rawText, wantHash)
	}
}

func TestSatelliteHubEndToEndWorkflow(t *testing.T) {
	hubEnv, decideDir, transportScript, satOwnerScript := setupSubprocessHubEnv(t)
	addCannedConfig(t, hubEnv.cfg, []map[string]string{
		{"id": "ack-note", "scope": "thread-reply-only", "text": "Canned reply text."},
	})

	satDir := t.TempDir()
	satDB := filepath.Join(satDir, "sat.db")
	satCfg := filepath.Join(satDir, "sat-config.json")
	satJSON, err := json.Marshal(map[string]any{
		"dbPath":            satDB,
		"ownerCheckCommand": satOwnerScript,
		"post": map[string]any{
			"mode":       "hub",
			"hubCommand": []string{transportScript},
		},
	})
	if err != nil {
		t.Fatal(err)
	}
	writeFile(t, satCfg, string(satJSON))

	// Satellite verifies --owner locally against satOwnerScript (different from hub's ownerCheckCommand).
	if _, errOut, code := runCLIWithStdin(satCfg, "hello",
		"post", "--to", "C0123", "--stdin", "--owner", "wrong-agent", "--purpose", "bad owner"); code != 2 || !strings.Contains(errOut, "sat-agent") {
		t.Fatalf("bad satellite owner = %d stderr=%q, want exit 2 naming sat-agent", code, errOut)
	}

	const rawText = "Satellite draft & <exact> bytes\nLine 2  \n"
	threadTarget := "https://acme.slack.com/archives/C0123/p1700000050000001"
	out, errOut, code := runCLIWithStdin(satCfg, rawText,
		"post", "--to", threadTarget, "--stdin", "--sha256", slackwatch.TextHash(rawText),
		"--owner", "sat-agent", "--purpose", "hub workflow", "--ref", "#1297")
	if code != 0 {
		t.Fatalf("satellite post failed: code=%d stderr=%q", code, errOut)
	}
	if strings.TrimSpace(out) != "outbox 1 pending approval in decide item D-1" {
		t.Fatalf("satellite post stdout = %q, want hub outbox 1 / D-1", out)
	}
	// Satellite has no write token and never creates or touches a local outbox database.
	if _, statErr := os.Stat(satDB); !errors.Is(statErr, os.ErrNotExist) {
		t.Fatalf("satellite created local db %s unexpectedly: %v", satDB, statErr)
	}

	// Verify ONE decide item was filed on the hub with exact text and hash.
	dRec, err := readFakeDecideRecord(decideDir, "D-1")
	if err != nil {
		t.Fatalf("read hub decide D-1: %v", err)
	}
	if dRec.Verbatim != rawText || !strings.Contains(dRec.Messages[0].Text, slackwatch.TextHash(rawText)[:8]) || !strings.Contains(dRec.Messages[0].Text, "Requested by: sat-agent") {
		t.Fatalf("decide item = %+v", dRec)
	}

	// Duplicate submitted from satellite is refused by hub with exit 2 and names hub outbox 1.
	dupOut, dupErr, dupCode := runCLIWithStdin(satCfg, rawText,
		"post", "--to", threadTarget, "--stdin", "--owner", "sat-agent", "--purpose", "duplicate")
	if dupCode != 2 || dupOut != "" || !strings.Contains(dupErr, "outbox 1") || !strings.Contains(dupErr, "pending") {
		t.Fatalf("satellite duplicate: code=%d stdout=%q stderr=%q, want exit 2 naming outbox 1 pending", dupCode, dupOut, dupErr)
	}

	// Human approves via decide UI on the hub.
	dRec.State = "answered"
	dRec.Answer = &slackwatch.DecideAnswer{Value: "yes", Key: "yes", AnsweredBy: "human", Via: "ui"}
	dRec.Messages = append(dRec.Messages, slackwatch.DecideMessage{
		Author: "human", Text: "yes: Post as written", OptionKey: "yes", Via: "ui",
	})
	if err := writeFakeDecideRecord(decideDir, dRec); err != nil {
		t.Fatal(err)
	}

	// Hub daemon polls and posts verbatim without any agent hop.
	hubCfg, hubStore, err := openStore(hubEnv.cfg)
	if err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { hubStore.Close() })
	ob := newOutbox(hubEnv.cfg, hubCfg, hubStore, discardLogger(), nil)
	if err := ob.Poll(context.Background()); err != nil {
		t.Fatalf("hub Poll: %v", err)
	}

	if len(hubEnv.posts) != 1 || hubEnv.posts[0].Get("text") != rawText+"\n\n"+cmdFooter ||
		hubEnv.posts[0].Get("channel") != "C0123" || hubEnv.posts[0].Get("thread_ts") != "1700000050.000001" {
		t.Fatalf("hub chat.postMessage = %v", hubEnv.posts)
	}
	hubRec := hubEnv.record()
	if hubRec.State != slackwatch.OutboxPosted || hubRec.WatchID == 0 || hubRec.Permalink == "" || !hubRec.DecideClosed {
		t.Fatalf("hub record = %+v", hubRec)
	}
	w, err := hubStore.FindWatch(slackwatch.PostRef{WatchID: hubRec.WatchID})
	if err != nil {
		t.Fatal(err)
	}
	if w.Owner != "sat-agent" || w.Source != slackwatch.SourceOutbox || w.Purpose != "hub workflow" ||
		len(w.Refs) != 1 || w.Refs[0] != "#1297" || w.State != slackwatch.StateOpen {
		t.Errorf("hub watch = %+v", w)
	}
	closedDecide, err := readFakeDecideRecord(decideDir, "D-1")
	if err != nil {
		t.Fatal(err)
	}
	if closedDecide.State != "done" || !strings.Contains(closedDecide.Outcome, hubRec.Permalink) {
		t.Errorf("closed decide = %+v", closedDecide)
	}
	notes := hubEnv.notes()
	if !strings.Contains(notes, "outbox-posted sat-agent") || !strings.Contains(notes, hubRec.Permalink) {
		t.Errorf("notes missing informational outbox-posted for sat-agent:\n%s", notes)
	}
	if strings.Contains(notes, "outbox-ready") || strings.Contains(notes, "approved post ready:") {
		t.Errorf("hub sent an agent handoff request unexpectedly:\n%s", notes)
	}

	// --owner-unchecked from satellite preserves ownerUnchecked on the hub record and decide prompt.
	uncheckedOut, uncheckedErr, code := runCLIWithStdin(satCfg, "Unchecked draft text.",
		"post", "--to", "C0123", "--stdin", "--owner", "external-owner", "--owner-unchecked", "--purpose", "unchecked", "--json")
	if code != 0 {
		t.Fatalf("unchecked satellite post = %d stderr=%q", code, uncheckedErr)
	}
	var uncheckedRec slackwatch.OutboxRecord
	if err := json.Unmarshal([]byte(uncheckedOut), &uncheckedRec); err != nil {
		t.Fatal(err)
	}
	if !uncheckedRec.OwnerUnchecked || uncheckedRec.Owner != "external-owner" {
		t.Errorf("uncheckedRec = %+v", uncheckedRec)
	}
	dRec2, err := readFakeDecideRecord(decideDir, uncheckedRec.DecideID)
	if err != nil {
		t.Fatal(err)
	}
	if !strings.Contains(dRec2.Messages[0].Text, "Requested by: external-owner (unchecked)") {
		t.Errorf("decide question missing unchecked marker:\n%s", dRec2.Messages[0].Text)
	}

	// --canned forwarded from satellite uses hub's canned config.
	cannedOut, cannedErr, code := runCLIWithStdin(satCfg, "",
		"post", "--to", cmdPostedLink, "--canned", "ack-note", "--owner", "sat-agent", "--purpose", "canned over hub", "--json")
	if code != 0 {
		t.Fatalf("canned satellite post = %d stderr=%q", code, cannedErr)
	}
	var cannedRec slackwatch.OutboxRecord
	if err := json.Unmarshal([]byte(cannedOut), &cannedRec); err != nil {
		t.Fatal(err)
	}
	if cannedRec.State != slackwatch.OutboxPosted || cannedRec.CannedID != "ack-note" {
		t.Errorf("cannedRec = %+v", cannedRec)
	}

	// startOutbox in hub mode must not start a local outbox poller or touch decide.
	satCfgLoaded, satStore, err := openStore(satCfg)
	if err != nil {
		t.Fatal(err)
	}
	defer satStore.Close()
	polled := false
	ctx, cancel := context.WithCancel(context.Background())
	startOutbox(ctx, satCfg, satCfgLoaded, satStore, discardLogger(), func(error) { polled = true })
	cancel()
	if polled {
		t.Error("startOutbox polled in hub mode")
	}
}

func TestSatelliteHubFailuresAndIntegrity(t *testing.T) {
	hubEnv, _, transportScript, ownerScript := setupSubprocessHubEnv(t)

	// 1. Tampered transport script modifies text without updating sha256: hub refuses with exit 2.
	tamperScript := filepath.Join(t.TempDir(), "tamper-hub.sh")
	writeExeScript(t, tamperScript, fmt.Sprintf(
		"#!/bin/sh\nsed 's/Original/Tampered/' | %q \"$@\"\n",
		transportScript,
	))
	satDir := t.TempDir()
	satDB := filepath.Join(satDir, "sat.db")
	satCfg := filepath.Join(satDir, "sat-config.json")
	writeFile(t, satCfg, fmt.Sprintf(`{"dbPath":%q,"ownerCheckCommand":%q,"post":{"mode":"hub","hubCommand":[%q]}}`, satDB, ownerScript, tamperScript))
	if out, errOut, code := runCLIWithStdin(satCfg, "Original text",
		"post", "--to", "C0123", "--stdin", "--owner", "sat-agent", "--purpose", "tamper"); code != 2 || out != "" || !strings.Contains(errOut, "sha256 mismatch") {
		t.Fatalf("tampered transport: code=%d out=%q err=%q, want exit 2 + sha256 mismatch", code, out, errOut)
	}
	if _, err := os.Stat(satDB); !errors.Is(err, os.ErrNotExist) {
		t.Fatalf("tampered refusal touched local sat.db: %v", err)
	}
	if ls := hubEnv.ok("outbox", "ls", "--json"); ls != "[]\n" {
		t.Fatalf("tampered draft stored on hub: %s", ls)
	}

	// 2. Unreachable / failing hub transport fails non-zero and NEVER falls back to local outbox.
	for _, tc := range []struct {
		name string
		cmd  []string
	}{
		{"missing executable", []string{filepath.Join(satDir, "no-such-ssh")}},
		{"failing transport", []string{"/bin/sh", "-c", "echo 'ssh: connect failed' >&2; exit 255"}},
	} {
		t.Run(tc.name, func(t *testing.T) {
			cfgPath := filepath.Join(t.TempDir(), "sat.json")
			dbPath := filepath.Join(t.TempDir(), "sat.db")
			body, err := json.Marshal(map[string]any{
				"dbPath":            dbPath,
				"ownerCheckCommand": ownerScript,
				"post":              map[string]any{"mode": "hub", "hubCommand": tc.cmd},
			})
			if err != nil {
				t.Fatal(err)
			}
			writeFile(t, cfgPath, string(body))
			out, _, code := runCLIWithStdin(cfgPath, "Important message",
				"post", "--to", "C0123", "--stdin", "--owner", "sat-agent", "--purpose", "unreachable")
			if code == 0 || out != "" {
				t.Fatalf("%s: code=%d out=%q, want non-zero with empty stdout", tc.name, code, out)
			}
			if _, err := os.Stat(dbPath); !errors.Is(err, os.ErrNotExist) {
				t.Fatalf("%s: created local db %s instead of refusing", tc.name, dbPath)
			}
		})
	}

	// 3. Satellite in hub mode refuses forwarding loops (--forwarded) and `pin`.
	loopCfg := filepath.Join(t.TempDir(), "hub-sat.json")
	writeFile(t, loopCfg, fmt.Sprintf(`{"dbPath":%q,"post":{"mode":"hub","hubCommand":[%q]}}`, filepath.Join(t.TempDir(), "sat.db"), transportScript))
	forwardedJSON := fmt.Sprintf(`{"to":"C0123","text":"hi","sha256":%q,"owner":"sat-agent","purpose":"loop"}`, slackwatch.TextHash("hi"))
	if _, errOut, code := runCLIWithStdin(loopCfg, forwardedJSON, "post", "--forwarded", "--json"); code == 0 || !strings.Contains(errOut, "hub") {
		t.Fatalf("forwarded into hub mode: code=%d stderr=%q", code, errOut)
	}
	if _, errOut, code := runCLIWithStdin(loopCfg, "", "pin"); code == 0 || !strings.Contains(errOut, "hub mode") {
		t.Fatalf("pin in hub mode: code=%d stderr=%q", code, errOut)
	}
}

func TestPostPlainAtGuardAndOverride(t *testing.T) {
	e := newDirectEnv(t, "")
	if _, errOut, code := runCLIWithStdin(e.cfg, "Hi @First Last, please review",
		"post", "--to", "C0123", "--stdin", "--owner", "agent-1", "--purpose", "mention guard"); code != 2 ||
		!strings.Contains(errOut, "@First Last") || !strings.Contains(errOut, "--allow-plain-at") {
		t.Fatalf("plain-@ refuse = %d stderr=%q, want exit 2 naming @First Last and --allow-plain-at", code, errOut)
	}
	if ls := e.ok("outbox", "ls", "--json"); ls != "[]\n" {
		t.Fatalf("refused draft stored in outbox: %s", ls)
	}

	// --allow-plain-at overrides the refusal.
	out, errOut, code := runCLIWithStdin(e.cfg, "Hi @First Last, please review",
		"post", "--to", "C0123", "--stdin", "--allow-plain-at", "--owner", "agent-1", "--purpose", "override", "--json")
	if code != 0 {
		t.Fatalf("override failed: code=%d stderr=%q", code, errOut)
	}
	var rec slackwatch.OutboxRecord
	if err := json.Unmarshal([]byte(out), &rec); err != nil {
		t.Fatal(err)
	}
	if rec.Text != "Hi @First Last, please review" {
		t.Errorf("stored text = %q", rec.Text)
	}

	// Emails and @here/@channel pass without --allow-plain-at.
	if _, errOut, code := runCLIWithStdin(e.cfg, "Notify @here and @channel or email alice@Example.com",
		"post", "--to", "C0123", "--stdin", "--owner", "agent-1", "--purpose", "safe mentions"); code != 0 {
		t.Fatalf("safe @ text failed: code=%d stderr=%q", code, errOut)
	}

	// post.plainAt = "warn" prints warning to stderr and continues.
	e.putConfig("post", map[string]any{
		"mode":           "direct",
		"expectUser":     cmdExpectUser,
		"pinSalt":        "s4lt",
		"tokenPin":       slackwatch.Pin("s4lt", cmdWriteToken),
		"writeTokenFile": e.tokenFile,
		"footer":         cmdFooter,
		"plainAt":        "warn",
	})
	out, errOut, code = runCLIWithStdin(e.cfg, "Ping @Bob Builder",
		"post", "--to", "C0123", "--stdin", "--owner", "agent-1", "--purpose", "warn mode")
	if code != 0 || !strings.Contains(out, "outbox ") || !strings.Contains(errOut, "@Bob Builder") {
		t.Fatalf("warn mode = %d out=%q err=%q, want exit 0 + @Bob Builder warning", code, out, errOut)
	}

	// --forwarded cannot combine with --allow-plain-at.
	if _, _, code := runCLIWithStdin(e.cfg, `{}`, "post", "--forwarded", "--allow-plain-at"); code != 2 {
		t.Fatalf("--forwarded --allow-plain-at exit = %d, want 2", code)
	}
}

func TestPostPreviewAndResolveMentionsCLI(t *testing.T) {
	e := newDirectEnv(t, "")
	e.userInfos = map[string]slackwatch.NamedUser{
		"U123": {ID: "U123", Name: "Alice", Display: "Alice"},
	}

	// 1. <@U123> passes, preview shows @Alice (U123), hash is over raw text.
	const rawMention = "Hello <@U123>, please check."
	out, errOut, code := runCLIWithStdin(e.cfg, rawMention,
		"post", "--to", "C0123", "--stdin", "--owner", "agent-1", "--purpose", "real mention", "--json")
	if code != 0 {
		t.Fatalf("real mention post = %d stderr=%q", code, errOut)
	}
	var rec slackwatch.OutboxRecord
	if err := json.Unmarshal([]byte(out), &rec); err != nil {
		t.Fatal(err)
	}
	if rec.Text != rawMention || rec.TextHash != slackwatch.TextHash(rawMention) {
		t.Errorf("stored = (%q, %q), want raw (%q, %q)", rec.Text, rec.TextHash, rawMention, slackwatch.TextHash(rawMention))
	}
	if got := e.dec.verbatims[rec.DecideID]; got != "Hello @Alice (U123), please check." {
		t.Errorf("preview = %q, want @Alice (U123)", got)
	}

	// 2. With resolveMentions: true and users:read, @First Last becomes <@U123>.
	e.usersBody = usersListBody(`{"id":"U123","name":"alice","real_name":"First Last","profile":{"display_name":"Alice"}}`)
	e.putConfig("post", map[string]any{
		"mode":            "direct",
		"expectUser":      cmdExpectUser,
		"pinSalt":         "s4lt",
		"tokenPin":        slackwatch.Pin("s4lt", cmdWriteToken),
		"writeTokenFile":  e.tokenFile,
		"footer":          cmdFooter,
		"resolveMentions": true,
		"plainAt":         "warn",
	})
	out, errOut, code = runCLIWithStdin(e.cfg, "Check with @First Last",
		"post", "--to", "C0123", "--stdin", "--owner", "agent-1", "--purpose", "resolve mention", "--json")
	if code != 0 {
		t.Fatalf("resolve mention post = %d stderr=%q", code, errOut)
	}
	if err := json.Unmarshal([]byte(out), &rec); err != nil {
		t.Fatal(err)
	}
	const wantResolved = "Check with <@U123>"
	if rec.Text != wantResolved || rec.TextHash != slackwatch.TextHash(wantResolved) {
		t.Errorf("resolved stored = (%q, %q), want (%q, %q)", rec.Text, rec.TextHash, wantResolved, slackwatch.TextHash(wantResolved))
	}
	if got := e.dec.verbatims[rec.DecideID]; got != "Check with @Alice (U123)" {
		t.Errorf("resolved preview = %q, want @Alice (U123)", got)
	}

	// 3. Without users:read (missing_scope), uncached @Other Name stays as is and warning applies.
	e.usersBody = `{"ok":false,"error":"missing_scope"}`
	out, errOut, code = runCLIWithStdin(e.cfg, "Check with @Other Name",
		"post", "--to", "C0123", "--stdin", "--owner", "agent-1", "--purpose", "missing scope", "--json")
	if code != 0 {
		t.Fatalf("missing scope warn post = %d stderr=%q", code, errOut)
	}
	if err := json.Unmarshal([]byte(out), &rec); err != nil {
		t.Fatal(err)
	}
	if rec.Text != "Check with @Other Name" {
		t.Errorf("missing scope text = %q, want unchanged", rec.Text)
	}
	if !strings.Contains(errOut, "@Other Name") {
		t.Errorf("stderr = %q, want warning naming @Other Name", errOut)
	}
}

func TestSatelliteHubPlainAtPropagation(t *testing.T) {
	hubEnv, _, transportScript, ownerScript := setupSubprocessHubEnv(t)

	satDir := t.TempDir()
	satDB := filepath.Join(satDir, "sat.db")
	satCfg := filepath.Join(satDir, "sat-config.json")
	satJSON, err := json.Marshal(map[string]any{
		"dbPath":            satDB,
		"ownerCheckCommand": ownerScript,
		"post": map[string]any{
			"mode":       "hub",
			"hubCommand": []string{transportScript},
		},
	})
	if err != nil {
		t.Fatal(err)
	}
	writeFile(t, satCfg, string(satJSON))

	// Plain @First Last is refused by the hub with exit 2 propagated to satellite.
	if _, errOut, code := runCLIWithStdin(satCfg, "Hi @First Last",
		"post", "--to", "C0123", "--stdin", "--owner", "sat-agent", "--purpose", "plain at"); code != 2 ||
		!strings.Contains(errOut, "@First Last") || !strings.Contains(errOut, "--allow-plain-at") {
		t.Fatalf("hub plain-@ refuse = %d stderr=%q, want exit 2", code, errOut)
	}
	if ls := hubEnv.ok("outbox", "ls", "--json"); ls != "[]\n" {
		t.Fatalf("hub stored refused draft: %s", ls)
	}

	// --allow-plain-at propagates from satellite to hub.
	out, errOut, code := runCLIWithStdin(satCfg, "Hi @First Last",
		"post", "--to", "C0123", "--stdin", "--allow-plain-at", "--owner", "sat-agent", "--purpose", "allow plain at")
	if code != 0 || !strings.Contains(out, "outbox 1") {
		t.Fatalf("hub --allow-plain-at = %d out=%q stderr=%q", code, out, errOut)
	}
}
