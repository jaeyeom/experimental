package slackwatch

import (
	"bytes"
	"context"
	"errors"
	"fmt"
	"log/slog"
	"os"
	"path/filepath"
	"regexp"
	"strings"
	"testing"
	"time"

	"github.com/chorong-sh/chorong/decide"
	outboxpkg "github.com/jaeyeom/experimental/devtools/pkg/outbox"
)

// fakeDecider is an in-memory decide ledger.
type fakeDecider struct {
	items         map[string]*DecideItem
	questions     map[string]string
	verbatims     map[string]string
	owners        map[string]string
	outcomes      map[string]string
	replies       []string
	optionReplies []string
	// log is every reply, options reply, and done call in order, as
	// "reply: text", "options: text", or "done: outcome".
	log []string
	// at is the time of the human messages answer adds.
	at                  time.Time
	dropRestoredOptions bool
	askErr              error
	replyErr            error
	doneErr             error
	next                int
}

func newFakeDecider() *fakeDecider {
	return &fakeDecider{items: map[string]*DecideItem{}, questions: map[string]string{}, verbatims: map[string]string{}, owners: map[string]string{}, outcomes: map[string]string{}}
}

func (d *fakeDecider) Ask(_ context.Context, owner, question, verbatim string) (string, error) {
	if d.askErr != nil {
		return "", d.askErr
	}
	if err := decide.CheckShape(question, decide.Config{}.ShapeLimits()); err != nil {
		return "", fmt.Errorf("decide shape: %w", err)
	}
	d.next++
	id := fmt.Sprintf("D-%d", d.next)
	d.items[id] = &DecideItem{
		ID: id, State: "open",
		Options: []DecideOption{
			{Key: decideKeyPost, Label: "Post as written", Recommended: true},
			{Key: decideKeyDrop, Label: "Don't post"},
		},
		Messages: []DecideMessage{{Author: owner, Text: question}},
	}
	d.questions[id] = question
	d.verbatims[id] = verbatim
	d.owners[id] = owner
	return id, nil
}

func (d *fakeDecider) Show(_ context.Context, id string) (DecideItem, error) {
	it, ok := d.items[id]
	if !ok {
		return DecideItem{}, errors.New("no such item")
	}
	return *it, nil
}

func (d *fakeDecider) Reply(_ context.Context, id, text string) error {
	if d.replyErr != nil {
		return d.replyErr
	}
	if err := decide.CheckShape(text, decide.Config{}.ShapeLimits()); err != nil {
		return fmt.Errorf("decide shape: %w", err)
	}
	it, ok := d.items[id]
	if !ok {
		return errors.New("no such item")
	}
	it.State = "open"
	it.Messages = append(it.Messages, DecideMessage{Author: d.owners[id], Text: text, By: "slackwatch"})
	d.replies = append(d.replies, text)
	d.log = append(d.log, "reply: "+text)
	return nil
}

func (d *fakeDecider) ReplyOptions(_ context.Context, id, text, _ string) error {
	if err := decide.CheckShape(text, decide.Config{}.ShapeLimits()); err != nil {
		return fmt.Errorf("decide shape: %w", err)
	}
	it, ok := d.items[id]
	if !ok {
		return errors.New("no such item")
	}
	d.optionReplies = append(d.optionReplies, text)
	d.log = append(d.log, "options: "+text)
	if !d.dropRestoredOptions {
		it.Options = []DecideOption{
			{Key: decideKeyPost, Label: "Post as written", Recommended: true},
			{Key: decideKeyDrop, Label: "Don't post"},
		}
	}
	it.Messages = append(it.Messages, DecideMessage{Author: d.owners[id], Text: text, By: "slackwatch"})
	return nil
}

func (d *fakeDecider) Done(_ context.Context, id, outcome string) error {
	if d.doneErr != nil {
		return d.doneErr
	}
	if err := decide.CheckShape(outcome, decide.Config{}.ShapeLimits()); err != nil {
		return fmt.Errorf("decide shape: %w", err)
	}
	it, ok := d.items[id]
	if !ok {
		return errors.New("no such item")
	}
	if it.State == "done" {
		return errors.New("already done")
	}
	it.State = "done"
	d.outcomes[id] = outcome
	d.log = append(d.log, "done: "+outcome)
	return nil
}

func (d *fakeDecider) DoneQuiet(_ context.Context, id, outcome string) error {
	if d.doneErr != nil {
		return d.doneErr
	}
	if outcome != "" {
		if err := decide.CheckShape(outcome, decide.Config{}.ShapeLimits()); err != nil {
			return fmt.Errorf("decide shape: %w", err)
		}
	}
	it, ok := d.items[id]
	if !ok {
		return errors.New("no such item")
	}
	if it.State == "done" {
		return errors.New("already done")
	}
	it.State = "done"
	d.outcomes[id] = outcome
	d.log = append(d.log, "done-quiet: "+outcome)
	return nil
}

// answer records a as decide answer and compose do: the item becomes
// answered and the thread gets a's message. An answer by anyone but
// human is a message sent with by.
func (d *fakeDecider) answer(id string, a DecideAnswer) {
	it := d.items[id]
	it.State = "answered"
	it.Answer = &a
	m := DecideMessage{Author: "human", Text: a.Value, OptionKey: a.Key, Via: a.Via, Time: d.at}
	if a.AnsweredBy != "human" {
		m.By = a.AnsweredBy
	}
	it.Messages = append(it.Messages, m)
}

// reply appends an agent reply sent by by, as decide reply does: the
// item reopens and keeps its answer.
func (d *fakeDecider) reply(id, by, text string) {
	it := d.items[id]
	it.State = "open"
	it.Messages = append(it.Messages, DecideMessage{Author: d.owners[id], Text: text, By: by})
}

// fakeWriter is a Slack write API.
type fakeWriter struct {
	user     string
	auths    int
	attempts int
	posts    []fakePost
	err      error
	errFor   map[string]error
}

type fakePost struct{ token, channel, thread, text string }

// postedBody is the direct-mode body: the approved text, a blank line,
// and the footer.
func postedBody() string { return approvedText + "\n\n" + footerText }

func (w *fakeWriter) AuthTest(_ context.Context, _ string) (AuthInfo, error) {
	w.auths++
	return AuthInfo{UserID: w.user, URL: "https://x.slack.com/"}, nil
}

func (w *fakeWriter) PostMessage(_ context.Context, token, channel, thread, text string) (string, string, error) {
	w.attempts++
	if w.err != nil {
		return "", "", w.err
	}
	if err := w.errFor[channel]; err != nil {
		return "", "", err
	}
	w.posts = append(w.posts, fakePost{token, channel, thread, text})
	return channel, fmt.Sprintf("1700000100.%06d", len(w.posts)), nil
}

// fakeReader returns one canned message and a canned recent history.
type fakeReader struct {
	msg         Message
	err         error // Message returns err when set
	calls       int
	recent      []Message
	recentErr   error
	recentFail  int // recentErr applies this many times; 0 means every call
	recentCalls int
	oldest      string
}

func (r *fakeReader) Message(_ context.Context, channel, ts, _ string) (Message, error) {
	r.calls++
	if r.err != nil {
		return Message{}, r.err
	}
	m := r.msg
	m.Channel, m.TS = channel, ts
	return m, nil
}

func (r *fakeReader) Recent(_ context.Context, channel, threadTS, oldest string) ([]Message, error) {
	r.recentCalls++
	r.oldest = oldest
	if r.recentErr != nil && (r.recentFail == 0 || r.recentCalls <= r.recentFail) {
		return nil, r.recentErr
	}
	out := make([]Message, 0, len(r.recent))
	for _, m := range r.recent {
		m.Channel = channel
		if threadTS != "" {
			m.ThreadTS = threadTS
		}
		out = append(out, m)
	}
	return out, nil
}

const (
	expectUser   = "UPOSTER"
	writeToken   = "xoxp-write"
	footerText   = "_sent by an agent_"
	approvedText = "Deploy is done & <@U5> can check.\nSee <https://example.com|notes>."
)

type outboxFixture struct {
	store  *Store
	dec    *fakeDecider
	rec    *recordingNotifier
	writer *fakeWriter
	reader *fakeReader
	ob     *Outbox
}

func newOutboxFixture(t *testing.T, mode string) *outboxFixture {
	t.Helper()
	s := openTestStore(t)
	if err := s.SetTeamURL("https://x.slack.com/"); err != nil {
		t.Fatal(err)
	}
	tokenFile := filepath.Join(t.TempDir(), "write-token")
	if err := os.WriteFile(tokenFile, []byte(writeToken+"\n"), 0o600); err != nil {
		t.Fatal(err)
	}
	cfg := Config{
		FallbackTarget: "fallback",
		FooterPattern:  Regexp{regexp.MustCompile(`_sent by an agent_`)},
		Post: PostConfig{
			Mode: mode, Agent: "poster", ExpectUser: expectUser,
			PinSalt: "salt", TokenPin: Pin("salt", writeToken),
			WriteTokenFile: tokenFile, Footer: footerText,
		},
	}
	f := &outboxFixture{store: s, dec: newFakeDecider(), rec: &recordingNotifier{}, writer: &fakeWriter{user: expectUser}, reader: &fakeReader{}}
	f.ob = &Outbox{
		Store: s, Config: cfg, Decide: f.dec, Notifier: f.rec, Writer: f.writer, Reader: f.reader,
		Now: testNow, Logger: slog.New(slog.DiscardHandler),
	}
	return f
}

func (f *outboxFixture) submit(t *testing.T) OutboxRecord {
	t.Helper()
	r, err := f.ob.Submit(context.Background(), Draft{
		Channel: "C1", DestName: "#general", Text: approvedText,
		Owner: "agent-1", Purpose: "announce deploy", Refs: []string{"#12"},
	})
	if err != nil {
		t.Fatal(err)
	}
	return r
}

func (f *outboxFixture) get(t *testing.T, id int64) OutboxRecord {
	t.Helper()
	r, err := f.store.GetOutbox(id)
	if err != nil {
		t.Fatal(err)
	}
	return r
}

func (f *outboxFixture) poll(t *testing.T) {
	t.Helper()
	if err := f.ob.Poll(context.Background()); err != nil {
		t.Fatal(err)
	}
}

func (f *outboxFixture) events() []string {
	var out []string
	for _, n := range f.rec.notes {
		out = append(out, n.Event+">"+n.Owner)
	}
	return out
}

var uiPost = DecideAnswer{Value: "yes", Key: "yes", AnsweredBy: "human", Via: "ui"}

func TestSubmitFilesDecideItem(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := f.submit(t)
	if r.State != OutboxPending || r.DecideID != "D-1" || r.TextHash != TextHash(approvedText) {
		t.Fatalf("record = %+v", r)
	}
	if f.dec.owners["D-1"] != DefaultDecideOwner {
		t.Errorf("decide owner = %q", f.dec.owners["D-1"])
	}
	q := f.dec.questions["D-1"]
	for _, want := range []string{"#general", "agent-1", "announce deploy", r.TextHash[:8]} {
		if !strings.Contains(q, want) {
			t.Errorf("question missing %q:\n%s", want, q)
		}
	}
	wantVerb := "Deploy is done & <@U5> can check.\nSee <https://example.com|notes>."
	if f.dec.verbatims["D-1"] != wantVerb {
		t.Errorf("verbatim = %q, want %q", f.dec.verbatims["D-1"], wantVerb)
	}
}

func TestSubmitThreadShowsParentLink(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	_, err := f.ob.Submit(context.Background(), Draft{
		Channel: "C1", ThreadTS: "1700000000.000100", DestName: "#general",
		ParentLink: "https://x.slack.com/archives/C1/p1700000000000100", Text: "hi", Owner: "a", Purpose: "p",
	})
	if err != nil {
		t.Fatal(err)
	}
	if q := f.dec.questions["D-1"]; !strings.Contains(q, "https://x.slack.com/archives/C1/p1700000000000100") {
		t.Errorf("question has no parent link:\n%s", q)
	}
}

func TestSubmitPostingOff(t *testing.T) {
	f := newOutboxFixture(t, "")
	_, err := f.ob.Submit(context.Background(), Draft{Channel: "C1", Text: "hi", Owner: "a", Purpose: "p"})
	if !errors.Is(err, ErrPostingOff) || !strings.Contains(err.Error(), "post.mode") {
		t.Fatalf("err = %v, want posting off naming post.mode", err)
	}
	if len(f.dec.items) != 0 {
		t.Error("decide item filed with posting off")
	}
}

func TestSubmitAskFailureMarksFailed(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	f.dec.askErr = errors.New("decide down")
	_, err := f.ob.Submit(context.Background(), Draft{Channel: "C1", Text: "hi", Owner: "a", Purpose: "p"})
	if err == nil {
		t.Fatal("submit succeeded")
	}
	if r := f.get(t, 1); r.State != OutboxFailed {
		t.Errorf("state = %s, want failed", r.State)
	}
}

func TestAcceptanceHandoffPostsOnce(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := f.submit(t)
	f.poll(t)
	if got := f.get(t, r.ID).State; got != OutboxPending {
		t.Fatalf("unanswered state = %s", got)
	}
	f.dec.answer(r.DecideID, uiPost)
	f.poll(t)
	f.poll(t)
	if err := f.ob.Poke(context.Background(), r.DecideID); err != nil {
		t.Fatal(err)
	}
	if got := f.get(t, r.ID).State; got != OutboxAwaitingHandoff {
		t.Fatalf("state = %s, want awaiting-handoff", got)
	}
	if got := f.events(); len(got) != 1 || got[0] != EventOutboxReady+">poster" {
		t.Fatalf("events = %v, want one ready to poster", got)
	}
	if msg := f.rec.notes[0].Message; msg != fmt.Sprintf("approved post ready: %d", r.ID) {
		t.Errorf("message = %q", msg)
	}
}

func TestAcceptanceDirectPostsOnceWithFooter(t *testing.T) {
	f := newOutboxFixture(t, PostModeDirect)
	r := f.submit(t)
	f.dec.answer(r.DecideID, uiPost)
	f.poll(t)
	// A second answer to the same item does not post again.
	f.dec.items[r.DecideID].State = "answered"
	f.poll(t)
	if err := f.ob.Poke(context.Background(), r.DecideID); err != nil {
		t.Fatal(err)
	}
	if len(f.writer.posts) != 1 {
		t.Fatalf("posts = %+v, want one", f.writer.posts)
	}
	p := f.writer.posts[0]
	if p.token != writeToken || p.channel != "C1" || p.text != approvedText+"\n\n"+footerText {
		t.Errorf("post = %+v", p)
	}
	got := f.get(t, r.ID)
	if got.State != OutboxPosted || got.WatchID == 0 || got.Permalink == "" {
		t.Fatalf("record = %+v", got)
	}
	w, err := f.store.FindWatch(PostRef{WatchID: got.WatchID})
	if err != nil {
		t.Fatal(err)
	}
	if w.Owner != "agent-1" || w.Source != SourceOutbox || w.Purpose != "announce deploy" || w.State != StateOpen {
		t.Errorf("watch = %+v", w)
	}
	wantOutcome := "Posted to #general.\n\n- " + got.Permalink
	if f.dec.outcomes[r.DecideID] != wantOutcome {
		t.Errorf("decide outcome = %q, want %q", f.dec.outcomes[r.DecideID], wantOutcome)
	}
}

func TestAcceptanceRefusals(t *testing.T) {
	for _, tc := range []struct {
		name   string
		answer DecideAnswer
		tamper bool
		state  string
		events []string
	}{
		{
			"via cli",
			DecideAnswer{Value: "yes", Key: "yes", AnsweredBy: "human", Via: "cli"},
			false, OutboxRejected,
			[]string{EventOutboxRejected + ">agent-1", EventOutboxRejected + ">"},
		},
		{
			"missing via",
			DecideAnswer{Value: "yes", Key: "yes", AnsweredBy: "human"},
			false, OutboxRejected,
			[]string{EventOutboxRejected + ">agent-1", EventOutboxRejected + ">"},
		},
		{
			"free text",
			DecideAnswer{Value: "say tomorrow instead", AnsweredBy: "human", Via: "ui"},
			false, OutboxNeedsRedraft,
			[]string{EventOutboxRedraft + ">agent-1"},
		},
		{
			"free text post",
			DecideAnswer{Value: "post it", AnsweredBy: "human", Via: "ui"},
			false, OutboxNeedsRedraft,
			[]string{EventOutboxRedraft + ">agent-1"},
		},
		{
			"drop",
			DecideAnswer{Value: "no", Key: "no", AnsweredBy: "human", Via: "ui"},
			false, OutboxDropped,
			[]string{EventOutboxDropped + ">agent-1"},
		},
		{
			"changed hash", uiPost, true, OutboxRejected,
			[]string{EventOutboxRejected + ">agent-1", EventOutboxRejected + ">"},
		},
	} {
		for _, mode := range []string{PostModeHandoff, PostModeDirect} {
			t.Run(tc.name+" "+mode, func(t *testing.T) {
				f := newOutboxFixture(t, mode)
				r := f.submit(t)
				if tc.tamper {
					if _, err := f.store.DB().Exec(`UPDATE outbox SET text = 'changed' WHERE id = ?`, r.ID); err != nil {
						t.Fatal(err)
					}
				}
				f.dec.answer(r.DecideID, tc.answer)
				f.poll(t)
				f.poll(t)
				got := f.get(t, r.ID)
				if got.State != tc.state {
					t.Errorf("state = %s, want %s (reason %q)", got.State, tc.state, got.Reason)
				}
				if len(f.writer.posts) != 0 {
					t.Errorf("posted %+v", f.writer.posts)
				}
				if ev := f.events(); strings.Join(ev, ",") != strings.Join(tc.events, ",") {
					t.Errorf("events = %v, want %v", ev, tc.events)
				}
				if f.dec.items[r.DecideID].State != "done" || f.dec.outcomes[r.DecideID] == "" {
					t.Errorf("decide item not closed: %+v", f.dec.items[r.DecideID])
				}
			})
		}
	}
}

// TestAcceptanceIgnoresMessagesSentWithBy: a message sent with by is not
// the user's, whatever its via, so it neither approves nor refuses.
func TestAcceptanceIgnoresMessagesSentWithBy(t *testing.T) {
	for _, a := range []DecideAnswer{
		{Value: "yes", Key: "yes", AnsweredBy: "agent-1", Via: "ui"},
		{Value: "no", Key: "no", AnsweredBy: "agent-1", Via: "cli"},
		{Value: "shorter", AnsweredBy: "agent-1", Via: "ui"},
	} {
		t.Run(a.Value, func(t *testing.T) {
			f := newOutboxFixture(t, PostModeDirect)
			r := f.submit(t)
			f.dec.answer(r.DecideID, a)
			f.poll(t)
			if got := f.get(t, r.ID); got.State != OutboxPending {
				t.Errorf("state = %s, want pending", got.State)
			}
			if len(f.writer.posts) != 0 || len(f.rec.notes) != 0 || f.dec.items[r.DecideID].State == "done" {
				t.Errorf("posts %v, events %v, decide %+v", f.writer.posts, f.events(), f.dec.items[r.DecideID])
			}
		})
	}
}

// TestAcceptanceSurvivesLaterReplies: a ui post pick still posts after
// agent replies and messages sent with by reopen the item.
func TestAcceptanceSurvivesLaterReplies(t *testing.T) {
	for _, mode := range []string{PostModeHandoff, PostModeDirect} {
		t.Run(mode, func(t *testing.T) {
			f := newOutboxFixture(t, mode)
			r := f.submit(t)
			f.dec.answer(r.DecideID, uiPost)
			f.dec.reply(r.DecideID, "agent-1", "thanks, waiting for slackwatch")
			f.dec.answer(r.DecideID, DecideAnswer{Value: "also cc ops", AnsweredBy: "agent-2", Via: "cli"})
			f.dec.reply(r.DecideID, "", "noted")
			f.poll(t)
			want, posts := OutboxAwaitingHandoff, 0
			if mode == PostModeDirect {
				want, posts = OutboxPosted, 1
			}
			if got := f.get(t, r.ID); got.State != want || got.Answer != "yes" {
				t.Fatalf("record = %+v, want %s", got, want)
			}
			if len(f.writer.posts) != posts {
				t.Errorf("posts = %+v, want %d", f.writer.posts, posts)
			}
		})
	}
}

// TestAcceptanceLaterHumanMessageWins: a human message after the post
// pick takes precedence and goes through the redraft or drop path.
func TestAcceptanceLaterHumanMessageWins(t *testing.T) {
	for _, tc := range []struct {
		name   string
		later  DecideAnswer
		state  string
		events []string
	}{
		{"free text", DecideAnswer{Value: "wait, say tomorrow", AnsweredBy: "human", Via: "ui"}, OutboxNeedsRedraft, []string{EventOutboxRedraft + ">agent-1"}},
		{"free text from cli", DecideAnswer{Value: "wait", AnsweredBy: "human", Via: "cli"}, OutboxNeedsRedraft, []string{EventOutboxRedraft + ">agent-1"}},
		{"drop", DecideAnswer{Value: "no", Key: "no", AnsweredBy: "human", Via: "ui"}, OutboxDropped, []string{EventOutboxDropped + ">agent-1"}},
	} {
		t.Run(tc.name, func(t *testing.T) {
			f := newOutboxFixture(t, PostModeDirect)
			r := f.submit(t)
			f.dec.answer(r.DecideID, uiPost)
			f.dec.reply(r.DecideID, "agent-1", "ok")
			f.dec.answer(r.DecideID, tc.later)
			f.poll(t)
			got := f.get(t, r.ID)
			if got.State != tc.state {
				t.Errorf("state = %s, want %s (reason %q)", got.State, tc.state, got.Reason)
			}
			if len(f.writer.posts) != 0 {
				t.Errorf("posted %+v", f.writer.posts)
			}
			if ev := f.events(); strings.Join(ev, ",") != strings.Join(tc.events, ",") {
				t.Fatalf("events = %v, want %v", ev, tc.events)
			}
			if tc.state == OutboxNeedsRedraft && (got.Answer != tc.later.Value || f.rec.notes[0].Text != tc.later.Value) {
				t.Errorf("answer = %q, note = %+v", got.Answer, f.rec.notes[0])
			}
		})
	}
}

func TestRedraftNotifiesAnswerText(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := f.submit(t)
	f.dec.answer(r.DecideID, DecideAnswer{Value: "mention the rollback plan", AnsweredBy: "human", Via: "ui"})
	f.poll(t)
	if got := f.get(t, r.ID); got.Answer != "mention the rollback plan" {
		t.Errorf("answer = %q", got.Answer)
	}
	if n := f.rec.notes[0]; !strings.Contains(n.Message, "mention the rollback plan") || n.Text != "mention the rollback plan" {
		t.Errorf("note = %+v", n)
	}
}

func TestWithdrawnDecideItemCancels(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := f.submit(t)
	f.dec.items[r.DecideID].State = "withdrawn"
	f.poll(t)
	if got := f.get(t, r.ID); got.State != OutboxCancelled {
		t.Errorf("state = %s, want cancelled", got.State)
	}
}

// An agent's done on an item the user has not read leaves it in the
// inbox as done-unread. The agent has ended it, so the draft is not
// posted.
func TestDoneUnreadDecideItemCancels(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := f.submit(t)
	f.dec.items[r.DecideID].State = "done-unread"
	f.poll(t)
	if got := f.get(t, r.ID); got.State != OutboxCancelled || got.Reason != "the user has not answered" {
		t.Errorf("record = %+v, want cancelled with 'the user has not answered'", got)
	}
}

func TestClosedDecideItemWithAcceptedPostPickPosts(t *testing.T) {
	pickAt := testNow()
	doneAt := pickAt.Add(4 * time.Second)

	t.Run("direct done closes quietly", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeDirect)
		f.reader.msg = Message{User: expectUser, Text: postedBody()}
		r := f.submit(t)
		f.dec.at = pickAt
		f.dec.answer(r.DecideID, uiPost)
		it := f.dec.items[r.DecideID]
		it.State = decideDone
		it.DoneAt = doneAt

		f.poll(t)
		got := f.get(t, r.ID)
		if got.State != OutboxPosted || !got.DecideClosed || len(f.writer.posts) != 1 {
			t.Fatalf("record = %+v, posts = %d", got, len(f.writer.posts))
		}
		if len(f.dec.replies) != 0 {
			t.Fatalf("replies = %q, want none in quiet mode", f.dec.replies)
		}
	})

	t.Run("direct done-unread closes quietly with outcome", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeDirect)
		f.reader.msg = Message{User: expectUser, Text: postedBody()}
		r := f.submit(t)
		f.dec.at = pickAt
		f.dec.answer(r.DecideID, uiPost)
		it := f.dec.items[r.DecideID]
		it.State = decideDoneUnread
		it.DoneAt = doneAt

		f.poll(t)
		got := f.get(t, r.ID)
		if got.State != OutboxPosted || !got.DecideClosed || len(f.writer.posts) != 1 {
			t.Fatalf("record = %+v, posts = %d", got, len(f.writer.posts))
		}
		wantMsg := "Posted to #general.\n\n- " + got.Permalink
		want := []string{"done-quiet: " + wantMsg}
		if fmt.Sprint(f.outcomeLog()) != fmt.Sprint(want) {
			t.Fatalf("decide calls = %q, want %q", f.outcomeLog(), want)
		}
	})

	t.Run("direct done with successReply reply keeps reply then done order", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeDirect)
		f.ob.Config.Post.SuccessReply = PostSuccessReplyReply
		f.reader.msg = Message{User: expectUser, Text: postedBody()}
		r := f.submit(t)
		f.dec.at = pickAt
		f.dec.answer(r.DecideID, uiPost)
		it := f.dec.items[r.DecideID]
		it.State = decideDone
		it.DoneAt = doneAt

		f.poll(t)
		got := f.get(t, r.ID)
		if got.State != OutboxPosted || !got.DecideClosed || len(f.writer.posts) != 1 {
			t.Fatalf("record = %+v, posts = %d", got, len(f.writer.posts))
		}
		wantMsg := "Posted to #general.\n\n- " + got.Permalink
		want := []string{"reply: " + wantMsg, "done: " + wantMsg}
		if fmt.Sprint(f.outcomeLog()) != fmt.Sprint(want) {
			t.Fatalf("decide calls = %q, want %q", f.outcomeLog(), want)
		}
	})

	t.Run("handoff done moves to awaiting-handoff", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeHandoff)
		r := f.submit(t)
		f.dec.at = pickAt
		f.dec.answer(r.DecideID, uiPost)
		it := f.dec.items[r.DecideID]
		it.State = decideDone
		it.DoneAt = doneAt

		f.poll(t)
		got := f.get(t, r.ID)
		if got.State != OutboxAwaitingHandoff {
			t.Fatalf("record = %+v, want awaiting-handoff", got)
		}
		if ev := f.events(); len(ev) != 1 || ev[0] != EventOutboxReady+">poster" {
			t.Fatalf("events = %v, want ready", ev)
		}
	})
}

func TestWithdrawnAfterPostPickCancels(t *testing.T) {
	f := newOutboxFixture(t, PostModeDirect)
	r := f.submit(t)
	pickAt := testNow()
	f.dec.at = pickAt
	f.dec.answer(r.DecideID, uiPost)
	it := f.dec.items[r.DecideID]
	it.State = decideWithdrawn
	it.WithdrawnAt = pickAt.Add(4 * time.Second)

	f.poll(t)
	got := f.get(t, r.ID)
	if got.State != OutboxCancelled || !got.DecideClosed {
		t.Fatalf("record = %+v, want cancelled with decideClosed", got)
	}
	if !strings.Contains(got.Reason, "withdrawn") {
		t.Errorf("reason = %q, want it to name withdrawal", got.Reason)
	}
	if len(f.writer.posts) != 0 {
		t.Errorf("posts = %+v, want none", f.writer.posts)
	}
	if ev := f.events(); len(ev) != 1 || ev[0] != EventOutboxCancelled+">agent-1" {
		t.Errorf("events = %v, want outbox-cancelled to agent-1", ev)
	}
}

func TestClosedDecideItemCancelCases(t *testing.T) {
	base := testNow()
	for _, tc := range []struct {
		name       string
		setup      func(t *testing.T, f *outboxFixture, r OutboxRecord)
		wantReason string
	}{
		{
			name: "done with no answer",
			setup: func(_ *testing.T, f *outboxFixture, r OutboxRecord) {
				it := f.dec.items[r.DecideID]
				it.State = decideDone
				it.DoneAt = base.Add(4 * time.Second)
			},
			wantReason: "the user has not answered",
		},
		{
			name: "post pick then free text then done",
			setup: func(_ *testing.T, f *outboxFixture, r OutboxRecord) {
				f.dec.at = base
				f.dec.answer(r.DecideID, uiPost)
				f.dec.at = base.Add(2 * time.Second)
				f.dec.answer(r.DecideID, DecideAnswer{Value: "wait, say tomorrow", AnsweredBy: "human", Via: "ui"})
				it := f.dec.items[r.DecideID]
				it.State = decideDone
				it.DoneAt = base.Add(4 * time.Second)
			},
			wantReason: "the user's latest message is free text, not a post pick",
		},
		{
			name: "post pick then drop then done",
			setup: func(_ *testing.T, f *outboxFixture, r OutboxRecord) {
				f.dec.at = base
				f.dec.answer(r.DecideID, uiPost)
				f.dec.at = base.Add(2 * time.Second)
				f.dec.answer(r.DecideID, DecideAnswer{Value: "no", Key: "no", AnsweredBy: "human", Via: "ui"})
				it := f.dec.items[r.DecideID]
				it.State = decideDone
				it.DoneAt = base.Add(4 * time.Second)
			},
			wantReason: "drop",
		},
		{
			name: "post pick after doneAt",
			setup: func(_ *testing.T, f *outboxFixture, r OutboxRecord) {
				it := f.dec.items[r.DecideID]
				it.State = decideDone
				it.DoneAt = base
				f.dec.at = base.Add(4 * time.Second)
				f.dec.answer(r.DecideID, uiPost)
				it.State = decideDone
			},
			wantReason: "after the decide item closed",
		},
		{
			name: "post pick equal to doneAt",
			setup: func(_ *testing.T, f *outboxFixture, r OutboxRecord) {
				f.dec.at = base
				f.dec.answer(r.DecideID, uiPost)
				it := f.dec.items[r.DecideID]
				it.State = decideDone
				it.DoneAt = base
			},
			wantReason: "not made before the decide item closed",
		},
		{
			name: "post pick with zero message timestamp",
			setup: func(_ *testing.T, f *outboxFixture, r OutboxRecord) {
				f.dec.at = time.Time{}
				f.dec.answer(r.DecideID, uiPost)
				it := f.dec.items[r.DecideID]
				it.State = decideDone
				it.DoneAt = base.Add(4 * time.Second)
			},
			wantReason: "no timestamp",
		},
		{
			name: "done without doneAt",
			setup: func(_ *testing.T, f *outboxFixture, r OutboxRecord) {
				f.dec.at = base
				f.dec.answer(r.DecideID, uiPost)
				it := f.dec.items[r.DecideID]
				it.State = decideDone
			},
			wantReason: "no close time",
		},
		{
			name: "cli post pick before doneAt",
			setup: func(_ *testing.T, f *outboxFixture, r OutboxRecord) {
				f.dec.at = base
				f.dec.answer(r.DecideID, DecideAnswer{Value: "yes", Key: "yes", AnsweredBy: "human", Via: "cli"})
				it := f.dec.items[r.DecideID]
				it.State = decideDone
				it.DoneAt = base.Add(4 * time.Second)
			},
			wantReason: `came via "cli"`,
		},
		{
			name: "changed hash before doneAt",
			setup: func(t *testing.T, f *outboxFixture, r OutboxRecord) {
				t.Helper()
				if _, err := f.store.DB().Exec(`UPDATE outbox SET text = 'changed' WHERE id = ?`, r.ID); err != nil {
					t.Fatal(err)
				}
				f.dec.at = base
				f.dec.answer(r.DecideID, uiPost)
				it := f.dec.items[r.DecideID]
				it.State = decideDone
				it.DoneAt = base.Add(4 * time.Second)
			},
			wantReason: "no longer matches its hash",
		},
	} {
		t.Run(tc.name, func(t *testing.T) {
			f := newOutboxFixture(t, PostModeDirect)
			r := f.submit(t)
			tc.setup(t, f, r)
			f.poll(t)
			got := f.get(t, r.ID)
			if got.State != OutboxCancelled || !got.DecideClosed {
				t.Fatalf("record = %+v, want cancelled with decideClosed", got)
			}
			if !strings.Contains(got.Reason, tc.wantReason) {
				t.Errorf("reason = %q, want substring %q", got.Reason, tc.wantReason)
			}
			if len(f.writer.posts) != 0 {
				t.Errorf("posts = %+v, want none", f.writer.posts)
			}
			if ev := f.events(); len(ev) != 1 || ev[0] != EventOutboxCancelled+">agent-1" {
				t.Errorf("events = %v, want outbox-cancelled to agent-1", ev)
			}
		})
	}
}

func TestManualPostedRespectsClosedDecideState(t *testing.T) {
	base := testNow()

	t.Run("done after post pick succeeds", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeHandoff)
		r := f.submit(t)
		f.dec.at = base
		f.dec.answer(r.DecideID, uiPost)
		it := f.dec.items[r.DecideID]
		it.State = decideDone
		it.DoneAt = base.Add(4 * time.Second)
		f.reader.msg = Message{User: expectUser, Text: approvedText}

		got, err := f.ob.PostedManual(context.Background(), r.ID, postedLink)
		if err != nil {
			t.Fatal(err)
		}
		if got.State != OutboxPosted || !got.Manual {
			t.Fatalf("record = %+v", got)
		}
	})

	t.Run("withdrawn after post pick refuses", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeHandoff)
		r := f.submit(t)
		f.dec.at = base
		f.dec.answer(r.DecideID, uiPost)
		it := f.dec.items[r.DecideID]
		it.State = decideWithdrawn
		it.WithdrawnAt = base.Add(4 * time.Second)

		_, err := f.ob.PostedManual(context.Background(), r.ID, postedLink)
		if err == nil || !strings.Contains(err.Error(), "withdrawn") {
			t.Fatalf("err = %v, want withdrawn refusal", err)
		}
		if f.reader.calls != 0 {
			t.Errorf("read back %d times, want 0", f.reader.calls)
		}
	})

	t.Run("post pick after doneAt refuses", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeHandoff)
		r := f.submit(t)
		f.dec.at = base.Add(4 * time.Second)
		f.dec.answer(r.DecideID, uiPost)
		it := f.dec.items[r.DecideID]
		it.State = decideDone
		it.DoneAt = base

		_, err := f.ob.PostedManual(context.Background(), r.ID, postedLink)
		if err == nil || !strings.Contains(err.Error(), "after the decide item closed") {
			t.Fatalf("err = %v, want after-close refusal", err)
		}
		if f.reader.calls != 0 {
			t.Errorf("read back %d times, want 0", f.reader.calls)
		}
	})
}

func TestCancel(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := f.submit(t)
	got, err := f.ob.Cancel(context.Background(), r.ID, "wrong channel")
	if err != nil {
		t.Fatal(err)
	}
	if got.State != OutboxCancelled || f.dec.items[r.DecideID].State != "done" {
		t.Errorf("record %+v, decide %+v", got, f.dec.items[r.DecideID])
	}
	f.dec.answer(r.DecideID, uiPost)
	f.poll(t)
	if len(f.rec.notes) != 0 {
		t.Errorf("cancelled record acted on: %v", f.events())
	}
	if _, err := f.ob.Cancel(context.Background(), r.ID, ""); err == nil {
		t.Error("cancelled twice")
	}
}

func redraft(t *testing.T, f *outboxFixture) OutboxRecord {
	t.Helper()
	r := f.submit(t)
	f.dec.answer(r.DecideID, DecideAnswer{Value: "mention the rollback plan", AnsweredBy: "human", Via: "ui"})
	f.poll(t)
	got := f.get(t, r.ID)
	if got.State != OutboxNeedsRedraft {
		t.Fatalf("state = %s, want needs-redraft", got.State)
	}
	return got
}

func TestCancelNeedsRedraft(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := redraft(t, f)
	got, err := f.ob.Cancel(context.Background(), r.ID, "dropping it")
	if err != nil {
		t.Fatal(err)
	}
	if got.State != OutboxCancelled || got.Reason != "dropping it" {
		t.Fatalf("record = %+v", got)
	}
	if f.dec.items[r.DecideID].State != "done" {
		t.Errorf("decide = %+v, want done", f.dec.items[r.DecideID])
	}
	c, err := f.store.OutboxCounts()
	if err != nil {
		t.Fatal(err)
	}
	if c.Pending != 0 || c.AwaitingHandoff != 0 || c.NeedsRedraft != 0 {
		t.Errorf("counts = %+v", c)
	}
}

func submitReplacing(t *testing.T, f *outboxFixture, old int64) (OutboxRecord, error) {
	t.Helper()
	return f.ob.Submit(context.Background(), Draft{
		Channel: "C1", DestName: "#general", Text: "revised text",
		Owner: "agent-1", Purpose: "announce deploy", Supersedes: old,
	})
}

func TestSupersedeNeedsRedraft(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	old := redraft(t, f)
	neu, err := submitReplacing(t, f, old.ID)
	if err != nil {
		t.Fatal(err)
	}
	if neu.Supersedes != old.ID || neu.State != OutboxPending {
		t.Fatalf("new = %+v", neu)
	}
	want := fmt.Sprintf("not posted: superseded by %d", neu.ID)
	got := f.get(t, old.ID)
	if got.State != OutboxCancelled || got.Reason != want {
		t.Fatalf("old = %+v, want reason %q", got, want)
	}
	if f.dec.items[old.DecideID].State != "done" {
		t.Errorf("decide = %+v, want done", f.dec.items[old.DecideID])
	}
	by, err := f.store.SupersededBy(old.ID)
	if err != nil || by != neu.ID {
		t.Errorf("SupersededBy = %d, %v", by, err)
	}
	if back, err := f.store.SupersededBy(neu.ID); err != nil || back != 0 {
		t.Errorf("SupersededBy(new) = %d, %v", back, err)
	}
}

func TestSupersedePendingAndAwaitingHandoff(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	old := f.submit(t)
	neu, err := submitReplacing(t, f, old.ID)
	if err != nil {
		t.Fatal(err)
	}
	want := fmt.Sprintf("not posted: superseded by %d", neu.ID)
	if got := f.get(t, old.ID); got.State != OutboxCancelled || got.Reason != want {
		t.Fatalf("pending old = %+v", got)
	}
	wantOutcome := supersededOutcome(neu.ID)
	if f.dec.outcomes[old.DecideID] != wantOutcome || f.dec.items[old.DecideID].State != "done" {
		t.Errorf("decide outcome = %q, item %+v", f.dec.outcomes[old.DecideID], f.dec.items[old.DecideID])
	}

	f = newOutboxFixture(t, PostModeHandoff)
	old = approveHandoff(t, f)
	if got := f.get(t, old.ID); got.State != OutboxAwaitingHandoff {
		t.Fatalf("state = %s, want awaiting-handoff", got.State)
	}
	if _, err := submitReplacing(t, f, old.ID); err != nil {
		t.Fatal(err)
	}
	if got := f.get(t, old.ID); got.State != OutboxCancelled {
		t.Errorf("awaiting-handoff old state = %s", got.State)
	}
}

func TestSupersedeRefusesFinished(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	old := approveHandoff(t, f)
	moved, err := f.store.moveOutbox(old.ID, []string{OutboxAwaitingHandoff}, outboxUpdate{state: OutboxPosted}, testNow())
	if err != nil || !moved {
		t.Fatalf("move = %v, %v", moved, err)
	}
	_, err = submitReplacing(t, f, old.ID)
	if err == nil || !strings.Contains(err.Error(), OutboxPosted) {
		t.Fatalf("err = %v, want a refusal naming posted", err)
	}
	if want := "only needs-redraft, pending, awaiting-handoff, rejected, cancelled, dropped, mismatch, or failed records can be superseded"; !strings.Contains(err.Error(), want) {
		t.Errorf("err = %v, want it to list %q", err, want)
	}
	recs, err := f.store.ListOutbox("")
	if err != nil {
		t.Fatal(err)
	}
	if len(recs) != 1 || recs[0].State != OutboxPosted {
		t.Fatalf("records = %+v", recs)
	}

	approved := newOutboxFixture(t, PostModeDirect)
	r := approved.submit(t)
	moved, err = approved.store.moveOutbox(r.ID, []string{OutboxPending}, outboxUpdate{state: OutboxApproved}, testNow())
	if err != nil || !moved {
		t.Fatalf("move = %v, %v", moved, err)
	}
	if _, err := submitReplacing(t, approved, r.ID); err == nil || !strings.Contains(err.Error(), OutboxApproved) {
		t.Fatalf("err = %v, want a refusal naming approved", err)
	}
	if recs, err = approved.store.ListOutbox(""); err != nil || len(recs) != 1 {
		t.Fatalf("records = %+v, %v", recs, err)
	}

	posting := newOutboxFixture(t, PostModeDirect)
	r = posting.submit(t)
	moved, err = posting.store.moveOutbox(r.ID, []string{OutboxPending}, outboxUpdate{state: OutboxPosting}, testNow())
	if err != nil || !moved {
		t.Fatalf("move = %v, %v", moved, err)
	}
	if _, err := submitReplacing(t, posting, r.ID); err == nil || !strings.Contains(err.Error(), OutboxPosting) {
		t.Fatalf("err = %v, want a refusal naming posting", err)
	}
	if got := posting.get(t, r.ID); got.State != OutboxPosting {
		t.Errorf("posting old state = %s", got.State)
	}
}

// finishAs submits a draft and moves it to state with reason.
func finishAs(t *testing.T, f *outboxFixture, state, reason string) OutboxRecord {
	t.Helper()
	r := f.submit(t)
	moved, err := f.store.moveOutbox(r.ID, []string{OutboxPending}, outboxUpdate{state: state, reason: &reason}, testNow())
	if err != nil || !moved {
		t.Fatalf("move to %s = %v, %v", state, moved, err)
	}
	return f.get(t, r.ID)
}

func TestSupersedeFinishedKeepsOld(t *testing.T) {
	for _, state := range []string{OutboxRejected, OutboxCancelled, OutboxDropped, OutboxMismatch} {
		t.Run(state, func(t *testing.T) {
			f := newOutboxFixture(t, PostModeHandoff)
			old := finishAs(t, f, state, "the old outcome")
			neu, err := submitReplacing(t, f, old.ID)
			if err != nil {
				t.Fatal(err)
			}
			if neu.Supersedes != old.ID || neu.State != OutboxPending {
				t.Fatalf("new = %+v", neu)
			}
			if got := f.get(t, old.ID); got.State != state || got.Reason != "the old outcome" {
				t.Fatalf("old = %+v, want %s with its outcome kept", got, state)
			}
			if by, err := f.store.SupersededBy(old.ID); err != nil || by != neu.ID {
				t.Errorf("SupersededBy = %d, %v", by, err)
			}
		})
	}
}

func TestSupersedeFailedClosesRetry(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	old := finishAs(t, f, OutboxFailed, "slack down")
	neu, err := submitReplacing(t, f, old.ID)
	if err != nil {
		t.Fatal(err)
	}
	if neu.Supersedes != old.ID {
		t.Fatalf("new = %+v", neu)
	}
	want := fmt.Sprintf("not posted: superseded by %d", neu.ID)
	if got := f.get(t, old.ID); got.State != OutboxCancelled || got.Reason != want {
		t.Fatalf("old = %+v, want cancelled with %q", got, want)
	}
	if by, err := f.store.SupersededBy(old.ID); err != nil || by != neu.ID {
		t.Errorf("SupersededBy = %d, %v", by, err)
	}
	if _, err := f.ob.Retry(context.Background(), old.ID, false); err == nil {
		t.Fatal("retry of a superseded failed record succeeded")
	}
	if got := f.get(t, old.ID); got.State != OutboxCancelled {
		t.Errorf("old state after retry = %s", got.State)
	}
}

func TestSupersedeTwiceRefused(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	old := finishAs(t, f, OutboxRejected, "picked from the CLI")
	first, err := submitReplacing(t, f, old.ID)
	if err != nil {
		t.Fatal(err)
	}
	_, err = submitReplacing(t, f, old.ID)
	want := fmt.Sprintf("outbox %d is already superseded by %d", old.ID, first.ID)
	if err == nil || !strings.Contains(err.Error(), want) {
		t.Fatalf("err = %v, want %q", err, want)
	}
	recs, err := f.store.ListOutbox("")
	if err != nil || len(recs) != 2 {
		t.Fatalf("records = %d, %v; want 2", len(recs), err)
	}

	f = newOutboxFixture(t, PostModeHandoff)
	open := redraft(t, f)
	first, err = submitReplacing(t, f, open.ID)
	if err != nil {
		t.Fatal(err)
	}
	if _, err := submitReplacing(t, f, open.ID); err == nil || !strings.Contains(err.Error(), fmt.Sprintf("superseded by %d", first.ID)) {
		t.Fatalf("err = %v, want a refusal naming %d", err, first.ID)
	}
}

func TestSupersedeFailureLeavesOld(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	old := redraft(t, f)
	_, err := f.ob.Submit(context.Background(), Draft{
		Text: "revised text", Owner: "agent-1", Purpose: "announce deploy", Supersedes: old.ID,
	})
	if err == nil {
		t.Fatal("empty destination succeeded")
	}
	if got := f.get(t, old.ID); got.State != OutboxNeedsRedraft || got.Reason != "" {
		t.Fatalf("old changed: %+v", got)
	}
	recs, err := f.store.ListOutbox("")
	if err != nil {
		t.Fatal(err)
	}
	if len(recs) != 1 {
		t.Fatalf("records = %d, want 1", len(recs))
	}

	f.dec.askErr = errors.New("decide down")
	_, err = submitReplacing(t, f, old.ID)
	if err == nil {
		t.Fatal("submit succeeded with decide down")
	}
	if got := f.get(t, old.ID); got.State != OutboxNeedsRedraft {
		t.Fatalf("old = %+v, want needs-redraft", got)
	}
	neu := f.get(t, 2)
	if neu.State != OutboxFailed || neu.Supersedes != 0 {
		t.Fatalf("failed submit = %+v", neu)
	}
	by, err := f.store.SupersededBy(old.ID)
	if err != nil || by != 0 {
		t.Errorf("SupersededBy = %d, %v", by, err)
	}
}

func approveHandoff(t *testing.T, f *outboxFixture) OutboxRecord {
	t.Helper()
	r := f.submit(t)
	f.dec.answer(r.DecideID, uiPost)
	f.poll(t)
	return r
}

const postedLink = "https://x.slack.com/archives/C1/p1700000100000001"

func TestHandoffPostedMatches(t *testing.T) {
	for name, text := range map[string]string{
		"exact":    approvedText,
		"escaped":  "Deploy is done &amp; <@U5> can check.  \nSee <https://example.com|notes>.\n\n",
		"footer":   approvedText + "\n" + footerText,
		"trailing": approvedText + " \t\n",
	} {
		t.Run(name, func(t *testing.T) {
			f := newOutboxFixture(t, PostModeHandoff)
			r := approveHandoff(t, f)
			f.rec.notes = nil
			f.reader.msg = Message{User: expectUser, Text: text}
			got, err := f.ob.Posted(context.Background(), r.ID, postedLink)
			if err != nil {
				t.Fatal(err)
			}
			if got.State != OutboxPosted || got.PostTS != "1700000100.000001" {
				t.Fatalf("record = %+v", got)
			}
			w, err := f.store.FindWatch(PostRef{WatchID: got.WatchID})
			if err != nil {
				t.Fatal(err)
			}
			if w.Owner != "agent-1" || w.Source != SourceOutbox || w.Flag != "" || w.Permalink != postedLink {
				t.Errorf("watch = %+v", w)
			}
			wantOutcome := "Posted to #general.\n\n- " + postedLink
			if f.dec.items[r.DecideID].State != "done" || f.dec.outcomes[r.DecideID] != wantOutcome {
				t.Errorf("decide = %+v outcome %q", f.dec.items[r.DecideID], f.dec.outcomes[r.DecideID])
			}
			if len(f.rec.notes) != 0 {
				t.Errorf("notified %v", f.events())
			}
		})
	}
}

func TestHandoffPostedMismatch(t *testing.T) {
	for name, tc := range map[string]struct {
		link string
		msg  Message
	}{
		"rewritten link": {postedLink, Message{User: expectUser, Text: "Deploy is done & <@U5> can check.\nSee <https://example.com/|notes>."}},
		"markdown":       {postedLink, Message{User: expectUser, Text: "*Deploy* is done & <@U5> can check.\nSee <https://example.com|notes>."}},
		"wrong author":   {postedLink, Message{User: "UOTHER", Text: approvedText}},
		"other channel":  {"https://x.slack.com/archives/C9/p1700000100000001", Message{User: expectUser, Text: approvedText}},
	} {
		t.Run(name, func(t *testing.T) {
			f := newOutboxFixture(t, PostModeHandoff)
			r := approveHandoff(t, f)
			f.rec.notes = nil
			f.reader.msg = tc.msg
			got, err := f.ob.Posted(context.Background(), r.ID, tc.link)
			if err != nil {
				t.Fatal(err)
			}
			if got.State != OutboxMismatch || got.WatchID == 0 {
				t.Fatalf("record = %+v", got)
			}
			w, err := f.store.FindWatch(PostRef{WatchID: got.WatchID})
			if err != nil {
				t.Fatal(err)
			}
			if w.Owner != "agent-1" || w.Flag == "" {
				t.Errorf("watch = %+v, want owned and flagged", w)
			}
			if ev := f.events(); strings.Join(ev, ",") != EventOutboxMismatch+">agent-1,"+EventOutboxMismatch+">" {
				t.Fatalf("events = %v", ev)
			}
			for _, n := range f.rec.notes {
				if !strings.Contains(n.Message, "Deploy is done & <@U5> can check.") || !strings.Contains(n.Message, tc.msg.Text[:10]) {
					t.Errorf("alert lacks both texts: %q", n.Message)
				}
			}
		})
	}
}

func TestRecheck(t *testing.T) {
	mismatch := func(t *testing.T) (*outboxFixture, OutboxRecord) {
		t.Helper()
		f := newOutboxFixture(t, PostModeHandoff)
		r, err := f.ob.Submit(context.Background(), Draft{
			Channel: "C1", DestName: "#general", Text: "Ship it",
			Owner: "agent-1", Purpose: "announce deploy",
		})
		if err != nil {
			t.Fatal(err)
		}
		f.dec.answer(r.DecideID, uiPost)
		f.poll(t)
		f.reader.msg = Message{User: expectUser, Text: "Ship it *Sent using* <@U1>"}
		got, err := f.ob.Posted(context.Background(), r.ID, postedLink)
		if err != nil {
			t.Fatal(err)
		}
		if got.State != OutboxMismatch {
			t.Fatalf("record = %+v, want mismatch", got)
		}
		return f, got
	}

	t.Run("fixed footer pattern", func(t *testing.T) {
		f, r := mismatch(t)
		posts := len(f.writer.posts)
		f.ob.Config.FooterPattern = Regexp{regexp.MustCompile(`Sent using\*? <@U1`)}
		got, err := f.ob.Recheck(context.Background(), r.ID)
		if err != nil {
			t.Fatal(err)
		}
		if got.State != OutboxPosted || got.Reason != "" {
			t.Fatalf("record = %+v, want posted", got)
		}
		if len(f.writer.posts) != posts {
			t.Fatalf("posts = %d, want %d", len(f.writer.posts), posts)
		}
		wantOutcome := "Posted to #general.\n\n- " + postedLink
		if f.dec.outcomes[r.DecideID] != wantOutcome || f.dec.items[r.DecideID].State != "done" {
			t.Fatalf("decide = %+v outcome %q", f.dec.items[r.DecideID], f.dec.outcomes[r.DecideID])
		}
		w, err := f.store.FindWatch(PostRef{WatchID: got.WatchID})
		if err != nil {
			t.Fatal(err)
		}
		if w.Flag != "" {
			t.Errorf("watch flag = %q", w.Flag)
		}
	})

	t.Run("still different", func(t *testing.T) {
		f, r := mismatch(t)
		f.reader.msg = Message{User: expectUser, Text: "Ship that"}
		_, err := f.ob.Recheck(context.Background(), r.ID)
		if err == nil || !strings.Contains(err.Error(), "the posted text differs from the approved text") {
			t.Fatalf("recheck = %v", err)
		}
		if got := f.get(t, r.ID); got.State != OutboxMismatch {
			t.Fatalf("record = %+v, want mismatch", got)
		}
	})

	t.Run("refuses other states", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeHandoff)
		pending := f.submit(t)
		if _, err := f.ob.Recheck(context.Background(), pending.ID); err == nil || !strings.Contains(err.Error(), "not mismatch") {
			t.Fatalf("pending recheck = %v", err)
		}
		f2 := newOutboxFixture(t, PostModeHandoff)
		f2.reader.msg = Message{User: expectUser, Text: approvedText}
		posted, err := f2.ob.Posted(context.Background(), approveHandoff(t, f2).ID, postedLink)
		if err != nil {
			t.Fatal(err)
		}
		if _, err := f2.ob.Recheck(context.Background(), posted.ID); err == nil || !strings.Contains(err.Error(), "not mismatch") {
			t.Fatalf("posted recheck = %v", err)
		}
	})
}

func TestHandoffPostedRequiresAwaiting(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := f.submit(t)
	if _, err := f.ob.Posted(context.Background(), r.ID, postedLink); err == nil {
		t.Error("posted accepted for a pending record")
	}
	if f.reader.calls != 0 {
		t.Error("read back a pending record")
	}
}

func TestManualPostedPendingWithUIApproval(t *testing.T) {
	for _, mode := range []string{PostModeHandoff, PostModeDirect} {
		t.Run(mode, func(t *testing.T) {
			f := newOutboxFixture(t, mode)
			r := f.submit(t)
			f.dec.answer(r.DecideID, uiPost)
			f.reader.msg = Message{User: expectUser, Text: approvedText}
			got, err := f.ob.PostedManual(context.Background(), r.ID, postedLink)
			if err != nil {
				t.Fatal(err)
			}
			if got.State != OutboxPosted || !got.Manual || got.Permalink != postedLink {
				t.Fatalf("record = %+v", got)
			}
			w, err := f.store.FindWatch(PostRef{WatchID: got.WatchID})
			if err != nil {
				t.Fatal(err)
			}
			if w.Owner != "agent-1" || w.Source != SourceOutbox || w.Flag != "" {
				t.Errorf("watch = %+v", w)
			}
			wantOutcome := "Posted to #general.\n\n- " + postedLink
			if f.dec.items[r.DecideID].State != "done" || f.dec.outcomes[r.DecideID] != wantOutcome {
				t.Errorf("decide = %+v outcome %q", f.dec.items[r.DecideID], f.dec.outcomes[r.DecideID])
			}
			f.poll(t)
			if len(f.writer.posts) != 0 || len(f.rec.notes) != 0 {
				t.Errorf("posts %v, events %v", f.writer.posts, f.events())
			}
		})
	}
}

func TestManualPostedAfterLaterReply(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := f.submit(t)
	f.dec.answer(r.DecideID, uiPost)
	f.dec.reply(r.DecideID, "agent-1", "posting by hand")
	f.reader.msg = Message{User: expectUser, Text: approvedText}
	got, err := f.ob.PostedManual(context.Background(), r.ID, postedLink)
	if err != nil {
		t.Fatal(err)
	}
	if got.State != OutboxPosted || !got.Manual {
		t.Fatalf("record = %+v", got)
	}
}

func TestManualPostedRefusesChangedHash(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := f.submit(t)
	if _, err := f.store.DB().Exec(`UPDATE outbox SET text = 'changed' WHERE id = ?`, r.ID); err != nil {
		t.Fatal(err)
	}
	f.dec.answer(r.DecideID, uiPost)
	f.reader.msg = Message{User: expectUser, Text: "changed"}
	_, err := f.ob.PostedManual(context.Background(), r.ID, postedLink)
	if err == nil || !strings.Contains(err.Error(), "no longer matches its hash") {
		t.Fatalf("err = %v, want a hash refusal", err)
	}
	if got := f.get(t, r.ID); got.State != OutboxPending || f.reader.calls != 0 {
		t.Errorf("record = %+v, reads %d", got, f.reader.calls)
	}
}

func TestManualPostedAwaitingHandoff(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := approveHandoff(t, f)
	f.reader.msg = Message{User: expectUser, Text: approvedText}
	got, err := f.ob.PostedManual(context.Background(), r.ID, postedLink)
	if err != nil {
		t.Fatal(err)
	}
	if got.State != OutboxPosted || !got.Manual {
		t.Fatalf("record = %+v", got)
	}
}

func TestManualPostedRequiresUIApproval(t *testing.T) {
	for name, a := range map[string]*DecideAnswer{
		"unanswered": nil,
		"cli post":   {Value: "yes", Key: "yes", AnsweredBy: "human", Via: "cli"},
		"agent post": {Value: "yes", Key: "yes", AnsweredBy: "agent", Via: "ui"},
		"no via":     {Value: "yes", Key: "yes", AnsweredBy: "human"},
		"drop":       {Value: "no", Key: "no", AnsweredBy: "human", Via: "ui"},
		"free text":  {Value: "shorter please", AnsweredBy: "human", Via: "ui"},
	} {
		t.Run(name, func(t *testing.T) {
			f := newOutboxFixture(t, PostModeHandoff)
			r := f.submit(t)
			if a != nil {
				f.dec.answer(r.DecideID, *a)
			}
			f.reader.msg = Message{User: expectUser, Text: approvedText}
			_, err := f.ob.PostedManual(context.Background(), r.ID, postedLink)
			if want := fmt.Sprintf("no ui approval found for %d: ", r.ID); err == nil || !strings.HasPrefix(err.Error(), want) {
				t.Fatalf("err = %v, want %q", err, want)
			}
			if got := f.get(t, r.ID); got.State != OutboxPending || got.Manual || got.WatchID != 0 {
				t.Errorf("record = %+v", got)
			}
			if f.reader.calls != 0 {
				t.Error("read back an unapproved record")
			}
		})
	}
}

func TestManualPostedRefusesOtherStates(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := f.submit(t)
	if _, err := f.ob.Cancel(context.Background(), r.ID, ""); err != nil {
		t.Fatal(err)
	}
	if _, err := f.ob.PostedManual(context.Background(), r.ID, postedLink); err == nil {
		t.Error("manual posted accepted a cancelled record")
	}
}

func TestManualPostedMismatchAlerts(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := f.submit(t)
	f.dec.answer(r.DecideID, uiPost)
	f.reader.msg = Message{User: expectUser, Text: "*Deploy* is done & <@U5> can check."}
	got, err := f.ob.PostedManual(context.Background(), r.ID, postedLink)
	if err != nil {
		t.Fatal(err)
	}
	if got.State != OutboxMismatch || !got.Manual || got.WatchID == 0 {
		t.Fatalf("record = %+v", got)
	}
	if ev := f.events(); strings.Join(ev, ",") != EventOutboxMismatch+">agent-1,"+EventOutboxMismatch+">" {
		t.Fatalf("events = %v", ev)
	}
}

func TestHandoffPostedIsNotManual(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := approveHandoff(t, f)
	f.reader.msg = Message{User: expectUser, Text: approvedText}
	got, err := f.ob.Posted(context.Background(), r.ID, postedLink)
	if err != nil {
		t.Fatal(err)
	}
	if got.Manual {
		t.Errorf("handoff post recorded as manual: %+v", got)
	}
}

func TestNormalizePosted(t *testing.T) {
	re := regexp.MustCompile(`_sent by an agent_`)
	for _, tc := range []struct{ posted, stored string }{
		{"a &amp; b &lt;c&gt;", "a & b <c>"},
		{"a &amp;lt;", "a &lt;"},
		{"line  \nnext\t\n\n", "line\nnext"},
		{"text\n\n_sent by an agent_", "text"},
		{"Ship it", "Ship it"},
	} {
		if got, want := NormalizePosted(tc.posted, re), NormalizeStored(tc.stored); got != want {
			t.Errorf("NormalizePosted(%q) = %q, want %q", tc.posted, got, want)
		}
	}
	inline := regexp.MustCompile(`Sent using\*? <@U1`)
	if got := NormalizePosted("Ship it *Sent using* <@U1>", inline); got != "Ship it" {
		t.Errorf("inline footer = %q, want the text alone", got)
	}
}

func TestInlineFooterComparePasses(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	f.ob.Config.FooterPattern = Regexp{regexp.MustCompile(`Sent using\*? <@U1`)}
	f.ob.Config.Post.Footer = " *Sent using* <@U1>"
	r := approveHandoff(t, f)
	f.rec.notes = nil
	f.reader.msg = Message{User: expectUser, Text: approvedText + " *Sent using* <@U1>"}
	got, err := f.ob.Posted(context.Background(), r.ID, postedLink)
	if err != nil {
		t.Fatal(err)
	}
	if got.State != OutboxPosted {
		t.Fatalf("record = %+v, want posted", got)
	}
}

func TestHandoffReadBack(t *testing.T) {
	cases := []struct {
		name   string
		stored string
		posted string
		match  bool
	}{
		{
			name:   "connector link and dropped blank line",
			stored: "*Heading*\n\nSee https://example.com/a/very/long/path",
			posted: "*Heading*\nSee <https://example.com/a/very/long/path|example.com/a/very/lo…>",
			match:  true,
		},
		{
			name:   "label is the url",
			stored: "See https://example.com/a",
			posted: "See <https://example.com/a|https://example.com/a>",
			match:  true,
		},
		{
			name:   "label is the url without its scheme",
			stored: "See https://example.com/a",
			posted: "See <https://example.com/a|example.com/a>",
			match:  true,
		},
		{
			name:   "truncated url prefix",
			stored: "See https://example.com/a/very/long/path",
			posted: "See <https://example.com/a/very/long/path|https://example.com/a/very/lo…>",
			match:  true,
		},
		{
			name:   "unrelated label",
			stored: "See https://example.com/a",
			posted: "See <https://example.com/a|notes>",
			match:  false,
		},
		{
			name:   "auto-linked email",
			stored: "Mail a@example.com today",
			posted: "Mail <mailto:a@example.com|a@example.com> today",
			match:  true,
		},
		{
			name:   "email with a different label",
			stored: "Mail a@example.com today",
			posted: "Mail <mailto:a@example.com|support> today",
			match:  false,
		},
		{
			name:   "auto-linked phone number",
			stored: "Call +1 555-123-4567 now",
			posted: "Call <tel:+15551234567|+1 555-123-4567> now",
			match:  true,
		},
		{
			name:   "phone link to a different number",
			stored: "Call 555-123-4567 now",
			posted: "Call <tel:5559999999|555-123-4567> now",
			match:  false,
		},
		{
			name:   "mentions are unchanged",
			stored: "Ask <@U5> in <#C1|general>",
			posted: "Ask <@U5> in <#C1|general>",
			match:  true,
		},
		{
			name:   "channel mention is not a stored name",
			stored: "Ask in general",
			posted: "Ask in <#C1|general>",
			match:  false,
		},
		{
			name:   "bold versus italic",
			stored: "*Heading*",
			posted: "_Heading_",
			match:  false,
		},
		{
			name:   "changed word",
			stored: "Ship it",
			posted: "Ship that",
			match:  false,
		},
	}
	if len(handoffRules) != 3 || handoffRules[0].name != "link label" || handoffRules[1].name != "auto link" || handoffRules[2].name != "blank lines" {
		t.Fatalf("handoff rules = %+v", handoffRules)
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			match := sameText(NormalizePosted(tc.posted, nil), NormalizeStored(tc.stored), true)
			if match != tc.match {
				t.Fatalf("handoff match = %v, want %v", match, tc.match)
			}
		})
	}
	dropped := sameText(
		NormalizePosted("*Heading*\nSee https://example.com/a", nil),
		NormalizeStored("*Heading*\n\nSee https://example.com/a"),
		false,
	)
	if dropped {
		t.Fatal("direct mode treated a dropped blank line as a match")
	}
}

func TestHandoffConnectorLinkComparePasses(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	text := "*Heading*\n\nSee https://example.com/a/very/long/path"
	r, err := f.ob.Submit(context.Background(), Draft{
		Channel: "C1", DestName: "#general", Text: text,
		Owner: "agent-1", Purpose: "announce deploy",
	})
	if err != nil {
		t.Fatal(err)
	}
	f.dec.answer(r.DecideID, uiPost)
	f.poll(t)
	f.rec.notes = nil
	f.reader.msg = Message{User: expectUser, Text: "*Heading*\nSee <https://example.com/a/very/long/path|example.com/a/very/lo…>"}
	got, err := f.ob.Posted(context.Background(), r.ID, postedLink)
	if err != nil {
		t.Fatal(err)
	}
	if got.State != OutboxPosted {
		t.Fatalf("record = %+v, want posted", got)
	}
}

func TestFooterRuleLinksAwaitingHandoff(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := approveHandoff(t, f)
	f.rec.notes = nil
	proc := &Processor{
		Store: f.store, Notifier: f.rec, OwnPosts: f.ob, Config: f.ob.Config, Self: expectUser,
		Now: testNow, AfterFunc: func(time.Duration, func()) {},
	}
	m := Message{
		Channel: "C1", ChannelType: "channel", TS: "1700000100.000001", User: expectUser,
		Text: "Deploy is done &amp; <@U5> can check.\nSee <https://example.com|notes>.\n" + footerText,
	}
	if err := proc.HandleMessage(context.Background(), m); err != nil {
		t.Fatal(err)
	}
	got := f.get(t, r.ID)
	if got.PostTS != m.TS || got.WatchID == 0 || got.State != OutboxAwaitingHandoff {
		t.Fatalf("record = %+v", got)
	}
	w, err := f.store.FindWatch(PostRef{Channel: "C1", TS: m.TS})
	if err != nil {
		t.Fatal(err)
	}
	if w.State != StateOpen || w.Owner != "agent-1" || w.Source != SourceOutbox {
		t.Errorf("watch = %+v, want an open outbox watch", w)
	}
	if len(f.rec.notes) != 0 {
		t.Errorf("notified %v", f.events())
	}

	// outbox posted confirms the link.
	f.reader.msg = Message{User: expectUser, Text: m.Text}
	got, err = f.ob.Posted(context.Background(), r.ID, postedLink)
	if err != nil {
		t.Fatal(err)
	}
	if got.State != OutboxPosted || got.WatchID != w.ID {
		t.Errorf("record = %+v, want posted on watch %d", got, w.ID)
	}
}

func TestFooterRuleLinkedThenDifferentMessageMismatch(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := approveHandoff(t, f)
	proc := &Processor{Store: f.store, Notifier: f.rec, OwnPosts: f.ob, Config: f.ob.Config, Self: expectUser, Now: testNow, AfterFunc: func(time.Duration, func()) {}}
	if err := proc.HandleMessage(context.Background(), Message{Channel: "C1", TS: "1700000100.000001", User: expectUser, Text: approvedText}); err != nil {
		t.Fatal(err)
	}
	f.reader.msg = Message{User: expectUser, Text: approvedText}
	got, err := f.ob.Posted(context.Background(), r.ID, "https://x.slack.com/archives/C1/p1700000100000002")
	if err != nil {
		t.Fatal(err)
	}
	if got.State != OutboxMismatch {
		t.Errorf("state = %s, want mismatch", got.State)
	}
}

func TestFooterRuleNonMatchingOwnPostStaysFooterWatch(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := approveHandoff(t, f)
	proc := &Processor{Store: f.store, Notifier: f.rec, OwnPosts: f.ob, Config: f.ob.Config, Self: expectUser, Now: testNow, AfterFunc: func(time.Duration, func()) {}}
	if err := proc.HandleMessage(context.Background(), Message{Channel: "C1", TS: "1700000100.000001", User: expectUser, Text: "other\n" + footerText}); err != nil {
		t.Fatal(err)
	}
	if got := f.get(t, r.ID); got.PostTS != "" {
		t.Errorf("linked a different text: %+v", got)
	}
	w, err := f.store.FindWatch(PostRef{Channel: "C1", TS: "1700000100.000001"})
	if err != nil || w.State != StateUnowned {
		t.Errorf("watch = %+v, %v, want unowned footer watch", w, err)
	}
}

func TestDirectPinMismatchDisables(t *testing.T) {
	f := newOutboxFixture(t, PostModeDirect)
	f.ob.Config.Post.TokenPin = Pin("salt", "xoxp-other")
	r := f.submit(t)
	f.dec.answer(r.DecideID, uiPost)
	f.poll(t)
	f.poll(t)
	if len(f.writer.posts) != 0 {
		t.Fatalf("posted with a bad pin: %+v", f.writer.posts)
	}
	if f.writer.auths != 0 {
		t.Errorf("auth.test called %d times before the pin check", f.writer.auths)
	}
	if got := f.get(t, r.ID).State; got != OutboxApproved {
		t.Errorf("state = %s, want approved", got)
	}
	reason, err := f.store.PostingDisabled()
	if err != nil || reason == "" {
		t.Fatalf("posting disabled = %q, %v", reason, err)
	}
	if ev := f.events(); strings.Join(ev, ",") != EventPostingDisabled+">" {
		t.Errorf("events = %v, want one fallback alert", ev)
	}

	// Re-pinning re-enables posting and the approved record posts.
	f.ob.Config.Post.TokenPin = Pin("salt", writeToken)
	if err := f.store.SetPostingDisabled(""); err != nil {
		t.Fatal(err)
	}
	f.poll(t)
	if len(f.writer.posts) != 1 || f.get(t, r.ID).State != OutboxPosted {
		t.Errorf("posts = %+v after re-pin", f.writer.posts)
	}
}

func TestDirectWrongUserDisables(t *testing.T) {
	f := newOutboxFixture(t, PostModeDirect)
	f.writer.user = "UOTHER"
	r := f.submit(t)
	f.dec.answer(r.DecideID, uiPost)
	f.poll(t)
	if len(f.writer.posts) != 0 {
		t.Fatalf("posted as the wrong user: %+v", f.writer.posts)
	}
	if reason, _ := f.store.PostingDisabled(); !strings.Contains(reason, "UOTHER") {
		t.Errorf("disabled reason = %q", reason)
	}
	if ev := f.events(); strings.Join(ev, ",") != EventPostingDisabled+">" {
		t.Errorf("events = %v", ev)
	}
}

func TestDirectAuthTestOncePerToken(t *testing.T) {
	f := newOutboxFixture(t, PostModeDirect)
	for i := range 3 {
		r, err := f.ob.Submit(context.Background(), Draft{
			Channel: "C1", DestName: "#general", Text: fmt.Sprintf("%s #%d", approvedText, i),
			Owner: "agent-1", Purpose: "announce deploy",
		})
		if err != nil {
			t.Fatal(err)
		}
		f.dec.answer(r.DecideID, uiPost)
		f.poll(t)
	}
	if len(f.writer.posts) != 3 || f.writer.auths != 1 {
		t.Errorf("posts %d auths %d, want 3 posts and one auth.test", len(f.writer.posts), f.writer.auths)
	}
}

func TestDirectFooterPatternMustMatchFooter(t *testing.T) {
	f := newOutboxFixture(t, PostModeDirect)
	f.ob.Config.FooterPattern = Regexp{regexp.MustCompile(`via bot`)}
	_, err := f.ob.Submit(context.Background(), Draft{Channel: "C1", Text: "hi", Owner: "a", Purpose: "p"})
	if err == nil || !strings.Contains(err.Error(), "footerPattern") {
		t.Fatalf("submit err = %v, want footerPattern refusal", err)
	}
	if len(f.dec.items) != 0 {
		t.Error("filed a decide item")
	}
}

func TestStaleCachedChannelIsResolvedAgain(t *testing.T) {
	f := newOutboxFixture(t, PostModeDirect)
	if err := f.store.PutChannel("general", "COLD", f.ob.Now()); err != nil {
		t.Fatal(err)
	}
	var listed int
	f.ob.Channels = &ChannelLookup{
		Store: f.store, Now: f.ob.Now, TTL: DefaultChannelCacheTTL, MaxWait: DefaultChannelLookupWait,
		List: listFunc(func(context.Context, string) (ChannelPage, error) {
			listed++
			return ChannelPage{Channels: []NamedChannel{{Name: "general", ID: "CNEW"}}}, nil
		}),
	}
	f.writer.errFor = map[string]error{"COLD": errors.New("channel_not_found")}
	r, err := f.ob.Submit(context.Background(), Draft{
		Channel: "COLD", DestName: "#general", Text: approvedText,
		Owner: "agent-1", Purpose: "announce deploy",
	})
	if err != nil {
		t.Fatal(err)
	}
	f.dec.answer(r.DecideID, uiPost)
	f.poll(t)
	if listed != 1 {
		t.Errorf("lookups = %d, want one resolve after channel_not_found", listed)
	}
	if len(f.writer.posts) != 1 || f.writer.posts[0].channel != "CNEW" {
		t.Fatalf("posts = %+v", f.writer.posts)
	}
	if got := f.get(t, r.ID); got.State != OutboxPosted || got.Channel != "CNEW" {
		t.Errorf("record = %+v", got)
	}
	id, _, ok, err := f.store.ChannelByName("general")
	if err != nil || !ok || id != "CNEW" {
		t.Errorf("cache = %q, %v, %v", id, ok, err)
	}
	if name, ok, err := f.store.ChannelName("COLD"); err != nil || ok {
		t.Errorf("stale id still cached as %q, %v, %v", name, ok, err)
	}
}

func TestStaleCachedChannelReadResolvesAgain(t *testing.T) {
	f, r := failedDirect(t)
	if err := f.store.PutChannel("general", r.Channel, f.ob.Now()); err != nil {
		t.Fatal(err)
	}
	f.reader.recentErr = errors.New("channel_not_found")
	f.reader.recentFail = 1
	f.reader.msg = Message{User: expectUser, Text: postedBody()}
	var listed int
	f.ob.Channels = &ChannelLookup{
		Store: f.store, Now: f.ob.Now, TTL: DefaultChannelCacheTTL, MaxWait: DefaultChannelLookupWait,
		List: listFunc(func(context.Context, string) (ChannelPage, error) {
			listed++
			return ChannelPage{Channels: []NamedChannel{{Name: "general", ID: "C2"}}}, nil
		}),
	}
	got, err := f.ob.Retry(context.Background(), r.ID, false)
	if err != nil {
		t.Fatal(err)
	}
	if listed != 1 {
		t.Errorf("lookups = %d, want one", listed)
	}
	if got.State != OutboxPosted || got.Channel != "C2" || len(f.writer.posts) != 1 || f.writer.posts[0].channel != "C2" {
		t.Fatalf("record %+v posts %+v", got, f.writer.posts)
	}
	id, _, ok, err := f.store.ChannelByName("general")
	if err != nil || !ok || id != "C2" {
		t.Errorf("cache = %q, %v, %v", id, ok, err)
	}
}

func TestDirectPostErrorFails(t *testing.T) {
	f := newOutboxFixture(t, PostModeDirect)
	f.writer.err = errors.New("channel_not_found")
	r := f.submit(t)
	f.dec.answer(r.DecideID, uiPost)
	f.poll(t)
	f.poll(t)
	if got := f.get(t, r.ID); got.State != OutboxFailed || !strings.Contains(got.Reason, "channel_not_found") {
		t.Errorf("record = %+v", got)
	}
	if ev := f.events(); strings.Join(ev, ",") != EventOutboxFailed+">agent-1,"+EventOutboxFailed+">" {
		t.Errorf("events = %v", ev)
	}
}

func TestCheckPost(t *testing.T) {
	footer := Regexp{regexp.MustCompile(`agent`)}
	for _, tc := range []struct {
		name string
		cfg  Config
		want string
	}{
		{"off", Config{}, "post.mode"},
		{"bad mode", Config{Post: PostConfig{Mode: "auto"}}, "post.mode"},
		{"handoff no agent", Config{Post: PostConfig{Mode: "handoff", ExpectUser: "U1"}}, "post.agent"},
		{"handoff no user", Config{Post: PostConfig{Mode: "handoff", Agent: "a"}}, "post.expectUser"},
		{"handoff ok", Config{Post: PostConfig{Mode: "handoff", Agent: "a", ExpectUser: "U1"}}, ""},
		{"direct no token", Config{FooterPattern: footer, Post: PostConfig{Mode: "direct", ExpectUser: "U1", Footer: "by agent"}}, "post.writeTokenFile"},
		{"direct no footer", Config{FooterPattern: footer, Post: PostConfig{Mode: "direct", ExpectUser: "U1", WriteTokenFile: "f"}}, "post.footer"},
		{"direct footer mismatch", Config{FooterPattern: footer, Post: PostConfig{Mode: "direct", ExpectUser: "U1", WriteTokenFile: "f", Footer: "by me"}}, "footerPattern"},
		{"direct no pattern", Config{Post: PostConfig{Mode: "direct", ExpectUser: "U1", WriteTokenFile: "f", Footer: "by agent"}}, "footerPattern"},
		{"direct footer partly removed", Config{FooterPattern: footer, Post: PostConfig{Mode: "direct", ExpectUser: "U1", WriteTokenFile: "f", Footer: "by agent"}}, "fully remove"},
		{"handoff footer partly removed", Config{FooterPattern: footer, Post: PostConfig{Mode: "handoff", Agent: "a", ExpectUser: "U1", Footer: "by agent"}}, "fully remove"},
		{"direct ok", Config{FooterPattern: footer, Post: PostConfig{Mode: "direct", ExpectUser: "U1", WriteTokenFile: "f", Footer: "agent"}}, ""},
		{"hub no command", Config{Post: PostConfig{Mode: "hub"}}, "post.hubCommand"},
		{"hub whitespace command", Config{Post: PostConfig{Mode: "hub", HubCommand: Command{"  "}}}, "post.hubCommand"},
		{"hub ok without write credentials", Config{Post: PostConfig{Mode: "hub", HubCommand: Command{"ssh", "hub", "slackwatch"}}}, ""},
	} {
		err := tc.cfg.CheckPost()
		if tc.want == "" {
			if err != nil {
				t.Errorf("%s: %v", tc.name, err)
			}
			continue
		}
		if err == nil || !strings.Contains(err.Error(), tc.want) {
			t.Errorf("%s: err = %v, want it to mention %q", tc.name, err, tc.want)
		}
	}
}

func TestOutboxCounts(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	approveHandoff(t, f)
	if _, err := f.ob.Submit(context.Background(), Draft{
		Channel: "C1", DestName: "#general", Text: "pending draft",
		Owner: "agent-1", Purpose: "announce deploy",
	}); err != nil {
		t.Fatal(err)
	}
	c, err := f.store.OutboxCounts()
	if err != nil {
		t.Fatal(err)
	}
	if c.Pending != 1 || c.AwaitingHandoff != 1 || c.NeedsRedraft != 0 {
		t.Errorf("counts = %+v", c)
	}
	recs, err := f.store.ListOutbox(OutboxPending)
	if err != nil || len(recs) != 1 {
		t.Errorf("ListOutbox(pending) = %v, %v", recs, err)
	}
}

func TestDecideCLI(t *testing.T) {
	var calls [][]string
	out := map[string]string{
		"ask": `{"id":"D-7","state":"open"}`,
		"show": `{"id":"D-7","state":"open","answer":{"value":"yes","key":"yes","answeredBy":"human","via":"ui"},` +
			`"messages":[{"author":"slackwatch","text":"Post?"},{"author":"human","text":"yes: Post as written","optionKey":"yes","via":"ui"},` +
			`{"author":"slackwatch","text":"ok","by":"agent-1"}]}`,
		"done": `{"id":"D-7","state":"done"}`,
	}
	d := DecideCLI{Run: func(_ context.Context, args ...string) ([]byte, error) {
		calls = append(calls, args)
		return []byte(out[args[0]]), nil
	}}
	id, err := d.Ask(context.Background(), "slackwatch", "Post?", "hello")
	if err != nil || id != "D-7" {
		t.Fatalf("Ask = %q, %v", id, err)
	}
	it, err := d.Show(context.Background(), "D-7")
	wantMsgs := []DecideMessage{
		{Author: "slackwatch", Text: "Post?"},
		{Author: "human", Text: "yes: Post as written", OptionKey: "yes", Via: "ui"},
		{Author: "slackwatch", Text: "ok", By: "agent-1"},
	}
	if err != nil || it.State != "open" || fmt.Sprint(it.Messages) != fmt.Sprint(wantMsgs) {
		t.Fatalf("Show = %+v, %v", it, err)
	}
	if err := d.Done(context.Background(), "D-7", "posted"); err != nil {
		t.Fatal(err)
	}
	want := [][]string{
		{"ask", "--class", "approval", "--owner", "slackwatch", "--owner-replies-only", "--verbatim", "hello", "--kind", "relay", "--option", "yes:Post as written", "--option", "no:Don't post", "--option", "edit:Edit (redraft)", "--rec", "yes", "--free-text", "--json", "Post?"},
		{"show", "--json", "D-7"},
		{"done", "--json", "D-7", "posted"},
	}
	if fmt.Sprint(calls) != fmt.Sprint(want) {
		t.Errorf("calls = %q\nwant %q", calls, want)
	}
}

func TestAskPassesNotifyPane(t *testing.T) {
	var calls [][]string
	d := DecideCLI{NotifyPane: "agentbus:ops", Run: func(_ context.Context, args ...string) ([]byte, error) {
		calls = append(calls, append([]string(nil), args...))
		if slicesHas(args, "--owner-replies-only") {
			return nil, errors.New("decide ask: exit status 2: flag provided but not defined: -owner-replies-only")
		}
		return []byte(`{"id":"D-3","state":"open"}`), nil
	}}
	if id, err := d.Ask(context.Background(), "slackwatch", "Post?", ""); err != nil || id != "D-3" {
		t.Fatalf("Ask = %q, %v", id, err)
	}
	want := [][]string{
		{"ask", "--class", "approval", "--owner", "slackwatch", "--owner-replies-only", "--notify-pane", "agentbus:ops", "--kind", "relay", "--option", "yes:Post as written", "--option", "no:Don't post", "--option", "edit:Edit (redraft)", "--rec", "yes", "--free-text", "--json", "Post?"},
		{"ask", "--class", "approval", "--owner", "slackwatch", "--notify-pane", "agentbus:ops", "--kind", "relay", "--option", "yes:Post as written", "--option", "no:Don't post", "--option", "edit:Edit (redraft)", "--rec", "yes", "--free-text", "--json", "Post?"},
	}
	if fmt.Sprint(calls) != fmt.Sprint(want) {
		t.Errorf("calls = %q\nwant %q", calls, want)
	}
	calls = nil
	if id, err := d.AskParent(context.Background(), "slackwatch", "D-9", "Post?", "hello"); err != nil || id != "D-3" {
		t.Fatalf("AskParent = %q, %v", id, err)
	}
	if len(calls) != 2 || !slicesHas(calls[0], "--parent") || !slicesHas(calls[0], "D-9") {
		t.Fatalf("AskParent calls = %q, want --parent D-9", calls)
	}
}

// failedDirect is a direct-mode record whose post failed, with the
// writer ready for another attempt.
func failedDirect(t *testing.T) (*outboxFixture, OutboxRecord) {
	t.Helper()
	f := newOutboxFixture(t, PostModeDirect)
	f.writer.err = errors.New("not_in_channel")
	r := f.submit(t)
	f.dec.answer(r.DecideID, uiPost)
	f.poll(t)
	f.writer.err = nil
	if got := f.get(t, r.ID); got.State != OutboxFailed {
		t.Fatalf("state = %s, want failed", got.State)
	}
	return f, f.get(t, r.ID)
}

func TestRetryPostsOnce(t *testing.T) {
	f, r := failedDirect(t)
	f.reader.msg = Message{User: expectUser, Text: postedBody()}
	got, err := f.ob.Retry(context.Background(), r.ID, false)
	if err != nil {
		t.Fatal(err)
	}
	if got.State != OutboxPosted || len(f.writer.posts) != 1 || f.reader.calls != 1 {
		t.Fatalf("state %s posts %d read-backs %d", got.State, len(f.writer.posts), f.reader.calls)
	}
	if f.writer.posts[0].text != postedBody() || f.writer.posts[0].channel != "C1" {
		t.Errorf("post = %+v", f.writer.posts[0])
	}
	if _, err := f.ob.Retry(context.Background(), r.ID, false); err == nil || !strings.Contains(err.Error(), OutboxPosted) {
		t.Fatalf("second retry err = %v", err)
	}
	if len(f.writer.posts) != 1 || f.get(t, r.ID).State != OutboxPosted {
		t.Errorf("second retry posted again: %d posts, state %s", len(f.writer.posts), f.get(t, r.ID).State)
	}
}

func TestRetryRefusesChangedHash(t *testing.T) {
	f, r := failedDirect(t)
	if _, err := f.store.DB().Exec(`UPDATE outbox SET text = ? WHERE id = ?`, "tampered", r.ID); err != nil {
		t.Fatal(err)
	}
	_, err := f.ob.Retry(context.Background(), r.ID, false)
	if err == nil || !strings.Contains(err.Error(), "hash") {
		t.Fatalf("err = %v", err)
	}
	if got := f.get(t, r.ID); got.State != OutboxFailed || len(f.writer.posts) != 0 {
		t.Errorf("state %s posts %d", got.State, len(f.writer.posts))
	}
}

func TestRetryRefusesNonUIAnswer(t *testing.T) {
	f, r := failedDirect(t)
	item := f.dec.items[r.DecideID]
	for i := range item.Messages {
		if item.Messages[i].OptionKey == decideKeyPost {
			item.Messages[i].Via = "cli"
		}
	}
	_, err := f.ob.Retry(context.Background(), r.ID, false)
	if err == nil || !strings.Contains(err.Error(), "via ui") {
		t.Fatalf("err = %v", err)
	}
	if f.get(t, r.ID).State != OutboxFailed || len(f.writer.posts) != 0 {
		t.Errorf("state %s posts %d", f.get(t, r.ID).State, len(f.writer.posts))
	}
}

func TestRetryRefusesOtherStates(t *testing.T) {
	f := newOutboxFixture(t, PostModeDirect)
	r := f.submit(t)
	_, err := f.ob.Retry(context.Background(), r.ID, false)
	if err == nil || !strings.Contains(err.Error(), OutboxPending) || !strings.Contains(err.Error(), OutboxFailed) {
		t.Fatalf("err = %v", err)
	}
	if f.get(t, r.ID).State != OutboxPending || len(f.writer.posts) != 0 {
		t.Errorf("pending record changed")
	}
}

func TestRetryRegistersExistingPost(t *testing.T) {
	f, r := failedDirect(t)
	const matchTS = "1700000099.000100"
	f.reader.recent = []Message{
		{User: "UOTHER", TS: "1700000098.000100", Text: postedBody()},
		{User: expectUser, TS: "1700000097.000100", Text: "a different message"},
		{User: expectUser, TS: matchTS, Text: postedBody()},
	}
	got, err := f.ob.Retry(context.Background(), r.ID, false)
	if err != nil {
		t.Fatal(err)
	}
	if got.State != OutboxPosted || got.PostTS != matchTS || len(f.writer.posts) != 0 || f.reader.calls != 0 {
		t.Fatalf("state %s ts %s posts %d read-backs %d", got.State, got.PostTS, len(f.writer.posts), f.reader.calls)
	}
	if f.reader.oldest != unixTS(testNow().Add(-retryLookback)) {
		t.Errorf("oldest = %q", f.reader.oldest)
	}
}

func TestRetrySearchErrorStaysFailed(t *testing.T) {
	f, r := failedDirect(t)
	f.reader.recentErr = errors.New("slack down")
	_, err := f.ob.Retry(context.Background(), r.ID, false)
	if err == nil || !strings.Contains(err.Error(), "slack down") {
		t.Fatalf("err = %v", err)
	}
	if f.get(t, r.ID).State != OutboxFailed || len(f.writer.posts) != 0 {
		t.Errorf("state %s posts %d", f.get(t, r.ID).State, len(f.writer.posts))
	}
}

func TestRetryRefusesChangedDestination(t *testing.T) {
	f, r := failedDirect(t)
	if _, err := f.store.DB().Exec(`UPDATE outbox SET channel = ? WHERE id = ?`, "C9", r.ID); err != nil {
		t.Fatal(err)
	}
	_, err := f.ob.Retry(context.Background(), r.ID, false)
	if err == nil || !strings.Contains(err.Error(), "destination") {
		t.Fatalf("err = %v", err)
	}
	if got := f.get(t, r.ID); got.State != OutboxFailed || got.Channel != "C9" || len(f.writer.posts) != 0 {
		t.Errorf("state %s channel %s posts %d", got.State, got.Channel, len(f.writer.posts))
	}
}

func TestRetryRefusesIdentityMismatch(t *testing.T) {
	f, r := failedDirect(t)
	f.ob.authed = ""
	f.writer.user = "UOTHER"
	_, err := f.ob.Retry(context.Background(), r.ID, false)
	if err == nil || !strings.Contains(err.Error(), "UOTHER") {
		t.Fatalf("err = %v", err)
	}
	if f.get(t, r.ID).State != OutboxFailed || len(f.writer.posts) != 0 {
		t.Errorf("state %s posts %d", f.get(t, r.ID).State, len(f.writer.posts))
	}
}

func TestRetryHandoffReturnsToAwaiting(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := f.submit(t)
	f.dec.answer(r.DecideID, uiPost)
	f.poll(t)
	if f.get(t, r.ID).State != OutboxAwaitingHandoff {
		t.Fatalf("state = %s", f.get(t, r.ID).State)
	}
	if _, err := f.store.DB().Exec(`UPDATE outbox SET state = ?, reason = ? WHERE id = ?`, OutboxFailed, "chat.postMessage: not_in_channel", r.ID); err != nil {
		t.Fatal(err)
	}
	got, err := f.ob.Retry(context.Background(), r.ID, false)
	if err != nil {
		t.Fatal(err)
	}
	if got.State != OutboxAwaitingHandoff || got.Reason != "" || len(f.writer.posts) != 0 {
		t.Fatalf("state %s reason %q posts %d", got.State, got.Reason, len(f.writer.posts))
	}
	ready := 0
	for _, n := range f.rec.notes {
		if n.Event == EventOutboxReady && n.Owner == "poster" && n.Message == fmt.Sprintf("approved post ready: %d", r.ID) {
			ready++
		}
	}
	if ready != 2 {
		t.Errorf("ready notices = %d, want 2", ready)
	}
}

func TestNotInChannelNotice(t *testing.T) {
	f := newOutboxFixture(t, PostModeDirect)
	f.writer.err = errors.New("not_in_channel")
	r := f.submit(t)
	f.dec.answer(r.DecideID, uiPost)
	f.poll(t)
	want := fmt.Sprintf("posting account is not a member of %s; join it, then: slackwatch outbox retry %d", r.Channel, r.ID)
	var notified bool
	for _, n := range f.rec.notes {
		if n.Event == EventOutboxFailed && strings.Contains(n.Message, want) {
			notified = true
		}
	}
	if !notified {
		t.Errorf("notify missing %q", want)
	}
	if !strings.Contains(strings.Join(f.dec.optionReplies, "\n"), want) {
		t.Errorf("replies = %v", f.dec.optionReplies)
	}
	if got := f.get(t, r.ID); got.State != OutboxFailed || !strings.Contains(got.Reason, "chat.postMessage: not_in_channel") {
		t.Errorf("record = %+v", got)
	}
}

func TestPostFailureNotice(t *testing.T) {
	r := OutboxRecord{ID: 7, Channel: "C1"}
	for _, tc := range []struct{ reason, want string }{
		{"chat.postMessage: not_in_channel", "posting account is not a member of C1; join it, then: slackwatch outbox retry 7"},
		{"chat.postMessage: channel_not_found", "channel C1 was not found; check the destination, then: slackwatch outbox retry 7"},
		{"chat.postMessage: is_archived", "channel C1 is archived; unarchive it, then: slackwatch outbox retry 7"},
		{"chat.postMessage: restricted_action", "posting is restricted in C1; fix that, then: slackwatch outbox retry 7"},
		{"chat.postMessage: fatal_error", "chat.postMessage: fatal_error"},
	} {
		if got := postFailureNotice(r, tc.reason); got != tc.want {
			t.Errorf("postFailureNotice(%q) = %q, want %q", tc.reason, got, tc.want)
		}
	}
}

func TestAskPassesOwnerOnlyWhenDecideSupportsIt(t *testing.T) {
	var calls [][]string
	d := DecideCLI{Run: func(_ context.Context, args ...string) ([]byte, error) {
		calls = append(calls, append([]string(nil), args...))
		if args[0] == "ask" && !slicesHas(args, "--owner-replies-only") {
			return nil, errors.New("missing flag")
		}
		return []byte(`{"id":"D-1","state":"open"}`), nil
	}}
	if id, err := d.Ask(context.Background(), "slackwatch", "Post?", ""); err != nil || id != "D-1" {
		t.Fatalf("Ask = %q, %v", id, err)
	}
	if len(calls) != 1 || !slicesHas(calls[0], "--owner-replies-only") {
		t.Fatalf("calls = %q", calls)
	}
}

func TestAskOmitsOwnerOnlyWhenDecideRejectsIt(t *testing.T) {
	var calls [][]string
	d := DecideCLI{Run: func(_ context.Context, args ...string) ([]byte, error) {
		calls = append(calls, append([]string(nil), args...))
		if slicesHas(args, "--owner-replies-only") {
			return nil, errors.New("decide ask: exit status 2: flag provided but not defined: -owner-replies-only")
		}
		return []byte(`{"id":"D-2","state":"open"}`), nil
	}}
	if id, err := d.Ask(context.Background(), "slackwatch", "Post?", ""); err != nil || id != "D-2" {
		t.Fatalf("Ask = %q, %v", id, err)
	}
	if len(calls) != 2 || !slicesHas(calls[0], "--owner-replies-only") || slicesHas(calls[1], "--owner-replies-only") {
		t.Fatalf("calls = %q", calls)
	}
}

func slicesHas(args []string, want string) bool {
	for _, a := range args {
		if a == want {
			return true
		}
	}
	return false
}

func TestOutboxReattachesLostOptionsOnce(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := f.submit(t)
	f.dec.items[r.DecideID].Options = nil
	f.dec.dropRestoredOptions = true
	var logs bytes.Buffer
	f.ob.Logger = slog.New(slog.NewTextHandler(&logs, nil))
	f.poll(t)
	f.poll(t)
	if len(f.dec.optionReplies) != 1 {
		t.Fatalf("reattach replies = %d, want 1: %q", len(f.dec.optionReplies), f.dec.optionReplies)
	}
	if f.dec.optionReplies[0] != f.dec.questions[r.DecideID] {
		t.Errorf("reattach text differs from the approval question\nreply %q\nquestion %q", f.dec.optionReplies[0], f.dec.questions[r.DecideID])
	}
	want := fmt.Sprintf("outbox %d: decide item lost its options; re-attached", r.ID)
	var notices int
	for _, n := range f.rec.notes {
		if n.Message == want && n.Owner == r.Owner {
			notices++
		}
	}
	if notices != 1 {
		t.Fatalf("notices = %d, events %v", notices, f.events())
	}
	if !strings.Contains(logs.String(), "re-attached") {
		t.Errorf("log = %q", logs.String())
	}
	if got := f.get(t, r.ID); got.State != OutboxPending {
		t.Fatalf("state = %s, want pending", got.State)
	}
}

func TestOutboxReattachesAgainAfterOptionsReturn(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := f.submit(t)
	f.dec.items[r.DecideID].Options = nil
	f.poll(t)
	if len(f.dec.optionReplies) != 1 {
		t.Fatalf("first loss replies = %d", len(f.dec.optionReplies))
	}
	f.dec.items[r.DecideID].Options = nil
	f.poll(t)
	if len(f.dec.optionReplies) != 2 {
		t.Fatalf("second loss replies = %d, want 2", len(f.dec.optionReplies))
	}
	want := fmt.Sprintf("outbox %d: decide item lost its options; re-attached", r.ID)
	var notices int
	for _, n := range f.rec.notes {
		if n.Message == want {
			notices++
		}
	}
	if notices != 2 {
		t.Fatalf("notices = %d, want 2", notices)
	}
}

func TestOutboxLeavesOptionsAlone(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := f.submit(t)
	f.dec.items[r.DecideID].Options = []DecideOption{
		{Key: decideKeyPost, Label: "Post as written"},
		{Key: decideKeyDrop, Label: "Don't post"},
	}
	var logs bytes.Buffer
	f.ob.Logger = slog.New(slog.NewTextHandler(&logs, nil))
	f.poll(t)
	if len(f.dec.optionReplies) != 0 || len(f.rec.notes) != 0 || logs.Len() != 0 {
		t.Fatalf("replies %q events %v log %q", f.dec.optionReplies, f.events(), logs.String())
	}
	if got := f.get(t, r.ID); got.State != OutboxPending {
		t.Fatalf("state = %s", got.State)
	}
}

func TestFreeTextPostStillNeedsRedraftWhenOptionsAreGone(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := f.submit(t)
	f.dec.items[r.DecideID].Options = nil
	f.dec.answer(r.DecideID, DecideAnswer{Value: "Post", AnsweredBy: "human", Via: "ui"})
	f.poll(t)
	if got := f.get(t, r.ID); got.State != OutboxNeedsRedraft {
		t.Fatalf("state = %s, want needs-redraft", got.State)
	}
	if len(f.dec.optionReplies) != 0 {
		t.Fatalf("reattached an answered item: %q", f.dec.optionReplies)
	}
}

func TestManualPostedNeedsRedraftWithVerifiedPost(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := f.submit(t)
	f.dec.answer(r.DecideID, DecideAnswer{Value: "shorter", AnsweredBy: "human", Via: "ui"})
	f.poll(t)
	if got := f.get(t, r.ID); got.State != OutboxNeedsRedraft {
		t.Fatalf("state = %s, want needs-redraft", got.State)
	}
	f.reader.msg = Message{User: expectUser, Text: approvedText}
	if _, err := f.ob.PostedManual(context.Background(), r.ID, postedLink); err == nil {
		t.Fatal("accepted needs-redraft without a post pick")
	}
	if got := f.get(t, r.ID); got.State != OutboxNeedsRedraft || f.reader.calls != 0 {
		t.Fatalf("record = %+v reads %d", got, f.reader.calls)
	}
	f.dec.items[r.DecideID].Messages = append(f.dec.items[r.DecideID].Messages, DecideMessage{
		Author: "human", Text: "post", OptionKey: decideKeyPost, Via: decideViaUI,
	})
	got, err := f.ob.PostedManual(context.Background(), r.ID, postedLink)
	if err != nil {
		t.Fatal(err)
	}
	if got.State != OutboxPosted || !got.Manual || got.Permalink != postedLink {
		t.Fatalf("record = %+v", got)
	}
}

func TestManualPostedNeedsRedraftRefusesUnverified(t *testing.T) {
	for _, tc := range []struct {
		name string
		msgs []DecideMessage
	}{
		{name: "free text post", msgs: []DecideMessage{{Author: "human", Text: "Post", Via: "ui"}}},
		{name: "cli post", msgs: []DecideMessage{{Author: "human", Text: "yes", OptionKey: "yes", Via: "cli"}}},
		{name: "agent post", msgs: []DecideMessage{{Author: "human", Text: "yes", OptionKey: "yes", Via: "ui", By: "agent"}}},
		{name: "stale pick before the draft text", msgs: nil},
	} {
		t.Run(tc.name, func(t *testing.T) {
			f := newOutboxFixture(t, PostModeHandoff)
			r := f.submit(t)
			f.dec.answer(r.DecideID, DecideAnswer{Value: "shorter", AnsweredBy: "human", Via: "ui"})
			f.poll(t)
			it := f.dec.items[r.DecideID]
			if tc.name == "stale pick before the draft text" {
				q := it.Messages[0].Text
				it.Messages = []DecideMessage{
					{Author: DefaultDecideOwner, Text: q},
					{Author: "human", Text: "post", OptionKey: decideKeyPost, Via: decideViaUI},
					{Author: DefaultDecideOwner, Text: q, By: "slackwatch"},
				}
			} else {
				it.Messages = append(it.Messages, tc.msgs...)
			}
			f.reader.msg = Message{User: expectUser, Text: approvedText}
			_, err := f.ob.PostedManual(context.Background(), r.ID, postedLink)
			if err == nil || !strings.Contains(err.Error(), "no ui approval found") {
				t.Fatalf("err = %v", err)
			}
			if got := f.get(t, r.ID); got.State != OutboxNeedsRedraft || f.reader.calls != 0 {
				t.Fatalf("record = %+v reads %d", got, f.reader.calls)
			}
		})
	}
}

// outcomeLog is the decide replies, options replies, and done calls, in
// order.
func (f *outboxFixture) outcomeLog() []string {
	return f.dec.log
}

func TestOutcomeReplyPostedBeforeDone(t *testing.T) {
	t.Run("default none closes quietly", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeDirect)
		f.reader.msg = Message{User: expectUser, Text: postedBody()}
		r := f.submit(t)
		f.dec.answer(r.DecideID, uiPost)
		f.poll(t)
		got := f.get(t, r.ID)
		if got.State != OutboxPosted || got.Permalink == "" {
			t.Fatalf("record = %+v", got)
		}
		wantMsg := "Posted to #general.\n\n- " + got.Permalink
		want := []string{"done-quiet: " + wantMsg}
		if fmt.Sprint(f.outcomeLog()) != fmt.Sprint(want) {
			t.Fatalf("decide calls = %q, want %q", f.outcomeLog(), want)
		}
		if len(f.dec.replies) != 0 {
			t.Fatalf("replies = %q, want none", f.dec.replies)
		}
	})
	t.Run("successReply reply keeps old behavior", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeDirect)
		f.ob.Config.Post.SuccessReply = PostSuccessReplyReply
		f.reader.msg = Message{User: expectUser, Text: postedBody()}
		r := f.submit(t)
		f.dec.answer(r.DecideID, uiPost)
		f.poll(t)
		got := f.get(t, r.ID)
		if got.State != OutboxPosted {
			t.Fatalf("state = %s", got.State)
		}
		wantMsg := "Posted to #general.\n\n- " + got.Permalink
		want := []string{"reply: " + wantMsg, "done: " + wantMsg}
		if fmt.Sprint(f.outcomeLog()) != fmt.Sprint(want) {
			t.Fatalf("decide calls = %q, want %q", f.outcomeLog(), want)
		}
	})
}

func TestOutcomeReplyMismatchLeavesItemOpen(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := approveHandoff(t, f)
	f.reader.msg = Message{User: expectUser, Text: "Ship that"}
	if _, err := f.ob.Posted(context.Background(), r.ID, postedLink); err != nil {
		t.Fatal(err)
	}
	f.poll(t)
	wantMsg := "Posted with a mismatch.\n\n- " + postedLink + "\n- the posted text differs from the approved text"
	want := []string{"reply: " + wantMsg}
	if fmt.Sprint(f.outcomeLog()) != fmt.Sprint(want) {
		t.Fatalf("decide calls = %q, want %q", f.outcomeLog(), want)
	}
	if it := f.dec.items[r.DecideID]; it.State != "open" {
		t.Fatalf("decide item state = %s, want open", it.State)
	}
}

func TestOutcomeReplyManualPosted(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := f.submit(t)
	f.dec.answer(r.DecideID, uiPost)
	f.reader.msg = Message{User: expectUser, Text: approvedText}
	if _, err := f.ob.PostedManual(context.Background(), r.ID, postedLink); err != nil {
		t.Fatal(err)
	}
	wantMsg := "Posted to #general.\n\n- " + postedLink
	want := []string{"done-quiet: " + wantMsg}
	if fmt.Sprint(f.outcomeLog()) != fmt.Sprint(want) {
		t.Fatalf("decide calls = %q, want %q", f.outcomeLog(), want)
	}
}

func TestOutcomeReplyFailedLeavesItemOpen(t *testing.T) {
	f := newOutboxFixture(t, PostModeDirect)
	f.writer.err = errors.New("fatal_error")
	r := f.submit(t)
	f.dec.answer(r.DecideID, uiPost)
	f.poll(t)
	f.poll(t)
	if got := f.get(t, r.ID); got.State != OutboxFailed {
		t.Fatalf("state = %s", got.State)
	}
	want := []string{"options: Post failed.\n\n- chat.postMessage: fatal_error\n- Reply post to retry."}
	if fmt.Sprint(f.outcomeLog()) != fmt.Sprint(want) {
		t.Fatalf("decide calls = %q, want %q", f.outcomeLog(), want)
	}
	it := f.dec.items[r.DecideID]
	if it.State == "done" || !hasPostDrop(it.Options) {
		t.Errorf("item = %+v, want open with post and drop", it)
	}
}

func TestOutcomeReplyManualRetry(t *testing.T) {
	f, r := failedDirect(t)
	f.dec.log = nil
	f.reader.msg = Message{User: expectUser, Text: postedBody()}
	got, err := f.ob.Retry(context.Background(), r.ID, false)
	if err != nil {
		t.Fatal(err)
	}
	wantMsg := "Posted to #general.\n\n- " + got.Permalink
	want := []string{"done-quiet: " + wantMsg}
	if fmt.Sprint(f.outcomeLog()) != fmt.Sprint(want) {
		t.Fatalf("decide calls = %q, want %q", f.outcomeLog(), want)
	}
}

func TestOutcomeReplyRecheck(t *testing.T) {
	mismatch := func(t *testing.T) (*outboxFixture, OutboxRecord) {
		t.Helper()
		f := newOutboxFixture(t, PostModeHandoff)
		r := approveHandoff(t, f)
		f.reader.msg = Message{User: expectUser, Text: approvedText + " *Sent using* <@U1>"}
		got, err := f.ob.Posted(context.Background(), r.ID, postedLink)
		if err != nil || got.State != OutboxMismatch {
			t.Fatalf("posted = %+v, %v", got, err)
		}
		f.dec.log = nil
		return f, got
	}
	t.Run("pass", func(t *testing.T) {
		f, r := mismatch(t)
		f.ob.Config.FooterPattern = Regexp{regexp.MustCompile(`Sent using\*? <@U1`)}
		if _, err := f.ob.Recheck(context.Background(), r.ID); err != nil {
			t.Fatal(err)
		}
		wantMsg := "Posted to #general.\n\n- " + postedLink
		want := []string{"done-quiet: " + wantMsg}
		if fmt.Sprint(f.outcomeLog()) != fmt.Sprint(want) {
			t.Fatalf("decide calls = %q, want %q", f.outcomeLog(), want)
		}
	})
	t.Run("still different", func(t *testing.T) {
		f, r := mismatch(t)
		if _, err := f.ob.Recheck(context.Background(), r.ID); err == nil {
			t.Fatal("recheck passed")
		}
		wantMsg := "Posted with a mismatch.\n\n- " + postedLink + "\n- the posted text differs from the approved text"
		want := []string{"reply: " + wantMsg}
		if fmt.Sprint(f.outcomeLog()) != fmt.Sprint(want) {
			t.Fatalf("decide calls = %q, want %q", f.outcomeLog(), want)
		}
		if it := f.dec.items[r.DecideID]; it.State != "open" {
			t.Fatalf("decide item state = %s, want open", it.State)
		}
	})
}

// mismatchRecord is a handoff record posted with a footer the config
// does not strip, so it is a mismatch. The decide log is cleared.
func mismatchRecord(t *testing.T) (*outboxFixture, OutboxRecord) {
	t.Helper()
	f := newOutboxFixture(t, PostModeHandoff)
	r := approveHandoff(t, f)
	f.reader.msg = Message{User: expectUser, Text: approvedText + " *Sent using* <@U1>"}
	got, err := f.ob.Posted(context.Background(), r.ID, postedLink)
	if err != nil || got.State != OutboxMismatch {
		t.Fatalf("posted = %+v, %v", got, err)
	}
	f.dec.log = nil
	return f, got
}

func TestRecheckPostDeleted(t *testing.T) {
	f, r := mismatchRecord(t)
	posts := len(f.writer.posts)
	f.reader.err = fmt.Errorf("slack conversations.history: %w", ErrMessageNotFound)
	got, err := f.ob.Recheck(context.Background(), r.ID)
	if err != nil {
		t.Fatal(err)
	}
	if got.State != OutboxCancelled || got.Reason != "post deleted" {
		t.Fatalf("record = %+v, want cancelled: post deleted", got)
	}
	if len(f.writer.posts) != posts {
		t.Fatalf("posts = %d, want %d", len(f.writer.posts), posts)
	}
	want := []string{
		"reply: Cancelled: post deleted.\n\n- Outbox " + fmt.Sprint(r.ID) + "\n- " + postedLink,
		"done: Cancelled.\n\n- post deleted",
	}
	if fmt.Sprint(f.outcomeLog()) != fmt.Sprint(want) {
		t.Fatalf("decide calls = %q, want %q", f.outcomeLog(), want)
	}
	w, err := f.store.FindWatch(PostRef{WatchID: got.WatchID})
	if err != nil {
		t.Fatal(err)
	}
	if w.Flag != "" {
		t.Errorf("watch flag = %q", w.Flag)
	}
	if c, err := f.store.OutboxCounts(); err != nil || c != (OutboxCounts{}) {
		t.Errorf("counts = %+v, %v", c, err)
	}
}

func TestRecheckReadErrorKeepsMismatch(t *testing.T) {
	f, r := mismatchRecord(t)
	f.reader.err = errors.New("slack conversations.history: ratelimited")
	if _, err := f.ob.Recheck(context.Background(), r.ID); err == nil {
		t.Fatal("recheck passed")
	}
	if got := f.get(t, r.ID); got.State != OutboxMismatch {
		t.Fatalf("record = %+v, want mismatch", got)
	}
}

func TestCancelMismatch(t *testing.T) {
	f, r := mismatchRecord(t)
	got, err := f.ob.Cancel(context.Background(), r.ID, "post deleted")
	if err != nil {
		t.Fatal(err)
	}
	if got.State != OutboxCancelled || got.Reason != "post deleted" {
		t.Fatalf("record = %+v", got)
	}
	want := []string{"reply: Cancelled.\n\n- post deleted", "done: Cancelled.\n\n- post deleted"}
	if fmt.Sprint(f.outcomeLog()) != fmt.Sprint(want) {
		t.Fatalf("decide calls = %q, want %q", f.outcomeLog(), want)
	}
	w, err := f.store.FindWatch(PostRef{WatchID: got.WatchID})
	if err != nil {
		t.Fatal(err)
	}
	if w.Flag != "" {
		t.Errorf("watch flag = %q", w.Flag)
	}
}

func TestCancelPosted(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	f.reader.msg = Message{User: expectUser, Text: approvedText}
	r, err := f.ob.Posted(context.Background(), approveHandoff(t, f).ID, postedLink)
	if err != nil || r.State != OutboxPosted {
		t.Fatalf("posted = %+v, %v", r, err)
	}
	if _, err := f.ob.Cancel(context.Background(), r.ID, "post deleted"); err == nil || !strings.Contains(err.Error(), "still there") {
		t.Fatalf("cancel of a live post = %v", err)
	}
	if got := f.get(t, r.ID); got.State != OutboxPosted {
		t.Fatalf("record = %+v, want posted", got)
	}
	f.dec.log = nil
	f.reader.err = ErrMessageNotFound
	got, err := f.ob.Cancel(context.Background(), r.ID, "post deleted")
	if err != nil {
		t.Fatal(err)
	}
	if got.State != OutboxCancelled || got.Reason != "post deleted" {
		t.Fatalf("record = %+v", got)
	}
	want := []string{"reply: Cancelled.\n\n- post deleted", "done: Cancelled.\n\n- post deleted"}
	if fmt.Sprint(f.outcomeLog()) != fmt.Sprint(want) {
		t.Fatalf("decide calls = %q, want %q", f.outcomeLog(), want)
	}
}

// failedThenAnswered is failedDirect with a later clock: the failure is
// at testNow and the clock then reads testNow plus a minute.
func failedThenAnswered(t *testing.T, answerAt time.Time) (*outboxFixture, OutboxRecord) {
	t.Helper()
	f, r := failedDirect(t)
	f.ob.Now = func() time.Time { return testNow().Add(time.Minute) }
	f.dec.log = nil
	f.writer.attempts = 0
	if !answerAt.IsZero() {
		f.dec.at = answerAt
		f.dec.answer(r.DecideID, uiPost)
	}
	return f, r
}

func TestAutoRetryOnFreshPost(t *testing.T) {
	f, r := failedThenAnswered(t, testNow().Add(30*time.Second))
	f.reader.msg = Message{User: expectUser, Text: postedBody()}
	f.poll(t)
	f.poll(t)
	got := f.get(t, r.ID)
	if got.State != OutboxPosted || f.writer.attempts != 1 {
		t.Fatalf("state %s attempts %d", got.State, f.writer.attempts)
	}
	wantMsg := "Posted to #general.\n\n- " + got.Permalink
	want := []string{"done-quiet: " + wantMsg}
	if fmt.Sprint(f.outcomeLog()) != fmt.Sprint(want) {
		t.Fatalf("decide calls = %q, want %q", f.outcomeLog(), want)
	}
}

func TestAutoRetryOnPoke(t *testing.T) {
	f, r := failedThenAnswered(t, testNow().Add(30*time.Second))
	f.reader.msg = Message{User: expectUser, Text: postedBody()}
	if err := f.ob.Poke(context.Background(), r.DecideID); err != nil {
		t.Fatal(err)
	}
	if got := f.get(t, r.ID); got.State != OutboxPosted || f.writer.attempts != 1 {
		t.Fatalf("state %s attempts %d", got.State, f.writer.attempts)
	}
}

func TestAutoRetryNeedsFreshAnswer(t *testing.T) {
	for name, at := range map[string]time.Time{
		"no new answer":          {},
		"older than the failure": testNow().Add(-time.Minute),
		"same second":            testNow().Add(500 * time.Millisecond),
	} {
		t.Run(name, func(t *testing.T) {
			f, r := failedThenAnswered(t, at)
			f.poll(t)
			if err := f.ob.Poke(context.Background(), r.DecideID); err != nil {
				t.Fatal(err)
			}
			if got := f.get(t, r.ID); got.State != OutboxFailed || f.writer.attempts != 0 || len(f.outcomeLog()) != 0 {
				t.Fatalf("state %s attempts %d decide %q", got.State, f.writer.attempts, f.outcomeLog())
			}
		})
	}
}

func TestAutoRetryFailsOnce(t *testing.T) {
	f, r := failedThenAnswered(t, testNow().Add(30*time.Second))
	f.writer.err = errors.New("fatal_error")
	f.poll(t)
	f.poll(t)
	if err := f.ob.Poke(context.Background(), r.DecideID); err != nil {
		t.Fatal(err)
	}
	if got := f.get(t, r.ID); got.State != OutboxFailed || f.writer.attempts != 1 {
		t.Fatalf("state %s attempts %d", got.State, f.writer.attempts)
	}
	want := []string{"options: Post failed.\n\n- chat.postMessage: fatal_error\n- Reply post to retry."}
	if fmt.Sprint(f.outcomeLog()) != fmt.Sprint(want) {
		t.Fatalf("decide calls = %q, want %q", f.outcomeLog(), want)
	}
}

func TestAutoRetryChecksRunOnce(t *testing.T) {
	f, r := failedThenAnswered(t, testNow().Add(30*time.Second))
	if _, err := f.store.DB().Exec(`UPDATE outbox SET text = ? WHERE id = ?`, "tampered", r.ID); err != nil {
		t.Fatal(err)
	}
	var logs bytes.Buffer
	f.ob.Logger = slog.New(slog.NewTextHandler(&logs, nil))
	f.poll(t)
	f.poll(t)
	if got := f.get(t, r.ID); got.State != OutboxFailed || f.writer.attempts != 0 {
		t.Fatalf("state %s attempts %d", got.State, f.writer.attempts)
	}
	if n := strings.Count(logs.String(), "hash"); n != 1 {
		t.Errorf("refused retries logged %d times, want 1:\n%s", n, logs.String())
	}
}

// TestDecideCLIPassesVerbatimAndNoLongLines checks that ask and reply options
// pass --verbatim for the draft and never pass --long-lines.
func TestDecideCLIPassesVerbatimAndNoLongLines(t *testing.T) {
	for _, tc := range []struct {
		name     string
		wantVerb bool
		call     func(DecideCLI) error
	}{
		{"ask", true, func(d DecideCLI) error {
			_, err := d.Ask(context.Background(), "slackwatch", "Post?", "draft body")
			return err
		}},
		{"reply", false, func(d DecideCLI) error { return d.Reply(context.Background(), "D-1", "Posted") }},
		{"reply options", true, func(d DecideCLI) error { return d.ReplyOptions(context.Background(), "D-1", "Post?", "draft body") }},
	} {
		t.Run(tc.name, func(t *testing.T) {
			var calls [][]string
			d := DecideCLI{Run: func(_ context.Context, args ...string) ([]byte, error) {
				calls = append(calls, append([]string(nil), args...))
				return []byte(`{"id":"D-1","state":"open"}`), nil
			}}
			if err := tc.call(d); err != nil {
				t.Fatal(err)
			}
			if len(calls) != 1 || slicesHas(calls[0], "--long-lines") {
				t.Fatalf("calls = %q", calls)
			}
			if tc.wantVerb && !slicesHas(calls[0], "--verbatim") {
				t.Fatalf("calls = %q, want --verbatim", calls)
			}
		})
	}
}

func TestDecideMessagesPassShapeCheckWithWorstCaseValues(t *testing.T) {
	limits := decide.Config{}.ShapeLimits()
	longThreadLink := "https://my-very-long-workspace.slack.com/archives/C0123456789/p1700000100000100?thread_ts=1700000000.000000&cid=C0123456789"
	if len(longThreadLink) < 120 {
		t.Fatalf("test permalink length = %d, want >= 120", len(longThreadLink))
	}
	hugeThreadLink := longThreadLink + "&extra=" + strings.Repeat("x", 100)
	longChannel := "#" + strings.Repeat("release-announcements-", 6)
	longOwner := strings.Repeat("agent-owner-", 11)
	longPurpose := "Announce release\nwith details: " + strings.Repeat("word ", 60)
	longReason := "Refused because\n" + strings.Repeat("detail ", 60)
	longRefs := []string{strings.Repeat("https://github.com/org/repo/issues/12345 ", 5)}

	for name, msg := range map[string]string{
		"question":             question(99, Draft{Channel: "C0123456789", ThreadTS: "1700000000.000000", DestName: longChannel, ParentLink: hugeThreadLink, Text: "hi", Owner: longOwner, Purpose: longPurpose, Refs: longRefs}, strings.Repeat("a", 64)),
		"posted thread 120+":   postedOutcome(OutboxRecord{Channel: "C0123456789", DestName: "#general"}, longThreadLink, ""),
		"posted thread 200+":   postedOutcome(OutboxRecord{Channel: "C0123456789", DestName: longChannel}, hugeThreadLink, ""),
		"posted mismatch":      postedOutcome(OutboxRecord{Channel: "C0123456789", DestName: longChannel}, longThreadLink, longReason),
		"superseded":           supersededOutcome(42),
		"dropped":              droppedOutcome,
		"redraft":              redraftOutcome(longOwner),
		"rejected":             rejectedOutcome(longReason),
		"fail post":            failPostReply(postFailureNotice(OutboxRecord{ID: 99, Channel: "C0123456789"}, "chat.postMessage: "+longReason)),
		"cancelled":            cancelledOutcome(longReason),
		"cancelled empty":      cancelledOutcome(""),
		"cancelled post":       cancelledPostOutcome(longReason),
		"cancelled post empty": cancelledPostOutcome(""),
		"recheck deleted":      recheckDeletedReply(99, longThreadLink),
		"recheck deleted huge": recheckDeletedReply(99, hugeThreadLink),
		"stuck post":           stuckPostReply(OutboxRecord{ID: 99, State: OutboxApproved, Reason: longReason}, 15*time.Minute),
	} {
		t.Run(name, func(t *testing.T) {
			if err := decide.CheckShape(msg, limits); err != nil {
				t.Errorf("%s failed decide.CheckShape: %v\nmessage:\n%s", name, err, msg)
			}
		})
	}

	// End-to-end thread post with 120+ char permalink passes both Reply and Done.
	f := newOutboxFixture(t, PostModeDirect)
	f.ob.Config.Post.SuccessReply = PostSuccessReplyReply
	if err := f.store.SetTeamURL("https://my-very-long-workspace.slack.com"); err != nil {
		t.Fatal(err)
	}
	f.reader.msg = Message{User: expectUser, Text: postedBody()}
	r, err := f.ob.Submit(context.Background(), Draft{
		Channel: "C0123456789", ThreadTS: "1700000000.000000", DestName: "#general",
		ParentLink: longThreadLink, Text: approvedText, Owner: "agent-1", Purpose: longPurpose,
	})
	if err != nil {
		t.Fatal(err)
	}
	f.dec.answer(r.DecideID, uiPost)
	f.poll(t)
	got := f.get(t, r.ID)
	if got.State != OutboxPosted || !got.DecideClosed {
		t.Fatalf("record = %+v, want posted with closed decide item", got)
	}
	if len(f.dec.replies) == 0 || f.dec.outcomes[r.DecideID] == "" {
		t.Fatalf("replies = %v, outcome = %q", f.dec.replies, f.dec.outcomes[r.DecideID])
	}
}

func TestRefusedOutcomeRetriedOnNextPoll(t *testing.T) {
	f := newOutboxFixture(t, PostModeDirect)
	f.ob.Config.Post.SuccessReply = PostSuccessReplyReply
	var logs bytes.Buffer
	f.ob.Logger = slog.New(slog.NewTextHandler(&logs, nil))
	f.reader.msg = Message{User: expectUser, Text: postedBody()}
	r := f.submit(t)
	f.dec.answer(r.DecideID, uiPost)

	// Simulate both reply and done being refused on the first attempt.
	f.dec.replyErr = decide.ErrShape
	f.dec.doneErr = decide.ErrShape
	f.poll(t)

	got := f.get(t, r.ID)
	if got.State != OutboxPosted || got.DecideClosed {
		t.Fatalf("after refused outcome: state=%s decideClosed=%v", got.State, got.DecideClosed)
	}
	if f.dec.items[r.DecideID].State == "done" {
		t.Fatalf("decide item should still be open after refused done")
	}
	if !strings.Contains(logs.String(), fmt.Sprintf("outbox=%d", r.ID)) {
		t.Errorf("logs missing outbox id:\n%s", logs.String())
	}

	// Next poll retries both reply and done and closes the item.
	f.dec.replyErr = nil
	f.dec.doneErr = nil
	f.poll(t)

	got = f.get(t, r.ID)
	if !got.DecideClosed {
		t.Fatalf("expected decideClosed=true after retry poll")
	}
	if f.dec.items[r.DecideID].State != "done" || f.dec.outcomes[r.DecideID] == "" {
		t.Fatalf("decide item = %+v, outcome = %q", f.dec.items[r.DecideID], f.dec.outcomes[r.DecideID])
	}
	if len(f.dec.replies) != 1 {
		t.Fatalf("replies = %d, want 1", len(f.dec.replies))
	}
}

func TestUpgradeClosesUnclosedOutboxEntries(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := approveHandoff(t, f)
	longThreadLink := "https://my-very-long-workspace.slack.com/archives/C0123456789/p1700000100000100?thread_ts=1700000000.000000&cid=C0123456789"
	// Simulate a pre-upgrade row that was posted with an unshaped >100-char
	// thread permalink as decide_outcome and left unclosed.
	if _, err := f.store.DB().Exec(`UPDATE outbox
SET state = ?, permalink = ?, post_ts = ?, decide_outcome = ?, decide_closed = 0, decide_replied = 0
WHERE id = ?`, OutboxPosted, longThreadLink, "1700000100.000100", longThreadLink, r.ID); err != nil {
		t.Fatal(err)
	}

	f.poll(t)

	got := f.get(t, r.ID)
	if !got.DecideClosed {
		t.Fatalf("expected decideClosed=true after upgrade poll")
	}
	if f.dec.items[r.DecideID].State != "done" {
		t.Fatalf("decide item state = %s, want done", f.dec.items[r.DecideID].State)
	}
	if !strings.Contains(f.dec.outcomes[r.DecideID], longThreadLink) {
		t.Errorf("outcome = %q, want link %q", f.dec.outcomes[r.DecideID], longThreadLink)
	}
}

func TestNewerSchemaLeavesPendingAndNotifiesOnce(t *testing.T) {
	f := newOutboxFixture(t, PostModeDirect)
	var logs bytes.Buffer
	f.ob.Logger = slog.New(slog.NewTextHandler(&logs, nil))
	r := f.submit(t)
	if r.SchemaVersion != OutboxSchemaVersion {
		t.Fatalf("schemaVersion = %d, want %d", r.SchemaVersion, OutboxSchemaVersion)
	}
	if _, err := f.store.DB().Exec(`UPDATE outbox SET schema_version = ? WHERE id = ?`, OutboxSchemaVersion+1, r.ID); err != nil {
		t.Fatal(err)
	}
	f.dec.answer(r.DecideID, uiPost)

	f.poll(t)
	f.poll(t)

	got := f.get(t, r.ID)
	if got.State != OutboxPending {
		t.Fatalf("state = %s, want %s", got.State, OutboxPending)
	}
	if len(f.writer.posts) != 0 {
		t.Fatalf("posts = %d, want 0", len(f.writer.posts))
	}
	wantMsg := fmt.Sprintf("outbox %d was filed by a newer slackwatch; restart the daemon", r.ID)
	if !strings.Contains(logs.String(), wantMsg) {
		t.Errorf("logs missing %q:\n%s", wantMsg, logs.String())
	}
	if ev := f.events(); len(ev) != 1 || ev[0] != EventOutboxNewerSchema+">agent-1" {
		t.Fatalf("events = %v, want one %s>agent-1", ev, EventOutboxNewerSchema)
	}
	if gotMsg := f.rec.notes[0].Message; gotMsg != wantMsg {
		t.Errorf("notice message = %q, want %q", gotMsg, wantMsg)
	}
}

func TestAcceptsBothCurrentAndLegacyPostKeys(t *testing.T) {
	for _, key := range []string{decideKeyPost, "post"} {
		t.Run(key, func(t *testing.T) {
			f := newOutboxFixture(t, PostModeDirect)
			f.reader.msg = Message{User: expectUser, Text: postedBody()}
			r := f.submit(t)
			f.dec.answer(r.DecideID, DecideAnswer{Value: key, Key: key, AnsweredBy: "human", Via: "ui"})

			f.poll(t)

			got := f.get(t, r.ID)
			if got.State != OutboxPosted {
				t.Fatalf("state = %s, want %s", got.State, OutboxPosted)
			}
			if len(f.writer.posts) != 1 {
				t.Fatalf("posts = %d, want 1", len(f.writer.posts))
			}
		})
	}
}

func TestKeyMismatchRejectionRetriedAfterUpgradePostsOnce(t *testing.T) {
	f := newOutboxFixture(t, PostModeDirect)
	f.reader.msg = Message{User: expectUser, Text: postedBody()}
	r := f.submit(t)
	f.dec.answer(r.DecideID, DecideAnswer{Value: "post", Key: "post", AnsweredBy: "human", Via: "ui"})
	// Simulate an older daemon that did not know "post" (or "yes") and rejected it.
	if _, err := f.store.DB().Exec(`UPDATE outbox SET state = ?, reason = ?, decide_closed = 1 WHERE id = ?`,
		OutboxRejected, `answer "post" is not an option slackwatch posts on`, r.ID); err != nil {
		t.Fatal(err)
	}

	f.poll(t)
	f.poll(t)

	got := f.get(t, r.ID)
	if got.State != OutboxPosted {
		t.Fatalf("state = %s, want %s", got.State, OutboxPosted)
	}
	if len(f.writer.posts) != 1 {
		t.Fatalf("posts = %d, want 1", len(f.writer.posts))
	}
}

func TestKeyMismatchRejectionManualRetry(t *testing.T) {
	f := newOutboxFixture(t, PostModeDirect)
	f.reader.msg = Message{User: expectUser, Text: postedBody()}
	r := f.submit(t)
	f.dec.answer(r.DecideID, DecideAnswer{Value: "post", Key: "post", AnsweredBy: "human", Via: "ui"})
	if _, err := f.store.DB().Exec(`UPDATE outbox SET state = ?, reason = ?, decide_closed = 1 WHERE id = ?`,
		OutboxRejected, `answer "post" is not an option slackwatch posts on`, r.ID); err != nil {
		t.Fatal(err)
	}

	got, err := f.ob.Retry(context.Background(), r.ID, false)
	if err != nil {
		t.Fatalf("Retry: %v", err)
	}
	if got.State != OutboxPosted {
		t.Fatalf("state = %s, want %s", got.State, OutboxPosted)
	}
	if len(f.writer.posts) != 1 {
		t.Fatalf("posts = %d, want 1", len(f.writer.posts))
	}
}

func TestBinaryReplacedCheckReportsOncePerRun(t *testing.T) {
	f := newOutboxFixture(t, PostModeDirect)
	var logs bytes.Buffer
	f.ob.Logger = slog.New(slog.NewTextHandler(&logs, nil))
	f.ob.BinaryReplaced = func() (bool, error) { return true, nil }

	f.poll(t)
	f.poll(t)

	const wantMsg = "slackwatch binary updated; restart needed"
	if !strings.Contains(logs.String(), wantMsg) {
		t.Errorf("logs missing %q:\n%s", wantMsg, logs.String())
	}
	if ev := f.events(); len(ev) != 1 || ev[0] != EventBinaryUpdated+">" {
		t.Fatalf("events = %v, want one %s>", ev, EventBinaryUpdated)
	}
	if gotMsg := f.rec.notes[0].Message; gotMsg != wantMsg {
		t.Errorf("notice message = %q, want %q", gotMsg, wantMsg)
	}
}

func TestBinaryReplacedAt(t *testing.T) {
	exe, err := os.Executable()
	if err != nil {
		t.Fatal(err)
	}
	stat, err := os.Stat(exe)
	if err != nil {
		t.Fatal(err)
	}
	curInfo := CurrentBinaryInfo()

	replaced, err := BinaryReplacedAt(exe, curInfo, stat)
	if err != nil || replaced {
		t.Fatalf("same binary = (%v, %v), want (false, nil)", replaced, err)
	}

	replaced, err = BinaryReplacedAt(exe, "different-build-info", stat)
	if err != nil || !replaced {
		t.Fatalf("different build info = (%v, %v), want (true, nil)", replaced, err)
	}

	other := filepath.Join(t.TempDir(), "other")
	if err := os.WriteFile(other, []byte("x"), 0o600); err != nil {
		t.Fatal(err)
	}
	otherStat, err := os.Stat(other)
	if err != nil {
		t.Fatal(err)
	}
	replaced, err = BinaryReplacedAt(exe, curInfo, otherStat)
	if err != nil || !replaced {
		t.Fatalf("different file stat = (%v, %v), want (true, nil)", replaced, err)
	}

	missing := filepath.Join(t.TempDir(), "missing")
	replaced, err = BinaryReplacedAt(missing, curInfo, stat)
	if err != nil || !replaced {
		t.Fatalf("missing binary = (%v, %v), want (true, nil)", replaced, err)
	}
}

func TestCannedPostDirectSkipsApprovalAndRecordsAudit(t *testing.T) {
	f := newOutboxFixture(t, PostModeDirect)
	const cannedText = "To re-request a review, click the refresh icon next to the reviewer."
	f.ob.Config.Canned = []CannedResponse{{
		ID:    "rerequest-review-howto",
		Scope: CannedScopeThreadReplyOnly,
		Text:  cannedText,
	}}

	r, err := f.ob.Submit(context.Background(), Draft{
		Channel:    "C0123",
		ThreadTS:   "1700000001.000001",
		ParentLink: "https://x.slack.com/archives/C0123/p1700000001000001",
		CannedID:   "rerequest-review-howto",
		Owner:      "agent-1",
		Purpose:    "explain review re-request",
		Refs:       []string{"#42"},
	})
	if err != nil {
		t.Fatalf("Submit canned: %v", err)
	}
	if len(f.dec.items) != 0 {
		t.Fatalf("decide items = %d, want 0", len(f.dec.items))
	}
	if r.State != OutboxPosted || r.DecideID != "" || r.CannedID != "rerequest-review-howto" {
		t.Fatalf("record = %+v", r)
	}
	if r.Text != cannedText || r.TextHash != TextHash(cannedText) {
		t.Errorf("text/hash = %q / %q, want %q / %q", r.Text, r.TextHash, cannedText, TextHash(cannedText))
	}
	if r.WatchID == 0 {
		t.Error("expected watch to be registered")
	}
	if len(f.writer.posts) != 1 || f.writer.posts[0].text != cannedText+"\n\n"+footerText || f.writer.posts[0].thread != "1700000001.000001" {
		t.Fatalf("posts = %+v", f.writer.posts)
	}
	if ev := f.events(); len(ev) != 1 || ev[0] != EventOutboxPosted+">agent-1" {
		t.Fatalf("events = %v, want [%s>agent-1]", ev, EventOutboxPosted)
	}
	if msg := f.rec.notes[0].Message; !strings.Contains(msg, "rerequest-review-howto") {
		t.Errorf("notice message = %q, want canned id", msg)
	}
	uses, err := f.store.CannedUseCounts()
	if err != nil {
		t.Fatal(err)
	}
	if uses["rerequest-review-howto"] != 1 {
		t.Errorf("uses = %v, want 1", uses)
	}
}

func TestCannedPostRefusals(t *testing.T) {
	f := newOutboxFixture(t, PostModeDirect)
	f.ob.Config.Canned = []CannedResponse{{
		ID:    "howto",
		Scope: CannedScopeThreadReplyOnly,
		Text:  "Fixed text.",
	}}

	cases := []struct {
		name  string
		draft Draft
	}{
		{
			name: "unknown id",
			draft: Draft{
				Channel: "C0123", ThreadTS: "1700000001.000001", CannedID: "no-such-id", Owner: "agent-1",
			},
		},
		{
			name: "channel top-level",
			draft: Draft{
				Channel: "C0123", CannedID: "howto", Owner: "agent-1",
			},
		},
		{
			name: "DM channel",
			draft: Draft{
				Channel: "D0123", CannedID: "howto", Owner: "agent-1",
			},
		},
		{
			name: "DM thread",
			draft: Draft{
				Channel: "D0123", ThreadTS: "1700000001.000001", CannedID: "howto", Owner: "agent-1",
			},
		},
		{
			name: "user id",
			draft: Draft{
				Channel: "U0123", CannedID: "howto", Owner: "agent-1",
			},
		},
		{
			name: "canned with text",
			draft: Draft{
				Channel: "C0123", ThreadTS: "1700000001.000001", CannedID: "howto", Text: "extra", Owner: "agent-1",
			},
		},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			if _, err := f.ob.Submit(context.Background(), tc.draft); err == nil {
				t.Fatalf("%s: expected error", tc.name)
			}
		})
	}
	if len(f.writer.posts) != 0 {
		t.Fatalf("posts = %+v, want none", f.writer.posts)
	}
	if len(f.dec.items) != 0 {
		t.Fatalf("decide items = %d, want 0", len(f.dec.items))
	}
}

func TestFreeTextMatchingCannedStillRequiresApproval(t *testing.T) {
	f := newOutboxFixture(t, PostModeDirect)
	const cannedText = "Exact same text."
	f.ob.Config.Canned = []CannedResponse{{
		ID:    "same",
		Scope: CannedScopeThreadReplyOnly,
		Text:  cannedText,
	}}
	r, err := f.ob.Submit(context.Background(), Draft{
		Channel:  "C0123",
		ThreadTS: "1700000001.000001",
		Text:     cannedText,
		Owner:    "agent-1",
		Purpose:  "free text post",
	})
	if err != nil {
		t.Fatalf("Submit free text: %v", err)
	}
	if r.State != OutboxPending || r.DecideID == "" || r.CannedID != "" {
		t.Fatalf("record = %+v, want pending with decide item", r)
	}
	if len(f.dec.items) != 1 {
		t.Fatalf("decide items = %d, want 1", len(f.dec.items))
	}
	if len(f.writer.posts) != 0 {
		t.Fatalf("posts = %+v, want none before approval", f.writer.posts)
	}
}

func TestCannedPostConfigReloadPreservesHistory(t *testing.T) {
	f := newOutboxFixture(t, PostModeDirect)
	cfg := f.ob.Config
	cfg.Canned = []CannedResponse{{
		ID:    "howto",
		Scope: CannedScopeThreadReplyOnly,
		Text:  "Version 1 text.",
	}}
	f.ob.Reload = func() (Config, error) { return cfg, nil }

	r1, err := f.ob.Submit(context.Background(), Draft{
		Channel: "C0123", ThreadTS: "1700000001.000001", CannedID: "howto", Owner: "agent-1", Purpose: "v1",
	})
	if err != nil {
		t.Fatal(err)
	}
	// Edit the entry on reload; new post uses v2, old record keeps v1.
	cfg.Canned = []CannedResponse{{
		ID:    "howto",
		Scope: CannedScopeThreadReplyOnly,
		Text:  "Version 2 text.",
	}}
	r2, err := f.ob.Submit(context.Background(), Draft{
		Channel: "C0123", ThreadTS: "1700000002.000001", CannedID: "howto", Owner: "agent-1", Purpose: "v2",
	})
	if err != nil {
		t.Fatal(err)
	}
	got1, err := f.store.GetOutbox(r1.ID)
	if err != nil {
		t.Fatal(err)
	}
	if got1.Text != "Version 1 text." || got1.TextHash != TextHash("Version 1 text.") {
		t.Errorf("old record changed: %+v", got1)
	}
	if r2.Text != "Version 2 text." || r2.TextHash != TextHash("Version 2 text.") {
		t.Errorf("new record = %+v", r2)
	}
	// Removing the entry refuses future posts.
	cfg.Canned = nil
	if _, err := f.ob.Submit(context.Background(), Draft{
		Channel: "C0123", ThreadTS: "1700000003.000001", CannedID: "howto", Owner: "agent-1", Purpose: "v3",
	}); err == nil {
		t.Fatal("expected error after removing canned entry")
	}
}

func TestCannedPostHandoffMode(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	f.ob.Config.Canned = []CannedResponse{{
		ID:    "howto",
		Scope: CannedScopeThreadReplyOnly,
		Text:  "Handoff canned text.",
	}}
	r, err := f.ob.Submit(context.Background(), Draft{
		Channel: "C0123", ThreadTS: "1700000001.000001", CannedID: "howto", Owner: "agent-1", Purpose: "help",
	})
	if err != nil {
		t.Fatal(err)
	}
	if r.State != OutboxAwaitingHandoff || r.DecideID != "" || r.CannedID != "howto" {
		t.Fatalf("record = %+v", r)
	}
	if len(f.dec.items) != 0 {
		t.Fatalf("decide items = %d, want 0", len(f.dec.items))
	}
	if ev := f.events(); len(ev) != 1 || ev[0] != EventOutboxReady+">poster" {
		t.Fatalf("events = %v", ev)
	}
	if msg := f.rec.notes[0].Message; !strings.Contains(msg, "howto") {
		t.Errorf("handoff ready notice = %q, want canned id", msg)
	}
}

func TestStuckApprovedDirectPostRepliesOnceAndClosesQuietlyLater(t *testing.T) {
	f := newOutboxFixture(t, PostModeDirect)
	now := testNow()
	f.ob.Now = func() time.Time { return now }
	f.ob.Config.Post.StuckAfter = Duration{5 * time.Minute}
	// Corrupt the token pin so writeToken fails and leaves the record in approved with a reason.
	goodPin := f.ob.Config.Post.TokenPin
	f.ob.Config.Post.TokenPin = "bad-pin"

	r := f.submit(t)
	f.dec.answer(r.DecideID, uiPost)
	f.poll(t)
	got := f.get(t, r.ID)
	if got.State != OutboxApproved || got.Reason == "" {
		t.Fatalf("record = %+v, want approved with reason", got)
	}
	if len(f.dec.replies) != 0 {
		t.Fatalf("stuck reply sent too early: %q", f.dec.replies)
	}

	// Still within stuckAfter: no reply.
	now = now.Add(4 * time.Minute)
	f.poll(t)
	if len(f.dec.replies) != 0 {
		t.Fatalf("stuck reply sent before stuckAfter: %q", f.dec.replies)
	}

	// Past stuckAfter: one reply with reason, item stays open.
	now = now.Add(2 * time.Minute)
	f.poll(t)
	if len(f.dec.replies) != 1 {
		t.Fatalf("replies = %q, want 1 stuck reply", f.dec.replies)
	}
	if !strings.Contains(f.dec.replies[0], "Post stuck") || !strings.Contains(f.dec.replies[0], got.Reason) {
		t.Errorf("stuck reply = %q, want reason %q", f.dec.replies[0], got.Reason)
	}
	if it := f.dec.items[r.DecideID]; it.State != "open" {
		t.Errorf("decide item state = %s, want open", it.State)
	}

	// Subsequent poll does not repeat the stuck notice.
	now = now.Add(10 * time.Minute)
	f.poll(t)
	if len(f.dec.replies) != 1 {
		t.Fatalf("stuck notice repeated: %q", f.dec.replies)
	}

	// Fixing the pin and re-enabling posting lets the stuck record post later
	// and close quietly, keeping the earlier stuck notice in the thread.
	f.ob.Config.Post.TokenPin = goodPin
	if err := f.store.SetPostingDisabled(""); err != nil {
		t.Fatal(err)
	}
	f.dec.log = nil
	f.poll(t)
	got = f.get(t, r.ID)
	if got.State != OutboxPosted || got.Permalink == "" {
		t.Fatalf("after recovery: %+v", got)
	}
	wantMsg := "Posted to #general.\n\n- " + got.Permalink
	want := []string{"done-quiet: " + wantMsg}
	if fmt.Sprint(f.outcomeLog()) != fmt.Sprint(want) {
		t.Fatalf("decide calls on recovery = %q, want %q", f.outcomeLog(), want)
	}
	if len(f.dec.replies) != 1 {
		t.Fatalf("replies after recovery = %q, want only the original stuck notice", f.dec.replies)
	}
	// Earlier stuck notice stays in the decide item thread.
	var foundStuck bool
	for _, m := range f.dec.items[r.DecideID].Messages {
		if strings.Contains(m.Text, "Post stuck") {
			foundStuck = true
		}
	}
	if !foundStuck {
		t.Errorf("earlier stuck notice missing from thread: %+v", f.dec.items[r.DecideID].Messages)
	}
}

func TestStuckHandoffPostRepliesOnceAndClosesQuietlyLater(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	now := testNow()
	f.ob.Now = func() time.Time { return now }
	// Default stuckAfter is 10m.
	r := approveHandoff(t, f)

	now = now.Add(9 * time.Minute)
	f.poll(t)
	if len(f.dec.replies) != 0 {
		t.Fatalf("stuck reply sent before 10m default: %q", f.dec.replies)
	}

	now = now.Add(2 * time.Minute)
	f.poll(t)
	f.poll(t)
	if len(f.dec.replies) != 1 || !strings.Contains(f.dec.replies[0], "awaiting handoff") {
		t.Fatalf("stuck replies = %q, want one awaiting-handoff notice", f.dec.replies)
	}
	if it := f.dec.items[r.DecideID]; it.State != "open" {
		t.Fatalf("decide item state = %s, want open", it.State)
	}

	f.dec.log = nil
	f.reader.msg = Message{User: expectUser, Text: approvedText}
	if _, err := f.ob.Posted(context.Background(), r.ID, postedLink); err != nil {
		t.Fatal(err)
	}
	wantMsg := "Posted to #general.\n\n- " + postedLink
	want := []string{"done-quiet: " + wantMsg}
	if fmt.Sprint(f.outcomeLog()) != fmt.Sprint(want) {
		t.Fatalf("decide calls = %q, want %q", f.outcomeLog(), want)
	}
}

func TestOutboxUsesSharedPkgOutboxFakeExecutorAndTransport(t *testing.T) {
	f := newOutboxFixture(t, PostModeDirect)
	var executed []outboxpkg.Record
	f.ob.PostExecutor = outboxpkg.ExecutorFunc(func(_ context.Context, r outboxpkg.Record) (string, string, error) {
		executed = append(executed, r)
		return r.Target, "1700000100.000099", nil
	})
	var notices []outboxpkg.Notice
	f.ob.Notifier = nil
	f.ob.Transport = outboxpkg.TransportFunc(func(_ context.Context, n outboxpkg.Notice) error {
		notices = append(notices, n)
		return nil
	})

	// 1. Approved direct post executes through shared Executor boundary and creates watch.
	r := f.submit(t)
	f.dec.answer(r.DecideID, uiPost)
	f.poll(t)
	if len(executed) != 1 || executed[0].Target != "C1" || executed[0].Verbatim != approvedText {
		t.Fatalf("executed = %+v, want 1 post for C1", executed)
	}
	got := f.get(t, r.ID)
	if got.State != OutboxPosted || got.PostTS != "1700000100.000099" || got.WatchID == 0 {
		t.Fatalf("record = %+v, want posted with watch", got)
	}

	// 2. Redraft notice flows through shared Transport boundary.
	r2, err := f.ob.Submit(context.Background(), Draft{
		Channel: "C1", DestName: "#general", Text: "second draft for redraft",
		Owner: "agent-1", Purpose: "announce deploy", Refs: []string{"#12"},
	})
	if err != nil {
		t.Fatal(err)
	}
	f.dec.answer(r2.DecideID, DecideAnswer{Value: "make it shorter", AnsweredBy: "human", Via: "ui"})
	f.poll(t)
	if len(notices) != 2 ||
		notices[0].State != EventOutboxPosted || notices[0].Owner != "agent-1" ||
		notices[1].State != EventOutboxRedraft || notices[1].Owner != "agent-1" {
		t.Fatalf("notices = %+v, want posted then redraft notices", notices)
	}
}

func TestInboundWatcherDecoupledFromAwaitingOutboxWhenOwnPostsNil(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := approveHandoff(t, f)
	f.rec.notes = nil

	// Processor with OwnPosts left nil stays purely focused on inbound watching & footer rules.
	proc := &Processor{
		Store: f.store, Notifier: f.rec, Config: f.ob.Config, Self: expectUser,
		Now: testNow, AfterFunc: func(time.Duration, func()) {},
	}
	m := Message{
		Channel: "C1", ChannelType: "channel", TS: "1700000100.000001", User: expectUser,
		Text: approvedText + "\n" + footerText,
	}
	if err := proc.HandleMessage(context.Background(), m); err != nil {
		t.Fatal(err)
	}
	got := f.get(t, r.ID)
	if got.PostTS != "" || got.WatchID != 0 {
		t.Fatalf("decoupled processor touched awaiting-handoff outbox: %+v", got)
	}
	w, err := f.store.FindWatch(PostRef{Channel: "C1", TS: m.TS})
	if err != nil {
		t.Fatal(err)
	}
	if w.Source != SourceFooter || w.State != StateUnowned {
		t.Fatalf("watch = %+v, want unowned footer watch", w)
	}
}

// newerDraft submits a second draft to the same destination as r.
func newerDraft(t *testing.T, f *outboxFixture, text string) OutboxRecord {
	t.Helper()
	r, err := f.ob.Submit(context.Background(), Draft{
		Channel: "C1", DestName: "#general", Text: text,
		Owner: "agent-1", Purpose: "announce deploy",
	})
	if err != nil {
		t.Fatal(err)
	}
	return r
}

func TestRetryRefusesNewerSameText(t *testing.T) {
	for _, state := range []string{OutboxPending, OutboxApproved, OutboxPosted} {
		t.Run(state, func(t *testing.T) {
			f, r := failedDirect(t)
			neu := newerDraft(t, f, r.Text+"\n")
			if _, err := f.store.DB().Exec(`UPDATE outbox SET state = ? WHERE id = ?`, state, neu.ID); err != nil {
				t.Fatal(err)
			}
			_, err := f.ob.Retry(context.Background(), r.ID, false)
			want := fmt.Sprintf("outbox %d: same text as outbox %d (%s); use --force to retry anyway", r.ID, neu.ID, state)
			if err == nil || err.Error() != want {
				t.Fatalf("err = %v, want %q", err, want)
			}
			if len(f.writer.posts) != 0 || f.get(t, r.ID).State != OutboxFailed {
				t.Errorf("posts %d, state %s", len(f.writer.posts), f.get(t, r.ID).State)
			}
		})
	}
}

func TestRetryForceIgnoresNewerSameText(t *testing.T) {
	f, r := failedDirect(t)
	newerDraft(t, f, r.Text)
	f.reader.msg = Message{User: expectUser, Text: postedBody()}
	got, err := f.ob.Retry(context.Background(), r.ID, true)
	if err != nil {
		t.Fatal(err)
	}
	if got.State != OutboxPosted || len(f.writer.posts) != 1 {
		t.Errorf("state %s posts %d", got.State, len(f.writer.posts))
	}
}

func TestRetryIgnoresOtherDestination(t *testing.T) {
	f, r := failedDirect(t)
	if _, err := f.ob.Submit(context.Background(), Draft{
		Channel: "C2", DestName: "#other", Text: r.Text, Owner: "agent-1", Purpose: "announce deploy",
	}); err != nil {
		t.Fatal(err)
	}
	f.reader.msg = Message{User: expectUser, Text: postedBody()}
	if got, err := f.ob.Retry(context.Background(), r.ID, false); err != nil || got.State != OutboxPosted {
		t.Fatalf("state %s err %v", got.State, err)
	}
}

func TestRetryRefusesNewerSimilarText(t *testing.T) {
	f, r := failedDirect(t)
	neu := newerDraft(t, f, r.Text+" (edited)")
	_, err := f.ob.Retry(context.Background(), r.ID, false)
	var dup *DuplicateError
	if !errors.As(err, &dup) || len(dup.Dups) != 1 || !dup.Dups[0].Similar || dup.Dups[0].ID != neu.ID {
		t.Fatalf("err = %v", err)
	}
	if !strings.Contains(err.Error(), "similar text to") {
		t.Errorf("err = %v", err)
	}
	if d, err := f.store.DuplicatedBy(r); err != nil || len(d) != 0 {
		t.Errorf("DuplicatedBy listed a similar item: %v, %v", d, err)
	}
}

func TestRetryHandoffRefusesNewerSameText(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	r := f.submit(t)
	if _, err := f.store.DB().Exec(`UPDATE outbox SET state = ? WHERE id = ?`, OutboxFailed, r.ID); err != nil {
		t.Fatal(err)
	}
	neu := newerDraft(t, f, r.Text)
	if _, err := f.ob.Retry(context.Background(), r.ID, false); err == nil || !strings.Contains(err.Error(), fmt.Sprintf("outbox %d (pending)", neu.ID)) {
		t.Fatalf("err = %v", err)
	}
}

func TestEditSimilarity(t *testing.T) {
	if got := editSimilarity("abc", "abc"); got != 1 {
		t.Errorf("equal = %v", got)
	}
	if got := editSimilarity("kitten", "sitting"); got < 0.57 || got > 0.58 {
		t.Errorf("kitten/sitting = %v", got)
	}
}

func TestAutoRetryCancelledByNewerSameText(t *testing.T) {
	f, r := failedThenAnswered(t, testNow().Add(30*time.Second))
	neu := newerDraft(t, f, r.Text)
	f.poll(t)
	got := f.get(t, r.ID)
	if got.State != OutboxFailed || f.writer.attempts != 0 {
		t.Fatalf("state %s attempts %d", got.State, f.writer.attempts)
	}
	if want := fmt.Sprintf("outbox %d (pending)", neu.ID); !strings.Contains(got.Reason, "not retried") || !strings.Contains(got.Reason, want) {
		t.Errorf("reason = %q", got.Reason)
	}
}

func TestSubmitRefusesPendingDuplicate(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	first := f.submit(t)

	_, err := f.ob.Submit(context.Background(), Draft{
		Channel: "C1", DestName: "#general", Text: approvedText,
		Owner: "agent-2", Purpose: "second attempt",
	})
	var dup *DuplicatePostError
	if !errors.As(err, &dup) {
		t.Fatalf("err = %v, want *DuplicatePostError", err)
	}
	if dup.Existing.ID != first.ID || dup.Existing.State != OutboxPending {
		t.Errorf("dup.Existing = %+v, want id=%d state=%s", dup.Existing, first.ID, OutboxPending)
	}
	if !strings.Contains(err.Error(), fmt.Sprintf("outbox %d (%s)", first.ID, OutboxPending)) {
		t.Errorf("err = %q, want outbox id and state", err.Error())
	}
	if len(f.dec.items) != 1 {
		t.Errorf("decide items = %d, want 1", len(f.dec.items))
	}
	recs, err := f.store.ListOutbox("")
	if err != nil {
		t.Fatal(err)
	}
	if len(recs) != 1 {
		t.Errorf("outbox records = %d, want 1", len(recs))
	}

	// Different thread, different channel, or different text are allowed.
	for _, d := range []Draft{
		{Channel: "C1", ThreadTS: "1700000000.000100", Text: approvedText, Owner: "agent-1", Purpose: "thread"},
		{Channel: "C2", Text: approvedText, Owner: "agent-1", Purpose: "other channel"},
		{Channel: "C1", Text: approvedText + " (updated)", Owner: "agent-1", Purpose: "new text"},
	} {
		if _, err := f.ob.Submit(context.Background(), d); err != nil {
			t.Errorf("distinct draft %+v refused: %v", d, err)
		}
	}
}

func TestSubmitRefusesActiveStates(t *testing.T) {
	for _, state := range []string{OutboxAwaitingHandoff, OutboxApproved, OutboxPosting} {
		t.Run(state, func(t *testing.T) {
			f := newOutboxFixture(t, PostModeDirect)
			first := f.submit(t)
			moved, err := f.store.moveOutbox(first.ID, []string{OutboxPending}, outboxUpdate{state: state}, testNow())
			if err != nil || !moved {
				t.Fatalf("move to %s = %v, %v", state, moved, err)
			}
			_, err = f.ob.Submit(context.Background(), Draft{
				Channel: "C1", DestName: "#general", Text: approvedText,
				Owner: "agent-1", Purpose: "duplicate",
			})
			var dup *DuplicatePostError
			if !errors.As(err, &dup) || dup.Existing.ID != first.ID || dup.Existing.State != state {
				t.Fatalf("err = %v, want *DuplicatePostError for id=%d state=%s", err, first.ID, state)
			}
			if !strings.Contains(err.Error(), state) {
				t.Errorf("err = %q, want state %s", err.Error(), state)
			}
		})
	}
}

func TestSubmitPostedWindowAndNonBlockingStates(t *testing.T) {
	t.Run("posted inside and outside default 7d window", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeDirect)
		now := testNow()
		f.ob.Now = func() time.Time { return now }

		first := f.submit(t)
		f.dec.answer(first.DecideID, uiPost)
		f.poll(t)
		posted := f.get(t, first.ID)
		if posted.State != OutboxPosted || posted.Permalink == "" {
			t.Fatalf("first = %+v, want posted with permalink", posted)
		}

		// Inside 7 days: refused, naming id, state, and permalink.
		now = now.Add(DefaultPostDuplicateWindow - time.Minute)
		_, err := f.ob.Submit(context.Background(), Draft{
			Channel: "C1", DestName: "#general", Text: approvedText,
			Owner: "agent-1", Purpose: "too soon",
		})
		var dup *DuplicatePostError
		if !errors.As(err, &dup) {
			t.Fatalf("inside window err = %v, want *DuplicatePostError", err)
		}
		for _, want := range []string{fmt.Sprintf("outbox %d", posted.ID), OutboxPosted, posted.Permalink} {
			if !strings.Contains(err.Error(), want) {
				t.Errorf("err = %q, want %q", err.Error(), want)
			}
		}

		// Outside 7 days: allowed.
		now = testNow().Add(DefaultPostDuplicateWindow + time.Second)
		second, err := f.ob.Submit(context.Background(), Draft{
			Channel: "C1", DestName: "#general", Text: approvedText,
			Owner: "agent-1", Purpose: "after window",
		})
		if err != nil {
			t.Fatalf("outside window err = %v", err)
		}
		if second.ID == posted.ID {
			t.Fatalf("unexpected id %d", second.ID)
		}
	})

	t.Run("custom and zero duplicateWindow", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeDirect)
		now := testNow()
		f.ob.Now = func() time.Time { return now }
		f.ob.Config.Post.DuplicateWindow = &Duration{time.Hour}

		first := f.submit(t)
		f.dec.answer(first.DecideID, uiPost)
		f.poll(t)

		now = now.Add(30 * time.Minute)
		if _, err := f.ob.Submit(context.Background(), Draft{Channel: "C1", Text: approvedText, Owner: "a", Purpose: "p"}); err == nil {
			t.Fatal("expected duplicate refusal inside custom 1h window")
		}
		now = now.Add(31 * time.Minute)
		r2, err := f.ob.Submit(context.Background(), Draft{Channel: "C1", Text: approvedText, Owner: "a", Purpose: "p"})
		if err != nil {
			t.Fatalf("outside custom 1h window: %v", err)
		}
		// Zero duplicateWindow disables posted blocking but still blocks pending.
		f.ob.Config.Post.DuplicateWindow = &Duration{0}
		if _, err := f.ob.Submit(context.Background(), Draft{Channel: "C1", Text: approvedText, Owner: "a", Purpose: "p"}); err == nil {
			t.Fatalf("pending r2 (%d) should still block even with duplicateWindow=0", r2.ID)
		}
		if _, err := f.ob.Cancel(context.Background(), r2.ID, "drop"); err != nil {
			t.Fatal(err)
		}
		if _, err := f.ob.Submit(context.Background(), Draft{Channel: "C1", Text: approvedText, Owner: "a", Purpose: "p"}); err != nil {
			t.Fatalf("duplicateWindow=0 should allow posted resubmission: %v", err)
		}
	})

	for _, state := range []string{OutboxCancelled, OutboxDropped, OutboxRejected, OutboxNeedsRedraft, OutboxFailed} {
		t.Run("non-blocking "+state, func(t *testing.T) {
			f := newOutboxFixture(t, PostModeHandoff)
			finishAs(t, f, state, "done without post")
			if _, err := f.ob.Submit(context.Background(), Draft{
				Channel: "C1", DestName: "#general", Text: approvedText,
				Owner: "agent-1", Purpose: "resubmit",
			}); err != nil {
				t.Fatalf("resubmit after %s: %v", state, err)
			}
		})
	}
}

func TestAllowDuplicateAndPrePostDuplicateCheck(t *testing.T) {
	t.Run("allowDuplicate overrides submit and pre-post checks", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeDirect)
		r1 := f.submit(t)

		// Submit intentional duplicate while r1 is still pending.
		r2, err := f.ob.Submit(context.Background(), Draft{
			Channel: "C1", DestName: "#general", Text: approvedText,
			Owner: "agent-1", Purpose: "intentional repost", AllowDuplicate: true,
		})
		if err != nil {
			t.Fatalf("Submit with AllowDuplicate: %v", err)
		}
		if !r2.AllowDuplicate {
			t.Fatal("r2.AllowDuplicate = false, want true")
		}
		// Approving r1 first must still post (newer AllowDuplicate draft does not block r1).
		f.dec.answer(r1.DecideID, uiPost)
		f.poll(t)
		if got := f.get(t, r1.ID); got.State != OutboxPosted {
			t.Fatalf("r1 state = %s, want posted", got.State)
		}
		// Approving r2 after r1 is posted must also post because r2 has AllowDuplicate.
		f.dec.answer(r2.DecideID, uiPost)
		f.poll(t)
		if got := f.get(t, r2.ID); got.State != OutboxPosted {
			t.Fatalf("r2 state = %s, want posted", got.State)
		}
		if len(f.writer.posts) != 2 {
			t.Fatalf("posts = %d, want 2", len(f.writer.posts))
		}
	})

	t.Run("pre-post check catches bypassed approved record when posted exists", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeDirect)
		r1 := f.submit(t)
		f.dec.answer(r1.DecideID, uiPost)
		f.poll(t)
		if len(f.writer.posts) != 1 {
			t.Fatalf("posts = %d, want 1", len(f.writer.posts))
		}

		// Insert a second record directly as approved, skipping Submit.
		now := testNow().Unix()
		res, err := f.store.DB().Exec(`INSERT INTO outbox
(channel, requested_to, thread_ts, dest_name, parent_link, text, text_hash, owner, purpose, refs, state, schema_version, created_at, updated_at)
VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)`,
			"C1", "C1", "", "#general", "", approvedText, TextHash(approvedText), "agent-2", "bypassed", "", OutboxApproved, OutboxSchemaVersion, now, now)
		if err != nil {
			t.Fatal(err)
		}
		id2, err := res.LastInsertId()
		if err != nil {
			t.Fatal(err)
		}
		f.poll(t)
		got2 := f.get(t, id2)
		if got2.State != OutboxRejected || !strings.Contains(got2.Reason, fmt.Sprintf("outbox %d", r1.ID)) {
			t.Fatalf("bypassed record = %+v, want rejected naming r1", got2)
		}
		if len(f.writer.posts) != 1 {
			t.Fatalf("posts = %d, want 1 (no double post)", len(f.writer.posts))
		}
	})

	t.Run("pre-post check catches concurrent pending records in direct mode", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeDirect)
		r1 := f.submit(t)

		// Insert a second pending record directly, skipping Submit, and file its decide item.
		decideID2, err := f.dec.Ask(context.Background(), DefaultDecideOwner, "dup", approvedText)
		if err != nil {
			t.Fatal(err)
		}
		now := testNow().Unix()
		res, err := f.store.DB().Exec(`INSERT INTO outbox
(channel, requested_to, thread_ts, dest_name, parent_link, text, text_hash, owner, purpose, refs, state, decide_id, schema_version, created_at, updated_at)
VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)`,
			"C1", "C1", "", "#general", "", approvedText, TextHash(approvedText), "agent-2", "bypassed", "", OutboxPending, decideID2, OutboxSchemaVersion, now, now)
		if err != nil {
			t.Fatal(err)
		}
		id2, err := res.LastInsertId()
		if err != nil {
			t.Fatal(err)
		}

		// Both approved before poll: r1 posts, r2 is rejected at promoteApproved/postDirect.
		f.dec.answer(r1.DecideID, uiPost)
		f.dec.answer(decideID2, uiPost)
		f.poll(t)
		if got1 := f.get(t, r1.ID); got1.State != OutboxPosted {
			t.Fatalf("r1 = %+v, want posted", got1)
		}
		if got2 := f.get(t, id2); got2.State != OutboxRejected {
			t.Fatalf("r2 = %+v, want rejected", got2)
		}
		if len(f.writer.posts) != 1 {
			t.Fatalf("posts = %d, want 1", len(f.writer.posts))
		}
	})

	t.Run("pre-post check catches bypassed pending record in handoff mode", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeHandoff)
		r1 := approveHandoff(t, f)
		f.rec.notes = nil

		decideID2, err := f.dec.Ask(context.Background(), DefaultDecideOwner, "dup", approvedText)
		if err != nil {
			t.Fatal(err)
		}
		now := testNow().Unix()
		res, err := f.store.DB().Exec(`INSERT INTO outbox
(channel, requested_to, thread_ts, dest_name, parent_link, text, text_hash, owner, purpose, refs, state, decide_id, schema_version, created_at, updated_at)
VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)`,
			"C1", "C1", "", "#general", "", approvedText, TextHash(approvedText), "agent-2", "bypassed", "", OutboxPending, decideID2, OutboxSchemaVersion, now, now)
		if err != nil {
			t.Fatal(err)
		}
		id2, err := res.LastInsertId()
		if err != nil {
			t.Fatal(err)
		}

		f.dec.answer(decideID2, uiPost)
		f.poll(t)
		got2 := f.get(t, id2)
		if got2.State != OutboxRejected || !strings.Contains(got2.Reason, fmt.Sprintf("outbox %d (%s)", r1.ID, OutboxAwaitingHandoff)) {
			t.Fatalf("r2 = %+v, want rejected naming awaiting-handoff r1", got2)
		}
		for _, ev := range f.events() {
			if strings.HasPrefix(ev, EventOutboxReady) {
				t.Errorf("unexpected ready event for duplicate: %v", f.events())
			}
		}
	})

	t.Run("supersedes same text on pending draft is allowed", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeHandoff)
		r1 := f.submit(t)
		r2, err := f.ob.Submit(context.Background(), Draft{
			Channel: "C1", DestName: "#general", Text: approvedText,
			Owner: "agent-1", Purpose: "updated purpose", Supersedes: r1.ID,
		})
		if err != nil {
			t.Fatalf("supersedes with same text refused: %v", err)
		}
		if got1 := f.get(t, r1.ID); got1.State != OutboxCancelled {
			t.Errorf("r1 state = %s, want cancelled", got1.State)
		}
		if r2.State != OutboxPending {
			t.Errorf("r2 state = %s, want pending", r2.State)
		}
	})

	t.Run("dm user id duplicate blocked even after channel rewritten to D", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeDirect)
		r1, err := f.ob.Submit(context.Background(), Draft{
			Channel: "U123", RequestedTo: "U123", Text: approvedText,
			Owner: "agent-1", Purpose: "dm",
		})
		if err != nil {
			t.Fatal(err)
		}
		f.dec.answer(r1.DecideID, uiPost)
		f.poll(t)
		// Simulate notePostedChannel rewriting U123 -> D456.
		if err := f.ob.notePostedChannel(&r1, "D456"); err != nil {
			t.Fatal(err)
		}

		_, err = f.ob.Submit(context.Background(), Draft{
			Channel: "U123", RequestedTo: "U123", Text: approvedText,
			Owner: "agent-1", Purpose: "dup dm",
		})
		var dup *DuplicatePostError
		if !errors.As(err, &dup) || dup.Existing.ID != r1.ID {
			t.Fatalf("err = %v, want *DuplicatePostError for %d", err, r1.ID)
		}
	})

	t.Run("canned duplicate refused unless AllowDuplicate", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeDirect)
		f.ob.Config.Canned = []CannedResponse{{
			ID: "howto", Scope: CannedScopeThreadReplyOnly, Text: "Canned reply.",
		}}
		r1, err := f.ob.Submit(context.Background(), Draft{
			Channel: "C1", ThreadTS: "1700000001.000001", CannedID: "howto",
			Owner: "agent-1", Purpose: "first",
		})
		if err != nil {
			t.Fatal(err)
		}
		_, err = f.ob.Submit(context.Background(), Draft{
			Channel: "C1", ThreadTS: "1700000001.000001", CannedID: "howto",
			Owner: "agent-1", Purpose: "dup",
		})
		var dup *DuplicatePostError
		if !errors.As(err, &dup) || dup.Existing.ID != r1.ID {
			t.Fatalf("err = %v, want *DuplicatePostError for %d", err, r1.ID)
		}
		if _, err := f.ob.Submit(context.Background(), Draft{
			Channel: "C1", ThreadTS: "1700000001.000001", CannedID: "howto",
			Owner: "agent-1", Purpose: "intentional", AllowDuplicate: true,
		}); err != nil {
			t.Fatalf("canned AllowDuplicate failed: %v", err)
		}
	})
}

func TestSubmitRecordsOwnerUnchecked(t *testing.T) {
	f := newOutboxFixture(t, PostModeDirect)
	f.ob.Config.Canned = []CannedResponse{{
		ID: "howto", Scope: CannedScopeThreadReplyOnly, Text: "Canned reply.",
	}}

	r1, err := f.ob.Submit(context.Background(), Draft{
		Channel: "C1", Text: approvedText, Owner: "other-agent", OwnerUnchecked: true, Purpose: "unchecked test",
	})
	if err != nil {
		t.Fatal(err)
	}
	if !r1.OwnerUnchecked {
		t.Fatal("r1.OwnerUnchecked = false, want true")
	}
	got, err := f.store.GetOutbox(r1.ID)
	if err != nil || !got.OwnerUnchecked {
		t.Fatalf("GetOutbox(%d) = %+v, err %v", r1.ID, got, err)
	}
	if q := f.dec.questions[r1.DecideID]; !strings.Contains(q, "Requested by: other-agent (unchecked)") {
		t.Errorf("decide question = %q, want Requested by: other-agent (unchecked)", q)
	}

	r2, err := f.ob.Submit(context.Background(), Draft{
		Channel: "C1", ThreadTS: "1700000001.000001", CannedID: "howto",
		Owner: "other-agent", OwnerUnchecked: true, Purpose: "canned unchecked",
	})
	if err != nil {
		t.Fatal(err)
	}
	if !r2.OwnerUnchecked {
		t.Fatal("r2.OwnerUnchecked = false, want true")
	}
}

func TestDirectModeNotifiesOutcomeOnlyOnHumanUIApproval(t *testing.T) {
	f := newOutboxFixture(t, PostModeDirect)
	r := f.submit(t)
	f.dec.answer(r.DecideID, uiPost)
	f.poll(t)

	if ev := f.events(); len(ev) != 1 || ev[0] != EventOutboxPosted+">agent-1" {
		t.Fatalf("events = %v, want [%s>agent-1]", ev, EventOutboxPosted)
	}
	note := f.rec.notes[0]
	if strings.Contains(note.Message, "approved post ready:") {
		t.Errorf("direct mode asked an agent to post: %q", note.Message)
	}
	if !strings.Contains(note.Message, "Posted Slack draft outbox") || note.PostLink == "" {
		t.Errorf("note = %+v, want informational posted notice with permalink", note)
	}
}

func TestOutboxRefusesLocalOperationsInHubMode(t *testing.T) {
	f := newOutboxFixture(t, PostModeHub)
	f.ob.Config.Post = PostConfig{Mode: PostModeHub, HubCommand: Command{"hub-sw"}}
	f.ob.Config.FooterPattern = Regexp{}

	if _, err := f.ob.Submit(context.Background(), Draft{
		Channel: "C1", Text: approvedText, Owner: "agent-1", Purpose: "test",
	}); err == nil || !strings.Contains(err.Error(), "hub") {
		t.Errorf("Submit err = %v, want hub mode refusal", err)
	}
	if err := f.ob.Poll(context.Background()); err == nil || !strings.Contains(err.Error(), "hub") {
		t.Errorf("Poll err = %v, want hub mode refusal", err)
	}
	if err := f.ob.Poke(context.Background(), "D-1"); err == nil || !strings.Contains(err.Error(), "hub") {
		t.Errorf("Poke err = %v, want hub mode refusal", err)
	}
	if _, err := f.ob.Retry(context.Background(), 1, false); err == nil || !strings.Contains(err.Error(), "hub") {
		t.Errorf("Retry err = %v, want hub mode refusal", err)
	}
}
