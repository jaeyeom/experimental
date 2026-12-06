package slackwatch

import (
	"bytes"
	"context"
	"errors"
	"log/slog"
	"slices"
	"strings"
	"testing"
)

func TestFindPlainAtMentions(t *testing.T) {
	cases := []struct {
		name string
		text string
		want []string
	}{
		{
			name: "first last",
			text: "Hey @First Last, please take a look.",
			want: []string{"@First Last"},
		},
		{
			name: "single capitalized name",
			text: "cc @Alice on this",
			want: []string{"@Alice"},
		},
		{
			name: "multiple mentions and delimiters",
			text: "(@Bob) and *@Carol*\n- @Dave",
			want: []string{"@Bob", "@Carol", "@Dave"},
		},
		{
			name: "email addresses ignored",
			text: "Mail foo@Example.com, alice.bob+tag@Domain.org, or @ada@Example.com",
			want: nil,
		},
		{
			name: "special mentions ignored",
			text: "Heads up @here, @channel, @everyone, @HERE, @Channel, <!here>, <!channel>",
			want: nil,
		},
		{
			name: "slack tokens ignored",
			text: "Ping <@U123>, <@W456>, <@U789|Alice>, <!subteam^S1|@Team>, <mailto:a@Example.com|a@Example.com>",
			want: nil,
		},
		{
			name: "urls and code ignored",
			text: "See https://example.com/@Alice/post and `@Bob` and ```\n@Carol\n```",
			want: nil,
		},
		{
			name: "lowercase and non-word ignored",
			text: "hey @alice or @123 or @ alone",
			want: nil,
		},
		{
			name: "mixed valid and plain",
			text: "Hi <@U123>, ask @Bob and mail foo@Example.com or @here",
			want: []string{"@Bob"},
		},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			got := FindPlainAtMentions(tc.text)
			if !slices.Equal(got, tc.want) {
				t.Errorf("FindPlainAtMentions(%q) = %q, want %q", tc.text, got, tc.want)
			}
		})
	}
}

func TestSubmitPlainAtPolicy(t *testing.T) {
	t.Run("default refuses and allow-plain-at overrides", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeHandoff)
		_, err := f.ob.Submit(context.Background(), Draft{
			Channel: "C1", Text: "Hi @First Last", Owner: "agent-1", Purpose: "p",
		})
		var plainErr *PlainAtMentionError
		if !errors.As(err, &plainErr) {
			t.Fatalf("Submit error = %v, want *PlainAtMentionError", err)
		}
		if !strings.Contains(err.Error(), "@First Last") || !strings.Contains(err.Error(), "--allow-plain-at") {
			t.Errorf("error = %q, want @First Last and --allow-plain-at", err.Error())
		}
		if len(f.dec.items) != 0 {
			t.Fatal("refused draft filed a decide item")
		}

		r, err := f.ob.Submit(context.Background(), Draft{
			Channel: "C1", Text: "Hi @First Last", Owner: "agent-1", Purpose: "p", AllowPlainAt: true,
		})
		if err != nil {
			t.Fatalf("Submit with AllowPlainAt: %v", err)
		}
		if r.Text != "Hi @First Last" {
			t.Errorf("r.Text = %q", r.Text)
		}
	})

	t.Run("warn logs warning and continues", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeHandoff)
		var logs bytes.Buffer
		f.ob.Logger = slog.New(slog.NewTextHandler(&logs, nil))
		f.ob.Config.Post.PlainAt = PostPlainAtWarn
		r, err := f.ob.Submit(context.Background(), Draft{
			Channel: "C1", Text: "Hi @First Last", Owner: "agent-1", Purpose: "p",
		})
		if err != nil {
			t.Fatalf("Submit with warn: %v", err)
		}
		if r.Text != "Hi @First Last" {
			t.Errorf("r.Text = %q", r.Text)
		}
		if !strings.Contains(logs.String(), "@First Last") {
			t.Errorf("warn logs = %q, want @First Last", logs.String())
		}
	})

	t.Run("allow skips check silently", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeHandoff)
		var logs bytes.Buffer
		f.ob.Logger = slog.New(slog.NewTextHandler(&logs, nil))
		f.ob.Config.Post.PlainAt = PostPlainAtAllow
		if _, err := f.ob.Submit(context.Background(), Draft{
			Channel: "C1", Text: "Hi @First Last", Owner: "agent-1", Purpose: "p",
		}); err != nil {
			t.Fatalf("Submit with allow: %v", err)
		}
		if logs.Len() != 0 {
			t.Errorf("unexpected logs under allow: %q", logs.String())
		}
	})

	t.Run("emails and special mentions pass under refuse", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeHandoff)
		if _, err := f.ob.Submit(context.Background(), Draft{
			Channel: "C1", Text: "Ping @here and @channel or mail alice@Example.com", Owner: "agent-1", Purpose: "p",
		}); err != nil {
			t.Fatalf("Submit safe @ text: %v", err)
		}
	})
}

func TestSubmitPreviewRendersMentionLabelsOverRawHash(t *testing.T) {
	f := newOutboxFixture(t, PostModeHandoff)
	f.ob.Names = testNames(t, &fakeInfo{users: map[string]NamedUser{
		"U123": {ID: "U123", Name: "Alice"},
		"W456": {ID: "W456", Name: "Bob", Display: "Bobby"},
	}}, nil)

	const raw = "Hi <@U123>, <@W456|old>, and <@U999>"
	r, err := f.ob.Submit(context.Background(), Draft{
		Channel: "C1", DestName: "#general", Text: raw, Owner: "agent-1", Purpose: "preview",
	})
	if err != nil {
		t.Fatalf("Submit: %v", err)
	}
	if r.Text != raw || r.TextHash != TextHash(raw) {
		t.Errorf("stored = (%q, %q), want (%q, %q)", r.Text, r.TextHash, raw, TextHash(raw))
	}
	wantPreview := "Hi @Alice (U123), @Bobby (W456), and <@U999>"
	if got := f.dec.verbatims["D-1"]; got != wantPreview {
		t.Errorf("preview = %q, want %q", got, wantPreview)
	}
	if !strings.Contains(f.dec.questions["D-1"], TextHash(raw)[:8]) {
		t.Errorf("question missing raw hash %s:\n%s", TextHash(raw)[:8], f.dec.questions["D-1"])
	}
}

func TestSubmitResolveMentions(t *testing.T) {
	t.Run("resolves unique mentions before hash and preview", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeHandoff)
		f.ob.Config.Post.ResolveMentions = true
		f.ob.Users = &UserLookup{
			Store: f.store, Now: testNow, TTL: DefaultChannelCacheTTL,
			List: userListFunc(func(context.Context, string) (UserPage, error) {
				return UserPage{Users: []NamedUser{
					{ID: "U123", Name: "alice", Display: "Alice", RealName: "First Last"},
					{ID: "U234", Name: "bob", Display: "Bob"},
					{ID: "U1", Name: "sam1", Display: "Sam"},
					{ID: "U2", Name: "sam2", Display: "Sam"},
				}}, nil
			}),
		}
		f.ob.Names = testNames(t, &fakeInfo{users: map[string]NamedUser{
			"U123": {ID: "U123", Name: "First Last", Display: "Alice"},
			"U234": {ID: "U234", Name: "Bob"},
		}}, nil)

		r, err := f.ob.Submit(context.Background(), Draft{
			Channel: "C1", Text: "Hi @First Last and @bob, cc mail@Example.com and @here", Owner: "agent-1", Purpose: "resolve",
		})
		if err != nil {
			t.Fatalf("Submit: %v", err)
		}
		const wantRaw = "Hi <@U123> and <@U234>, cc mail@Example.com and @here"
		if r.Text != wantRaw || r.TextHash != TextHash(wantRaw) {
			t.Errorf("stored = (%q, %q), want (%q, %q)", r.Text, r.TextHash, wantRaw, TextHash(wantRaw))
		}
		const wantPreview = "Hi @Alice (U123) and @Bob (U234), cc mail@Example.com and @here"
		if got := f.dec.verbatims["D-1"]; got != wantPreview {
			t.Errorf("preview = %q, want %q", got, wantPreview)
		}
	})

	t.Run("missing scope leaves text unchanged and plain-at check applies", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeHandoff)
		var logs bytes.Buffer
		f.ob.Logger = slog.New(slog.NewTextHandler(&logs, nil))
		f.ob.Config.Post.ResolveMentions = true
		f.ob.Config.Post.PlainAt = PostPlainAtWarn
		f.ob.Users = &UserLookup{
			Store: f.store, Now: testNow, TTL: DefaultChannelCacheTTL,
			List: userListFunc(func(context.Context, string) (UserPage, error) {
				return UserPage{}, errors.New("slack users.list: missing_scope")
			}),
		}
		r, err := f.ob.Submit(context.Background(), Draft{
			Channel: "C1", Text: "Hi @First Last", Owner: "agent-1", Purpose: "missing scope",
		})
		if err != nil {
			t.Fatalf("Submit: %v", err)
		}
		if r.Text != "Hi @First Last" {
			t.Errorf("r.Text = %q, want unchanged", r.Text)
		}
		if !strings.Contains(logs.String(), "plain-text @mention") {
			t.Errorf("logs = %q, want plain-text @mention warning", logs.String())
		}
	})

	t.Run("ambiguous mention is left unchanged and refused by default", func(t *testing.T) {
		f := newOutboxFixture(t, PostModeHandoff)
		f.ob.Config.Post.ResolveMentions = true
		f.ob.Users = &UserLookup{
			Store: f.store, Now: testNow, TTL: DefaultChannelCacheTTL,
			List: userListFunc(func(context.Context, string) (UserPage, error) {
				return UserPage{Users: []NamedUser{
					{ID: "U1", Name: "sam1", Display: "Sam"},
					{ID: "U2", Name: "sam2", Display: "Sam"},
				}}, nil
			}),
		}
		_, err := f.ob.Submit(context.Background(), Draft{
			Channel: "C1", Text: "Hi @Sam", Owner: "agent-1", Purpose: "ambiguous",
		})
		var plainErr *PlainAtMentionError
		if !errors.As(err, &plainErr) {
			t.Fatalf("err = %v, want *PlainAtMentionError", err)
		}
	})
}
