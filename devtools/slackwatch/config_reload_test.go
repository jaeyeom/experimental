package slackwatch

import (
	"bytes"
	"context"
	"fmt"
	"log/slog"
	"os"
	"path/filepath"
	"reflect"
	"regexp"
	"slices"
	"strings"
	"sync"
	"sync/atomic"
	"testing"
	"time"
)

func boolPtr(v bool) *bool             { return &v }
func durPtr(d time.Duration) *Duration { return &Duration{Duration: d} }

// TestDiffConfigCoversEveryField uses reflection to ensure every field
// in Config and its nested config structs is classified as either applied
// or needsRestart by DiffConfig.
func TestDiffConfigCoversEveryField(t *testing.T) {
	base := defaultConfig()
	base.Inbound = &InboundConfig{Target: "t1", Kinds: []string{inboundDM}}
	base.Enrich = []EnrichConfig{{Match: Regexp{regexp.MustCompile("a")}, Command: Command{"cmd"}, TimeoutSeconds: 5}}
	base.Canned = []CannedResponse{{ID: "c1", Scope: CannedScopeThreadReplyOnly, Text: "hi"}}

	tests := []struct {
		name        string
		mutate      func(*Config)
		wantApplied string
		wantRestart string
	}{
		// Top-level Config fields.
		{name: "NotifyTemplate", mutate: func(c *Config) { c.NotifyTemplate = "echo new" }, wantApplied: "notifyTemplate"},
		{name: "LivenessTemplate", mutate: func(c *Config) { c.LivenessTemplate = "true" }, wantApplied: "livenessTemplate"},
		{name: "NotifyTimeout", mutate: func(c *Config) { c.NotifyTimeout = Duration{5 * time.Second} }, wantApplied: "notifyTimeout"},
		{name: "NotifyCheckCommand", mutate: func(c *Config) { c.NotifyCheckCommand = "check" }, wantApplied: "notifyCheckCommand"},
		{name: "OwnerCheckCommand", mutate: func(c *Config) { c.OwnerCheckCommand = "whoami" }, wantApplied: "ownerCheckCommand"},
		{name: "NotifyRetryAfter", mutate: func(c *Config) { c.NotifyRetryAfter = []Duration{} }, wantApplied: "notifyRetryAfter"},
		{name: "Targets", mutate: func(c *Config) { c.Targets = map[string]string{"a": "b"} }, wantApplied: "targets"},
		{name: "FallbackTarget", mutate: func(c *Config) { c.FallbackTarget = "fb" }, wantApplied: "fallbackTarget"},
		{name: "FooterPattern", mutate: func(c *Config) { c.FooterPattern = Regexp{regexp.MustCompile("foo")} }, wantApplied: "footerPattern"},
		{name: "NotifySelf", mutate: func(c *Config) { c.NotifySelf = true }, wantApplied: "notifySelf"},
		{name: "SweepInterval", mutate: func(c *Config) { c.SweepInterval = Duration{time.Minute} }, wantApplied: "sweepInterval"},
		{name: "QuietExpiry", mutate: func(c *Config) { c.QuietExpiry = Duration{time.Hour} }, wantApplied: "quietExpiry"},
		{name: "ReopenWindow", mutate: func(c *Config) { c.ReopenWindow = Duration{time.Hour} }, wantApplied: "reopenWindow"},
		{name: "ReopenOn", mutate: func(c *Config) { c.ReopenOn = ReopenOnAddressed }, wantApplied: "reopenOn"},
		{name: "UnownedGrace", mutate: func(c *Config) { c.UnownedGrace = Duration{time.Second} }, wantApplied: "unownedGrace"},
		{name: "ExcerptLimit", mutate: func(c *Config) { c.ExcerptLimit = 42 }, wantApplied: "excerptLimit"},
		{name: "DBPath", mutate: func(c *Config) { c.DBPath = "/other.db" }, wantRestart: "dbPath"},
		{name: "TokenFile", mutate: func(c *Config) { c.TokenFile = "/other.tok" }, wantRestart: "tokenFile"},
		{name: "ChannelCacheTTL", mutate: func(c *Config) { c.ChannelCacheTTL = Duration{time.Minute} }, wantApplied: "channelCacheTtl"},
		{name: "ChannelLookupWait", mutate: func(c *Config) { c.ChannelLookupWait = Duration{time.Second} }, wantApplied: "channelLookupWait"},
		{name: "Outbox", mutate: func(c *Config) { c.Outbox = "ops/outbox" }, wantApplied: "outbox"},
		{name: "DecideCommand", mutate: func(c *Config) { c.DecideCommand = Command{"/bin/decide"} }, wantApplied: "decideCommand"},
		{name: "Inbound", mutate: func(c *Config) { c.Inbound = nil }, wantApplied: "inbound"},
		{name: "Canned", mutate: func(c *Config) { c.Canned = nil }, wantApplied: "canned"},
		{name: "Enrich", mutate: func(c *Config) { c.Enrich = nil }, wantApplied: "enrich"},

		// PostConfig fields.
		{name: "Post.Mode", mutate: func(c *Config) { c.Post.Mode = PostModeDirect }, wantRestart: "post.mode"},
		{name: "Post.Agent", mutate: func(c *Config) { c.Post.Agent = "agent" }, wantApplied: "post.agent"},
		{name: "Post.ExpectUser", mutate: func(c *Config) { c.Post.ExpectUser = "U1" }, wantApplied: "post.expectUser"},
		{name: "Post.PinSalt", mutate: func(c *Config) { c.Post.PinSalt = "salt" }, wantApplied: "post.pinSalt"},
		{name: "Post.TokenPin", mutate: func(c *Config) { c.Post.TokenPin = "pin" }, wantApplied: "post.tokenPin"},
		{name: "Post.WriteTokenFile", mutate: func(c *Config) { c.Post.WriteTokenFile = "/w.tok" }, wantApplied: "post.writeTokenFile"},
		{name: "Post.Footer", mutate: func(c *Config) { c.Post.Footer = "footer" }, wantApplied: "post.footer"},
		{name: "Post.HubCommand", mutate: func(c *Config) { c.Post.HubCommand = Command{"hub"} }, wantApplied: "post.hubCommand"},
		{name: "Post.DecideOwner", mutate: func(c *Config) { c.Post.DecideOwner = "owner" }, wantApplied: "post.decideOwner"},
		{name: "Post.DecideNotifyPane", mutate: func(c *Config) { c.Post.DecideNotifyPane = "pane" }, wantApplied: "post.decideNotifyPane"},
		{name: "Post.StuckAfter", mutate: func(c *Config) { c.Post.StuckAfter = Duration{time.Minute} }, wantApplied: "post.stuckAfter"},
		{name: "Post.SuccessReply", mutate: func(c *Config) { c.Post.SuccessReply = PostSuccessReplyReply }, wantApplied: "post.successReply"},
		{name: "Post.DuplicateWindow", mutate: func(c *Config) { c.Post.DuplicateWindow = durPtr(time.Hour) }, wantApplied: "post.duplicateWindow"},
		{name: "Post.PlainAt", mutate: func(c *Config) { c.Post.PlainAt = PostPlainAtWarn }, wantApplied: "post.plainAt"},
		{name: "Post.ResolveMentions", mutate: func(c *Config) { c.Post.ResolveMentions = true }, wantApplied: "post.resolveMentions"},

		// InboundConfig fields.
		{name: "Inbound.Target", mutate: func(c *Config) { c.Inbound.Target = "t2" }, wantApplied: "inbound.target"},
		{name: "Inbound.Kinds", mutate: func(c *Config) { c.Inbound.Kinds = []string{inboundMention} }, wantApplied: "inbound.kinds"},
		{name: "Inbound.IgnoreAuthors", mutate: func(c *Config) { c.Inbound.IgnoreAuthors = []string{"UBOT"} }, wantApplied: "inbound.ignoreAuthors"},
		{name: "Inbound.IgnoreChannels", mutate: func(c *Config) { c.Inbound.IgnoreChannels = []string{"C1"} }, wantApplied: "inbound.ignoreChannels"},

		// NamesConfig fields.
		{name: "Names.Command", mutate: func(c *Config) { c.Names.Command = Command{"lookup"} }, wantApplied: "names.command"},
		{name: "Names.Timeout", mutate: func(c *Config) { c.Names.Timeout = durPtr(time.Second) }, wantApplied: "names.timeout"},
		{name: "Names.UsersInfo", mutate: func(c *Config) { c.Names.UsersInfo = boolPtr(false) }, wantApplied: "names.users_info"},
		{name: "Names.CacheTTL", mutate: func(c *Config) { c.Names.CacheTTL = durPtr(time.Minute) }, wantApplied: "names.cacheTtl"},
		{name: "Names.MaxWait", mutate: func(c *Config) { c.Names.MaxWait = durPtr(time.Second) }, wantApplied: "names.maxWait"},

		// CannedResponse fields.
		{name: "Canned.ID", mutate: func(c *Config) { c.Canned[0].ID = "c2" }, wantApplied: "canned"},
		{name: "Canned.Scope", mutate: func(c *Config) { c.Canned[0].Scope = "other" }, wantApplied: "canned"},
		{name: "Canned.Text", mutate: func(c *Config) { c.Canned[0].Text = "bye" }, wantApplied: "canned"},

		// EnrichConfig fields.
		{name: "Enrich.Match", mutate: func(c *Config) { c.Enrich[0].Match = Regexp{regexp.MustCompile("b")} }, wantApplied: "enrich"},
		{name: "Enrich.Command", mutate: func(c *Config) { c.Enrich[0].Command = Command{"other"} }, wantApplied: "enrich"},
		{name: "Enrich.TimeoutSeconds", mutate: func(c *Config) { c.Enrich[0].TimeoutSeconds = 9 }, wantApplied: "enrich"},
	}

	covered := make(map[string]bool, len(tests))
	for _, tc := range tests {
		covered[tc.name] = true
		t.Run(tc.name, func(t *testing.T) {
			next := cloneTestConfig(base)
			tc.mutate(&next)
			applied, restart := DiffConfig(base, next)
			if tc.wantApplied != "" {
				if !slices.Equal(applied, []string{tc.wantApplied}) || len(restart) != 0 {
					t.Fatalf("DiffConfig = (applied=%v, restart=%v), want (applied=[%s], restart=[])",
						applied, restart, tc.wantApplied)
				}
				return
			}
			if !slices.Equal(restart, []string{tc.wantRestart}) || len(applied) != 0 {
				t.Fatalf("DiffConfig = (applied=%v, restart=%v), want (applied=[], restart=[%s])",
					applied, restart, tc.wantRestart)
			}
		})
	}

	// Ensure no new struct field was added without updating DiffConfig and this test.
	structs := []struct {
		prefix string
		typ    reflect.Type
	}{
		{"", reflect.TypeFor[Config]()},
		{"Post.", reflect.TypeFor[PostConfig]()},
		{"Inbound.", reflect.TypeFor[InboundConfig]()},
		{"Names.", reflect.TypeFor[NamesConfig]()},
		{"Canned.", reflect.TypeFor[CannedResponse]()},
		{"Enrich.", reflect.TypeFor[EnrichConfig]()},
	}
	for _, s := range structs {
		for i := range s.typ.NumField() {
			f := s.typ.Field(i)
			name := s.prefix + f.Name
			if name == "Post" || name == "Names" {
				continue
			}
			if !covered[name] {
				t.Errorf("field %s is not covered in TestDiffConfigCoversEveryField", name)
			}
		}
	}
}

func cloneTestConfig(c Config) Config {
	out := c
	if c.Inbound != nil {
		in := *c.Inbound
		in.Kinds = slices.Clone(in.Kinds)
		in.IgnoreAuthors = slices.Clone(in.IgnoreAuthors)
		in.IgnoreChannels = slices.Clone(in.IgnoreChannels)
		out.Inbound = &in
	}
	out.Canned = slices.Clone(c.Canned)
	out.Enrich = slices.Clone(c.Enrich)
	if c.Targets != nil {
		out.Targets = make(map[string]string, len(c.Targets))
		for k, v := range c.Targets {
			out.Targets[k] = v
		}
	}
	return out
}

func TestDiffConfigEqualityEdgeCases(t *testing.T) {
	a := defaultConfig()
	a.FooterPattern = Regexp{regexp.MustCompile("^-- ")}
	a.Enrich = []EnrichConfig{{Match: Regexp{regexp.MustCompile("x")}, Command: Command{"c"}, TimeoutSeconds: 3}}
	a.Post.DuplicateWindow = durPtr(time.Hour)
	a.Names.UsersInfo = boolPtr(true)

	b := defaultConfig()
	b.FooterPattern = Regexp{regexp.MustCompile("^-- ")}
	b.Enrich = []EnrichConfig{{Match: Regexp{regexp.MustCompile("x")}, Command: Command{"c"}, TimeoutSeconds: 3}}
	b.Post.DuplicateWindow = durPtr(time.Hour)
	b.Names.UsersInfo = boolPtr(true)
	b.Targets = map[string]string{}

	if applied, restart := DiffConfig(a, b); len(applied) != 0 || len(restart) != 0 {
		t.Fatalf("equivalent configs reported diff: applied=%v restart=%v", applied, restart)
	}

	b.NotifyRetryAfter = []Duration{}
	a.NotifyRetryAfter = nil
	applied, _ := DiffConfig(a, b)
	if !slices.Equal(applied, []string{"notifyRetryAfter"}) {
		t.Fatalf("nil vs empty NotifyRetryAfter: applied=%v, want [notifyRetryAfter]", applied)
	}
}

func TestValidateReloadConfig(t *testing.T) {
	dir := t.TempDir()
	write := func(name, body string) string {
		p := filepath.Join(dir, name)
		if err := os.WriteFile(p, []byte(body), 0o600); err != nil {
			t.Fatal(err)
		}
		return p
	}

	valid := write("valid.json", `{"excerptLimit": 120, "post": {"mode": "handoff", "agent": "ops", "expectUser": "U1"}}`)
	if _, err := ValidateReloadConfig(valid); err != nil {
		t.Fatalf("valid config rejected: %v", err)
	}

	for name, body := range map[string]string{
		"syntax":         `{bad json`,
		"unknownKey":     `{"unknown": true}`,
		"badReopenOn":    `{"reopenOn": "never"}`,
		"badPostMode":    `{"post": {"mode": "invalid"}}`,
		"footerMismatch": `{"footerPattern": "NO_MATCH", "post": {"mode": "direct", "expectUser": "U1", "writeTokenFile": "/w", "footer": "Sent by bot"}}`,
		"missingAgent":   `{"post": {"mode": "handoff", "expectUser": "U1"}}`,
	} {
		t.Run(name, func(t *testing.T) {
			if _, err := ValidateReloadConfig(write(name+".json", body)); err == nil {
				t.Fatalf("%s: expected error", name)
			}
		})
	}
}

func TestLiveConfigAndReloader(t *testing.T) {
	dir := t.TempDir()
	cfgPath := filepath.Join(dir, "config.json")
	initial := fmt.Sprintf(`{"dbPath": %q, "tokenFile": %q, "excerptLimit": 100, "fallbackTarget": "old"}`,
		filepath.Join(dir, "a.db"), filepath.Join(dir, "tok1"))
	if err := os.WriteFile(cfgPath, []byte(initial), 0o600); err != nil {
		t.Fatal(err)
	}
	cfg, err := LoadConfig(cfgPath)
	if err != nil {
		t.Fatal(err)
	}

	live := NewLiveConfig(cfg)
	var logBuf bytes.Buffer
	var onApplyCalls int
	reloader := &ConfigReloader{
		Path:   cfgPath,
		Live:   live,
		Logger: slog.New(slog.NewTextHandler(&logBuf, nil)),
		OnApply: func(Config) {
			onApplyCalls++
		},
	}

	// Valid reload with no changes.
	res := reloader.Reload()
	if !res.OK || len(res.Applied) != 0 || len(res.NeedsRestart) != 0 {
		t.Fatalf("no-op reload = %+v", res)
	}
	if onApplyCalls != 0 {
		t.Fatalf("onApplyCalls = %d, want 0", onApplyCalls)
	}

	// Invalid reload keeps old config and logs error.
	if err := os.WriteFile(cfgPath, []byte(`{"excerptLimit": 5, "bogus": true}`), 0o600); err != nil {
		t.Fatal(err)
	}
	res = reloader.Reload()
	if res.OK || !strings.Contains(res.Error, "bogus") {
		t.Fatalf("invalid reload = %+v, want error mentioning bogus", res)
	}
	if got := live.Get(); got.ExcerptLimit != 100 || got.FallbackTarget != "old" {
		t.Fatalf("old config not preserved: %+v", got)
	}
	if !strings.Contains(logBuf.String(), "config reload failed") {
		t.Fatalf("expected failure log, got %q", logBuf.String())
	}

	// Mixed live + restart-only reload applies live keys and locks restart-only keys.
	logBuf.Reset()
	mixed := fmt.Sprintf(`{"dbPath": %q, "tokenFile": %q, "excerptLimit": 50, "fallbackTarget": "new", "post": {"mode": "handoff", "agent": "poster", "expectUser": "U1"}}`,
		filepath.Join(dir, "b.db"), filepath.Join(dir, "tok2"))
	if err := os.WriteFile(cfgPath, []byte(mixed), 0o600); err != nil {
		t.Fatal(err)
	}
	res = reloader.Reload()
	if !res.OK {
		t.Fatalf("mixed reload failed: %+v", res)
	}
	if !slices.Equal(res.NeedsRestart, []string{"dbPath", "tokenFile", "post.mode"}) {
		t.Fatalf("needsRestart = %v, want [dbPath tokenFile post.mode]", res.NeedsRestart)
	}
	for _, want := range []string{"excerptLimit", "fallbackTarget", "post.agent", "post.expectUser"} {
		if !slices.Contains(res.Applied, want) {
			t.Errorf("applied = %v, missing %q", res.Applied, want)
		}
	}
	got := live.Get()
	if got.ExcerptLimit != 50 || got.FallbackTarget != "new" || got.Post.Agent != "poster" {
		t.Fatalf("live keys not applied: %+v", got)
	}
	if got.DBPath != filepath.Join(dir, "a.db") || got.TokenFile != filepath.Join(dir, "tok1") || got.Post.Mode != "" {
		t.Fatalf("restart-only keys changed unexpectedly: db=%q tok=%q mode=%q", got.DBPath, got.TokenFile, got.Post.Mode)
	}
	if !strings.Contains(logBuf.String(), "need restart") {
		t.Fatalf("expected restart warning in log, got %q", logBuf.String())
	}

	// Repeating reload still reports restart-only keys until reverted.
	res = reloader.Reload()
	if !res.OK || len(res.Applied) != 0 || !slices.Equal(res.NeedsRestart, []string{"dbPath", "tokenFile", "post.mode"}) {
		t.Fatalf("repeat reload = %+v", res)
	}
}

func TestLiveConfigReloadConcurrent(t *testing.T) {
	dir := t.TempDir()
	cfgPath := filepath.Join(dir, "config.json")
	if err := os.WriteFile(cfgPath, []byte(`{"excerptLimit": 1}`), 0o600); err != nil {
		t.Fatal(err)
	}
	initial, err := LoadConfig(cfgPath)
	if err != nil {
		t.Fatal(err)
	}
	live := NewLiveConfig(initial)
	reloader := &ConfigReloader{
		Path:   cfgPath,
		Live:   live,
		Logger: slog.New(slog.NewTextHandler(&bytes.Buffer{}, nil)),
	}
	var wg sync.WaitGroup
	for i := range 8 {
		wg.Add(2)
		go func(n int) {
			defer wg.Done()
			for range 20 {
				_ = reloader.Reload()
				_ = n
			}
		}(i)
		go func() {
			defer wg.Done()
			for range 50 {
				_ = live.Get()
			}
		}()
	}
	wg.Wait()
}

func TestProcessorAndNotifierUseLiveConfig(t *testing.T) {
	dir := t.TempDir()
	store, err := OpenStore(filepath.Join(dir, "slackwatch.db"))
	if err != nil {
		t.Fatal(err)
	}
	defer store.Close()

	logFile := filepath.Join(dir, "delivered.txt")
	cfg1 := defaultConfig()
	cfg1.NotifyTemplate = fmt.Sprintf(`printf '%%s|%%s|%%s\n' "$SLACKWATCH_TARGET" "$SLACKWATCH_TEXT" "$SLACKWATCH_EVENT" >> %q`, logFile)
	cfg1.Targets = map[string]string{"owner": "target-one"}
	cfg1.ExcerptLimit = 100
	cfg1.NotifyRetryAfter = []Duration{}

	live := NewLiveConfig(cfg1)
	var liveNames atomic.Pointer[Names]
	liveNames.Store(NewNames(cfg1.Names, store, nil, nil))

	n := &Notifier{
		Store:     store,
		Config:    cfg1,
		GetConfig: live.Get,
		GetNames:  liveNames.Load,
		Logger:    slog.New(slog.NewTextHandler(&bytes.Buffer{}, nil)),
	}
	now := time.Unix(1700000000, 0).UTC()
	p := &Processor{
		Store:     store,
		Notifier:  n,
		Config:    cfg1,
		GetConfig: live.Get,
		Self:      "U_SELF",
		Now:       func() time.Time { return now },
		Logger:    slog.New(slog.NewTextHandler(&bytes.Buffer{}, nil)),
	}

	owner := "owner"
	if _, _, err := store.AddWatch(PostRef{Channel: "C1", TS: "1.0"}, WatchUpdate{Owner: &owner}, now); err != nil {
		t.Fatal(err)
	}
	if err := p.HandleMessage(context.Background(), Message{Channel: "C1", TS: "2.0", ThreadTS: "1.0", User: "U2", Text: "first reply text"}); err != nil {
		t.Fatal(err)
	}

	// Reload targets, excerptLimit, notifySelf, and inbound.ignoreChannels live.
	cfg2 := cloneTestConfig(cfg1)
	cfg2.Targets = map[string]string{"owner": "target-two"}
	cfg2.ExcerptLimit = 5
	cfg2.NotifySelf = true
	cfg2.Inbound = &InboundConfig{Target: "owner", IgnoreChannels: []string{"C_IGN"}}
	live.Apply(cfg2)

	if err := p.HandleMessage(context.Background(), Message{Channel: "C1", TS: "3.0", ThreadTS: "1.0", User: "U_SELF", Text: "second reply text"}); err != nil {
		t.Fatal(err)
	}
	if err := p.HandleMessage(context.Background(), Message{Channel: "C_IGN", TS: "4.0", User: "U2", Text: "ping <@U_SELF>"}); err != nil {
		t.Fatal(err)
	}

	data, err := os.ReadFile(logFile)
	if err != nil {
		t.Fatal(err)
	}
	lines := strings.Split(strings.TrimSpace(string(data)), "\n")
	if len(lines) != 2 {
		t.Fatalf("deliveries = %q, want 2 lines", string(data))
	}
	if lines[0] != "target-one|first reply text|reply" {
		t.Errorf("line 0 = %q, want target-one|first reply text|reply", lines[0])
	}
	if lines[1] != "target-two|secon|reply" {
		t.Errorf("line 1 = %q, want target-two|secon|reply", lines[1])
	}

	// Ignored channel message was not stored in inbound.
	inboundRows, err := store.ListInbound(time.Time{})
	if err != nil {
		t.Fatal(err)
	}
	if len(inboundRows) != 0 {
		t.Errorf("inbound rows = %+v, want none from ignored channel", inboundRows)
	}
}
