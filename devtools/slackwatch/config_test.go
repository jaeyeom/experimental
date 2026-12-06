package slackwatch

import (
	"os"
	"path/filepath"
	"reflect"
	"strings"
	"testing"
	"time"
)

func writeFile(t *testing.T, name, data string, mode os.FileMode) string {
	t.Helper()
	path := filepath.Join(t.TempDir(), name)
	if err := os.WriteFile(path, []byte(data), mode); err != nil {
		t.Fatal(err)
	}
	if err := os.Chmod(path, mode); err != nil {
		t.Fatal(err)
	}
	return path
}

func TestLoadConfigDefaults(t *testing.T) {
	t.Setenv("XDG_STATE_HOME", "/xdg/state")
	path := writeFile(t, "config.json", `{"notifyTemplate": "echo hi"}`, 0o600)
	cfg, err := LoadConfig(path)
	if err != nil {
		t.Fatal(err)
	}
	if cfg.NotifyTemplate != "echo hi" {
		t.Errorf("NotifyTemplate = %q", cfg.NotifyTemplate)
	}
	if cfg.NotifySelf {
		t.Error("NotifySelf default should be false")
	}
	if cfg.SweepInterval.Duration != 6*time.Hour {
		t.Errorf("SweepInterval = %v", cfg.SweepInterval)
	}
	if cfg.QuietExpiry.Duration != 336*time.Hour {
		t.Errorf("QuietExpiry = %v", cfg.QuietExpiry)
	}
	if cfg.ReopenWindow.Duration != 720*time.Hour {
		t.Errorf("ReopenWindow = %v", cfg.ReopenWindow)
	}
	if cfg.ReopenOn != ReopenOnAny {
		t.Errorf("ReopenOn = %q, want %q", cfg.ReopenOn, ReopenOnAny)
	}
	if cfg.ExcerptLimit != 300 {
		t.Errorf("ExcerptLimit = %d", cfg.ExcerptLimit)
	}
	if cfg.NotifyTimeout.Duration != 30*time.Second {
		t.Errorf("NotifyTimeout = %v", cfg.NotifyTimeout)
	}
	if cfg.NotifyCheckCommand != "" {
		t.Errorf("NotifyCheckCommand = %q", cfg.NotifyCheckCommand)
	}
	if cfg.OwnerCheckCommand != DefaultOwnerCheckCommand {
		t.Errorf("OwnerCheckCommand = %q, want %q", cfg.OwnerCheckCommand, DefaultOwnerCheckCommand)
	}
	if len(cfg.NotifyRetryAfter) != 2 || cfg.NotifyRetryAfter[0].Duration != 2*time.Second || cfg.NotifyRetryAfter[1].Duration != 5*time.Second {
		t.Errorf("NotifyRetryAfter = %+v", cfg.NotifyRetryAfter)
	}
	if cfg.UnownedGrace.Duration != 10*time.Second {
		t.Errorf("UnownedGrace = %v", cfg.UnownedGrace)
	}
	if cfg.ChannelCacheTTL.Duration != DefaultChannelCacheTTL {
		t.Errorf("ChannelCacheTTL = %v", cfg.ChannelCacheTTL)
	}
	if cfg.ChannelLookupWait.Duration != DefaultChannelLookupWait {
		t.Errorf("ChannelLookupWait = %v", cfg.ChannelLookupWait)
	}
	if want := "/xdg/state/slackwatch/slackwatch.db"; cfg.DBPath != want {
		t.Errorf("DBPath = %q, want %q", cfg.DBPath, want)
	}
}

func TestLoadConfigMissingFileUsesDefaults(t *testing.T) {
	cfg, err := LoadConfig(filepath.Join(t.TempDir(), "missing.json"))
	if err != nil {
		t.Fatal(err)
	}
	if cfg.ExcerptLimit != 300 {
		t.Errorf("ExcerptLimit = %d", cfg.ExcerptLimit)
	}
}

func TestLoadConfigOverrides(t *testing.T) {
	path := writeFile(t, "config.json", `{
		"notifyTemplate": "notify",
		"livenessTemplate": "alive",
		"notifyTimeout": "10s",
		"notifyCheckCommand": "agentbus status",
		"ownerCheckCommand": "custom whoami",
		"notifyRetryAfter": ["1s", "250ms"],
		"targets": {"ops": "pane:1"},
		"fallbackTarget": "ops",
		"footerPattern": "^-- (\\S+)$",
		"notifySelf": true,
		"sweepInterval": "90m",
		"quietExpiry": "1h30m",
		"reopenWindow": "48h",
		"unownedGrace": "3s",
		"excerptLimit": 50,
		"dbPath": "/tmp/x.db",
		"tokenFile": "/tmp/tokens",
		"outbox": "ops/outbox"
	}`, 0o600)
	cfg, err := LoadConfig(path)
	if err != nil {
		t.Fatal(err)
	}
	if cfg.SweepInterval.Duration != 90*time.Minute {
		t.Errorf("SweepInterval = %v", cfg.SweepInterval)
	}
	if cfg.QuietExpiry.Duration != 90*time.Minute {
		t.Errorf("QuietExpiry = %v", cfg.QuietExpiry)
	}
	if cfg.ReopenWindow.Duration != 48*time.Hour {
		t.Errorf("ReopenWindow = %v", cfg.ReopenWindow)
	}
	if cfg.NotifyTimeout.Duration != 10*time.Second {
		t.Errorf("NotifyTimeout = %v", cfg.NotifyTimeout)
	}
	if cfg.NotifyCheckCommand != "agentbus status" {
		t.Errorf("NotifyCheckCommand = %q", cfg.NotifyCheckCommand)
	}
	if cfg.OwnerCheckCommand != "custom whoami" {
		t.Errorf("OwnerCheckCommand = %q", cfg.OwnerCheckCommand)
	}
	disabledPath := writeFile(t, "disabled.json", `{"ownerCheckCommand": ""}`, 0o600)
	disabledCfg, err := LoadConfig(disabledPath)
	if err != nil {
		t.Fatal(err)
	}
	if disabledCfg.OwnerCheckCommand != "" {
		t.Errorf("disabled OwnerCheckCommand = %q, want empty", disabledCfg.OwnerCheckCommand)
	}
	if len(cfg.NotifyRetryAfter) != 2 || cfg.NotifyRetryAfter[0].Duration != time.Second || cfg.NotifyRetryAfter[1].Duration != 250*time.Millisecond {
		t.Errorf("NotifyRetryAfter = %+v", cfg.NotifyRetryAfter)
	}
	if cfg.UnownedGrace.Duration != 3*time.Second {
		t.Errorf("UnownedGrace = %v", cfg.UnownedGrace)
	}
	if !cfg.NotifySelf || cfg.ExcerptLimit != 50 || cfg.DBPath != "/tmp/x.db" ||
		cfg.TokenFile != "/tmp/tokens" || cfg.Targets["ops"] != "pane:1" ||
		cfg.FallbackTarget != "ops" || cfg.LivenessTemplate != "alive" ||
		cfg.Outbox != "ops/outbox" {
		t.Errorf("cfg = %+v", cfg)
	}
	if cfg.FooterPattern.Regexp == nil || !cfg.FooterPattern.MatchString("-- ops") {
		t.Errorf("FooterPattern = %v", cfg.FooterPattern)
	}
}

func TestLoadConfigInbound(t *testing.T) {
	path := writeFile(t, "config.json", `{
		"inbound": {"target": "bus-in", "ignoreAuthors": ["UBOT"]}
	}`, 0o600)
	cfg, err := LoadConfig(path)
	if err != nil {
		t.Fatal(err)
	}
	if cfg.Inbound == nil || cfg.Inbound.Target != "bus-in" ||
		!reflect.DeepEqual(cfg.Inbound.Kinds, []string{"dm", "mention"}) ||
		!reflect.DeepEqual(cfg.Inbound.IgnoreAuthors, []string{"UBOT"}) ||
		len(cfg.Inbound.IgnoreChannels) != 0 {
		t.Errorf("inbound = %+v", cfg.Inbound)
	}
	for name, body := range map[string]string{
		"missing target": `{"inbound": {}}`,
		"blank target":   `{"inbound": {"target": "  "}}`,
		"bad kind":       `{"inbound": {"target": "bus", "kinds": ["dm", "ping"]}}`,
		"unknown":        `{"inbound": {"target": "bus", "extra": true}}`,
	} {
		t.Run(name, func(t *testing.T) {
			path := writeFile(t, "config.json", body, 0o600)
			if _, err := LoadConfig(path); err == nil {
				t.Fatal("expected error")
			}
		})
	}
}

func TestLoadConfigPostDecideNotifyPane(t *testing.T) {
	path := writeFile(t, "config.json", `{"post": {"decideNotifyPane": "agentbus:ops"}}`, 0o600)
	cfg, err := LoadConfig(path)
	if err != nil {
		t.Fatal(err)
	}
	if cfg.Post.DecideNotifyPane != "agentbus:ops" {
		t.Errorf("Post.DecideNotifyPane = %q", cfg.Post.DecideNotifyPane)
	}
}

func TestLoadConfigRejectsUnknownKeys(t *testing.T) {
	path := writeFile(t, "config.json", `{"notifyTemplate": "x", "botToken": "xoxb"}`, 0o600)
	_, err := LoadConfig(path)
	if err == nil || !strings.Contains(err.Error(), "botToken") {
		t.Fatalf("err = %v, want unknown key error", err)
	}
}

func TestLoadConfigRejectsBadValues(t *testing.T) {
	for name, body := range map[string]string{
		"duration":      `{"sweepInterval": "6 hours"}`,
		"durationType":  `{"sweepInterval": 6}`,
		"footerPattern": `{"footerPattern": "("}`,
		"trailing":      `{} {}`,
	} {
		t.Run(name, func(t *testing.T) {
			path := writeFile(t, "config.json", body, 0o600)
			if _, err := LoadConfig(path); err == nil {
				t.Fatal("expected error")
			}
		})
	}
}

func TestConfigPath(t *testing.T) {
	t.Setenv("XDG_CONFIG_HOME", "/xdg/config")
	t.Setenv("SLACKWATCH_CONFIG", "")
	if got, want := ConfigPath(""), "/xdg/config/slackwatch/config.json"; got != want {
		t.Errorf("default = %q, want %q", got, want)
	}
	t.Setenv("SLACKWATCH_CONFIG", "/env/config.json")
	if got := ConfigPath(""); got != "/env/config.json" {
		t.Errorf("env = %q", got)
	}
	if got := ConfigPath("/flag/config.json"); got != "/flag/config.json" {
		t.Errorf("flag = %q", got)
	}
}

func TestCheckTokenFile(t *testing.T) {
	open := writeFile(t, "tokens-open", "secret", 0o644)
	err := CheckTokenFile(open)
	if err == nil {
		t.Fatal("0644 token file should be rejected")
	}
	if strings.Contains(err.Error(), "secret") {
		t.Errorf("error leaks token: %v", err)
	}
	private := writeFile(t, "tokens-private", "secret", 0o600)
	if err := CheckTokenFile(private); err != nil {
		t.Fatalf("0600 token file rejected: %v", err)
	}
	if err := CheckTokenFile(""); err == nil {
		t.Fatal("empty tokenFile should be rejected")
	}
	if err := CheckTokenFile(filepath.Join(t.TempDir(), "missing")); err == nil {
		t.Fatal("missing token file should be rejected")
	}
}

func TestLoadTokens(t *testing.T) {
	good := writeFile(t, "tokens", `{"appToken": "xapp-1", "userToken": "xoxp-2"}`, 0o600)
	got, err := LoadTokens(good)
	if err != nil {
		t.Fatal(err)
	}
	if got.AppToken != "xapp-1" || got.UserToken != "xoxp-2" {
		t.Errorf("tokens = %+v", got)
	}
	for name, body := range map[string]string{
		"raw":     "xoxp-secret",
		"missing": `{"appToken": "xapp-secret"}`,
		"unknown": `{"appToken": "xapp-secret", "userToken": "xoxp-secret", "bot": "x"}`,
	} {
		_, err := LoadTokens(writeFile(t, "tokens-"+name, body, 0o600))
		if err == nil {
			t.Errorf("%s: accepted", name)
			continue
		}
		if strings.Contains(err.Error(), "secret") {
			t.Errorf("%s: error leaks token: %v", name, err)
		}
	}
}

func TestLoadConfigReopenOn(t *testing.T) {
	cfg, err := LoadConfig(writeFile(t, "ok.json", `{"reopenOn": "addressed"}`, 0o600))
	if err != nil {
		t.Fatal(err)
	}
	if cfg.ReopenOn != ReopenOnAddressed || cfg.ReopenMode() != ReopenOnAddressed {
		t.Errorf("ReopenOn = %q, ReopenMode = %q", cfg.ReopenOn, cfg.ReopenMode())
	}
	if _, err := LoadConfig(writeFile(t, "bad.json", `{"reopenOn": "bogus"}`, 0o600)); err == nil {
		t.Fatal("invalid reopenOn should be rejected")
	}
}

func TestLoadConfigCanned(t *testing.T) {
	path := writeFile(t, "canned-ok.json", `{
		"canned": [
			{"id": "rerequest-review-howto", "scope": "thread-reply-only", "text": "Click Re-request review."}
		]
	}`, 0o600)
	cfg, err := LoadConfig(path)
	if err != nil {
		t.Fatal(err)
	}
	got, ok := cfg.CannedByID("rerequest-review-howto")
	if !ok || got.Scope != CannedScopeThreadReplyOnly || got.Text != "Click Re-request review." {
		t.Fatalf("CannedByID = %+v, %v", got, ok)
	}
	if _, ok := cfg.CannedByID("missing"); ok {
		t.Error("CannedByID(missing) = true, want false")
	}

	for name, body := range map[string]string{
		"bad scope":     `{"canned": [{"id": "a", "scope": "channel", "text": "hi"}]}`,
		"missing scope": `{"canned": [{"id": "a", "text": "hi"}]}`,
		"empty scope":   `{"canned": [{"id": "a", "scope": " ", "text": "hi"}]}`,
		"missing id":    `{"canned": [{"scope": "thread-reply-only", "text": "hi"}]}`,
		"empty id":      `{"canned": [{"id": " ", "scope": "thread-reply-only", "text": "hi"}]}`,
		"missing text":  `{"canned": [{"id": "a", "scope": "thread-reply-only"}]}`,
		"empty text":    `{"canned": [{"id": "a", "scope": "thread-reply-only", "text": "  \n"}]}`,
		"duplicate id":  `{"canned": [{"id": "a", "scope": "thread-reply-only", "text": "one"}, {"id": "a", "scope": "thread-reply-only", "text": "two"}]}`,
		"unknown field": `{"canned": [{"id": "a", "scope": "thread-reply-only", "text": "one", "extra": true}]}`,
	} {
		t.Run(name, func(t *testing.T) {
			p := writeFile(t, "bad-canned.json", body, 0o600)
			if _, err := LoadConfig(p); err == nil {
				t.Fatalf("%s: expected error", name)
			}
		})
	}
}

func TestPostStuckAfterAndSuccessReplyConfig(t *testing.T) {
	cfg, err := LoadConfig(filepath.Join(t.TempDir(), "missing.json"))
	if err != nil {
		t.Fatal(err)
	}
	if cfg.Post.StuckAfterOrDefault() != DefaultPostStuckAfter {
		t.Errorf("default stuckAfter = %v, want %v", cfg.Post.StuckAfterOrDefault(), DefaultPostStuckAfter)
	}
	if cfg.Post.SuccessReplyOrDefault() != PostSuccessReplyNone {
		t.Errorf("default successReply = %q, want %q", cfg.Post.SuccessReplyOrDefault(), PostSuccessReplyNone)
	}

	p := writeFile(t, "post-ok.json", `{"post": {"stuckAfter": "5m", "successReply": "reply"}}`, 0o600)
	cfg, err = LoadConfig(p)
	if err != nil {
		t.Fatal(err)
	}
	if cfg.Post.StuckAfterOrDefault() != 5*time.Minute || cfg.Post.SuccessReplyOrDefault() != PostSuccessReplyReply {
		t.Errorf("post config = %+v", cfg.Post)
	}

	for name, body := range map[string]string{
		"bad successReply":    `{"post": {"successReply": "loud"}}`,
		"neg stuckAfter":      `{"post": {"stuckAfter": "-1m"}}`,
		"neg duplicateWindow": `{"post": {"duplicateWindow": "-1m"}}`,
	} {
		t.Run(name, func(t *testing.T) {
			bad := writeFile(t, "bad-post.json", body, 0o600)
			if _, err := LoadConfig(bad); err == nil {
				t.Fatalf("%s: expected error", name)
			}
		})
	}
}

func TestPostDuplicateWindowConfig(t *testing.T) {
	cfg, err := LoadConfig(filepath.Join(t.TempDir(), "missing.json"))
	if err != nil {
		t.Fatal(err)
	}
	if got := cfg.Post.DuplicateWindowOrDefault(); got != DefaultPostDuplicateWindow {
		t.Errorf("default duplicateWindow = %v, want %v", got, DefaultPostDuplicateWindow)
	}
	if DefaultPostDuplicateWindow != 7*24*time.Hour {
		t.Errorf("DefaultPostDuplicateWindow = %v, want 168h", DefaultPostDuplicateWindow)
	}

	p := writeFile(t, "post-dup-24h.json", `{"post": {"duplicateWindow": "24h"}}`, 0o600)
	cfg, err = LoadConfig(p)
	if err != nil {
		t.Fatal(err)
	}
	if got := cfg.Post.DuplicateWindowOrDefault(); got != 24*time.Hour {
		t.Errorf("custom duplicateWindow = %v, want 24h", got)
	}

	pZero := writeFile(t, "post-dup-0s.json", `{"post": {"duplicateWindow": "0s"}}`, 0o600)
	cfg, err = LoadConfig(pZero)
	if err != nil {
		t.Fatal(err)
	}
	if got := cfg.Post.DuplicateWindowOrDefault(); got != 0 {
		t.Errorf("zero duplicateWindow = %v, want 0", got)
	}
}

func TestLoadConfigPostHubCommand(t *testing.T) {
	strPath := writeFile(t, "hub-str.json", `{"post": {"mode": "hub", "hubCommand": "hub-slackwatch"}}`, 0o600)
	cfg, err := LoadConfig(strPath)
	if err != nil {
		t.Fatal(err)
	}
	if cfg.Post.Mode != PostModeHub || !reflect.DeepEqual([]string(cfg.Post.HubCommand), []string{"hub-slackwatch"}) {
		t.Errorf("Post = %+v", cfg.Post)
	}
	if err := cfg.CheckPost(); err != nil {
		t.Errorf("CheckPost() = %v, want nil in hub mode without write token", err)
	}

	listPath := writeFile(t, "hub-list.json", `{"post": {"mode": "hub", "hubCommand": ["ssh", "hub", "slackwatch"]}}`, 0o600)
	cfg, err = LoadConfig(listPath)
	if err != nil {
		t.Fatal(err)
	}
	if !reflect.DeepEqual([]string(cfg.Post.HubCommand), []string{"ssh", "hub", "slackwatch"}) {
		t.Errorf("HubCommand = %v", cfg.Post.HubCommand)
	}

	for name, body := range map[string]string{
		"empty string": `{"post": {"mode": "hub", "hubCommand": ""}}`,
		"empty list":   `{"post": {"mode": "hub", "hubCommand": []}}`,
	} {
		t.Run(name, func(t *testing.T) {
			p := writeFile(t, "bad-hub.json", body, 0o600)
			if _, err := LoadConfig(p); err == nil {
				t.Fatalf("%s: expected error", name)
			}
		})
	}
}

func TestLoadConfigPostPlainAtAndResolveMentions(t *testing.T) {
	cfg, err := LoadConfig(filepath.Join(t.TempDir(), "missing.json"))
	if err != nil {
		t.Fatal(err)
	}
	if cfg.Post.PlainAtOrDefault() != PostPlainAtRefuse || cfg.Post.ResolveMentions {
		t.Errorf("defaults = (%q, %v), want (%q, false)", cfg.Post.PlainAtOrDefault(), cfg.Post.ResolveMentions, PostPlainAtRefuse)
	}
	for _, policy := range []string{PostPlainAtRefuse, PostPlainAtWarn, PostPlainAtAllow} {
		p := writeFile(t, "ok-"+policy+".json", `{"post": {"plainAt": "`+policy+`", "resolveMentions": true}}`, 0o600)
		got, err := LoadConfig(p)
		if err != nil {
			t.Fatalf("%s: %v", policy, err)
		}
		if got.Post.PlainAtOrDefault() != policy || !got.Post.ResolveMentions {
			t.Errorf("policy %s = %+v", policy, got.Post)
		}
	}
	bad := writeFile(t, "bad-plain-at.json", `{"post": {"plainAt": "ignore"}}`, 0o600)
	if _, err := LoadConfig(bad); err == nil {
		t.Fatal("expected error for unknown post.plainAt")
	}
}
