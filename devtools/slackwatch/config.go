// Package slackwatch tracks Slack posts made on a user's behalf and pushes
// replies to whoever owns each post.
//
// This package holds the config loader and the SQLite store shared by the
// server and the CLI.
package slackwatch

import (
	"bytes"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"io/fs"
	"os"
	"os/exec"
	"path/filepath"
	"regexp"
	"slices"
	"strings"
	"time"
)

// Default config values.
const (
	DefaultSweepInterval = 6 * time.Hour
	DefaultQuietExpiry   = 336 * time.Hour
	DefaultReopenWindow  = 720 * time.Hour
	DefaultExcerptLimit  = 300
	DefaultNotifyTimeout = 30 * time.Second
	DefaultUnownedGrace  = 10 * time.Second
	// DefaultNotifyRetry1 and DefaultNotifyRetry2 are the waits before
	// the first and second notify retries.
	DefaultNotifyRetry1 = 2 * time.Second
	DefaultNotifyRetry2 = 5 * time.Second
	// DefaultOwnerCheckCommand is ownerCheckCommand when it is unset.
	DefaultOwnerCheckCommand = "agentbus whoami"

	// ReopenOnAny and ReopenOnAddressed control which replies reopen a
	// closed thread watch within reopenWindow.
	ReopenOnAny       = "any"
	ReopenOnAddressed = "addressed"
)

// ValidReopenOn reports whether v is a valid non-empty reopenOn value.
func ValidReopenOn(v string) bool {
	return v == ReopenOnAny || v == ReopenOnAddressed
}

// Config is ~/.config/slackwatch/config.json. Tokens are never stored here.
// TokenFile names a separate file that only the user can read.
type Config struct {
	NotifyTemplate   string   `json:"notifyTemplate"`
	LivenessTemplate string   `json:"livenessTemplate"`
	NotifyTimeout    Duration `json:"notifyTimeout"`
	// NotifyCheckCommand runs after a failed notify attempt. Exit 0 means
	// the note was stored or delivered. Empty skips the check.
	NotifyCheckCommand string `json:"notifyCheckCommand"`
	// OwnerCheckCommand runs to discover the names the caller holds for
	// slackwatch post and slackwatch add. Defaults to "agentbus whoami";
	// empty disables the check.
	OwnerCheckCommand string `json:"ownerCheckCommand"`
	// NotifyRetryAfter is the wait before each retry. Nil means 2s then
	// 5s. An empty slice disables retries.
	NotifyRetryAfter []Duration        `json:"notifyRetryAfter"`
	Targets          map[string]string `json:"targets"`
	FallbackTarget   string            `json:"fallbackTarget"`
	FooterPattern    Regexp            `json:"footerPattern"`
	NotifySelf       bool              `json:"notifySelf"`
	SweepInterval    Duration          `json:"sweepInterval"`
	QuietExpiry      Duration          `json:"quietExpiry"`
	ReopenWindow     Duration          `json:"reopenWindow"`
	ReopenOn         string            `json:"reopenOn"`
	UnownedGrace     Duration          `json:"unownedGrace"`
	ExcerptLimit     int               `json:"excerptLimit"`
	DBPath           string            `json:"dbPath"`
	TokenFile        string            `json:"tokenFile"`
	// ChannelCacheTTL is how long a cached channel name → id is trusted.
	// The default is 168h. Zero trusts nothing.
	ChannelCacheTTL Duration `json:"channelCacheTtl"`
	// ChannelLookupWait is the longest a name lookup waits out Slack rate limits.
	// The default is 60s. Zero fails on the first rate limit.
	ChannelLookupWait Duration `json:"channelLookupWait"`
	// Outbox is where agents send Slack drafts for approval and posting,
	// such as an agentbus name. slackwatch skill names it.
	Outbox string `json:"outbox"`
	// Post configures slackwatch post. Posting is off unless Post.Mode is
	// set.
	Post PostConfig `json:"post"`
	// DecideCommand is the argv prefix of every decide call. Empty means
	// decide from PATH.
	DecideCommand Command `json:"decideCommand"`
	// Inbound, when set, notifies an agent about new DMs and mentions.
	// Nil stores those messages and does not notify.
	Inbound *InboundConfig `json:"inbound"`
	// Names shows user names next to ids in notices. The zero value asks
	// Slack users.info.
	Names NamesConfig `json:"names"`
	// Canned lists pre-approved texts configured by the user that skip
	// the per-post decide approval.
	Canned []CannedResponse `json:"canned"`

	// Enrich lists local commands that add context to matching notices.
	Enrich []EnrichConfig `json:"enrich"`
}

// CannedScopeThreadReplyOnly restricts a canned response to replies in
// an existing channel thread.
const CannedScopeThreadReplyOnly = "thread-reply-only"

// CannedResponse is a pre-approved text configured in config.json.
type CannedResponse struct {
	ID    string `json:"id"`
	Scope string `json:"scope"`
	Text  string `json:"text"`
}

// ValidCannedScope reports whether scope is a supported canned response scope.
func ValidCannedScope(scope string) bool {
	return scope == CannedScopeThreadReplyOnly
}

// CannedByID looks up a configured canned response by id.
func (c Config) CannedByID(id string) (CannedResponse, bool) {
	for _, entry := range c.Canned {
		if entry.ID == id {
			return entry, true
		}
	}
	return CannedResponse{}, false
}

func validateCanned(entries []CannedResponse) error {
	seen := make(map[string]struct{}, len(entries))
	for i, c := range entries {
		if strings.TrimSpace(c.ID) == "" {
			return fmt.Errorf("canned[%d]: id is required", i)
		}
		if _, dup := seen[c.ID]; dup {
			return fmt.Errorf("canned: duplicate id %q", c.ID)
		}
		seen[c.ID] = struct{}{}
		if strings.TrimSpace(c.Scope) == "" {
			return fmt.Errorf("canned %q: scope is required", c.ID)
		}
		if !ValidCannedScope(c.Scope) {
			return fmt.Errorf("canned %q: unknown scope %q (must be %s)", c.ID, c.Scope, CannedScopeThreadReplyOnly)
		}
		if strings.TrimSpace(c.Text) == "" {
			return fmt.Errorf("canned %q: text is required", c.ID)
		}
	}
	return nil
}

// InboundConfig is the optional "inbound" config object. Target is
// required. Kinds defaults to dm and mention. Ignore lists default to
// empty.
type InboundConfig struct {
	Target         string   `json:"target"`
	Kinds          []string `json:"kinds"`
	IgnoreAuthors  []string `json:"ignoreAuthors"`
	IgnoreChannels []string `json:"ignoreChannels"`
}

// normalize checks inbound and fills kinds when they were omitted.
func (in *InboundConfig) normalize() error {
	if in == nil {
		return nil
	}
	if strings.TrimSpace(in.Target) == "" {
		return errors.New("inbound.target is required")
	}
	if len(in.Kinds) == 0 {
		in.Kinds = []string{inboundDM, inboundMention}
	}
	for _, kind := range in.Kinds {
		if kind != inboundDM && kind != inboundMention {
			return fmt.Errorf("inbound.kinds %q must be dm or mention", kind)
		}
	}
	return nil
}

// wantInboundNotify reports whether a newly stored inbound message of
// kind by author should notify inbound.target. An ignored channel never
// reaches this check.
func (c Config) wantInboundNotify(kind, author string) bool {
	in := c.Inbound
	if in == nil || strings.TrimSpace(in.Target) == "" {
		return false
	}
	if slices.Contains(in.IgnoreAuthors, author) {
		return false
	}
	kinds := in.Kinds
	if len(kinds) == 0 {
		kinds = []string{inboundDM, inboundMention}
	}
	return slices.Contains(kinds, kind)
}

// ignoresInboundChannel reports whether channel is listed in
// inbound.ignoreChannels. Those messages are dropped entirely.
func (c Config) ignoresInboundChannel(channel string) bool {
	return c.Inbound != nil && slices.Contains(c.Inbound.IgnoreChannels, channel)
}

// DefaultDecideCommand is decideCommand when it is unset.
const DefaultDecideCommand = "decide"

// DecideArgv is decideCommand, or decide when it is unset.
func (c Config) DecideArgv() []string {
	if len(c.DecideCommand) == 0 {
		return []string{DefaultDecideCommand}
	}
	return c.DecideCommand
}

// ResolveDecide returns the path of the decide executable, looked up on
// PATH unless decideCommand names a path.
func (c Config) ResolveDecide() (string, error) {
	name := c.DecideArgv()[0]
	path, err := exec.LookPath(name)
	if err != nil {
		return "", fmt.Errorf("decideCommand %q: %w", name, err)
	}
	return path, nil
}

// Command is a command written in JSON as a path string or an argv
// list.
type Command []string

// UnmarshalJSON accepts a non-empty string or a list of strings whose
// first element is non-empty.
func (c *Command) UnmarshalJSON(b []byte) error {
	var s string
	if err := json.Unmarshal(b, &s); err == nil {
		if s == "" {
			return errors.New("command must not be empty")
		}
		*c = Command{s}
		return nil
	}
	var argv []string
	if err := json.Unmarshal(b, &argv); err != nil {
		return fmt.Errorf("command must be a path or a list of strings: %w", err)
	}
	if len(argv) == 0 || argv[0] == "" {
		return errors.New("command must not be empty")
	}
	*c = argv
	return nil
}

// Posting modes for PostConfig.Mode.
const (
	PostModeHandoff = "handoff"
	PostModeDirect  = "direct"
	PostModeHub     = "hub"
)

// DefaultDecideOwner is the decide owner of approval items when
// post.decideOwner is unset.
const DefaultDecideOwner = "slackwatch"

// DefaultPostStuckAfter is how long an approved outbox record may wait
// unposted before slackwatch replies on its decide item.
const DefaultPostStuckAfter = 10 * time.Minute

// DefaultPostDuplicateWindow is how long a posted outbox record blocks an
// identical resubmission unless --allow-duplicate is passed.
const DefaultPostDuplicateWindow = 7 * 24 * time.Hour

// PostSuccessReplyNone and PostSuccessReplyReply control whether a
// successful post replies on its decide item before closing it.
const (
	PostSuccessReplyNone  = "none"
	PostSuccessReplyReply = "reply"
)

// ValidPostSuccessReply reports whether v is a valid non-empty
// post.successReply value.
func ValidPostSuccessReply(v string) bool {
	return v == PostSuccessReplyNone || v == PostSuccessReplyReply
}

// Plain-at mention policies for PostConfig.PlainAt.
const (
	PostPlainAtRefuse = "refuse"
	PostPlainAtWarn   = "warn"
	PostPlainAtAllow  = "allow"
)

// ValidPostPlainAt reports whether v is a valid non-empty post.plainAt value.
func ValidPostPlainAt(v string) bool {
	return v == PostPlainAtRefuse || v == PostPlainAtWarn || v == PostPlainAtAllow
}

// ErrPostingOff means post.mode is not set.
var ErrPostingOff = errors.New("posting is disabled: set post.mode to handoff, direct, or hub in slackwatch config")

// PostConfig is the "post" object of the config. Mode is handoff,
// direct, or hub; empty disables posting. Agent is the handoff target.
// ExpectUser is the Slack user id posts must come from (required for
// handoff and direct). PinSalt, TokenPin, WriteTokenFile, and Footer
// apply to direct mode only. HubCommand is the slackwatch command on
// the hub for hub mode, such as ["ssh", "hub", "slackwatch"].
// DecideNotifyPane, when set, is passed as --notify-pane to every
// decide ask, so answers notify that target and not decide's default.
// StuckAfter is how long an approved record may wait unposted before
// slackwatch replies on its decide item. SuccessReply is "none" (default,
// close quietly) or "reply". DuplicateWindow is how long a posted record
// blocks an identical resubmission (default 168h; 0s disables). PlainAt
// controls plain-text @mentions without a <@U…> token: "refuse" (default),
// "warn", or "allow". ResolveMentions resolves plain @name mentions to
// <@U…> at submit time before hashing and filing when users:read is
// available.
type PostConfig struct {
	Mode           string  `json:"mode"`
	Agent          string  `json:"agent"`
	ExpectUser     string  `json:"expectUser"`
	PinSalt        string  `json:"pinSalt"`
	TokenPin       string  `json:"tokenPin"`
	WriteTokenFile string  `json:"writeTokenFile"`
	Footer         string  `json:"footer"`
	HubCommand     Command `json:"hubCommand"`
	DecideOwner    string  `json:"decideOwner"`
	// DecideNotifyPane is any target decide accepts for --notify-pane.
	DecideNotifyPane string    `json:"decideNotifyPane"`
	StuckAfter       Duration  `json:"stuckAfter"`
	SuccessReply     string    `json:"successReply"`
	DuplicateWindow  *Duration `json:"duplicateWindow"`
	PlainAt          string    `json:"plainAt"`
	ResolveMentions  bool      `json:"resolveMentions"`
}

// DecideOwnerOrDefault is the owner of the decide items slackwatch
// files: DecideOwner, else DefaultDecideOwner.
func (p PostConfig) DecideOwnerOrDefault() string {
	if p.DecideOwner == "" {
		return DefaultDecideOwner
	}
	return p.DecideOwner
}

// StuckAfterOrDefault is StuckAfter, or DefaultPostStuckAfter when unset.
func (p PostConfig) StuckAfterOrDefault() time.Duration {
	if p.StuckAfter.Duration > 0 {
		return p.StuckAfter.Duration
	}
	return DefaultPostStuckAfter
}

// SuccessReplyOrDefault is SuccessReply, or PostSuccessReplyNone when unset.
func (p PostConfig) SuccessReplyOrDefault() string {
	if p.SuccessReply == "" {
		return PostSuccessReplyNone
	}
	return p.SuccessReply
}

// DuplicateWindowOrDefault is DuplicateWindow, or DefaultPostDuplicateWindow
// when unset. Zero disables blocking on already-posted records.
func (p PostConfig) DuplicateWindowOrDefault() time.Duration {
	if p.DuplicateWindow != nil {
		return p.DuplicateWindow.Duration
	}
	return DefaultPostDuplicateWindow
}

// PlainAtOrDefault is PlainAt, or PostPlainAtRefuse when unset.
func (p PostConfig) PlainAtOrDefault() string {
	if p.PlainAt == "" {
		return PostPlainAtRefuse
	}
	return p.PlainAt
}

// CheckPost reports whether the config allows posting. It returns
// ErrPostingOff when post.mode is unset. In direct mode footerPattern
// must match post.footer. When post.footer is set, it must also remove
// the whole footer, so agent posts stay distinguishable. In hub mode,
// post.hubCommand is required and write credentials are not required.
func (c Config) CheckPost() error {
	p := c.Post
	switch p.Mode {
	case "":
		return ErrPostingOff
	case PostModeHandoff:
		if p.Agent == "" {
			return errors.New("post.mode is handoff but post.agent is not set")
		}
	case PostModeDirect:
		if err := c.checkDirectPost(p); err != nil {
			return err
		}
	case PostModeHub:
		if len(p.HubCommand) == 0 || strings.TrimSpace(p.HubCommand[0]) == "" {
			return errors.New("post.mode is hub but post.hubCommand is not set")
		}
	default:
		return fmt.Errorf("post.mode %q must be %s, %s, or %s", p.Mode, PostModeHandoff, PostModeDirect, PostModeHub)
	}
	if p.Mode != PostModeHub && p.ExpectUser == "" {
		return fmt.Errorf("post.mode is %s but post.expectUser is not set", p.Mode)
	}
	if err := p.validateOptions(); err != nil {
		return err
	}
	return c.checkFooterRemoved()
}

func (c Config) checkDirectPost(p PostConfig) error {
	if p.WriteTokenFile == "" {
		return errors.New("post.mode is direct but post.writeTokenFile is not set")
	}
	if strings.TrimSpace(p.Footer) == "" {
		return errors.New("post.mode is direct but post.footer is not set")
	}
	if c.FooterPattern.Regexp == nil || !c.FooterPattern.MatchString(p.Footer) {
		return fmt.Errorf("footerPattern does not match post.footer %q; refusing to post", p.Footer)
	}
	return nil
}

func (p PostConfig) validateOptions() error {
	if len(p.HubCommand) > 0 && strings.TrimSpace(p.HubCommand[0]) == "" {
		return errors.New("post.hubCommand must not be empty")
	}
	if p.SuccessReply != "" && !ValidPostSuccessReply(p.SuccessReply) {
		return fmt.Errorf("post.successReply %q must be %s or %s", p.SuccessReply, PostSuccessReplyNone, PostSuccessReplyReply)
	}
	if p.StuckAfter.Duration < 0 {
		return errors.New("post.stuckAfter must not be negative")
	}
	if p.DuplicateWindow != nil && p.DuplicateWindow.Duration < 0 {
		return errors.New("post.duplicateWindow must not be negative")
	}
	if p.PlainAt != "" && !ValidPostPlainAt(p.PlainAt) {
		return fmt.Errorf("post.plainAt %q must be %s, %s, or %s", p.PlainAt, PostPlainAtRefuse, PostPlainAtWarn, PostPlainAtAllow)
	}
	return nil
}

// checkFooterRemoved reports a post.footer that footerPattern does not
// take off the end of a message. An empty footer skips the check.
func (c Config) checkFooterRemoved() error {
	if c.Post.Footer == "" {
		return nil
	}
	const probe = "text"
	got := NormalizePosted(probe+c.Post.Footer, c.FooterPattern.Regexp)
	if got == probe {
		return nil
	}
	return fmt.Errorf("footerPattern does not fully remove post.footer %q: NormalizePosted leaves %q; refusing to post", c.Post.Footer, strings.TrimPrefix(got, probe))
}

// ReopenMode returns ReopenOn, or ReopenOnAny when it is unset.
func (c Config) ReopenMode() string {
	if c.ReopenOn == "" {
		return ReopenOnAny
	}
	return c.ReopenOn
}

// Target resolves name through the targets map. An unknown name is used
// as a raw address.
func (c Config) Target(name string) string {
	if t, ok := c.Targets[name]; ok {
		return t
	}
	return name
}

// Duration is a time.Duration written in JSON as a string such as "6h".
type Duration struct {
	time.Duration
}

// UnmarshalJSON parses a Go duration string.
func (d *Duration) UnmarshalJSON(b []byte) error {
	var s string
	if err := json.Unmarshal(b, &s); err != nil {
		return fmt.Errorf("duration must be a string such as \"6h\": %w", err)
	}
	v, err := time.ParseDuration(s)
	if err != nil {
		return fmt.Errorf("parse duration: %w", err)
	}
	d.Duration = v
	return nil
}

// MarshalJSON writes the duration as a string.
func (d Duration) MarshalJSON() ([]byte, error) {
	b, err := json.Marshal(d.String())
	if err != nil {
		return nil, fmt.Errorf("marshal duration: %w", err)
	}
	return b, nil
}

// Regexp is a regular expression written in JSON as a string. The zero
// value (nil Regexp) means no pattern.
type Regexp struct {
	*regexp.Regexp
}

// UnmarshalJSON compiles the pattern. An empty string means no pattern.
func (r *Regexp) UnmarshalJSON(b []byte) error {
	var s string
	if err := json.Unmarshal(b, &s); err != nil {
		return fmt.Errorf("pattern must be a string: %w", err)
	}
	if s == "" {
		r.Regexp = nil
		return nil
	}
	re, err := regexp.Compile(s)
	if err != nil {
		return fmt.Errorf("compile pattern: %w", err)
	}
	r.Regexp = re
	return nil
}

// MarshalJSON writes the pattern source.
func (r Regexp) MarshalJSON() ([]byte, error) {
	s := ""
	if r.Regexp != nil {
		s = r.String()
	}
	b, err := json.Marshal(s)
	if err != nil {
		return nil, fmt.Errorf("marshal pattern: %w", err)
	}
	return b, nil
}

// ConfigPath returns flagPath if set, else $SLACKWATCH_CONFIG, else
// ${XDG_CONFIG_HOME:-~/.config}/slackwatch/config.json.
func ConfigPath(flagPath string) string {
	if flagPath != "" {
		return flagPath
	}
	if v := os.Getenv("SLACKWATCH_CONFIG"); v != "" {
		return v
	}
	return filepath.Join(xdgDir("XDG_CONFIG_HOME", ".config"), "slackwatch", "config.json")
}

// DefaultDBPath returns ${XDG_STATE_HOME:-~/.local/state}/slackwatch/slackwatch.db.
func DefaultDBPath() string {
	return filepath.Join(xdgDir("XDG_STATE_HOME", filepath.Join(".local", "state")), "slackwatch", "slackwatch.db")
}

func xdgDir(env, homeRel string) string {
	if v := os.Getenv(env); v != "" {
		return v
	}
	home, err := os.UserHomeDir()
	if err != nil {
		return homeRel
	}
	return filepath.Join(home, homeRel)
}

func defaultConfig() Config {
	return Config{
		SweepInterval: Duration{DefaultSweepInterval},
		QuietExpiry:   Duration{DefaultQuietExpiry},
		ReopenWindow:  Duration{DefaultReopenWindow},
		ReopenOn:      ReopenOnAny,
		UnownedGrace:  Duration{DefaultUnownedGrace},
		ExcerptLimit:  DefaultExcerptLimit,
		NotifyTimeout: Duration{DefaultNotifyTimeout},
		NotifyRetryAfter: []Duration{
			{DefaultNotifyRetry1},
			{DefaultNotifyRetry2},
		},
		DBPath:            DefaultDBPath(),
		ChannelCacheTTL:   Duration{DefaultChannelCacheTTL},
		ChannelLookupWait: Duration{DefaultChannelLookupWait},
		OwnerCheckCommand: DefaultOwnerCheckCommand,
	}
}

// LoadConfig reads the config at path over the defaults. A missing file
// yields the defaults. Unknown keys are an error.
func LoadConfig(path string) (Config, error) {
	cfg := defaultConfig()
	data, err := os.ReadFile(path)
	if errors.Is(err, fs.ErrNotExist) {
		return cfg, nil
	}
	if err != nil {
		return Config{}, fmt.Errorf("read slackwatch config: %w", err)
	}
	dec := json.NewDecoder(bytes.NewReader(data))
	dec.DisallowUnknownFields()
	if err := dec.Decode(&cfg); err != nil {
		return Config{}, fmt.Errorf("parse slackwatch config %s: %w", path, err)
	}
	if err := cfg.Inbound.normalize(); err != nil {
		return Config{}, fmt.Errorf("parse slackwatch config %s: %w", path, err)
	}
	if err := validateEnrich(cfg.Enrich); err != nil {
		return Config{}, fmt.Errorf("parse slackwatch config %s: %w", path, err)
	}
	if err := validateCanned(cfg.Canned); err != nil {
		return Config{}, fmt.Errorf("parse slackwatch config %s: %w", path, err)
	}
	if cfg.ReopenOn != "" && !ValidReopenOn(cfg.ReopenOn) {
		return Config{}, fmt.Errorf("parse slackwatch config %s: reopenOn %q must be %s or %s", path, cfg.ReopenOn, ReopenOnAny, ReopenOnAddressed)
	}
	if err := cfg.Post.validateOptions(); err != nil {
		return Config{}, fmt.Errorf("parse slackwatch config %s: %w", path, err)
	}
	if err := dec.Decode(&struct{}{}); !errors.Is(err, io.EOF) {
		return Config{}, fmt.Errorf("parse slackwatch config %s: trailing data after JSON object", path)
	}
	return cfg, nil
}

// Tokens are the Slack tokens in the token file, a JSON object such as
// {"appToken": "xapp-...", "userToken": "xoxp-..."}. AppToken is the
// app-level token for Socket Mode and UserToken the read-only user token.
type Tokens struct {
	AppToken  string `json:"appToken"`
	UserToken string `json:"userToken"`
}

// LoadTokens reads the token file. Errors never include its contents.
func LoadTokens(path string) (Tokens, error) {
	data, err := os.ReadFile(path)
	if err != nil {
		return Tokens{}, fmt.Errorf("read token file: %w", err)
	}
	var t Tokens
	dec := json.NewDecoder(bytes.NewReader(data))
	dec.DisallowUnknownFields()
	if dec.Decode(&t) != nil || t.AppToken == "" || t.UserToken == "" {
		return Tokens{}, fmt.Errorf(`token file %s must be a JSON object with only "appToken" and "userToken"`, path)
	}
	return t, nil
}

// CheckTokenFile returns an error unless path names a regular file that
// group and others cannot read. It never reads the file contents.
func CheckTokenFile(path string) error {
	if path == "" {
		return errors.New("tokenFile is not set in slackwatch config")
	}
	info, err := os.Stat(path)
	if err != nil {
		return fmt.Errorf("token file: %w", err)
	}
	if !info.Mode().IsRegular() {
		return fmt.Errorf("token file %s is not a regular file", path)
	}
	if perm := info.Mode().Perm(); perm&0o044 != 0 {
		return fmt.Errorf("token file %s has mode %04o; it must not be readable by group or others (chmod 600)", path, perm)
	}
	return nil
}
