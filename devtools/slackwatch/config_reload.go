package slackwatch

import (
	"fmt"
	"log/slog"
	"maps"
	"slices"
	"sync"
	"sync/atomic"
)

// Restart-only config keys cannot be applied without restarting serve.
const (
	keyDBPath    = "dbPath"
	keyTokenFile = "tokenFile"
	keyPostMode  = "post.mode"
)

// ReloadResult describes the outcome of a live config reload request.
type ReloadResult struct {
	OK           bool     `json:"ok"`
	Applied      []string `json:"applied"`
	NeedsRestart []string `json:"needsRestart"`
	Error        string   `json:"error,omitempty"`
}

// LiveConfig holds the running daemon's active Config and locks
// restart-only fields to their startup values.
type LiveConfig struct {
	startup Config
	current atomic.Pointer[Config]
}

// NewLiveConfig returns a LiveConfig initialized with initial.
func NewLiveConfig(initial Config) *LiveConfig {
	l := &LiveConfig{startup: initial}
	cur := initial
	l.current.Store(&cur)
	return l
}

// Get returns the active config snapshot.
func (l *LiveConfig) Get() Config {
	return *l.current.Load()
}

// Apply atomically applies the live-reloadable fields of newCfg while
// keeping restart-only fields at their startup values. It returns the
// changed live keys and any restart-only keys whose values in newCfg
// differ from the running startup values.
func (l *LiveConfig) Apply(newCfg Config) (applied, needsRestart []string) {
	cur := l.Get()
	applied, needsRestart = DiffConfig(cur, newCfg)
	effective := newCfg
	effective.DBPath = l.startup.DBPath
	effective.TokenFile = l.startup.TokenFile
	effective.Post.Mode = l.startup.Post.Mode
	l.current.Store(&effective)
	return applied, needsRestart
}

// ValidateReloadConfig reads and fully validates the config file at path
// before it can be applied to a running daemon.
func ValidateReloadConfig(path string) (Config, error) {
	cfg, err := LoadConfig(path)
	if err != nil {
		return Config{}, err
	}
	if cfg.Post.Mode != "" {
		if err := cfg.CheckPost(); err != nil {
			return Config{}, fmt.Errorf("validate slackwatch config %s: %w", path, err)
		}
	}
	return cfg, nil
}

// ConfigReloader serializes config reloads triggered by SIGHUP or the
// control socket so both follow the exact same path.
type ConfigReloader struct {
	mu      sync.Mutex
	Path    string
	Live    *LiveConfig
	Load    func(string) (Config, error)
	OnApply func(Config)
	Logger  *slog.Logger
}

// Reload rereads and validates Path, atomically swaps live keys on
// success, and logs the outcome. On error it leaves the old config intact.
func (r *ConfigReloader) Reload() ReloadResult {
	r.mu.Lock()
	defer r.mu.Unlock()

	load := r.Load
	if load == nil {
		load = ValidateReloadConfig
	}
	logger := r.Logger
	if logger == nil {
		logger = slog.Default()
	}

	newCfg, err := load(r.Path)
	if err != nil {
		logger.Error("slackwatch serve: config reload failed; keeping previous config", "path", r.Path, "error", err)
		return ReloadResult{
			OK:           false,
			Applied:      []string{},
			NeedsRestart: []string{},
			Error:        err.Error(),
		}
	}

	applied, needsRestart := r.Live.Apply(newCfg)
	if len(applied) > 0 && r.OnApply != nil {
		r.OnApply(r.Live.Get())
	}
	logReloadOutcome(logger, r.Path, applied, needsRestart)
	return ReloadResult{
		OK:           true,
		Applied:      applied,
		NeedsRestart: needsRestart,
	}
}

func logReloadOutcome(logger *slog.Logger, path string, applied, needsRestart []string) {
	switch {
	case len(needsRestart) > 0:
		logger.Warn("slackwatch serve: config reloaded; some keys need restart",
			"path", path, "applied", applied, "needsRestart", needsRestart)
	case len(applied) > 0:
		logger.Info("slackwatch serve: config reloaded", "path", path, "applied", applied)
	default:
		logger.Info("slackwatch serve: config reloaded", "path", path, "changed", false)
	}
}

// DiffConfig compares oldCfg and newCfg and returns the changed keys
// partitioned into live-reloadable (applied) and restart-only
// (needsRestart) keys. Both returned slices are non-nil.
func DiffConfig(oldCfg, newCfg Config) (applied, needsRestart []string) {
	applied = []string{}
	needsRestart = []string{}

	if oldCfg.DBPath != newCfg.DBPath {
		needsRestart = append(needsRestart, keyDBPath)
	}
	if oldCfg.TokenFile != newCfg.TokenFile {
		needsRestart = append(needsRestart, keyTokenFile)
	}
	if oldCfg.Post.Mode != newCfg.Post.Mode {
		needsRestart = append(needsRestart, keyPostMode)
	}

	applied = diffNotifyFields(applied, oldCfg, newCfg)
	applied = diffWatchFields(applied, oldCfg, newCfg)
	applied = diffLookupAndMiscFields(applied, oldCfg, newCfg)
	applied = diffPostConfig(applied, oldCfg.Post, newCfg.Post)
	applied = diffInboundConfig(applied, oldCfg.Inbound, newCfg.Inbound)
	applied = diffNamesConfig(applied, oldCfg.Names, newCfg.Names)
	return applied, needsRestart
}

func diffNotifyFields(applied []string, a, b Config) []string {
	if a.NotifyTemplate != b.NotifyTemplate {
		applied = append(applied, "notifyTemplate")
	}
	if a.LivenessTemplate != b.LivenessTemplate {
		applied = append(applied, "livenessTemplate")
	}
	if a.NotifyTimeout != b.NotifyTimeout {
		applied = append(applied, "notifyTimeout")
	}
	if a.NotifyCheckCommand != b.NotifyCheckCommand {
		applied = append(applied, "notifyCheckCommand")
	}
	if a.OwnerCheckCommand != b.OwnerCheckCommand {
		applied = append(applied, "ownerCheckCommand")
	}
	if !equalDurationSlice(a.NotifyRetryAfter, b.NotifyRetryAfter) {
		applied = append(applied, "notifyRetryAfter")
	}
	if !equalStringMap(a.Targets, b.Targets) {
		applied = append(applied, "targets")
	}
	if a.FallbackTarget != b.FallbackTarget {
		applied = append(applied, "fallbackTarget")
	}
	if a.NotifySelf != b.NotifySelf {
		applied = append(applied, "notifySelf")
	}
	if a.ExcerptLimit != b.ExcerptLimit {
		applied = append(applied, "excerptLimit")
	}
	return applied
}

func diffWatchFields(applied []string, a, b Config) []string {
	if regexSource(a.FooterPattern) != regexSource(b.FooterPattern) {
		applied = append(applied, "footerPattern")
	}
	if a.SweepInterval != b.SweepInterval {
		applied = append(applied, "sweepInterval")
	}
	if a.QuietExpiry != b.QuietExpiry {
		applied = append(applied, "quietExpiry")
	}
	if a.ReopenWindow != b.ReopenWindow {
		applied = append(applied, "reopenWindow")
	}
	if a.ReopenOn != b.ReopenOn {
		applied = append(applied, "reopenOn")
	}
	if a.UnownedGrace != b.UnownedGrace {
		applied = append(applied, "unownedGrace")
	}
	return applied
}

func diffLookupAndMiscFields(applied []string, a, b Config) []string {
	if a.ChannelCacheTTL != b.ChannelCacheTTL {
		applied = append(applied, "channelCacheTtl")
	}
	if a.ChannelLookupWait != b.ChannelLookupWait {
		applied = append(applied, "channelLookupWait")
	}
	if a.Outbox != b.Outbox {
		applied = append(applied, "outbox")
	}
	if !slices.Equal(a.DecideCommand, b.DecideCommand) {
		applied = append(applied, "decideCommand")
	}
	if !slices.Equal(a.Canned, b.Canned) {
		applied = append(applied, "canned")
	}
	if !equalEnrich(a.Enrich, b.Enrich) {
		applied = append(applied, "enrich")
	}
	return applied
}

func diffPostConfig(applied []string, a, b PostConfig) []string {
	applied = diffPostIdentity(applied, a, b)
	applied = diffPostBehavior(applied, a, b)
	return applied
}

func diffPostIdentity(applied []string, a, b PostConfig) []string {
	if a.Agent != b.Agent {
		applied = append(applied, "post.agent")
	}
	if a.ExpectUser != b.ExpectUser {
		applied = append(applied, "post.expectUser")
	}
	if a.PinSalt != b.PinSalt {
		applied = append(applied, "post.pinSalt")
	}
	if a.TokenPin != b.TokenPin {
		applied = append(applied, "post.tokenPin")
	}
	if a.WriteTokenFile != b.WriteTokenFile {
		applied = append(applied, "post.writeTokenFile")
	}
	if a.Footer != b.Footer {
		applied = append(applied, "post.footer")
	}
	if !slices.Equal(a.HubCommand, b.HubCommand) {
		applied = append(applied, "post.hubCommand")
	}
	return applied
}

func diffPostBehavior(applied []string, a, b PostConfig) []string {
	if a.DecideOwner != b.DecideOwner {
		applied = append(applied, "post.decideOwner")
	}
	if a.DecideNotifyPane != b.DecideNotifyPane {
		applied = append(applied, "post.decideNotifyPane")
	}
	if a.StuckAfter != b.StuckAfter {
		applied = append(applied, "post.stuckAfter")
	}
	if a.SuccessReply != b.SuccessReply {
		applied = append(applied, "post.successReply")
	}
	if !equalDurationPtr(a.DuplicateWindow, b.DuplicateWindow) {
		applied = append(applied, "post.duplicateWindow")
	}
	if a.PlainAt != b.PlainAt {
		applied = append(applied, "post.plainAt")
	}
	if a.ResolveMentions != b.ResolveMentions {
		applied = append(applied, "post.resolveMentions")
	}
	return applied
}

func diffInboundConfig(applied []string, a, b *InboundConfig) []string {
	if a == nil && b == nil {
		return applied
	}
	if (a == nil) != (b == nil) {
		return append(applied, "inbound")
	}
	if a.Target != b.Target {
		applied = append(applied, "inbound.target")
	}
	if !slices.Equal(a.Kinds, b.Kinds) {
		applied = append(applied, "inbound.kinds")
	}
	if !slices.Equal(a.IgnoreAuthors, b.IgnoreAuthors) {
		applied = append(applied, "inbound.ignoreAuthors")
	}
	if !slices.Equal(a.IgnoreChannels, b.IgnoreChannels) {
		applied = append(applied, "inbound.ignoreChannels")
	}
	return applied
}

func diffNamesConfig(applied []string, a, b NamesConfig) []string {
	if !slices.Equal(a.Command, b.Command) {
		applied = append(applied, "names.command")
	}
	if !equalDurationPtr(a.Timeout, b.Timeout) {
		applied = append(applied, "names.timeout")
	}
	if !equalBoolPtr(a.UsersInfo, b.UsersInfo) {
		applied = append(applied, "names.users_info")
	}
	if !equalDurationPtr(a.CacheTTL, b.CacheTTL) {
		applied = append(applied, "names.cacheTtl")
	}
	if !equalDurationPtr(a.MaxWait, b.MaxWait) {
		applied = append(applied, "names.maxWait")
	}
	return applied
}

func regexSource(r Regexp) string {
	if r.Regexp == nil {
		return ""
	}
	return r.String()
}

func equalStringMap(a, b map[string]string) bool {
	if len(a) == 0 && len(b) == 0 {
		return true
	}
	return maps.Equal(a, b)
}

// equalDurationSlice preserves the nil vs empty-slice distinction
// because nil NotifyRetryAfter means default retries while empty disables
// them.
func equalDurationSlice(a, b []Duration) bool {
	if (a == nil) != (b == nil) {
		return false
	}
	return slices.Equal(a, b)
}

func equalDurationPtr(a, b *Duration) bool {
	if a == nil || b == nil {
		return a == b
	}
	return *a == *b
}

func equalBoolPtr(a, b *bool) bool {
	if a == nil || b == nil {
		return a == b
	}
	return *a == *b
}

func equalEnrich(a, b []EnrichConfig) bool {
	if len(a) != len(b) {
		return false
	}
	for i := range a {
		if regexSource(a[i].Match) != regexSource(b[i].Match) ||
			!slices.Equal(a[i].Command, b[i].Command) ||
			a[i].TimeoutSeconds != b[i].TimeoutSeconds {
			return false
		}
	}
	return true
}
