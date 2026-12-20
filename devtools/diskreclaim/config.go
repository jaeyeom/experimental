// Package diskreclaim keeps free disk space above a floor by removing only
// safe, rebuildable caches and running an always-on disk-growth alarm.
package diskreclaim

import (
	"bytes"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"strings"
	"time"

	"github.com/jaeyeom/experimental/devtools/diskwatch"
	"github.com/pelletier/go-toml/v2"
)

const (
	// ModeDryRun logs what would be removed without deleting anything.
	ModeDryRun = "dry-run"
	// ModeLive deletes eligible caches and output bases until target free space is reached.
	ModeLive = "live"

	// DefaultMount is the filesystem checked by default.
	DefaultMount = "/"
	// DefaultFloorBytes is the free-space floor that starts reclamation (100 GiB).
	DefaultFloorBytes uint64 = 100 << 30
	// DefaultTargetBytes is the free-space target that stops reclamation (120 GiB).
	DefaultTargetBytes uint64 = 120 << 30
	// DefaultPRCacheTTL is how long gh PR state results are cached.
	DefaultPRCacheTTL = 10 * time.Minute
	// DefaultCheckTimeout bounds each workspace in-use check command.
	DefaultCheckTimeout = 15 * time.Second
	// DefaultCommandTimeout bounds bazel clean --expunge.
	DefaultCommandTimeout = 5 * time.Minute
	// DefaultGHTimeout bounds gh pr list calls.
	DefaultGHTimeout = 30 * time.Second
	// DefaultNotifyTimeout bounds notify command execution.
	DefaultNotifyTimeout = 30 * time.Second

	// DefaultAlarmSampleInterval is the growth-alarm sampling interval.
	DefaultAlarmSampleInterval = 30 * time.Second
	// DefaultAlarmWindow is the averaging window for free-space drop rate.
	DefaultAlarmWindow = 5 * time.Minute
	// DefaultAlarmTriggerRate is the drop rate per minute that fires the alarm (2 GiB/min).
	DefaultAlarmTriggerRate uint64 = 2 << 30
	// DefaultAlarmRearmRate is the drop rate per minute required to re-arm (1 GiB/min).
	DefaultAlarmRearmRate uint64 = 1 << 30
	// DefaultAlarmRearmDuration is how long rate must stay below RearmRate to re-arm.
	DefaultAlarmRearmDuration = 10 * time.Minute
)

// Config holds the parsed and validated diskreclaim configuration.
type Config struct {
	Mode            string
	Mount           string
	FloorBytes      uint64
	TargetBytes     uint64
	LogFile         string
	StateFile       string
	BazelBin        string
	GHBin           string
	BazelDiskCache  string
	PipCache        string
	UVCache         string
	PlainCaches     []string
	OutputBaseRoots []string
	Never           []string
	CheckCommands   [][]string
	Notify          []string
	PRCacheTTL      time.Duration
	CheckTimeout    time.Duration
	CommandTimeout  time.Duration
	GHTimeout       time.Duration
	NotifyTimeout   time.Duration
	Alarm           AlarmConfig
}

// AlarmConfig configures the always-on disk-growth alarm.
type AlarmConfig struct {
	SampleInterval    time.Duration
	Window            time.Duration
	TriggerRatePerMin uint64
	RearmRatePerMin   uint64
	RearmDuration     time.Duration
}

type fileConfig struct {
	Mode            string          `toml:"mode"`
	Mount           string          `toml:"mount"`
	Floor           string          `toml:"floor"`
	Target          string          `toml:"target"`
	LogFile         string          `toml:"log_file"`
	StateFile       string          `toml:"state_file"`
	BazelBin        string          `toml:"bazel_bin"`
	GHBin           string          `toml:"gh_bin"`
	BazelDiskCache  string          `toml:"bazel_disk_cache"`
	PipCache        string          `toml:"pip_cache"`
	UVCache         string          `toml:"uv_cache"`
	PlainCaches     []string        `toml:"plain_caches"`
	OutputBaseRoots []string        `toml:"output_base_roots"`
	Never           []string        `toml:"never"`
	CheckCommands   [][]string      `toml:"check_commands"`
	Notify          []string        `toml:"notify"`
	PRCacheTTL      string          `toml:"pr_cache_ttl"`
	CheckTimeout    string          `toml:"check_timeout"`
	CommandTimeout  string          `toml:"command_timeout"`
	GHTimeout       string          `toml:"gh_timeout"`
	NotifyTimeout   string          `toml:"notify_timeout"`
	Alarm           fileAlarmConfig `toml:"alarm"`
}

type fileAlarmConfig struct {
	SampleInterval string `toml:"sample_interval"`
	Window         string `toml:"window"`
	TriggerRate    string `toml:"trigger_rate"`
	RearmRate      string `toml:"rearm_rate"`
	RearmDuration  string `toml:"rearm_duration"`
}

// DefaultConfig returns defaults with dry-run mode, / mount, 100/120 GiB bounds,
// and default growth-alarm thresholds. No destructive paths are populated by default.
func DefaultConfig() Config {
	return Config{
		Mode:           ModeDryRun,
		Mount:          DefaultMount,
		FloorBytes:     DefaultFloorBytes,
		TargetBytes:    DefaultTargetBytes,
		BazelBin:       "bazel",
		GHBin:          "gh",
		PRCacheTTL:     DefaultPRCacheTTL,
		CheckTimeout:   DefaultCheckTimeout,
		CommandTimeout: DefaultCommandTimeout,
		GHTimeout:      DefaultGHTimeout,
		NotifyTimeout:  DefaultNotifyTimeout,
		Alarm: AlarmConfig{
			SampleInterval:    DefaultAlarmSampleInterval,
			Window:            DefaultAlarmWindow,
			TriggerRatePerMin: DefaultAlarmTriggerRate,
			RearmRatePerMin:   DefaultAlarmRearmRate,
			RearmDuration:     DefaultAlarmRearmDuration,
		},
	}
}

// LoadConfig reads and parses a TOML config file with unknown fields rejected.
// home is used to expand leading ~/ entries.
func LoadConfig(path, home string) (Config, error) {
	data, err := os.ReadFile(path) //nolint:gosec // G304: user-specified config path
	if err != nil {
		return Config{}, fmt.Errorf("read config: %w", err)
	}
	return ParseConfig(data, home)
}

// ParseConfig parses TOML config bytes with DisallowUnknownFields enabled.
func ParseConfig(data []byte, home string) (Config, error) {
	var raw fileConfig
	if len(bytes.TrimSpace(data)) > 0 {
		dec := toml.NewDecoder(bytes.NewReader(data))
		dec.DisallowUnknownFields()
		if err := dec.Decode(&raw); err != nil {
			return Config{}, fmt.Errorf("parse config: %w", err)
		}
	}
	cfg := DefaultConfig()
	if err := applyCoreFields(&cfg, raw, home); err != nil {
		return Config{}, err
	}
	if err := applyPathFields(&cfg, raw, home); err != nil {
		return Config{}, err
	}
	if err := applyCommandFields(&cfg, raw); err != nil {
		return Config{}, err
	}
	if err := applyDurationFields(&cfg, raw); err != nil {
		return Config{}, err
	}
	alarm, err := parseAlarmConfig(raw.Alarm, cfg.Alarm)
	if err != nil {
		return Config{}, err
	}
	cfg.Alarm = alarm
	return cfg, nil
}

func applyCoreFields(cfg *Config, raw fileConfig, home string) error {
	if raw.Mode != "" {
		if raw.Mode != ModeDryRun && raw.Mode != ModeLive {
			return fmt.Errorf("mode must be %q or %q, got %q", ModeDryRun, ModeLive, raw.Mode)
		}
		cfg.Mode = raw.Mode
	}
	if raw.Mount != "" {
		cfg.Mount = filepath.Clean(raw.Mount)
	}
	if raw.Floor != "" {
		n, err := parseByteSize(raw.Floor)
		if err != nil {
			return fmt.Errorf("floor: %w", err)
		}
		cfg.FloorBytes = n
	}
	if raw.Target != "" {
		n, err := parseByteSize(raw.Target)
		if err != nil {
			return fmt.Errorf("target: %w", err)
		}
		cfg.TargetBytes = n
	}
	if cfg.FloorBytes == 0 {
		return errors.New("floor must be positive")
	}
	if cfg.TargetBytes <= cfg.FloorBytes {
		return errors.New("target must be greater than floor")
	}
	var err error
	if cfg.LogFile, err = expandHome(raw.LogFile, home); err != nil {
		return fmt.Errorf("log_file: %w", err)
	}
	if cfg.StateFile, err = expandHome(raw.StateFile, home); err != nil {
		return fmt.Errorf("state_file: %w", err)
	}
	return nil
}

func applyPathFields(cfg *Config, raw fileConfig, home string) error {
	var err error
	if cfg.BazelDiskCache, err = expandCleanPath("bazel_disk_cache", raw.BazelDiskCache, home); err != nil {
		return err
	}
	if cfg.PipCache, err = expandCleanPath("pip_cache", raw.PipCache, home); err != nil {
		return err
	}
	if cfg.UVCache, err = expandCleanPath("uv_cache", raw.UVCache, home); err != nil {
		return err
	}
	if cfg.PlainCaches, err = expandCleanPaths("plain_caches", raw.PlainCaches, home); err != nil {
		return err
	}
	if cfg.OutputBaseRoots, err = expandCleanPaths("output_base_roots", raw.OutputBaseRoots, home); err != nil {
		return err
	}
	if cfg.Never, err = expandCleanPaths("never", raw.Never, home); err != nil {
		return err
	}
	return nil
}

func applyCommandFields(cfg *Config, raw fileConfig) error {
	if raw.BazelBin != "" {
		cfg.BazelBin = raw.BazelBin
	}
	if raw.GHBin != "" {
		cfg.GHBin = raw.GHBin
	}
	if len(raw.Notify) > 0 {
		if err := validateArgv("notify", raw.Notify); err != nil {
			return err
		}
		cfg.Notify = append([]string(nil), raw.Notify...)
	}
	for i, argv := range raw.CheckCommands {
		if err := validateArgv(fmt.Sprintf("check_commands[%d]", i), argv); err != nil {
			return err
		}
		cfg.CheckCommands = append(cfg.CheckCommands, append([]string(nil), argv...))
	}
	return nil
}

func applyDurationFields(cfg *Config, raw fileConfig) error {
	var err error
	if cfg.PRCacheTTL, err = parseOptionalDuration("pr_cache_ttl", raw.PRCacheTTL, cfg.PRCacheTTL); err != nil {
		return err
	}
	if cfg.CheckTimeout, err = parseOptionalDuration("check_timeout", raw.CheckTimeout, cfg.CheckTimeout); err != nil {
		return err
	}
	if cfg.CommandTimeout, err = parseOptionalDuration("command_timeout", raw.CommandTimeout, cfg.CommandTimeout); err != nil {
		return err
	}
	if cfg.GHTimeout, err = parseOptionalDuration("gh_timeout", raw.GHTimeout, cfg.GHTimeout); err != nil {
		return err
	}
	if cfg.NotifyTimeout, err = parseOptionalDuration("notify_timeout", raw.NotifyTimeout, cfg.NotifyTimeout); err != nil {
		return err
	}
	return nil
}

func parseAlarmConfig(raw fileAlarmConfig, base AlarmConfig) (AlarmConfig, error) {
	var err error
	if base.SampleInterval, err = parseOptionalDuration("alarm.sample_interval", raw.SampleInterval, base.SampleInterval); err != nil {
		return AlarmConfig{}, err
	}
	if base.Window, err = parseOptionalDuration("alarm.window", raw.Window, base.Window); err != nil {
		return AlarmConfig{}, err
	}
	if base.RearmDuration, err = parseOptionalDuration("alarm.rearm_duration", raw.RearmDuration, base.RearmDuration); err != nil {
		return AlarmConfig{}, err
	}
	if raw.TriggerRate != "" {
		n, err := parseRatePerMin(raw.TriggerRate)
		if err != nil {
			return AlarmConfig{}, fmt.Errorf("alarm.trigger_rate: %w", err)
		}
		base.TriggerRatePerMin = n
	}
	if raw.RearmRate != "" {
		n, err := parseRatePerMin(raw.RearmRate)
		if err != nil {
			return AlarmConfig{}, fmt.Errorf("alarm.rearm_rate: %w", err)
		}
		base.RearmRatePerMin = n
	}
	if base.TriggerRatePerMin == 0 {
		return AlarmConfig{}, errors.New("alarm.trigger_rate must be positive")
	}
	if base.RearmRatePerMin >= base.TriggerRatePerMin {
		return AlarmConfig{}, errors.New("alarm.rearm_rate must be below alarm.trigger_rate")
	}
	return base, nil
}

func parseByteSize(raw string) (uint64, error) {
	amt, err := diskwatch.ParseAmount(raw)
	if err != nil {
		return 0, fmt.Errorf("parse byte size: %w", err)
	}
	if amt.IsPercent {
		return 0, fmt.Errorf("percentage %q is not supported; use a byte size such as 100GiB", raw)
	}
	return amt.Bytes, nil
}

func parseRatePerMin(raw string) (uint64, error) {
	text := strings.TrimSpace(raw)
	lower := strings.ToLower(text)
	switch {
	case strings.HasSuffix(lower, "/min"):
		text = strings.TrimSpace(text[:len(text)-len("/min")])
	case strings.HasSuffix(lower, "/m"):
		text = strings.TrimSpace(text[:len(text)-len("/m")])
	case strings.Contains(lower, "/"):
		return 0, fmt.Errorf("rate %q must be per minute (for example 2GiB/min)", raw)
	}
	return parseByteSize(text)
}

func parseOptionalDuration(field, raw string, fallback time.Duration) (time.Duration, error) {
	if raw == "" {
		return fallback, nil
	}
	d, err := time.ParseDuration(raw)
	if err != nil {
		return 0, fmt.Errorf("%s: %w", field, err)
	}
	if d <= 0 {
		return 0, fmt.Errorf("%s must be positive", field)
	}
	return d, nil
}

func expandCleanPath(field, raw, home string) (string, error) {
	if strings.TrimSpace(raw) == "" {
		return "", nil
	}
	p, err := expandHome(strings.TrimSpace(raw), home)
	if err != nil {
		return "", fmt.Errorf("%s: %w", field, err)
	}
	return filepath.Clean(p), nil
}

func expandCleanPaths(field string, items []string, home string) ([]string, error) {
	if len(items) == 0 {
		return nil, nil
	}
	out := make([]string, 0, len(items))
	for i, item := range items {
		p, err := expandCleanPath(fmt.Sprintf("%s[%d]", field, i), item, home)
		if err != nil {
			return nil, err
		}
		if p == "" {
			return nil, fmt.Errorf("%s[%d] is empty", field, i)
		}
		out = append(out, p)
	}
	return out, nil
}

func validateArgv(field string, argv []string) error {
	if len(argv) == 0 {
		return fmt.Errorf("%s is empty", field)
	}
	for i, arg := range argv {
		if arg == "" {
			return fmt.Errorf("%s[%d] is empty", field, i)
		}
	}
	return nil
}

// PlainCachePaths returns configured plain cache directories in order:
// pip, uv, then plain_caches, with duplicates removed.
func (c Config) PlainCachePaths() []string {
	seen := make(map[string]bool)
	var out []string
	add := func(p string) {
		if p == "" {
			return
		}
		clean := filepath.Clean(p)
		if seen[clean] {
			return
		}
		seen[clean] = true
		out = append(out, clean)
	}
	add(c.PipCache)
	add(c.UVCache)
	for _, p := range c.PlainCaches {
		add(p)
	}
	return out
}
