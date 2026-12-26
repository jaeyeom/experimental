// Package usercfg loads and validates optional .devcheck.yaml repository overrides.
package usercfg

import (
	"bytes"
	"errors"
	"fmt"
	"io"
	"io/fs"
	"os"
	"path"
	"path/filepath"
	"slices"
	"strings"

	"github.com/bmatcuk/doublestar/v4"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
	"gopkg.in/yaml.v3"
)

const supportedVersion = 1

// Config represents the parsed contents of an optional .devcheck.yaml file.
type Config struct {
	Version      int
	Ignore       []string
	Units        []UnitConfig
	Phases       map[profile.Phase]PhaseConfig
	DisableTools []string
	Inspect      InspectConfig
	SourcePath   string
}

// UnitConfig defines unit-level overrides or additions in .devcheck.yaml.
type UnitConfig struct {
	Path      string
	Languages []string
	Disable   bool
	Phases    map[profile.Phase]PhaseConfig
}

// PhaseConfig overrides the check and/or fix commands for a phase.
type PhaseConfig struct {
	Check []string
	Fix   []string
}

// InspectConfig customizes devcheck inspect output.
type InspectConfig struct {
	HideTasks []string
	Notes     []string
}

type rawConfig struct {
	Version      *int                      `yaml:"version"`
	Ignore       []string                  `yaml:"ignore"`
	Units        []rawUnitConfig           `yaml:"units"`
	Phases       map[string]rawPhaseConfig `yaml:"phases"`
	DisableTools []string                  `yaml:"disable_tools"`
	Inspect      rawInspectConfig          `yaml:"inspect"`
}

type rawUnitConfig struct {
	Path      string                    `yaml:"path"`
	Languages []string                  `yaml:"languages"`
	Disable   bool                      `yaml:"disable"`
	Phases    map[string]rawPhaseConfig `yaml:"phases"`
}

type rawPhaseConfig struct {
	Check yaml.Node `yaml:"check"`
	Fix   yaml.Node `yaml:"fix"`
}

type rawInspectConfig struct {
	HideTasks []string `yaml:"hide_tasks"`
	Notes     []string `yaml:"notes"`
}

// DefaultFilenames returns the supported default configuration filenames in lookup priority order.
func DefaultFilenames() []string {
	return []string{".devcheck.yaml", ".devcheck.yml"}
}

// Load reads and validates configuration from explicitPath, or optional .devcheck.yaml/.devcheck.yml in root.
// When explicitPath is empty and no default config file exists in root, Load returns (nil, nil).
func Load(root, explicitPath string) (*Config, error) {
	cfgPath, found, err := resolveConfigFile(root, explicitPath)
	if err != nil {
		return nil, err
	}
	if !found {
		return nil, nil
	}
	data, err := os.ReadFile(cfgPath)
	if err != nil {
		return nil, fmt.Errorf("read config %s: %w", cfgPath, err)
	}
	cfg, err := Parse(data, cfgPath)
	if err != nil {
		return nil, err
	}
	return cfg, nil
}

func resolveConfigFile(root, explicitPath string) (string, bool, error) {
	if strings.TrimSpace(explicitPath) != "" {
		abs, err := filepath.Abs(explicitPath)
		if err != nil {
			return "", false, fmt.Errorf("resolve config path %q: %w", explicitPath, err)
		}
		info, err := os.Stat(abs)
		if err != nil {
			return "", false, fmt.Errorf("stat config %s: %w", abs, err)
		}
		if info.IsDir() {
			return "", false, fmt.Errorf("config path %s is a directory", abs)
		}
		return abs, true, nil
	}
	absRoot, err := filepath.Abs(root)
	if err != nil {
		return "", false, fmt.Errorf("resolve repository root %q: %w", root, err)
	}
	for _, name := range DefaultFilenames() {
		candidate := filepath.Join(absRoot, name)
		info, statErr := os.Stat(candidate)
		if statErr == nil {
			if info.IsDir() {
				return "", false, fmt.Errorf("config path %s is a directory", candidate)
			}
			return candidate, true, nil
		}
		if !errors.Is(statErr, fs.ErrNotExist) {
			return "", false, fmt.Errorf("stat config %s: %w", candidate, statErr)
		}
	}
	return "", false, nil
}

// Parse decodes and strictly validates YAML configuration bytes.
func Parse(data []byte, sourcePath string) (*Config, error) {
	if len(bytes.TrimSpace(data)) == 0 {
		return &Config{
			Version:    supportedVersion,
			SourcePath: sourcePath,
		}, nil
	}

	dec := yaml.NewDecoder(bytes.NewReader(data))
	dec.KnownFields(true)

	var raw rawConfig
	if err := dec.Decode(&raw); err != nil {
		if errors.Is(err, io.EOF) {
			return &Config{
				Version:    supportedVersion,
				SourcePath: sourcePath,
			}, nil
		}
		return nil, fmt.Errorf("parse config %s: %w", sourcePath, err)
	}

	var extra any
	if err := dec.Decode(&extra); err != io.EOF {
		if err == nil {
			return nil, fmt.Errorf("parse config %s: multiple YAML documents are not supported", sourcePath)
		}
		return nil, fmt.Errorf("parse config %s: %w", sourcePath, err)
	}

	cfg, err := convertAndValidate(raw, sourcePath)
	if err != nil {
		return nil, fmt.Errorf("validate config %s: %w", sourcePath, err)
	}
	return cfg, nil
}

func convertAndValidate(raw rawConfig, sourcePath string) (*Config, error) {
	version := supportedVersion
	if raw.Version != nil {
		version = *raw.Version
	}
	if version != supportedVersion {
		return nil, fmt.Errorf("unsupported version %d (supported: %d)", version, supportedVersion)
	}

	ignore, err := validateIgnorePatterns(raw.Ignore)
	if err != nil {
		return nil, err
	}
	units, err := convertUnits(raw.Units)
	if err != nil {
		return nil, err
	}
	phases, err := convertPhases("phases", raw.Phases)
	if err != nil {
		return nil, err
	}
	disableTools, err := validateNonEmptyList("disable_tools", raw.DisableTools)
	if err != nil {
		return nil, err
	}
	inspect, err := convertInspect(raw.Inspect)
	if err != nil {
		return nil, err
	}

	return &Config{
		Version:      version,
		Ignore:       ignore,
		Units:        units,
		Phases:       phases,
		DisableTools: disableTools,
		Inspect:      inspect,
		SourcePath:   sourcePath,
	}, nil
}

func validateIgnorePatterns(patterns []string) ([]string, error) {
	if len(patterns) == 0 {
		return nil, nil
	}
	out := make([]string, 0, len(patterns))
	for i, pat := range patterns {
		trimmed := strings.TrimSpace(pat)
		if trimmed == "" {
			return nil, fmt.Errorf("ignore[%d]: pattern cannot be empty", i)
		}
		if !doublestar.ValidatePattern(trimmed) {
			return nil, fmt.Errorf("ignore[%d]: invalid glob pattern %q", i, pat)
		}
		out = append(out, trimmed)
	}
	return out, nil
}

func convertUnits(rawUnits []rawUnitConfig) ([]UnitConfig, error) {
	if len(rawUnits) == 0 {
		return nil, nil
	}
	seen := make(map[string]struct{}, len(rawUnits))
	out := make([]UnitConfig, 0, len(rawUnits))
	for i, raw := range rawUnits {
		unitPath, err := normalizeUnitPath(i, raw.Path)
		if err != nil {
			return nil, err
		}
		if _, dup := seen[unitPath]; dup {
			return nil, fmt.Errorf("units[%d].path: duplicate unit %q", i, unitPath)
		}
		seen[unitPath] = struct{}{}

		langs, err := normalizeUnitLanguages(i, raw.Languages)
		if err != nil {
			return nil, err
		}
		phases, err := convertPhases(fmt.Sprintf("units[%d].phases", i), raw.Phases)
		if err != nil {
			return nil, err
		}
		out = append(out, UnitConfig{
			Path:      unitPath,
			Languages: langs,
			Disable:   raw.Disable,
			Phases:    phases,
		})
	}
	return out, nil
}

func normalizeUnitPath(idx int, rawPath string) (string, error) {
	trimmed := strings.TrimSpace(rawPath)
	if trimmed == "" {
		return "", fmt.Errorf("units[%d].path: cannot be empty", idx)
	}
	slashed := filepath.ToSlash(trimmed)
	if path.IsAbs(slashed) {
		return "", fmt.Errorf("units[%d].path: %q must be relative to repository root", idx, rawPath)
	}
	cleaned := path.Clean(slashed)
	if cleaned == ".." || strings.HasPrefix(cleaned, "../") {
		return "", fmt.Errorf("units[%d].path: %q escapes repository root", idx, rawPath)
	}
	return cleaned, nil
}

func normalizeUnitLanguages(idx int, rawLangs []string) ([]string, error) {
	if len(rawLangs) == 0 {
		return nil, nil
	}
	seen := make(map[string]struct{}, len(rawLangs))
	out := make([]string, 0, len(rawLangs))
	for j, raw := range rawLangs {
		norm := profile.NormalizeLanguage(raw)
		if norm == "" {
			return nil, fmt.Errorf("units[%d].languages[%d]: language cannot be empty", idx, j)
		}
		if _, dup := seen[norm]; dup {
			continue
		}
		seen[norm] = struct{}{}
		out = append(out, norm)
	}
	return out, nil
}

func convertPhases(prefix string, rawPhases map[string]rawPhaseConfig) (map[profile.Phase]PhaseConfig, error) {
	if len(rawPhases) == 0 {
		return nil, nil
	}
	keys := make([]string, 0, len(rawPhases))
	for k := range rawPhases {
		keys = append(keys, k)
	}
	slices.Sort(keys)

	out := make(map[profile.Phase]PhaseConfig, len(rawPhases))
	for _, key := range keys {
		phase := profile.Phase(strings.ToLower(strings.TrimSpace(key)))
		if !phase.Valid() {
			return nil, fmt.Errorf("%s: invalid phase %q (want format, lint, typecheck, or test)", prefix, key)
		}
		if _, dup := out[phase]; dup {
			return nil, fmt.Errorf("%s: duplicate phase %q", prefix, phase)
		}
		pc, err := convertPhaseConfig(prefix+"."+key, rawPhases[key])
		if err != nil {
			return nil, err
		}
		out[phase] = pc
	}
	return out, nil
}

func convertPhaseConfig(prefix string, raw rawPhaseConfig) (PhaseConfig, error) {
	if raw.Check.Kind == 0 && raw.Fix.Kind == 0 {
		return PhaseConfig{}, fmt.Errorf("%s: at least one of check or fix must be specified", prefix)
	}
	var pc PhaseConfig
	if raw.Check.Kind != 0 {
		cmd, err := decodeCommandArray(prefix+".check", &raw.Check)
		if err != nil {
			return PhaseConfig{}, err
		}
		pc.Check = cmd
	}
	if raw.Fix.Kind != 0 {
		cmd, err := decodeCommandArray(prefix+".fix", &raw.Fix)
		if err != nil {
			return PhaseConfig{}, err
		}
		pc.Fix = cmd
	}
	return pc, nil
}

func decodeCommandArray(field string, node *yaml.Node) ([]string, error) {
	if node.Kind == yaml.ScalarNode && node.Tag == "!!null" {
		return nil, fmt.Errorf("%s: command array cannot be empty", field)
	}
	var cmd []string
	if err := node.Decode(&cmd); err != nil {
		return nil, fmt.Errorf("%s: %w", field, err)
	}
	return validateCommandArray(field, cmd)
}

func validateCommandArray(field string, cmd []string) ([]string, error) {
	if len(cmd) == 0 {
		return nil, fmt.Errorf("%s: command array cannot be empty", field)
	}
	out := make([]string, len(cmd))
	copy(out, cmd)
	if strings.TrimSpace(out[0]) == "" {
		return nil, fmt.Errorf("%s[0]: executable cannot be empty", field)
	}
	out[0] = strings.TrimSpace(out[0])
	return out, nil
}

func validateNonEmptyList(field string, items []string) ([]string, error) {
	if len(items) == 0 {
		return nil, nil
	}
	out := make([]string, 0, len(items))
	for i, item := range items {
		trimmed := strings.TrimSpace(item)
		if trimmed == "" {
			return nil, fmt.Errorf("%s[%d]: value cannot be empty", field, i)
		}
		out = append(out, trimmed)
	}
	return out, nil
}

func convertInspect(raw rawInspectConfig) (InspectConfig, error) {
	hideTasks, err := validateHideTasks(raw.HideTasks)
	if err != nil {
		return InspectConfig{}, err
	}
	notes, err := validateNonEmptyList("inspect.notes", raw.Notes)
	if err != nil {
		return InspectConfig{}, err
	}
	return InspectConfig{
		HideTasks: hideTasks,
		Notes:     notes,
	}, nil
}

func validateHideTasks(patterns []string) ([]string, error) {
	if len(patterns) == 0 {
		return nil, nil
	}
	out := make([]string, 0, len(patterns))
	for i, pat := range patterns {
		trimmed := strings.TrimSpace(pat)
		if trimmed == "" {
			return nil, fmt.Errorf("inspect.hide_tasks[%d]: pattern cannot be empty", i)
		}
		if !doublestar.ValidatePattern(trimmed) {
			return nil, fmt.Errorf("inspect.hide_tasks[%d]: invalid glob pattern %q", i, pat)
		}
		out = append(out, trimmed)
	}
	return out, nil
}

// DisplayPath returns a clean path for reporting the config file location relative to root when inside it.
func (c *Config) DisplayPath(root string) string {
	if c == nil || c.SourcePath == "" {
		return ""
	}
	if rel, ok := relInsideRoot(root, c.SourcePath); ok {
		return rel
	}
	return filepath.ToSlash(filepath.Clean(c.SourcePath))
}

// IsInsideRepo reports whether the loaded config file resides inside root.
func (c *Config) IsInsideRepo(root string) bool {
	if c == nil || c.SourcePath == "" {
		return false
	}
	_, ok := relInsideRoot(root, c.SourcePath)
	return ok
}

func relInsideRoot(root, target string) (string, bool) {
	if root == "" || target == "" {
		return "", false
	}
	absRoot, err := filepath.Abs(root)
	if err != nil {
		return "", false
	}
	absTarget, err := filepath.Abs(target)
	if err != nil {
		return "", false
	}
	rel, err := filepath.Rel(absRoot, absTarget)
	if err != nil {
		return "", false
	}
	slashed := filepath.ToSlash(rel)
	if slashed == "." || slashed == ".." || strings.HasPrefix(slashed, "../") {
		return "", false
	}
	return slashed, true
}

// IsToolDisabled reports whether any of the provided tool names or command names are suppressed by disable_tools.
func (c *Config) IsToolDisabled(names ...string) bool {
	if c == nil || len(c.DisableTools) == 0 {
		return false
	}
	for _, dis := range c.DisableTools {
		for _, candidate := range names {
			if candidate != "" && strings.EqualFold(dis, candidate) {
				return true
			}
		}
	}
	return false
}

// UnitByPath looks up a configured UnitConfig by normalized repository-relative path.
func (c *Config) UnitByPath(unitPath string) (UnitConfig, bool) {
	if c == nil {
		return UnitConfig{}, false
	}
	target := cleanUnitKey(unitPath)
	for _, u := range c.Units {
		if cleanUnitKey(u.Path) == target {
			return u, true
		}
	}
	return UnitConfig{}, false
}

// IsUnitDisabled reports whether unitPath has disable: true in configuration.
func (c *Config) IsUnitDisabled(unitPath string) bool {
	u, ok := c.UnitByPath(unitPath)
	return ok && u.Disable
}

// RepoPhaseCommand returns the repo-level command override for phase and mode, if configured.
func (c *Config) RepoPhaseCommand(phase profile.Phase, isFix bool) ([]string, bool) {
	if c == nil {
		return nil, false
	}
	pc, ok := c.Phases[phase]
	if !ok {
		return nil, false
	}
	return selectPhaseCommand(pc, isFix)
}

// UnitPhaseCommand returns the unit-level command override for unitPath, phase, and mode, if configured.
func (c *Config) UnitPhaseCommand(unitPath string, phase profile.Phase, isFix bool) ([]string, bool) {
	u, ok := c.UnitByPath(unitPath)
	if !ok || u.Disable {
		return nil, false
	}
	pc, ok := u.Phases[phase]
	if !ok {
		return nil, false
	}
	return selectPhaseCommand(pc, isFix)
}

// HasAnyPhaseOverride reports whether any repo-level or unit-level phase override is configured.
func (c *Config) HasAnyPhaseOverride() bool {
	if c == nil {
		return false
	}
	if len(c.Phases) > 0 {
		return true
	}
	for _, u := range c.Units {
		if !u.Disable && len(u.Phases) > 0 {
			return true
		}
	}
	return false
}

// HasUnitPhaseOverride reports whether any enabled unit configures an override for phase in the given mode.
func (c *Config) HasUnitPhaseOverride(phase profile.Phase, isFix bool) bool {
	if c == nil {
		return false
	}
	for _, u := range c.Units {
		if u.Disable {
			continue
		}
		if pc, ok := u.Phases[phase]; ok {
			if _, hasCmd := selectPhaseCommand(pc, isFix); hasCmd {
				return true
			}
		}
	}
	return false
}

// MatchesHiddenTask reports whether taskName matches any glob in inspect.hide_tasks.
func (c *Config) MatchesHiddenTask(taskName string) bool {
	if c == nil || len(c.Inspect.HideTasks) == 0 {
		return false
	}
	for _, pat := range c.Inspect.HideTasks {
		if matched, err := doublestar.Match(pat, taskName); err == nil && matched {
			return true
		}
	}
	return false
}

func selectPhaseCommand(pc PhaseConfig, isFix bool) ([]string, bool) {
	var cmd []string
	if isFix {
		cmd = pc.Fix
	} else {
		cmd = pc.Check
	}
	if len(cmd) == 0 {
		return nil, false
	}
	out := make([]string, len(cmd))
	copy(out, cmd)
	return out, true
}

func cleanUnitKey(p string) string {
	trimmed := strings.TrimSpace(p)
	if trimmed == "" {
		return "."
	}
	return path.Clean(filepath.ToSlash(trimmed))
}
