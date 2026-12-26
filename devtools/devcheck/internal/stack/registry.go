// Package stack provides a declarative plugin registry for detecting repository stacks, tools, and health.
package stack

import (
	"fmt"
	"os/exec"
	"path"
	"slices"
	"strings"
	"time"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/repo"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/usercfg"
)

const (
	defaultReadLimit = 512 << 10
	dotRoot          = "."
)

// ChangedMode controls how changed files are mapped onto a ToolSpec invocation.
type ChangedMode string

const (
	// ChangedNone runs the tool across the whole unit/workspace regardless of changed files.
	ChangedNone ChangedMode = "none"
	// ChangedFiles passes changed matching file paths directly.
	ChangedFiles ChangedMode = "files"
	// ChangedGoPkgs passes changed Go package directories.
	ChangedGoPkgs ChangedMode = "go_pkgs"
	// ChangedPyTests passes changed Python test files when applicable.
	ChangedPyTests ChangedMode = "py_tests"
	// ChangedBazelPkgs passes changed Bazel package patterns.
	ChangedBazelPkgs ChangedMode = "bazel_pkgs"
)

// ToolSpec declaratively describes a candidate check or fix tool for a detected stack.
type ToolSpec struct {
	Name         string
	Phase        profile.Phase
	Language     string
	Command      string
	CheckArgs    []string
	FixArgs      []string
	ChangedMode  ChangedMode
	Extensions   []string
	TriggerFiles []string
	LockGroup    string
	Timeout      time.Duration
	ParserName   string
	Dir          string
	RequiredBy   []string
}

// ToolProber abstracts PATH lookup so detection and health checks are deterministic in tests.
type ToolProber interface {
	LookPath(file string) (string, error)
}

// OSProber implements ToolProber using exec.LookPath.
type OSProber struct{}

// LookPath resolves file on the process PATH.
func (OSProber) LookPath(file string) (string, error) {
	p, err := exec.LookPath(file)
	if err != nil {
		return "", fmt.Errorf("look up %s: %w", file, err)
	}
	return p, nil
}

// Detection holds the findings emitted by a single stack plugin.
type Detection struct {
	BuildSystems []profile.BuildSystemInfo
	Units        []profile.Unit
	CI           []profile.CIJob
	Infra        []string
	ConfigFiles  map[string]string
	Tools        []ToolSpec
}

// Plugin detects a language ecosystem or build system from a repository index.
type Plugin interface {
	Name() string
	Detect(idx *repo.Index, prober ToolProber) (Detection, error)
}

// Registry coordinates stack plugins and builds a normalized RepoProfile.
type Registry struct {
	plugins []Plugin
}

// NewRegistry creates a Registry initialized with the supplied plugins.
func NewRegistry(plugins ...Plugin) *Registry {
	r := &Registry{}
	for _, p := range plugins {
		r.Register(p)
	}
	return r
}

// DefaultRegistry returns a Registry populated with the built-in language, build, task, CI, and infra plugins.
func DefaultRegistry() *Registry {
	return NewRegistry(
		goPlugin{},
		pythonPlugin{},
		jsPlugin{},
		rustPlugin{},
		shellPlugin{},
		protoPlugin{},
		makePlugin{},
		bazelPlugin{},
		tasksPlugin{},
		ciPlugin{},
		infraPlugin{},
	)
}

// Register appends a plugin to the registry.
func (r *Registry) Register(p Plugin) {
	if p == nil {
		return
	}
	r.plugins = append(r.plugins, p)
}

// Inspect runs all registered plugins against idx, checks ToolHealth via prober, and returns a normalized RepoProfile and candidate ToolSpecs.
func (r *Registry) Inspect(idx *repo.Index, prober ToolProber) (*profile.RepoProfile, []ToolSpec, error) {
	return r.InspectWithConfig(idx, prober, nil)
}

// InspectWithConfig runs all registered plugins against idx, applies optional usercfg overrides, checks ToolHealth via prober, and returns a normalized RepoProfile and candidate ToolSpecs.
func (r *Registry) InspectWithConfig(idx *repo.Index, prober ToolProber, cfg *usercfg.Config) (*profile.RepoProfile, []ToolSpec, error) {
	if idx == nil {
		return nil, nil, fmt.Errorf("repository index cannot be nil")
	}
	if prober == nil {
		prober = OSProber{}
	}

	prof := &profile.RepoProfile{
		Root:          idx.Root(),
		Name:          idx.Name(),
		HasGit:        idx.HasGit(),
		DefaultBranch: idx.DefaultBranch(),
		Guides:        idx.Guides(),
		ConfigFiles:   make(map[string]string),
	}

	unitMap := make(map[string]*profile.Unit)
	var tools []ToolSpec

	for _, p := range r.plugins {
		det, err := p.Detect(idx, prober)
		if err != nil {
			return nil, nil, fmt.Errorf("plugin %s: %w", p.Name(), err)
		}
		prof.BuildSystems = append(prof.BuildSystems, det.BuildSystems...)
		mergeUnits(unitMap, det.Units)
		prof.CI = append(prof.CI, det.CI...)
		prof.Infra = append(prof.Infra, det.Infra...)
		mergeConfigMap(prof.ConfigFiles, det.ConfigFiles)
		tools = append(tools, det.Tools...)
	}

	healthTools := applyUserConfig(idx, prof, unitMap, tools, cfg)
	// Return candidate specs without synthetic config-only tool health entries.
	specs := filterOutConfigHealthOnly(healthTools)

	for _, u := range unitMap {
		prof.Units = append(prof.Units, *u)
	}
	if cfg != nil && len(cfg.Inspect.HideTasks) > 0 {
		for i := range prof.Units {
			prof.Units[i].Tasks = filterHiddenTasks(prof.Units[i].Tasks, cfg)
		}
	}
	if len(prof.ConfigFiles) == 0 {
		prof.ConfigFiles = nil
	}
	prof.ToolHealth = collectToolHealth(healthTools, prober)
	prof.Normalize()
	if err := prof.Validate(); err != nil {
		return nil, nil, fmt.Errorf("invalid repo profile: %w", err)
	}
	return prof, specs, nil
}

func filterOutConfigHealthOnly(tools []ToolSpec) []ToolSpec {
	out := make([]ToolSpec, 0, len(tools))
	for _, spec := range tools {
		if len(spec.RequiredBy) == 1 && spec.RequiredBy[0] == ".devcheck.yaml" {
			continue
		}
		out = append(out, spec)
	}
	return out
}

func mergeUnits(dst map[string]*profile.Unit, incoming []profile.Unit) {
	for _, u := range incoming {
		key := unitKey(u.Path)
		existing, ok := dst[key]
		if !ok {
			cp := profile.Unit{
				Path:           key,
				Languages:      append([]profile.LanguageStat(nil), u.Languages...),
				Frameworks:     append([]string(nil), u.Frameworks...),
				PackageManager: u.PackageManager,
				Configs:        cloneStringMap(u.Configs),
				Tasks:          append([]profile.Task(nil), u.Tasks...),
			}
			dst[key] = &cp
			continue
		}
		existing.Languages = mergeLanguages(existing.Languages, u.Languages)
		existing.Frameworks = append(existing.Frameworks, u.Frameworks...)
		if existing.PackageManager == "" {
			existing.PackageManager = u.PackageManager
		}
		if existing.Configs == nil && len(u.Configs) > 0 {
			existing.Configs = make(map[string]string, len(u.Configs))
		}
		mergeConfigMap(existing.Configs, u.Configs)
		existing.Tasks = append(existing.Tasks, u.Tasks...)
	}
}

func mergeLanguages(base, incoming []profile.LanguageStat) []profile.LanguageStat {
	byName := make(map[string]int, len(base))
	out := make([]profile.LanguageStat, len(base))
	copy(out, base)
	for i, lang := range out {
		byName[lang.Name] = i
	}
	for _, lang := range incoming {
		if idx, ok := byName[lang.Name]; ok {
			if out[idx].Version == "" {
				out[idx].Version = lang.Version
			}
			if lang.FileCount > out[idx].FileCount {
				out[idx].FileCount = lang.FileCount
			}
			continue
		}
		byName[lang.Name] = len(out)
		out = append(out, lang)
	}
	return out
}

func mergeConfigMap(dst, src map[string]string) {
	for k, v := range src {
		if v == "" {
			continue
		}
		if _, exists := dst[k]; !exists {
			dst[k] = v
		}
	}
}

func cloneStringMap(src map[string]string) map[string]string {
	if len(src) == 0 {
		return nil
	}
	dst := make(map[string]string, len(src))
	for k, v := range src {
		dst[k] = v
	}
	return dst
}

func collectToolHealth(tools []ToolSpec, prober ToolProber) []profile.ToolStatus {
	type entry struct {
		requiredBy []string
		neededBy   []string
	}
	byCmd := make(map[string]*entry)
	for _, spec := range tools {
		if spec.Command == "" {
			continue
		}
		e, ok := byCmd[spec.Command]
		if !ok {
			e = &entry{}
			byCmd[spec.Command] = e
		}
		e.requiredBy = append(e.requiredBy, spec.RequiredBy...)
		if len(spec.RequiredBy) == 0 && spec.Language != "" {
			e.requiredBy = append(e.requiredBy, spec.Language)
		}
		if spec.Phase != "" {
			e.neededBy = append(e.neededBy, string(spec.Phase))
		}
	}

	statuses := make([]profile.ToolStatus, 0, len(byCmd))
	for cmd, e := range byCmd {
		resolved, err := prober.LookPath(cmd)
		status := profile.ToolStatus{
			Name:       cmd,
			Available:  err == nil,
			RequiredBy: e.requiredBy,
			NeededBy:   e.neededBy,
		}
		if err == nil {
			status.Path = resolved
		}
		statuses = append(statuses, status)
	}
	return statuses
}

func unitKey(p string) string {
	cleaned := path.Clean(strings.TrimSpace(p))
	if cleaned == "" {
		return dotRoot
	}
	return cleaned
}

func dirOf(relPath string) string {
	d := path.Dir(relPath)
	if d == "" {
		return dotRoot
	}
	return d
}

func joinRel(dir, name string) string {
	if dir == "" || dir == dotRoot {
		return name
	}
	return path.Join(dir, name)
}

func isWithinDir(file, dir string) bool {
	if dir == "" || dir == dotRoot {
		return true
	}
	return file == dir || strings.HasPrefix(file, dir+"/")
}

func deepestUnitForFile(file string, units []string) string {
	best := ""
	for _, u := range units {
		if !isWithinDir(file, u) {
			continue
		}
		if best == "" || len(u) > len(best) || (u != dotRoot && best == dotRoot) {
			best = u
		}
	}
	return best
}

func assignFileCounts(files []string, unitDirs []string) map[string]int {
	counts := make(map[string]int, len(unitDirs))
	for _, u := range unitDirs {
		counts[u] = 0
	}
	for _, f := range files {
		if u := deepestUnitForFile(f, unitDirs); u != "" {
			counts[u]++
		}
	}
	return counts
}

func firstMatchingFile(idx *repo.Index, unitDir string, names []string) string {
	for _, name := range names {
		rel := joinRel(unitDir, name)
		if idx.HasFile(rel) {
			return rel
		}
	}
	return ""
}

func sortedKeys(m map[string]struct{}) []string {
	out := make([]string, 0, len(m))
	for k := range m {
		out = append(out, k)
	}
	slices.Sort(out)
	return out
}

func uniqueSorted(items []string) []string {
	if len(items) == 0 {
		return nil
	}
	out := append([]string(nil), items...)
	slices.Sort(out)
	return slices.Compact(out)
}

type taskClassRule struct {
	kind     profile.TaskKind
	exact    []string
	prefixes []string
}

func classifyTaskName(name string, rules []taskClassRule) profile.TaskKind {
	lower := strings.ToLower(name)
	for _, r := range rules {
		if slices.Contains(r.exact, lower) {
			return r.kind
		}
	}
	for _, r := range rules {
		for _, p := range r.prefixes {
			if strings.HasPrefix(lower, p) {
				return r.kind
			}
		}
	}
	return profile.TaskKindOther
}

func classifyCommonTask(name string) profile.TaskKind {
	return classifyTaskName(name, []taskClassRule{
		{kind: profile.TaskKindFormat, exact: []string{"format", "fmt"}, prefixes: []string{"format-", "fmt-", "format:"}},
		{kind: profile.TaskKindLint, exact: []string{"lint"}, prefixes: []string{"lint-", "lint:"}},
		{kind: profile.TaskKindTypecheck, exact: []string{"typecheck", "type-check", "types"}, prefixes: []string{"typecheck-", "type-check-"}},
		{kind: profile.TaskKindTest, exact: []string{"test"}, prefixes: []string{"test-", "test:"}},
		{kind: profile.TaskKindBuild, exact: []string{"build"}, prefixes: []string{"build-", "build:"}},
		{kind: profile.TaskKindGenerate, exact: []string{"generate", "gen", "codegen"}, prefixes: []string{"generate-", "gen-"}},
		{kind: profile.TaskKindCheck, exact: []string{"check", "verify", "ci"}, prefixes: []string{"check-"}},
	})
}

func tomlString(v any) string {
	if s, ok := v.(string); ok {
		return strings.TrimSpace(s)
	}
	return ""
}
