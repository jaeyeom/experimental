// Package plan builds deterministic, staged execution plans from repository profiles and tool specs.
package plan

import (
	"fmt"
	"path"
	"slices"
	"strings"
	"time"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/stack"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/usercfg"
)

const dotRoot = "."

// Mode selects read-only verification or mutating auto-fix execution.
type Mode string

const (
	// ModeCheck runs tools in read-only verification mode.
	ModeCheck Mode = "check"
	// ModeFix runs tools in mutating auto-fix mode.
	ModeFix Mode = "fix"
)

// Valid reports whether m is a recognized execution mode.
func (m Mode) Valid() bool {
	return m == ModeCheck || m == ModeFix
}

// ScopeKind describes how a step scopes its target inputs.
type ScopeKind string

const (
	// ScopeWrapper indicates a build-system or task-runner wrapper target.
	ScopeWrapper ScopeKind = "wrapper"
	// ScopeFiles indicates explicit file arguments were passed.
	ScopeFiles ScopeKind = "files"
	// ScopePackages indicates explicit package patterns were passed.
	ScopePackages ScopeKind = "packages"
	// ScopeUnit indicates the tool runs across its full unit directory.
	ScopeUnit ScopeKind = "unit"
)

// Step represents a single planned tool invocation (or a skipped entry with reason).
type Step struct {
	Name         string        `json:"name"`
	Phase        profile.Phase `json:"phase"`
	Language     string        `json:"language,omitempty"`
	Unit         string        `json:"unit"`
	Dir          string        `json:"dir"`
	Command      string        `json:"command"`
	Args         []string      `json:"args,omitempty"`
	LockGroup    string        `json:"lockGroup,omitempty"`
	Timeout      time.Duration `json:"-"`
	ParserName   string        `json:"parserName,omitempty"`
	Scope        ScopeKind     `json:"scope"`
	TargetFiles  []string      `json:"targetFiles,omitempty"`
	Skipped      bool          `json:"skipped,omitempty"`
	SkipReason   string        `json:"skipReason,omitempty"`
	MissingTools []string      `json:"missingTools,omitempty"`
	IsWrapper    bool          `json:"isWrapper,omitempty"`
	IsShell      bool          `json:"-"`
	Mode         Mode          `json:"mode"`
}

// Display returns the printable command line for s.
func (s Step) Display() string {
	if len(s.Args) == 0 {
		return s.Command
	}
	return s.Command + " " + strings.Join(s.Args, " ")
}

// Stage groups steps that execute together after previous stages complete.
type Stage struct {
	Number int             `json:"number"`
	Name   string          `json:"name"`
	Phases []profile.Phase `json:"phases"`
	Steps  []Step          `json:"steps"`
}

// ExecutionPlan is a staged, deterministic plan for check or fix execution.
type ExecutionPlan struct {
	Root         string   `json:"root"`
	Name         string   `json:"name"`
	Mode         Mode     `json:"mode"`
	Direct       bool     `json:"direct,omitempty"`
	GitScope     string   `json:"gitScope,omitempty"`
	ChangedFiles []string `json:"changedFiles,omitempty"`
	Stages       []Stage  `json:"stages"`
}

// Options configures execution plan construction.
type Options struct {
	Mode         Mode
	Only         []profile.Phase
	Languages    []string
	Units        []string
	Direct       bool
	GitScope     GitScope
	ChangedFiles []string
	RepoFiles    []string
	Prober       stack.ToolProber
	Config       *usercfg.Config
}

type unitLangKey struct {
	unit string
	lang string
}

type planner struct {
	prof       *profile.RepoProfile
	specs      []stack.ToolSpec
	opts       Options
	prober     stack.ToolProber
	phases     map[profile.Phase]bool
	langs      map[string]bool
	units      map[string]bool
	fileSet    map[string]struct{}
	gitScoped  bool
	hasFilters bool
}

// Build constructs a staged ExecutionPlan from prof, candidate specs, and opts.
func Build(prof *profile.RepoProfile, specs []stack.ToolSpec, opts Options) (*ExecutionPlan, error) {
	if prof == nil {
		return nil, fmt.Errorf("repo profile cannot be nil")
	}
	if opts.Mode == "" {
		opts.Mode = ModeCheck
	}
	if !opts.Mode.Valid() {
		return nil, fmt.Errorf("invalid mode %q (want check or fix)", opts.Mode)
	}
	if opts.GitScope != GitScopeNone && !prof.HasGit {
		return nil, fmt.Errorf("--%s requires a git repository", opts.GitScope)
	}

	p := newPlanner(prof, specs, opts)
	execPlan := &ExecutionPlan{
		Root:     prof.Root,
		Name:     prof.Name,
		Mode:     opts.Mode,
		Direct:   opts.Direct,
		GitScope: string(opts.GitScope),
	}
	if p.gitScoped {
		execPlan.ChangedFiles = normalizeChangedFiles(opts.ChangedFiles)
	}

	if unified, ok := p.selectUnifiedWrapper(); ok {
		execPlan.Stages = []Stage{
			{
				Number: 3,
				Name:   "test",
				Phases: []profile.Phase{profile.PhaseTest},
				Steps:  []Step{unified},
			},
		}
		return execPlan, nil
	}

	stageDefs := []struct {
		number int
		name   string
		phases []profile.Phase
	}{
		{number: 1, name: "format", phases: []profile.Phase{profile.PhaseFormat}},
		{number: 2, name: "lint+typecheck", phases: []profile.Phase{profile.PhaseLint, profile.PhaseTypecheck}},
		{number: 3, name: "test", phases: []profile.Phase{profile.PhaseTest}},
	}
	for _, def := range stageDefs {
		var steps []Step
		for _, phase := range def.phases {
			if !p.phases[phase] {
				continue
			}
			steps = append(steps, p.planPhase(phase, execPlan.ChangedFiles)...)
		}
		if len(steps) > 0 {
			execPlan.Stages = append(execPlan.Stages, Stage{
				Number: def.number,
				Name:   def.name,
				Phases: def.phases,
				Steps:  steps,
			})
		}
	}
	return execPlan, nil
}

func newPlanner(prof *profile.RepoProfile, specs []stack.ToolSpec, opts Options) *planner {
	prober := opts.Prober
	if prober == nil {
		prober = stack.OSProber{}
	}
	phases := make(map[profile.Phase]bool)
	if len(opts.Only) == 0 {
		for _, ph := range profile.Phases() {
			phases[ph] = true
		}
	} else {
		for _, ph := range opts.Only {
			phases[ph] = true
		}
	}

	langs := make(map[string]bool, len(opts.Languages))
	for _, l := range opts.Languages {
		if norm := NormalizeLanguage(l); norm != "" {
			langs[norm] = true
		}
	}

	units := make(map[string]bool, len(opts.Units))
	for _, u := range opts.Units {
		units[cleanRel(u)] = true
	}

	fileSet := make(map[string]struct{}, len(opts.RepoFiles))
	for _, f := range opts.RepoFiles {
		fileSet[cleanRel(f)] = struct{}{}
	}

	filteredSpecs := filterSpecsByConfig(specs, opts.Config)

	return &planner{
		prof:       prof,
		specs:      filteredSpecs,
		opts:       opts,
		prober:     prober,
		phases:     phases,
		langs:      langs,
		units:      units,
		fileSet:    fileSet,
		gitScoped:  opts.GitScope != GitScopeNone,
		hasFilters: len(opts.Only) > 0 || len(langs) > 0 || len(units) > 0,
	}
}

func filterSpecsByConfig(specs []stack.ToolSpec, cfg *usercfg.Config) []stack.ToolSpec {
	if cfg == nil {
		return specs
	}
	out := make([]stack.ToolSpec, 0, len(specs))
	for _, spec := range specs {
		if cfg.IsToolDisabled(spec.Name, spec.Command) {
			continue
		}
		if cfg.IsUnitDisabled(cleanRel(spec.Dir)) {
			continue
		}
		out = append(out, spec)
	}
	return out
}

func (p *planner) available(cmd string) bool {
	if cmd == "" {
		return false
	}
	_, err := p.prober.LookPath(cmd)
	return err == nil
}

func (p *planner) canUseWrappers() bool {
	return !p.opts.Direct && len(p.langs) == 0 && len(p.units) == 0
}

func (p *planner) isToolDisabled(names ...string) bool {
	return p.opts.Config != nil && p.opts.Config.IsToolDisabled(names...)
}

func (p *planner) selectUnifiedWrapper() (Step, bool) {
	if !p.canUseWrappers() || p.gitScoped || p.hasFilters || p.opts.Mode != ModeCheck {
		return Step{}, false
	}
	if p.opts.Config != nil && p.opts.Config.HasAnyPhaseOverride() {
		return Step{}, false
	}
	for _, name := range []string{"make", "just"} {
		if p.isToolDisabled(name, name+"-check") {
			continue
		}
		bs, ok := p.findRootBuildSystem(name)
		if !ok || !p.available(name) {
			continue
		}
		if t, found := findTarget(bs.Targets, "check"); found {
			return Step{
				Name:      name + "-check",
				Phase:     profile.PhaseTest,
				Unit:      dotRoot,
				Dir:       dotRoot,
				Command:   t.Command,
				Args:      append([]string(nil), t.Args...),
				LockGroup: name,
				Timeout:   10 * time.Minute,
				Scope:     ScopeWrapper,
				IsWrapper: true,
				Mode:      p.opts.Mode,
			}, true
		}
	}
	return Step{}, false
}

func (p *planner) planPhase(phase profile.Phase, changedFiles []string) []Step {
	if p.canUseWrappers() {
		if p.gitScoped {
			if phase == profile.PhaseTest {
				if steps, handled := p.planChangedBazelTest(changedFiles); handled {
					return steps
				}
			}
		} else {
			if step, ok := p.selectRepoPhaseOverride(phase); ok {
				return []Step{step}
			}
			if !p.hasUnitPhaseOverride(phase) {
				if step, ok := p.selectPhaseWrapper(phase); ok {
					return []Step{step}
				}
			}
		}
	}
	return p.planDirectPhase(phase, changedFiles)
}

func (p *planner) selectRepoPhaseOverride(phase profile.Phase) (Step, bool) {
	if p.opts.Config == nil || p.opts.Direct {
		return Step{}, false
	}
	cmd, ok := p.opts.Config.RepoPhaseCommand(phase, p.opts.Mode == ModeFix)
	if !ok {
		return Step{}, false
	}
	return Step{
		Name:      "config-" + string(phase),
		Phase:     phase,
		Unit:      dotRoot,
		Dir:       dotRoot,
		Command:   cmd[0],
		Args:      append([]string(nil), cmd[1:]...),
		Timeout:   configuredPhaseTimeout(phase),
		Scope:     ScopeWrapper,
		IsWrapper: true,
		Mode:      p.opts.Mode,
	}, true
}

func (p *planner) hasUnitPhaseOverride(phase profile.Phase) bool {
	if p.opts.Config == nil || p.opts.Direct {
		return false
	}
	return p.opts.Config.HasUnitPhaseOverride(phase, p.opts.Mode == ModeFix)
}

func configuredPhaseTimeout(phase profile.Phase) time.Duration {
	if phase == profile.PhaseTest {
		return 5 * time.Minute
	}
	return 3 * time.Minute
}

func (p *planner) selectPhaseWrapper(phase profile.Phase) (Step, bool) {
	if p.opts.Mode == ModeFix {
		return p.selectFixPhaseWrapper(phase)
	}
	return p.selectCheckPhaseWrapper(phase)
}

func (p *planner) selectCheckPhaseWrapper(phase profile.Phase) (Step, bool) {
	switch phase {
	case profile.PhaseFormat:
		return p.findTaskWrapper(phase, []string{"make", "just"}, []string{"check-format", "format-check", "fmt-check"}, 3*time.Minute)
	case profile.PhaseLint:
		if step, ok := p.findTaskWrapper(phase, []string{"make"}, []string{"lint"}, 3*time.Minute); ok {
			return step, true
		}
		if step, ok := p.findBazelSpec(phase, "bazel-lint-"); ok {
			return step, true
		}
		return p.findTaskWrapper(phase, []string{"just"}, []string{"lint"}, 3*time.Minute)
	case profile.PhaseTypecheck:
		return p.findTaskWrapper(phase, []string{"make", "just"}, []string{"typecheck", "type-check"}, 3*time.Minute)
	case profile.PhaseTest:
		if step, ok := p.findTaskWrapper(phase, []string{"make"}, []string{"test"}, 5*time.Minute); ok {
			return step, true
		}
		if step, ok := p.findBazelSpec(phase, "bazel-test"); ok {
			return step, true
		}
		return p.findTaskWrapper(phase, []string{"just"}, []string{"test"}, 5*time.Minute)
	default:
		return Step{}, false
	}
}

func (p *planner) selectFixPhaseWrapper(phase profile.Phase) (Step, bool) {
	switch phase {
	case profile.PhaseFormat:
		if step, ok := p.findTaskWrapper(phase, []string{"make"}, []string{"format", "fmt"}, 3*time.Minute); ok {
			return step, true
		}
		if step, ok := p.findBazelSpec(phase, "bazel-format-"); ok {
			return step, true
		}
		return p.findTaskWrapper(phase, []string{"just"}, []string{"format", "fmt"}, 3*time.Minute)
	case profile.PhaseLint:
		return p.findTaskWrapper(phase, []string{"make", "just"}, []string{"fix"}, 3*time.Minute)
	default:
		return Step{}, false
	}
}

func (p *planner) findRootBuildSystem(name string) (profile.BuildSystemInfo, bool) {
	for _, bs := range p.prof.BuildSystems {
		if bs.Name == name && cleanRel(bs.Root) == dotRoot {
			return bs, true
		}
	}
	return profile.BuildSystemInfo{}, false
}

func findTarget(targets []profile.Task, names ...string) (profile.Task, bool) {
	for _, want := range names {
		for _, t := range targets {
			if t.Name == want {
				return t, true
			}
		}
	}
	return profile.Task{}, false
}

func (p *planner) findTaskWrapper(phase profile.Phase, runners, targetNames []string, timeout time.Duration) (Step, bool) {
	for _, runner := range runners {
		if p.isToolDisabled(runner) {
			continue
		}
		bs, ok := p.findRootBuildSystem(runner)
		if !ok || !p.available(runner) {
			continue
		}
		t, found := findTarget(bs.Targets, targetNames...)
		if !found || p.isToolDisabled(runner+"-"+t.Name) {
			continue
		}
		return Step{
			Name:      runner + "-" + t.Name,
			Phase:     phase,
			Unit:      dotRoot,
			Dir:       dotRoot,
			Command:   t.Command,
			Args:      append([]string(nil), t.Args...),
			LockGroup: runner,
			Timeout:   timeout,
			Scope:     ScopeWrapper,
			IsWrapper: true,
			Mode:      p.opts.Mode,
		}, true
	}
	return Step{}, false
}

func (p *planner) findBazelSpec(phase profile.Phase, namePrefix string) (Step, bool) {
	for _, spec := range p.specs {
		if spec.Phase != phase || cleanRel(spec.Dir) != dotRoot {
			continue
		}
		if !isBazelCommand(spec.Command) || !strings.HasPrefix(spec.Name, namePrefix) {
			continue
		}
		if !p.available(spec.Command) {
			continue
		}
		args := spec.CheckArgs
		if p.opts.Mode == ModeFix && len(spec.FixArgs) > 0 {
			args = spec.FixArgs
		}
		return Step{
			Name:      spec.Name,
			Phase:     phase,
			Unit:      dotRoot,
			Dir:       dotRoot,
			Command:   spec.Command,
			Args:      append([]string(nil), args...),
			LockGroup: spec.LockGroup,
			Timeout:   spec.Timeout,
			Scope:     ScopeWrapper,
			IsWrapper: true,
			IsShell:   true,
			Mode:      p.opts.Mode,
		}, true
	}
	return Step{}, false
}

func (p *planner) planChangedBazelTest(changedFiles []string) ([]Step, bool) {
	var bazelSpec *stack.ToolSpec
	for i := range p.specs {
		spec := &p.specs[i]
		if spec.Phase == profile.PhaseTest && cleanRel(spec.Dir) == dotRoot && isBazelCommand(spec.Command) && spec.ChangedMode == stack.ChangedBazelPkgs {
			bazelSpec = spec
			break
		}
	}
	if bazelSpec == nil || !p.available(bazelSpec.Command) {
		return nil, false
	}
	if len(changedFiles) == 0 {
		return []Step{{
			Name:       bazelSpec.Name,
			Phase:      profile.PhaseTest,
			Unit:       dotRoot,
			Dir:        dotRoot,
			Command:    bazelSpec.Command,
			Args:       append([]string(nil), bazelSpec.CheckArgs...),
			LockGroup:  bazelSpec.LockGroup,
			Timeout:    bazelSpec.Timeout,
			Scope:      ScopePackages,
			Skipped:    true,
			SkipReason: "no matching changed files",
			IsWrapper:  true,
			IsShell:    true,
			Mode:       p.opts.Mode,
		}}, true
	}
	pkgs, covered := mapChangedFilesToBazelPkgs(changedFiles, p.fileSet)
	if len(pkgs) == 0 {
		return nil, false
	}
	args := replaceArg(bazelSpec.CheckArgs, "//...", pkgs)
	steps := []Step{{
		Name:        bazelSpec.Name,
		Phase:       profile.PhaseTest,
		Unit:        dotRoot,
		Dir:         dotRoot,
		Command:     bazelSpec.Command,
		Args:        args,
		LockGroup:   bazelSpec.LockGroup,
		Timeout:     bazelSpec.Timeout,
		Scope:       ScopePackages,
		TargetFiles: pkgs,
		IsWrapper:   true,
		IsShell:     true,
		Mode:        p.opts.Mode,
	}}
	// Run direct tests for changed files that sit outside any Bazel package.
	var uncovered []string
	for _, f := range changedFiles {
		if !covered[f] {
			uncovered = append(uncovered, f)
		}
	}
	if len(uncovered) > 0 {
		for _, s := range p.planDirectPhase(profile.PhaseTest, uncovered) {
			if !s.Skipped {
				steps = append(steps, s)
			}
		}
	}
	return steps, true
}

func mapChangedFilesToBazelPkgs(changedFiles []string, fileSet map[string]struct{}) ([]string, map[string]bool) {
	covered := make(map[string]bool, len(changedFiles))
	pkgSet := make(map[string]struct{})
	for _, f := range changedFiles {
		base := path.Base(f)
		if base == "MODULE.bazel" || base == "WORKSPACE" || base == "WORKSPACE.bazel" {
			covered[f] = true
			pkgSet["//..."] = struct{}{}
			continue
		}
		dir := path.Dir(f)
		if dir == "" {
			dir = dotRoot
		}
		pkgDir, ok := nearestBazelPkg(dir, fileSet)
		if !ok {
			continue
		}
		covered[f] = true
		if pkgDir == dotRoot {
			pkgSet["//..."] = struct{}{}
		} else {
			pkgSet["//"+pkgDir+"/..."] = struct{}{}
		}
	}
	if _, all := pkgSet["//..."]; all {
		return []string{"//..."}, covered
	}
	pkgs := make([]string, 0, len(pkgSet))
	for pkg := range pkgSet {
		pkgs = append(pkgs, pkg)
	}
	slices.Sort(pkgs)
	return pkgs, covered
}

func nearestBazelPkg(startDir string, fileSet map[string]struct{}) (string, bool) {
	if len(fileSet) == 0 {
		return "", false
	}
	dir := cleanRel(startDir)
	for {
		for _, marker := range []string{"BUILD.bazel", "BUILD"} {
			candidate := marker
			if dir != dotRoot {
				candidate = dir + "/" + marker
			}
			if _, ok := fileSet[candidate]; ok {
				return dir, true
			}
		}
		if dir == dotRoot {
			return "", false
		}
		parent := path.Dir(dir)
		if parent == dir || parent == "" {
			return "", false
		}
		dir = parent
	}
}

func (p *planner) planDirectPhase(phase profile.Phase, changedFiles []string) []Step {
	unitOverrides := p.collectUnitPhaseOverrides(phase, changedFiles)
	groups := p.groupDirectSpecs(phase, unitOverrides)

	keys := make([]unitLangKey, 0, len(groups))
	for k := range groups {
		keys = append(keys, k)
	}
	slices.SortFunc(keys, func(a, b unitLangKey) int {
		if c := strings.Compare(a.unit, b.unit); c != 0 {
			return c
		}
		return strings.Compare(a.lang, b.lang)
	})

	var steps []Step
	for _, key := range keys {
		candidates := sortCandidates(groups[key])
		steps = append(steps, p.selectDirectStep(key, phase, candidates, changedFiles))
	}
	steps = append(steps, sortedUnitOverrideSteps(unitOverrides)...)
	slices.SortStableFunc(steps, func(a, b Step) int {
		if c := strings.Compare(a.Unit, b.Unit); c != 0 {
			return c
		}
		return strings.Compare(a.Language, b.Language)
	})
	return steps
}

func (p *planner) groupDirectSpecs(phase profile.Phase, unitOverrides map[string]Step) map[unitLangKey][]stack.ToolSpec {
	groups := make(map[unitLangKey][]stack.ToolSpec)
	for _, spec := range p.specs {
		if spec.Phase != phase || spec.Language == "" || isWrapperCommand(spec.Command) {
			continue
		}
		lang := NormalizeLanguage(spec.Language)
		unit := cleanRel(spec.Dir)
		if _, overridden := unitOverrides[unit]; overridden {
			continue
		}
		if len(p.langs) > 0 && !p.langs[lang] {
			continue
		}
		if len(p.units) > 0 && !p.units[unit] {
			continue
		}
		if !p.specEligibleForMode(spec) {
			continue
		}
		key := unitLangKey{unit: unit, lang: lang}
		groups[key] = append(groups[key], spec)
	}
	return groups
}

func (p *planner) collectUnitPhaseOverrides(phase profile.Phase, changedFiles []string) map[string]Step {
	if p.opts.Config == nil || p.opts.Direct {
		return nil
	}
	isFix := p.opts.Mode == ModeFix
	overrides := make(map[string]Step)
	for _, u := range p.opts.Config.Units {
		if u.Disable {
			continue
		}
		unitPath := cleanRel(u.Path)
		if len(p.units) > 0 && !p.units[unitPath] {
			continue
		}
		cmd, ok := p.opts.Config.UnitPhaseCommand(unitPath, phase, isFix)
		if !ok {
			continue
		}
		unitLangs := p.unitLanguages(unitPath, u.Languages)
		if !p.matchesLanguageFilter(unitLangs) {
			continue
		}
		step := Step{
			Name:     "config-" + string(phase),
			Phase:    phase,
			Language: singleUnitLanguage(unitLangs),
			Unit:     unitPath,
			Dir:      unitPath,
			Command:  cmd[0],
			Args:     append([]string(nil), cmd[1:]...),
			Timeout:  configuredPhaseTimeout(phase),
			Scope:    ScopeUnit,
			Mode:     p.opts.Mode,
		}
		if p.gitScoped && len(scopeFilesToDir(changedFiles, unitPath)) == 0 {
			step.Skipped = true
			step.SkipReason = "no matching changed files"
		}
		overrides[unitPath] = step
	}
	return overrides
}

func (p *planner) unitLanguages(unitPath string, cfgLangs []string) []string {
	seen := make(map[string]struct{})
	var out []string
	add := func(raw string) {
		norm := NormalizeLanguage(raw)
		if norm == "" {
			return
		}
		if _, ok := seen[norm]; ok {
			return
		}
		seen[norm] = struct{}{}
		out = append(out, norm)
	}
	for _, l := range cfgLangs {
		add(l)
	}
	for _, u := range p.prof.Units {
		if cleanRel(u.Path) == unitPath {
			for _, st := range u.Languages {
				add(st.Name)
			}
		}
	}
	return out
}

func (p *planner) matchesLanguageFilter(unitLangs []string) bool {
	if len(p.langs) == 0 {
		return true
	}
	for _, l := range unitLangs {
		if p.langs[l] {
			return true
		}
	}
	return false
}

func singleUnitLanguage(langs []string) string {
	if len(langs) == 1 {
		return langs[0]
	}
	return ""
}

func sortedUnitOverrideSteps(overrides map[string]Step) []Step {
	if len(overrides) == 0 {
		return nil
	}
	keys := make([]string, 0, len(overrides))
	for k := range overrides {
		keys = append(keys, k)
	}
	slices.Sort(keys)
	out := make([]Step, 0, len(keys))
	for _, k := range keys {
		out = append(out, overrides[k])
	}
	return out
}

func (p *planner) specEligibleForMode(spec stack.ToolSpec) bool {
	if p.opts.Mode == ModeFix {
		return len(spec.FixArgs) > 0
	}
	// Avoid package.json format/lint scripts in read-only check mode because
	// they are frequently wired to mutating commands (e.g., prettier --write).
	if (spec.Phase == profile.PhaseFormat || spec.Phase == profile.PhaseLint) && isJSPackageManager(spec.Command) {
		return false
	}
	return true
}

func sortCandidates(specs []stack.ToolSpec) []stack.ToolSpec {
	out := append([]stack.ToolSpec(nil), specs...)
	slices.SortStableFunc(out, func(a, b stack.ToolSpec) int {
		return candidatePriority(a) - candidatePriority(b)
	})
	return out
}

func candidatePriority(spec stack.ToolSpec) int {
	if isJSPackageManager(spec.Command) && spec.Phase != profile.PhaseTest {
		return 50
	}
	switch spec.Name {
	case "go-vet":
		return 10
	case "unnecessary-interface-assertion-linter":
		return 20
	case "uv-ruff-format", "uv-ruff-check", "uv-mypy", "uv-pytest":
		return 30
	default:
		return 0
	}
}

func (p *planner) selectDirectStep(key unitLangKey, phase profile.Phase, candidates []stack.ToolSpec, changedFiles []string) Step {
	if p.gitScoped && !anySpecMatchesChanged(candidates, key.unit, changedFiles) {
		return Step{
			Name:       candidates[0].Name,
			Phase:      phase,
			Language:   key.lang,
			Unit:       key.unit,
			Dir:        key.unit,
			Command:    candidates[0].Command,
			Scope:      ScopeUnit,
			Skipped:    true,
			SkipReason: "no matching changed files",
			Mode:       p.opts.Mode,
		}
	}
	var selected *stack.ToolSpec
	tried := make([]string, 0, len(candidates))
	for i := range candidates {
		spec := &candidates[i]
		tried = append(tried, spec.Command)
		if p.available(spec.Command) {
			selected = spec
			break
		}
	}
	if selected == nil {
		return Step{
			Name:         key.lang + "-" + string(phase),
			Phase:        phase,
			Language:     key.lang,
			Unit:         key.unit,
			Dir:          key.unit,
			Command:      candidates[0].Command,
			Scope:        ScopeUnit,
			Skipped:      true,
			SkipReason:   fmt.Sprintf("missing tool (tried: %s)", strings.Join(uniquePreserve(tried), ", ")),
			MissingTools: uniquePreserve(tried),
			Mode:         p.opts.Mode,
		}
	}
	return p.buildDirectStep(*selected, changedFiles)
}

func anySpecMatchesChanged(candidates []stack.ToolSpec, unit string, allChanged []string) bool {
	scoped := scopeFilesToDir(allChanged, unit)
	for _, spec := range candidates {
		if len(matchFilesForSpec(spec, scoped)) > 0 {
			return true
		}
	}
	return false
}

func (p *planner) buildDirectStep(spec stack.ToolSpec, changedFiles []string) Step {
	baseArgs := spec.CheckArgs
	if p.opts.Mode == ModeFix {
		baseArgs = spec.FixArgs
	}
	step := Step{
		Name:       spec.Name,
		Phase:      spec.Phase,
		Language:   NormalizeLanguage(spec.Language),
		Unit:       cleanRel(spec.Dir),
		Dir:        cleanRel(spec.Dir),
		Command:    spec.Command,
		Args:       append([]string(nil), baseArgs...),
		LockGroup:  spec.LockGroup,
		Timeout:    spec.Timeout,
		ParserName: spec.ParserName,
		Scope:      ScopeUnit,
		IsShell:    isBazelCommand(spec.Command),
		Mode:       p.opts.Mode,
	}
	if !p.gitScoped {
		return step
	}
	return applyChangedFiles(&step, spec, changedFiles)
}

func applyChangedFiles(step *Step, spec stack.ToolSpec, allChanged []string) Step {
	scoped := scopeFilesToDir(allChanged, step.Dir)
	matched := matchFilesForSpec(spec, scoped)
	if len(matched) == 0 {
		step.Skipped = true
		step.SkipReason = "no matching changed files"
		return *step
	}

	switch spec.ChangedMode {
	case stack.ChangedFiles:
		step.Scope = ScopeFiles
		step.TargetFiles = matched
		step.Args = applyFileArgs(spec.Command, step.Args, matched)
	case stack.ChangedGoPkgs:
		if hasAnyBase(matched, "go.mod", "go.sum") {
			step.Scope = ScopeUnit
			step.TargetFiles = matched
			return *step
		}
		pkgs := goPackageDirs(matched)
		if len(pkgs) == 0 {
			step.Skipped = true
			step.SkipReason = "no matching changed Go packages"
			return *step
		}
		step.Scope = ScopePackages
		step.TargetFiles = pkgs
		step.Args = replaceArg(step.Args, "./...", pkgs)
	case stack.ChangedPyTests:
		tests := pythonTestFiles(matched)
		if len(tests) == len(matched) {
			step.Scope = ScopeFiles
			step.TargetFiles = tests
			step.Args = append(step.Args, tests...)
			return *step
		}
		step.Scope = ScopeUnit
		step.TargetFiles = matched
	default:
		step.Scope = ScopeUnit
		step.TargetFiles = matched
	}
	return *step
}

func applyFileArgs(command string, args, files []string) []string {
	if command == "buf" {
		out := append([]string(nil), args...)
		for _, f := range files {
			out = append(out, "--path", f)
		}
		return out
	}
	if slices.Contains(args, dotRoot) {
		return replaceArg(args, dotRoot, files)
	}
	return append(append([]string(nil), args...), files...)
}

func replaceArg(args []string, target string, replacement []string) []string {
	out := make([]string, 0, len(args)+len(replacement))
	replaced := false
	for _, arg := range args {
		if arg == target {
			out = append(out, replacement...)
			replaced = true
			continue
		}
		out = append(out, arg)
	}
	if !replaced {
		out = append(out, replacement...)
	}
	return out
}

func scopeFilesToDir(files []string, relDir string) []string {
	dir := cleanRel(relDir)
	if dir == dotRoot {
		return normalizeChangedFiles(files)
	}
	prefix := dir + "/"
	var out []string
	for _, f := range normalizeChangedFiles(files) {
		if strings.HasPrefix(f, prefix) {
			out = append(out, strings.TrimPrefix(f, prefix))
		}
	}
	return out
}

func matchFilesForSpec(spec stack.ToolSpec, files []string) []string {
	extSet := make(map[string]struct{}, len(spec.Extensions))
	for _, ext := range spec.Extensions {
		extSet[strings.ToLower(ext)] = struct{}{}
	}
	triggers := make(map[string]struct{}, len(spec.TriggerFiles))
	for _, name := range spec.TriggerFiles {
		triggers[name] = struct{}{}
	}
	for _, name := range defaultTriggersForLanguage(spec.Language) {
		triggers[name] = struct{}{}
	}
	var out []string
	for _, f := range files {
		ext := strings.ToLower(path.Ext(f))
		base := path.Base(f)
		_, extOK := extSet[ext]
		_, trigOK := triggers[base]
		if extOK || trigOK || (len(extSet) == 0 && len(triggers) == 0) {
			out = append(out, f)
		}
	}
	return out
}

func defaultTriggersForLanguage(lang string) []string {
	switch NormalizeLanguage(lang) {
	case "go":
		return []string{"go.mod", "go.sum"}
	case "rust":
		return []string{"Cargo.toml", "Cargo.lock"}
	case "javascript", "typescript":
		return []string{"package.json", "tsconfig.json"}
	case "protobuf":
		return []string{"buf.yaml", "buf.gen.yaml"}
	default:
		return nil
	}
}

func goPackageDirs(files []string) []string {
	seen := make(map[string]struct{})
	var dirs []string
	for _, f := range files {
		if !strings.HasSuffix(strings.ToLower(f), ".go") {
			continue
		}
		dir := cleanRel(path.Dir(f))
		if dir != dotRoot && !strings.HasPrefix(dir, "./") {
			dir = "./" + dir
		}
		if _, ok := seen[dir]; ok {
			continue
		}
		seen[dir] = struct{}{}
		dirs = append(dirs, dir)
	}
	slices.Sort(dirs)
	return dirs
}

func pythonTestFiles(files []string) []string {
	var out []string
	for _, f := range files {
		base := path.Base(f)
		if strings.HasPrefix(base, "test_") || strings.HasSuffix(base, "_test.py") {
			out = append(out, f)
		}
	}
	return out
}

func hasAnyBase(files []string, names ...string) bool {
	for _, f := range files {
		if slices.Contains(names, path.Base(f)) {
			return true
		}
	}
	return false
}

func isWrapperCommand(cmd string) bool {
	switch cmd {
	case "make", "bazel", "bazelisk", "just", "task", "mise", "pre-commit", "lefthook":
		return true
	default:
		return false
	}
}

func isBazelCommand(cmd string) bool {
	return cmd == "bazel" || cmd == "bazelisk"
}

func isJSPackageManager(cmd string) bool {
	switch cmd {
	case "npm", "pnpm", "yarn", "bun":
		return true
	default:
		return false
	}
}

// NormalizeLanguage canonicalizes common language aliases to profile names.
func NormalizeLanguage(raw string) string {
	return profile.NormalizeLanguage(raw)
}

func normalizeChangedFiles(files []string) []string {
	if len(files) == 0 {
		return nil
	}
	out := make([]string, 0, len(files))
	for _, f := range files {
		cleaned := cleanRel(f)
		if cleaned == "" || cleaned == dotRoot {
			continue
		}
		out = append(out, cleaned)
	}
	slices.Sort(out)
	return slices.Compact(out)
}

func uniquePreserve(items []string) []string {
	seen := make(map[string]struct{}, len(items))
	out := make([]string, 0, len(items))
	for _, item := range items {
		if _, ok := seen[item]; ok {
			continue
		}
		seen[item] = struct{}{}
		out = append(out, item)
	}
	return out
}

func cleanRel(p string) string {
	trimmed := strings.TrimSpace(p)
	if trimmed == "" {
		return dotRoot
	}
	return path.Clean(strings.ReplaceAll(trimmed, "\\", "/"))
}
