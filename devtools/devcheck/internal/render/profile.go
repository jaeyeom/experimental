// Package render formats DevCheck repository profiles for human, agent, and JSON consumption.
package render

import (
	"bytes"
	"encoding/json"
	"fmt"
	"io"
	"slices"
	"strings"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
)

const (
	summaryListCap        = 8
	summaryTaskCap        = 5
	summaryFrameworkCap   = 6
	summaryConfigCap      = 5
	summaryCIJobCap       = 8
	summaryCICmdCap       = 4
	summaryBuildCap       = 6
	summaryMissingToolCap = 10
)

// Depth controls how much detail compact rendering emits.
type Depth string

const (
	// DepthSummary caps long lists with "+N more" and omits layout on single-root repos.
	DepthSummary Depth = "summary"
	// DepthFull emits all entries without summary truncation.
	DepthFull Depth = "full"
)

// Section identifies a section selectable via --sections.
type Section string

const (
	// SectionStack selects repo metadata, build systems, stacks, infra, and missing tools.
	SectionStack Section = "stack"
	// SectionTasks selects classified task entrypoints.
	SectionTasks Section = "tasks"
	// SectionCI selects CI workflows and verification commands.
	SectionCI Section = "ci"
	// SectionLayout selects the directory/unit layout summary.
	SectionLayout Section = "layout"
	// SectionConfigs selects top-level config file mappings.
	SectionConfigs Section = "configs"
	// SectionGuides selects repository guide and convention files.
	SectionGuides Section = "guides"
)

// Options configures RepoProfile rendering.
type Options struct {
	JSON     bool
	Sections []Section
	Depth    Depth
}

// ParseDepth parses a depth flag value ("summary" or "full").
func ParseDepth(raw string) (Depth, error) {
	switch Depth(strings.ToLower(strings.TrimSpace(raw))) {
	case "", DepthSummary:
		return DepthSummary, nil
	case DepthFull:
		return DepthFull, nil
	default:
		return "", fmt.Errorf("invalid depth %q (want summary or full)", raw)
	}
}

// ParseSections parses a comma-separated list of section names.
func ParseSections(raw string) ([]Section, error) {
	if strings.TrimSpace(raw) == "" {
		return nil, nil
	}
	seen := make(map[Section]struct{})
	var out []Section
	for _, part := range strings.Split(raw, ",") {
		name := Section(strings.ToLower(strings.TrimSpace(part)))
		if name == "" {
			continue
		}
		if !validSection(name) {
			return nil, fmt.Errorf("invalid section %q (want stack, tasks, ci, layout, configs, or guides)", part)
		}
		if _, ok := seen[name]; ok {
			continue
		}
		seen[name] = struct{}{}
		out = append(out, name)
	}
	return out, nil
}

func validSection(s Section) bool {
	switch s {
	case SectionStack, SectionTasks, SectionCI, SectionLayout, SectionConfigs, SectionGuides:
		return true
	default:
		return false
	}
}

// WriteProfile renders prof to w according to opts.
func WriteProfile(w io.Writer, prof *profile.RepoProfile, opts Options) error {
	if prof == nil {
		return fmt.Errorf("repo profile cannot be nil")
	}
	depth := opts.Depth
	if depth == "" {
		depth = DepthSummary
	}
	if depth != DepthSummary && depth != DepthFull {
		return fmt.Errorf("invalid depth %q (want summary or full)", depth)
	}
	cp := cloneProfile(prof)
	cp.Normalize()

	selected := buildSectionSet(opts.Sections)
	if opts.JSON {
		return writeJSONProfile(w, &cp, selected)
	}
	return writeCompactProfile(w, &cp, selected, depth)
}

func buildSectionSet(sections []Section) map[Section]bool {
	if len(sections) == 0 {
		return nil
	}
	out := make(map[Section]bool, len(sections))
	for _, s := range sections {
		out[s] = true
	}
	return out
}

func wantSection(selected map[Section]bool, s Section) bool {
	if len(selected) == 0 {
		return true
	}
	return selected[s]
}

func writeJSONProfile(w io.Writer, prof *profile.RepoProfile, selected map[Section]bool) error {
	target := prof
	if len(selected) > 0 {
		filtered := filterProfileJSON(prof, selected)
		target = &filtered
	}
	enc := json.NewEncoder(w)
	enc.SetIndent("", "  ")
	enc.SetEscapeHTML(false)
	if err := enc.Encode(target); err != nil {
		return fmt.Errorf("encode profile json: %w", err)
	}
	return nil
}

func filterProfileJSON(prof *profile.RepoProfile, selected map[Section]bool) profile.RepoProfile {
	out := profile.RepoProfile{
		Root:          prof.Root,
		Name:          prof.Name,
		HasGit:        prof.HasGit,
		DefaultBranch: prof.DefaultBranch,
	}
	if selected[SectionGuides] {
		out.Guides = prof.Guides
		out.Notes = prof.Notes
	}
	if selected[SectionConfigs] {
		out.ConfigFiles = prof.ConfigFiles
	}
	if selected[SectionCI] {
		out.CI = prof.CI
	}
	if selected[SectionStack] {
		out.BuildSystems = prof.BuildSystems
		out.Units = prof.Units
		out.Infra = prof.Infra
		out.ToolHealth = prof.ToolHealth
		out.Notes = prof.Notes
		return out
	}
	if selected[SectionTasks] {
		out.BuildSystems = slimBuildSystemsForTasks(prof.BuildSystems)
		out.Units = slimUnits(prof.Units, true, selected[SectionLayout])
		return out
	}
	if selected[SectionLayout] {
		out.Units = slimUnits(prof.Units, false, true)
	}
	return out
}

func slimBuildSystemsForTasks(systems []profile.BuildSystemInfo) []profile.BuildSystemInfo {
	var out []profile.BuildSystemInfo
	for _, bs := range systems {
		if len(bs.Targets) == 0 {
			continue
		}
		out = append(out, profile.BuildSystemInfo{
			Name:    bs.Name,
			Kind:    bs.Kind,
			Root:    bs.Root,
			Targets: bs.Targets,
		})
	}
	return out
}

func slimUnits(units []profile.Unit, includeTasks, includeLangs bool) []profile.Unit {
	var out []profile.Unit
	for _, u := range units {
		if includeTasks && !includeLangs && len(u.Tasks) == 0 {
			continue
		}
		su := profile.Unit{Path: u.Path}
		if includeLangs {
			su.Languages = u.Languages
		}
		if includeTasks {
			su.Tasks = u.Tasks
		}
		out = append(out, su)
	}
	return out
}

func writeCompactProfile(w io.Writer, prof *profile.RepoProfile, selected map[Section]bool, depth Depth) error {
	var buf bytes.Buffer
	full := depth == DepthFull

	if wantSection(selected, SectionStack) {
		writeRepoHeader(&buf, prof)
	}
	if wantSection(selected, SectionGuides) && len(prof.Guides) > 0 {
		writeCommaSection(&buf, "guides", prof.Guides, capLimit(full, summaryListCap))
	}
	if wantSection(selected, SectionStack) {
		writeBuildSection(&buf, prof.BuildSystems, full)
		writeStacksSection(&buf, prof.Units, full)
		if len(prof.Infra) > 0 {
			writeCommaSection(&buf, "infra", prof.Infra, capLimit(full, summaryListCap))
		}
	}
	if wantSection(selected, SectionConfigs) && len(prof.ConfigFiles) > 0 {
		writeConfigsSection(&buf, prof.ConfigFiles, full)
	}
	if wantSection(selected, SectionTasks) {
		writeTasksSection(&buf, prof, full)
	}
	if wantSection(selected, SectionCI) && len(prof.CI) > 0 {
		writeCISection(&buf, prof.CI, full)
	}
	if shouldWriteLayout(prof, selected, full) {
		writeLayoutSection(&buf, prof.Units, full)
	}
	if shouldWriteNotes(prof, selected) {
		writeNotesSection(&buf, prof.Notes, full)
	}
	if wantSection(selected, SectionStack) {
		writeMissingToolsSection(&buf, prof.ToolHealth, full)
	}

	if _, err := w.Write(buf.Bytes()); err != nil {
		return fmt.Errorf("write profile: %w", err)
	}
	return nil
}

func writeRepoHeader(buf *bytes.Buffer, prof *profile.RepoProfile) {
	vcs := "no-vcs"
	if prof.HasGit {
		if prof.DefaultBranch != "" {
			vcs = "git: " + prof.DefaultBranch
		} else {
			vcs = "git"
		}
	}
	meta := vcs
	if isMonorepo(prof) {
		meta += ", monorepo"
	}
	fmt.Fprintf(buf, "repo: %s (%s)\n", prof.Name, meta)
}

func isMonorepo(prof *profile.RepoProfile) bool {
	if len(prof.Units) > 1 {
		return true
	}
	for _, bs := range prof.BuildSystems {
		if bs.Root != "" && bs.Root != "." {
			return true
		}
	}
	return false
}

func writeBuildSection(buf *bytes.Buffer, systems []profile.BuildSystemInfo, full bool) {
	if len(systems) == 0 {
		return
	}
	ordered := orderBuildSystems(systems)
	items := make([]string, 0, len(ordered))
	for i, bs := range ordered {
		label := formatBuildSystem(bs, i == 0 && len(ordered) > 1)
		items = append(items, label)
	}
	writeCommaSection(buf, "build", items, capLimit(full, summaryBuildCap))
}

func orderBuildSystems(systems []profile.BuildSystemInfo) []profile.BuildSystemInfo {
	out := append([]profile.BuildSystemInfo(nil), systems...)
	slices.SortFunc(out, func(a, b profile.BuildSystemInfo) int {
		aRoot := a.Root == "."
		bRoot := b.Root == "."
		if aRoot != bRoot {
			if aRoot {
				return -1
			}
			return 1
		}
		pa, pb := buildPriority(a.Name), buildPriority(b.Name)
		if pa != pb {
			return pa - pb
		}
		if c := strings.Compare(a.Name, b.Name); c != 0 {
			return c
		}
		return strings.Compare(a.Root, b.Root)
	})
	return out
}

func buildPriority(name string) int {
	switch name {
	case "bazel":
		return 0
	case "make":
		return 1
	case "just":
		return 2
	case "task":
		return 3
	case "mise":
		return 4
	case "pre-commit":
		return 5
	case "lefthook":
		return 6
	default:
		return 7
	}
}

func formatBuildSystem(bs profile.BuildSystemInfo, primary bool) string {
	label := bs.Name
	if bs.Root != "" && bs.Root != "." {
		label += "@" + bs.Root
	}
	if primary {
		label += " (primary)"
	}
	if bs.Name == "mise" {
		if tools := formatMiseTools(bs.Configs); tools != "" {
			label += " (" + tools + ")"
		}
	}
	return label
}

func formatMiseTools(configs map[string]string) string {
	var pairs []string
	for k, v := range configs {
		if name, ok := strings.CutPrefix(k, "tool."); ok && v != "" {
			pairs = append(pairs, name+"="+v)
		}
	}
	if len(pairs) == 0 {
		return ""
	}
	slices.Sort(pairs)
	return "tools: " + strings.Join(pairs, ", ")
}

func writeStacksSection(buf *bytes.Buffer, units []profile.Unit, full bool) {
	if len(units) == 0 {
		return
	}
	buf.WriteString("stacks:\n")
	limit := capLimit(full, summaryListCap)
	shown := units
	extra := 0
	if limit > 0 && len(units) > limit {
		shown = units[:limit]
		extra = len(units) - limit
	}
	for _, u := range shown {
		fmt.Fprintf(buf, "  %s: %s\n", u.Path, formatUnitSummary(u, full))
	}
	if extra > 0 {
		fmt.Fprintf(buf, "  +%d more\n", extra)
	}
}

func formatUnitSummary(u profile.Unit, full bool) string {
	var parts []string
	if len(u.Languages) > 0 {
		langs := make([]string, 0, len(u.Languages))
		for _, lang := range u.Languages {
			s := lang.Name
			if lang.Version != "" {
				s += " " + lang.Version
			}
			s += fmt.Sprintf(" (%d files)", lang.FileCount)
			langs = append(langs, s)
		}
		parts = append(parts, strings.Join(langs, ", "))
	}
	if u.PackageManager != "" {
		parts = append(parts, "pm: "+u.PackageManager)
	}
	if len(u.Frameworks) > 0 {
		parts = append(parts, "deps: "+joinWithCap(u.Frameworks, capLimit(full, summaryFrameworkCap)))
	}
	if len(u.Configs) > 0 {
		keys := sortedStringMapKeys(u.Configs)
		parts = append(parts, "cfg: "+joinWithCap(keys, capLimit(full, summaryConfigCap)))
	}
	return strings.Join(parts, " | ")
}

func writeConfigsSection(buf *bytes.Buffer, configs map[string]string, full bool) {
	keys := sortedStringMapKeys(configs)
	pairs := make([]string, 0, len(keys))
	for _, k := range keys {
		pairs = append(pairs, k+"="+configs[k])
	}
	writeCommaSection(buf, "configs", pairs, capLimit(full, summaryListCap))
}

func writeTasksSection(buf *bytes.Buffer, prof *profile.RepoProfile, full bool) {
	byKind := collectTasksByKind(prof)
	if len(byKind) == 0 {
		return
	}
	order := []profile.TaskKind{
		profile.TaskKindCheck,
		profile.TaskKindFormat,
		profile.TaskKindLint,
		profile.TaskKindTypecheck,
		profile.TaskKindTest,
		profile.TaskKindBuild,
		profile.TaskKindGenerate,
	}
	if full {
		order = append(order, profile.TaskKindOther)
	}
	var lines []string
	for _, kind := range order {
		cmds := byKind[kind]
		if len(cmds) == 0 {
			continue
		}
		lines = append(lines, fmt.Sprintf("  %s: %s", kind, joinWithCap(cmds, capLimit(full, summaryTaskCap))))
	}
	if len(lines) == 0 {
		return
	}
	buf.WriteString("tasks:\n")
	for _, line := range lines {
		buf.WriteString(line)
		buf.WriteByte('\n')
	}
}

func collectTasksByKind(prof *profile.RepoProfile) map[profile.TaskKind][]string {
	sets := make(map[profile.TaskKind]map[string]struct{})
	add := func(t profile.Task) {
		cmd := formatTaskCommand(t)
		if cmd == "" {
			return
		}
		m, ok := sets[t.Kind]
		if !ok {
			m = make(map[string]struct{})
			sets[t.Kind] = m
		}
		m[cmd] = struct{}{}
	}
	for _, bs := range prof.BuildSystems {
		for _, t := range bs.Targets {
			add(t)
		}
	}
	for _, u := range prof.Units {
		for _, t := range u.Tasks {
			add(t)
		}
	}
	out := make(map[profile.TaskKind][]string, len(sets))
	for kind, set := range sets {
		items := make([]string, 0, len(set))
		for cmd := range set {
			items = append(items, cmd)
		}
		slices.Sort(items)
		out[kind] = items
	}
	return out
}

func formatTaskCommand(t profile.Task) string {
	if t.Command == "" {
		return ""
	}
	cmd := t.Command
	if len(t.Args) > 0 {
		cmd += " " + strings.Join(t.Args, " ")
	}
	if t.Dir != "" && t.Dir != "." {
		return cmd + " (@" + t.Dir + ")"
	}
	return cmd
}

func writeCISection(buf *bytes.Buffer, jobs []profile.CIJob, full bool) {
	filtered := jobs
	if !full {
		var withCmds []profile.CIJob
		for _, j := range jobs {
			if len(j.Commands) > 0 {
				withCmds = append(withCmds, j)
			}
		}
		if len(withCmds) > 0 {
			filtered = withCmds
		}
	}
	buf.WriteString("ci:\n")
	limit := capLimit(full, summaryCIJobCap)
	shown := filtered
	extra := 0
	if limit > 0 && len(filtered) > limit {
		shown = filtered[:limit]
		extra = len(filtered) - limit
	}
	for _, j := range shown {
		label := j.Workflow + " / " + j.Name
		if len(j.Commands) == 0 {
			fmt.Fprintf(buf, "  %s: (no run checks)\n", label)
			continue
		}
		fmt.Fprintf(buf, "  %s: %s\n", label, joinWithCapSep(j.Commands, "; ", capLimit(full, summaryCICmdCap)))
	}
	if extra > 0 {
		fmt.Fprintf(buf, "  +%d more\n", extra)
	}
}

func shouldWriteLayout(prof *profile.RepoProfile, selected map[Section]bool, full bool) bool {
	if len(prof.Units) == 0 {
		return false
	}
	if len(selected) > 0 {
		return selected[SectionLayout]
	}
	return full || isMonorepo(prof)
}

func writeLayoutSection(buf *bytes.Buffer, units []profile.Unit, full bool) {
	entries := buildLayoutEntries(units, full)
	if len(entries) == 0 {
		return
	}
	buf.WriteString("layout:\n")
	limit := capLimit(full, summaryListCap)
	shown := entries
	extra := 0
	if limit > 0 && len(entries) > limit {
		shown = entries[:limit]
		extra = len(entries) - limit
	}
	for _, entry := range shown {
		fmt.Fprintf(buf, "  %s\n", entry)
	}
	if extra > 0 {
		fmt.Fprintf(buf, "  +%d more\n", extra)
	}
}

func buildLayoutEntries(units []profile.Unit, full bool) []string {
	langSets := make(map[string]map[string]struct{})
	for _, u := range units {
		key := u.Path
		if !full && key != "." {
			key, _, _ = strings.Cut(key, "/")
		}
		set, ok := langSets[key]
		if !ok {
			set = make(map[string]struct{})
			langSets[key] = set
		}
		for _, lang := range u.Languages {
			set[lang.Name] = struct{}{}
		}
	}
	keys := make([]string, 0, len(langSets))
	for k := range langSets {
		keys = append(keys, k)
	}
	slices.Sort(keys)
	entries := make([]string, 0, len(keys))
	for _, k := range keys {
		langs := sortedBoolSetKeys(langSets[k])
		if len(langs) == 0 {
			entries = append(entries, k)
			continue
		}
		entries = append(entries, fmt.Sprintf("%s (%s)", k, strings.Join(langs, ", ")))
	}
	return entries
}

func shouldWriteNotes(prof *profile.RepoProfile, selected map[Section]bool) bool {
	if len(prof.Notes) == 0 {
		return false
	}
	return len(selected) == 0 || selected[SectionGuides] || selected[SectionStack]
}

func writeNotesSection(buf *bytes.Buffer, notes []string, full bool) {
	if len(notes) == 0 {
		return
	}
	buf.WriteString("notes:\n")
	limit := capLimit(full, summaryListCap)
	shown := notes
	extra := 0
	if limit > 0 && len(notes) > limit {
		shown = notes[:limit]
		extra = len(notes) - limit
	}
	for _, note := range shown {
		fmt.Fprintf(buf, "  %s\n", note)
	}
	if extra > 0 {
		fmt.Fprintf(buf, "  +%d more\n", extra)
	}
}

func writeMissingToolsSection(buf *bytes.Buffer, statuses []profile.ToolStatus, full bool) {
	var missing []profile.ToolStatus
	for _, ts := range statuses {
		if !ts.Available {
			missing = append(missing, ts)
		}
	}
	if len(missing) == 0 {
		return
	}
	buf.WriteString("missing_tools:\n")
	limit := capLimit(full, summaryMissingToolCap)
	shown := missing
	extra := 0
	if limit > 0 && len(missing) > limit {
		shown = missing[:limit]
		extra = len(missing) - limit
	}
	for _, ts := range shown {
		if len(ts.RequiredBy) > 0 {
			fmt.Fprintf(buf, "  %s (%s)\n", ts.Name, strings.Join(ts.RequiredBy, ", "))
			continue
		}
		fmt.Fprintf(buf, "  %s\n", ts.Name)
	}
	if extra > 0 {
		fmt.Fprintf(buf, "  +%d more\n", extra)
	}
}

func writeCommaSection(buf *bytes.Buffer, key string, items []string, limit int) {
	fmt.Fprintf(buf, "%s: %s\n", key, joinWithCap(items, limit))
}

func joinWithCap(items []string, limit int) string {
	return joinWithCapSep(items, ", ", limit)
}

func joinWithCapSep(items []string, sep string, limit int) string {
	if limit > 0 && len(items) > limit {
		return fmt.Sprintf("%s%s+%d more", strings.Join(items[:limit], sep), sep, len(items)-limit)
	}
	return strings.Join(items, sep)
}

func capLimit(full bool, summaryCap int) int {
	if full {
		return 0
	}
	return summaryCap
}

func sortedStringMapKeys(m map[string]string) []string {
	out := make([]string, 0, len(m))
	for k := range m {
		out = append(out, k)
	}
	slices.Sort(out)
	return out
}

func sortedBoolSetKeys(m map[string]struct{}) []string {
	out := make([]string, 0, len(m))
	for k := range m {
		out = append(out, k)
	}
	slices.Sort(out)
	return out
}

func cloneProfile(src *profile.RepoProfile) profile.RepoProfile {
	cp := profile.RepoProfile{
		Root:          src.Root,
		Name:          src.Name,
		HasGit:        src.HasGit,
		DefaultBranch: src.DefaultBranch,
		Guides:        append([]string(nil), src.Guides...),
		Infra:         append([]string(nil), src.Infra...),
		ConfigFiles:   cloneMap(src.ConfigFiles),
		CI:            append([]profile.CIJob(nil), src.CI...),
		Notes:         append([]string(nil), src.Notes...),
		ToolHealth:    make([]profile.ToolStatus, len(src.ToolHealth)),
		BuildSystems:  make([]profile.BuildSystemInfo, len(src.BuildSystems)),
		Units:         make([]profile.Unit, len(src.Units)),
	}
	for i, bs := range src.BuildSystems {
		cp.BuildSystems[i] = profile.BuildSystemInfo{
			Name:    bs.Name,
			Kind:    bs.Kind,
			Root:    bs.Root,
			Configs: cloneMap(bs.Configs),
			Targets: append([]profile.Task(nil), bs.Targets...),
		}
	}
	for i, u := range src.Units {
		cp.Units[i] = profile.Unit{
			Path:           u.Path,
			PackageManager: u.PackageManager,
			Languages:      append([]profile.LanguageStat(nil), u.Languages...),
			Frameworks:     append([]string(nil), u.Frameworks...),
			Configs:        cloneMap(u.Configs),
			Tasks:          append([]profile.Task(nil), u.Tasks...),
		}
	}
	for i, ts := range src.ToolHealth {
		cp.ToolHealth[i] = profile.ToolStatus{
			Name:       ts.Name,
			Available:  ts.Available,
			Path:       ts.Path,
			RequiredBy: append([]string(nil), ts.RequiredBy...),
			NeededBy:   append([]string(nil), ts.NeededBy...),
		}
	}
	return cp
}

func cloneMap(src map[string]string) map[string]string {
	if len(src) == 0 {
		return nil
	}
	dst := make(map[string]string, len(src))
	for k, v := range src {
		dst[k] = v
	}
	return dst
}
