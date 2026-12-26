// Package profile defines the pure domain types for DevCheck repository profiles.
package profile

import (
	"fmt"
	"path"
	"path/filepath"
	"slices"
	"strings"
)

// Phase represents a check execution phase.
type Phase string

const (
	// PhaseFormat checks or applies source formatting.
	PhaseFormat Phase = "format"
	// PhaseLint runs static analysis and lint rules.
	PhaseLint Phase = "lint"
	// PhaseTypecheck runs type checking or compilation checks.
	PhaseTypecheck Phase = "typecheck"
	// PhaseTest executes automated tests.
	PhaseTest Phase = "test"
)

// Phases returns all phases in canonical execution order.
func Phases() []Phase {
	return []Phase{PhaseFormat, PhaseLint, PhaseTypecheck, PhaseTest}
}

// Valid reports whether p is a recognized Phase.
func (p Phase) Valid() bool {
	switch p {
	case PhaseFormat, PhaseLint, PhaseTypecheck, PhaseTest:
		return true
	default:
		return false
	}
}

// TaskKind classifies a discovered repository task or target.
type TaskKind string

const (
	// TaskKindFormat formats source files.
	TaskKindFormat TaskKind = "format"
	// TaskKindLint lints source files.
	TaskKindLint TaskKind = "lint"
	// TaskKindTypecheck checks types or compiles code.
	TaskKindTypecheck TaskKind = "typecheck"
	// TaskKindTest runs tests.
	TaskKindTest TaskKind = "test"
	// TaskKindBuild builds artifacts.
	TaskKindBuild TaskKind = "build"
	// TaskKindGenerate generates code or files.
	TaskKindGenerate TaskKind = "generate"
	// TaskKindCheck runs an aggregate verification suite.
	TaskKindCheck TaskKind = "check"
	// TaskKindOther represents any unclassified task.
	TaskKindOther TaskKind = "other"
)

// Valid reports whether k is a recognized TaskKind.
func (k TaskKind) Valid() bool {
	switch k {
	case TaskKindFormat, TaskKindLint, TaskKindTypecheck, TaskKindTest,
		TaskKindBuild, TaskKindGenerate, TaskKindCheck, TaskKindOther:
		return true
	default:
		return false
	}
}

// DiagnosticKind classifies what kind of check emitted a Diagnostic.
type DiagnosticKind string

const (
	// DiagnosticFormat indicates a formatting difference or error.
	DiagnosticFormat DiagnosticKind = "format"
	// DiagnosticLint indicates a linter finding.
	DiagnosticLint DiagnosticKind = "lint"
	// DiagnosticTypecheck indicates a type-checker error.
	DiagnosticTypecheck DiagnosticKind = "typecheck"
	// DiagnosticTest indicates a test failure.
	DiagnosticTest DiagnosticKind = "test"
	// DiagnosticBuild indicates a build failure.
	DiagnosticBuild DiagnosticKind = "build"
)

// Valid reports whether k is a recognized DiagnosticKind.
func (k DiagnosticKind) Valid() bool {
	switch k {
	case DiagnosticFormat, DiagnosticLint, DiagnosticTypecheck, DiagnosticTest, DiagnosticBuild:
		return true
	default:
		return false
	}
}

// Severity represents the severity level of a Diagnostic.
type Severity string

const (
	// SeverityError indicates a blocking failure.
	SeverityError Severity = "error"
	// SeverityWarning indicates a non-blocking warning.
	SeverityWarning Severity = "warning"
	// SeverityInfo indicates informational output.
	SeverityInfo Severity = "info"
	// SeverityHint indicates a minor suggestion.
	SeverityHint Severity = "hint"
)

// Valid reports whether s is a recognized Severity.
func (s Severity) Valid() bool {
	switch s {
	case SeverityError, SeverityWarning, SeverityInfo, SeverityHint:
		return true
	default:
		return false
	}
}

// RepoProfile describes the inspected structure, stacks, tasks, and tool health of a repository.
type RepoProfile struct {
	Root          string            `json:"root"`
	Name          string            `json:"name"`
	HasGit        bool              `json:"hasGit"`
	DefaultBranch string            `json:"defaultBranch,omitempty"`
	Guides        []string          `json:"guides,omitempty"`
	BuildSystems  []BuildSystemInfo `json:"buildSystems,omitempty"`
	Units         []Unit            `json:"units,omitempty"`
	CI            []CIJob           `json:"ci,omitempty"`
	Infra         []string          `json:"infra,omitempty"`
	ConfigFiles   map[string]string `json:"configFiles,omitempty"`
	ToolHealth    []ToolStatus      `json:"toolHealth,omitempty"`
	Notes         []string          `json:"notes,omitempty"`
}

// BuildSystemInfo describes a detected build system root and its targets/configs.
type BuildSystemInfo struct {
	Name    string            `json:"name"`
	Kind    string            `json:"kind,omitempty"`
	Root    string            `json:"root"`
	Targets []Task            `json:"targets,omitempty"`
	Configs map[string]string `json:"configs,omitempty"`
}

// Unit represents a logical project or package root within a repository.
type Unit struct {
	Path           string            `json:"path"`
	Languages      []LanguageStat    `json:"languages,omitempty"`
	Frameworks     []string          `json:"frameworks,omitempty"`
	PackageManager string            `json:"packageManager,omitempty"`
	Configs        map[string]string `json:"configs,omitempty"`
	Tasks          []Task            `json:"tasks,omitempty"`
}

// LanguageStat summarizes a detected language within a Unit.
type LanguageStat struct {
	Name      string `json:"name"`
	Version   string `json:"version,omitempty"`
	FileCount int    `json:"fileCount"`
}

// Task describes a runnable command discovered from a build system or manifest.
type Task struct {
	Name        string   `json:"name"`
	Kind        TaskKind `json:"kind"`
	Runner      string   `json:"runner,omitempty"`
	Command     string   `json:"command"`
	Args        []string `json:"args,omitempty"`
	Dir         string   `json:"dir,omitempty"`
	Description string   `json:"description,omitempty"`
	SourceFile  string   `json:"sourceFile,omitempty"`
}

// CIJob describes a job discovered from a CI workflow configuration.
type CIJob struct {
	Workflow string   `json:"workflow"`
	Name     string   `json:"name"`
	File     string   `json:"file"`
	Commands []string `json:"commands,omitempty"`
}

// ToolStatus reports whether a referenced CLI tool is installed on PATH.
type ToolStatus struct {
	Name       string   `json:"name"`
	Available  bool     `json:"available"`
	Path       string   `json:"path,omitempty"`
	RequiredBy []string `json:"requiredBy,omitempty"`
	NeededBy   []string `json:"neededBy,omitempty"`
}

// Diagnostic represents a structured finding emitted by a formatter, linter, typechecker, test, or build tool.
type Diagnostic struct {
	Kind     DiagnosticKind `json:"kind"`
	Tool     string         `json:"tool"`
	Unit     string         `json:"unit,omitempty"`
	File     string         `json:"file"`
	Line     int            `json:"line,omitempty"`
	Col      int            `json:"col,omitempty"`
	EndLine  int            `json:"endLine,omitempty"`
	EndCol   int            `json:"endCol,omitempty"`
	Code     string         `json:"code,omitempty"`
	TestName string         `json:"testName,omitempty"`
	Severity Severity       `json:"severity"`
	Message  string         `json:"message"`
	Fixable  bool           `json:"fixable,omitempty"`
}

// Validate checks that the RepoProfile and all nested records are valid.
func (p *RepoProfile) Validate() error {
	if p == nil {
		return fmt.Errorf("repo profile cannot be nil")
	}
	if p.Root == "" {
		return fmt.Errorf("root cannot be empty")
	}
	if !filepath.IsAbs(p.Root) {
		return fmt.Errorf("root must be an absolute path: %s", p.Root)
	}
	if err := validateBuildSystems(p.BuildSystems); err != nil {
		return err
	}
	if err := validateUnits(p.Units); err != nil {
		return err
	}
	if err := validateCIJobs(p.CI); err != nil {
		return err
	}
	return validateToolHealth(p.ToolHealth)
}

func validateBuildSystems(systems []BuildSystemInfo) error {
	for i := range systems {
		if err := systems[i].Validate(); err != nil {
			return fmt.Errorf("buildSystems[%d]: %w", i, err)
		}
	}
	return nil
}

func validateUnits(units []Unit) error {
	for i := range units {
		if err := units[i].Validate(); err != nil {
			return fmt.Errorf("units[%d]: %w", i, err)
		}
	}
	return nil
}

func validateCIJobs(jobs []CIJob) error {
	for i := range jobs {
		if err := jobs[i].Validate(); err != nil {
			return fmt.Errorf("ci[%d]: %w", i, err)
		}
	}
	return nil
}

func validateToolHealth(statuses []ToolStatus) error {
	for i := range statuses {
		if err := statuses[i].Validate(); err != nil {
			return fmt.Errorf("toolHealth[%d]: %w", i, err)
		}
	}
	return nil
}

// Validate checks that the BuildSystemInfo has required fields and valid targets.
func (b *BuildSystemInfo) Validate() error {
	if b.Name == "" {
		return fmt.Errorf("name cannot be empty")
	}
	if b.Root == "" {
		return fmt.Errorf("root cannot be empty")
	}
	for i := range b.Targets {
		if err := b.Targets[i].Validate(); err != nil {
			return fmt.Errorf("targets[%d]: %w", i, err)
		}
	}
	return nil
}

// Validate checks that the Unit has a path, valid languages, and valid tasks.
func (u *Unit) Validate() error {
	if u.Path == "" {
		return fmt.Errorf("path cannot be empty")
	}
	for i, lang := range u.Languages {
		if lang.Name == "" {
			return fmt.Errorf("languages[%d]: name cannot be empty", i)
		}
		if lang.FileCount < 0 {
			return fmt.Errorf("languages[%d]: fileCount cannot be negative", i)
		}
	}
	for i := range u.Tasks {
		if err := u.Tasks[i].Validate(); err != nil {
			return fmt.Errorf("tasks[%d]: %w", i, err)
		}
	}
	return nil
}

// Validate checks that the Task has required fields and a recognized kind.
func (t *Task) Validate() error {
	if t.Name == "" {
		return fmt.Errorf("name cannot be empty")
	}
	if !t.Kind.Valid() {
		return fmt.Errorf("invalid task kind: %s", t.Kind)
	}
	if t.Command == "" {
		return fmt.Errorf("command cannot be empty")
	}
	return nil
}

// Validate checks that the CIJob has required fields.
func (j *CIJob) Validate() error {
	if j.Name == "" {
		return fmt.Errorf("name cannot be empty")
	}
	if j.File == "" {
		return fmt.Errorf("file cannot be empty")
	}
	return nil
}

// Validate checks that the ToolStatus has a tool name.
func (s *ToolStatus) Validate() error {
	if s.Name == "" {
		return fmt.Errorf("name cannot be empty")
	}
	return nil
}

// Validate checks that the Diagnostic has valid kind, severity, target, message, and positions.
func (d *Diagnostic) Validate() error {
	if d == nil {
		return fmt.Errorf("diagnostic cannot be nil")
	}
	if !d.Kind.Valid() {
		return fmt.Errorf("invalid diagnostic kind: %s", d.Kind)
	}
	if !d.Severity.Valid() {
		return fmt.Errorf("invalid severity: %s", d.Severity)
	}
	if err := d.validateIdentity(); err != nil {
		return err
	}
	return d.validatePositions()
}

func (d *Diagnostic) validateIdentity() error {
	if d.Tool == "" {
		return fmt.Errorf("tool cannot be empty")
	}
	if d.File == "" && d.TestName == "" {
		return fmt.Errorf("file or testName must be set")
	}
	if d.Message == "" {
		return fmt.Errorf("message cannot be empty")
	}
	return nil
}

func (d *Diagnostic) validatePositions() error {
	if d.Line < 0 || d.Col < 0 || d.EndLine < 0 || d.EndCol < 0 {
		return fmt.Errorf("position fields cannot be negative")
	}
	if d.EndLine > 0 && d.EndLine < d.Line {
		return fmt.Errorf("endLine cannot be before line")
	}
	if d.EndLine == d.Line && d.EndCol > 0 && d.EndCol < d.Col {
		return fmt.Errorf("endCol cannot be before col on the same line")
	}
	return nil
}

// String formats the Diagnostic as a concise human-readable line.
func (d *Diagnostic) String() string {
	location := d.File
	if location == "" {
		location = d.TestName
	}
	if d.Line > 0 {
		location = fmt.Sprintf("%s:%d", location, d.Line)
		if d.Col > 0 {
			location = fmt.Sprintf("%s:%d", location, d.Col)
		}
	}
	return fmt.Sprintf("%s: %s: %s [%s]", location, d.Severity, d.Message, d.Tool)
}

// Normalize canonicalizes relative paths and deterministically sorts and deduplicates slices.
func (p *RepoProfile) Normalize() {
	if p == nil {
		return
	}
	p.Guides = normalizePaths(p.Guides)
	p.Infra = dedupeSort(p.Infra)
	p.ConfigFiles = normalizeConfigMap(p.ConfigFiles)
	p.Notes = normalizeNotes(p.Notes)
	normalizeBuildSystems(p.BuildSystems)
	normalizeUnits(p.Units)
	normalizeCIJobs(p.CI)
	normalizeToolHealth(p.ToolHealth)
}

func normalizeBuildSystems(systems []BuildSystemInfo) {
	for i := range systems {
		systems[i].Root = cleanRelPath(systems[i].Root)
		systems[i].Configs = normalizeConfigMap(systems[i].Configs)
		normalizeTasks(systems[i].Targets)
	}
	slices.SortFunc(systems, func(a, b BuildSystemInfo) int {
		if c := strings.Compare(a.Root, b.Root); c != 0 {
			return c
		}
		if c := strings.Compare(a.Name, b.Name); c != 0 {
			return c
		}
		return strings.Compare(a.Kind, b.Kind)
	})
}

func normalizeUnits(units []Unit) {
	for i := range units {
		units[i].Path = cleanRelPath(units[i].Path)
		units[i].Frameworks = dedupeSort(units[i].Frameworks)
		units[i].Configs = normalizeConfigMap(units[i].Configs)
		slices.SortFunc(units[i].Languages, func(a, b LanguageStat) int {
			return strings.Compare(a.Name, b.Name)
		})
		normalizeTasks(units[i].Tasks)
	}
	slices.SortFunc(units, func(a, b Unit) int {
		return strings.Compare(a.Path, b.Path)
	})
}

func normalizeTasks(tasks []Task) {
	for i := range tasks {
		if tasks[i].Dir != "" {
			tasks[i].Dir = cleanRelPath(tasks[i].Dir)
		}
		if tasks[i].SourceFile != "" {
			tasks[i].SourceFile = cleanRelPath(tasks[i].SourceFile)
		}
	}
	slices.SortFunc(tasks, func(a, b Task) int {
		if c := strings.Compare(string(a.Kind), string(b.Kind)); c != 0 {
			return c
		}
		if c := strings.Compare(a.Name, b.Name); c != 0 {
			return c
		}
		if c := strings.Compare(a.Command, b.Command); c != 0 {
			return c
		}
		if c := strings.Compare(a.Dir, b.Dir); c != 0 {
			return c
		}
		return strings.Compare(a.SourceFile, b.SourceFile)
	})
}

func normalizeCIJobs(jobs []CIJob) {
	for i := range jobs {
		jobs[i].File = cleanRelPath(jobs[i].File)
	}
	slices.SortFunc(jobs, func(a, b CIJob) int {
		if c := strings.Compare(a.File, b.File); c != 0 {
			return c
		}
		if c := strings.Compare(a.Workflow, b.Workflow); c != 0 {
			return c
		}
		return strings.Compare(a.Name, b.Name)
	})
}

func normalizeToolHealth(statuses []ToolStatus) {
	for i := range statuses {
		statuses[i].RequiredBy = dedupeSort(statuses[i].RequiredBy)
		statuses[i].NeededBy = dedupeSort(statuses[i].NeededBy)
	}
	slices.SortFunc(statuses, func(a, b ToolStatus) int {
		return strings.Compare(a.Name, b.Name)
	})
}

func normalizePaths(paths []string) []string {
	if len(paths) == 0 {
		return nil
	}
	out := make([]string, 0, len(paths))
	for _, p := range paths {
		if p == "" {
			continue
		}
		out = append(out, cleanRelPath(p))
	}
	return dedupeSort(out)
}

func normalizeConfigMap(configs map[string]string) map[string]string {
	if len(configs) == 0 {
		return nil
	}
	out := make(map[string]string, len(configs))
	for k, v := range configs {
		if v == "" {
			continue
		}
		out[k] = cleanRelPath(v)
	}
	if len(out) == 0 {
		return nil
	}
	return out
}

func dedupeSort(items []string) []string {
	if len(items) == 0 {
		return nil
	}
	out := make([]string, 0, len(items))
	for _, item := range items {
		if item == "" {
			continue
		}
		out = append(out, item)
	}
	if len(out) == 0 {
		return nil
	}
	slices.Sort(out)
	return slices.Compact(out)
}

func cleanRelPath(p string) string {
	if p == "" {
		return "."
	}
	return path.Clean(filepath.ToSlash(p))
}

func normalizeNotes(notes []string) []string {
	if len(notes) == 0 {
		return nil
	}
	seen := make(map[string]struct{}, len(notes))
	out := make([]string, 0, len(notes))
	for _, note := range notes {
		trimmed := strings.TrimSpace(note)
		if trimmed == "" {
			continue
		}
		if _, ok := seen[trimmed]; ok {
			continue
		}
		seen[trimmed] = struct{}{}
		out = append(out, trimmed)
	}
	if len(out) == 0 {
		return nil
	}
	return out
}

// NormalizeLanguage canonicalizes common language aliases to profile names.
func NormalizeLanguage(raw string) string {
	switch strings.ToLower(strings.TrimSpace(raw)) {
	case "golang", "go":
		return "go"
	case "py", "python":
		return "python"
	case "js", "javascript":
		return "javascript"
	case "ts", "typescript":
		return "typescript"
	case "rs", "rust":
		return "rust"
	case "sh", "bash", "zsh", "shell":
		return "shell"
	case "proto", "protobuf":
		return "protobuf"
	default:
		return strings.ToLower(strings.TrimSpace(raw))
	}
}
