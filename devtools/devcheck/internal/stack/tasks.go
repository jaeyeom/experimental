package stack

import (
	"path"
	"regexp"
	"slices"
	"strings"
	"time"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/repo"
	"github.com/pelletier/go-toml/v2"
	"gopkg.in/yaml.v3"
)

var justRecipeRe = regexp.MustCompile(`^([A-Za-z][A-Za-z0-9_-]*)(?:\s+[^:#\n]*)?:(.*)$`)

type tasksPlugin struct{}

func (tasksPlugin) Name() string { return "tasks" }

func (tasksPlugin) Detect(idx *repo.Index, _ ToolProber) (Detection, error) {
	det := Detection{ConfigFiles: make(map[string]string)}
	detectJustfiles(idx, &det)
	detectTaskfiles(idx, &det)
	detectMiseFiles(idx, &det)
	detectPreCommitFiles(idx, &det)
	detectLefthookFiles(idx, &det)
	if len(det.ConfigFiles) == 0 {
		det.ConfigFiles = nil
	}
	return det, nil
}

func detectJustfiles(idx *repo.Index, det *Detection) {
	var files []string
	for _, name := range []string{"justfile", ".justfile", "Justfile"} {
		files = append(files, idx.FilesByBase(name)...)
	}
	seen := make(map[string]struct{})
	for _, rel := range uniqueSorted(files) {
		dir := dirOf(rel)
		if _, ok := seen[dir]; ok {
			continue
		}
		seen[dir] = struct{}{}
		mergeConfigMap(det.ConfigFiles, map[string]string{"justfile": rel})
		targets := parseJustfile(idx, rel, dir)
		det.BuildSystems = append(det.BuildSystems, profile.BuildSystemInfo{
			Name:    "just",
			Kind:    "just",
			Root:    dir,
			Targets: targets,
			Configs: map[string]string{"justfile": rel},
		})
		det.Tools = append(det.Tools, runnerToolSpecs("just", dir, targets)...)
	}
}

func parseJustfile(idx *repo.Index, rel, dir string) []profile.Task {
	data, err := idx.ReadFileLimited(rel, defaultReadLimit)
	if err != nil {
		return nil
	}
	var tasks []profile.Task
	var pendingDoc string
	seen := make(map[string]struct{})
	for _, raw := range strings.Split(string(data), "\n") {
		line := strings.TrimRight(raw, "\r")
		trimmed := strings.TrimSpace(line)
		if trimmed == "" {
			pendingDoc = ""
			continue
		}
		if after, ok := strings.CutPrefix(trimmed, "#"); ok {
			pendingDoc = strings.TrimSpace(after)
			continue
		}
		if shouldSkipJustLine(line) {
			pendingDoc = ""
			continue
		}
		task, ok := parseJustRecipeLine(line, rel, dir, pendingDoc)
		pendingDoc = ""
		if !ok {
			continue
		}
		if _, dup := seen[task.Name]; dup {
			continue
		}
		seen[task.Name] = struct{}{}
		tasks = append(tasks, task)
	}
	return tasks
}

func shouldSkipJustLine(line string) bool {
	if strings.HasPrefix(line, " ") || strings.HasPrefix(line, "\t") {
		return true
	}
	for _, prefix := range []string{"@", "[", "set ", "alias ", "export ", "import ", "mod "} {
		if strings.HasPrefix(line, prefix) {
			return true
		}
	}
	return false
}

func parseJustRecipeLine(line, rel, dir, doc string) (profile.Task, bool) {
	match := justRecipeRe.FindStringSubmatch(line)
	if len(match) != 3 || strings.HasPrefix(match[2], "=") {
		return profile.Task{}, false
	}
	name := match[1]
	return profile.Task{
		Name:        name,
		Kind:        classifyCommonTask(name),
		Runner:      "just",
		Command:     "just",
		Args:        []string{name},
		Dir:         dir,
		Description: doc,
		SourceFile:  rel,
	}, true
}

func detectTaskfiles(idx *repo.Index, det *Detection) {
	var files []string
	for _, name := range []string{"Taskfile.yml", "Taskfile.yaml"} {
		files = append(files, idx.FilesByBase(name)...)
	}
	seen := make(map[string]struct{})
	for _, rel := range uniqueSorted(files) {
		dir := dirOf(rel)
		if _, ok := seen[dir]; ok {
			continue
		}
		seen[dir] = struct{}{}
		mergeConfigMap(det.ConfigFiles, map[string]string{"taskfile": rel})
		targets := parseTaskfile(idx, rel, dir)
		det.BuildSystems = append(det.BuildSystems, profile.BuildSystemInfo{
			Name:    "task",
			Kind:    "task",
			Root:    dir,
			Targets: targets,
			Configs: map[string]string{"taskfile": rel},
		})
		det.Tools = append(det.Tools, runnerToolSpecs("task", dir, targets)...)
	}
}

type taskfileYAML struct {
	Tasks map[string]yaml.Node `yaml:"tasks"`
}

func parseTaskfile(idx *repo.Index, rel, dir string) []profile.Task {
	data, err := idx.ReadFileLimited(rel, defaultReadLimit)
	if err != nil {
		return nil
	}
	var doc taskfileYAML
	if err := yaml.Unmarshal(data, &doc); err != nil {
		return nil
	}
	names := sortedMapKeys(doc.Tasks)
	var tasks []profile.Task
	for _, name := range names {
		desc, internal := decodeTaskfileEntry(doc.Tasks[name])
		if internal || strings.HasPrefix(name, "_") {
			continue
		}
		tasks = append(tasks, profile.Task{
			Name:        name,
			Kind:        classifyCommonTask(name),
			Runner:      "task",
			Command:     "task",
			Args:        []string{name},
			Dir:         dir,
			Description: desc,
			SourceFile:  rel,
		})
	}
	return tasks
}

func decodeTaskfileEntry(node yaml.Node) (string, bool) {
	if node.Kind != yaml.MappingNode {
		return "", false
	}
	var entry struct {
		Desc     string `yaml:"desc"`
		Internal bool   `yaml:"internal"`
	}
	if err := node.Decode(&entry); err != nil {
		return "", false
	}
	return strings.TrimSpace(entry.Desc), entry.Internal
}

func detectMiseFiles(idx *repo.Index, det *Detection) {
	var files []string
	for _, name := range []string{"mise.toml", ".mise.toml"} {
		files = append(files, idx.FilesByBase(name)...)
	}
	seen := make(map[string]struct{})
	for _, rel := range uniqueSorted(files) {
		dir := dirOf(rel)
		if _, ok := seen[dir]; ok {
			continue
		}
		seen[dir] = struct{}{}
		mergeConfigMap(det.ConfigFiles, map[string]string{"mise": rel})
		targets, configs := parseMiseFile(idx, rel, dir)
		det.BuildSystems = append(det.BuildSystems, profile.BuildSystemInfo{
			Name:    "mise",
			Kind:    "mise",
			Root:    dir,
			Targets: targets,
			Configs: configs,
		})
		det.Tools = append(det.Tools, runnerToolSpecs("mise", dir, targets)...)
	}
}

type miseTOML struct {
	Tools map[string]any `toml:"tools"`
	Tasks map[string]any `toml:"tasks"`
}

func parseMiseFile(idx *repo.Index, rel, dir string) ([]profile.Task, map[string]string) {
	configs := map[string]string{"mise.toml": rel}
	data, err := idx.ReadFileLimited(rel, defaultReadLimit)
	if err != nil {
		return nil, configs
	}
	var doc miseTOML
	if err := toml.Unmarshal(data, &doc); err != nil {
		return nil, configs
	}
	for name, raw := range doc.Tools {
		if ver := miseToolVersion(raw); ver != "" {
			configs["tool."+name] = ver
		}
	}
	var tasks []profile.Task
	for _, name := range sortedMapKeys(doc.Tasks) {
		desc := miseTaskDescription(doc.Tasks[name])
		tasks = append(tasks, profile.Task{
			Name:        name,
			Kind:        classifyCommonTask(name),
			Runner:      "mise",
			Command:     "mise",
			Args:        []string{"run", name},
			Dir:         dir,
			Description: desc,
			SourceFile:  rel,
		})
	}
	return tasks, configs
}

func miseToolVersion(raw any) string {
	if s := tomlString(raw); s != "" {
		return s
	}
	if m, ok := raw.(map[string]any); ok {
		return tomlString(m["version"])
	}
	return ""
}

func miseTaskDescription(raw any) string {
	m, ok := raw.(map[string]any)
	if !ok {
		return ""
	}
	return tomlString(m["description"])
}

type preCommitYAML struct {
	Repos []struct {
		Hooks []struct {
			ID   string `yaml:"id"`
			Name string `yaml:"name"`
		} `yaml:"hooks"`
	} `yaml:"repos"`
}

func detectPreCommitFiles(idx *repo.Index, det *Detection) {
	for _, rel := range idx.FilesByBase(".pre-commit-config.yaml") {
		dir := dirOf(rel)
		mergeConfigMap(det.ConfigFiles, map[string]string{"pre-commit": rel})
		targets := parsePreCommit(idx, rel, dir)
		det.BuildSystems = append(det.BuildSystems, profile.BuildSystemInfo{
			Name:    "pre-commit",
			Kind:    "pre-commit",
			Root:    dir,
			Targets: targets,
			Configs: map[string]string{"pre-commit": rel},
		})
		det.Tools = append(det.Tools, ToolSpec{
			Name:        "pre-commit",
			Phase:       profile.PhaseLint,
			Command:     "pre-commit",
			CheckArgs:   []string{"run", "--all-files"},
			ChangedMode: ChangedNone,
			Timeout:     3 * time.Minute,
			Dir:         dir,
			RequiredBy:  []string{path.Base(rel)},
		})
	}
}

func parsePreCommit(idx *repo.Index, rel, dir string) []profile.Task {
	data, err := idx.ReadFileLimited(rel, defaultReadLimit)
	if err != nil {
		return nil
	}
	var doc preCommitYAML
	if err := yaml.Unmarshal(data, &doc); err != nil {
		return nil
	}
	var tasks []profile.Task
	seen := make(map[string]struct{})
	for _, r := range doc.Repos {
		for _, h := range r.Hooks {
			if h.ID == "" {
				continue
			}
			if _, dup := seen[h.ID]; dup {
				continue
			}
			seen[h.ID] = struct{}{}
			tasks = append(tasks, profile.Task{
				Name:        h.ID,
				Kind:        classifyCommonTask(h.ID),
				Runner:      "pre-commit",
				Command:     "pre-commit",
				Args:        []string{"run", h.ID, "--all-files"},
				Dir:         dir,
				Description: strings.TrimSpace(h.Name),
				SourceFile:  rel,
			})
		}
	}
	return tasks
}

func detectLefthookFiles(idx *repo.Index, det *Detection) {
	var files []string
	for _, name := range []string{"lefthook.yml", "lefthook.yaml"} {
		files = append(files, idx.FilesByBase(name)...)
	}
	for _, rel := range uniqueSorted(files) {
		dir := dirOf(rel)
		mergeConfigMap(det.ConfigFiles, map[string]string{"lefthook": rel})
		targets := parseLefthook(idx, rel, dir)
		det.BuildSystems = append(det.BuildSystems, profile.BuildSystemInfo{
			Name:    "lefthook",
			Kind:    "lefthook",
			Root:    dir,
			Targets: targets,
			Configs: map[string]string{"lefthook": rel},
		})
		det.Tools = append(det.Tools, ToolSpec{
			Name:        "lefthook",
			Phase:       profile.PhaseLint,
			Command:     "lefthook",
			CheckArgs:   []string{"run", "pre-commit"},
			ChangedMode: ChangedNone,
			Timeout:     3 * time.Minute,
			Dir:         dir,
			RequiredBy:  []string{path.Base(rel)},
		})
	}
}

func parseLefthook(idx *repo.Index, rel, dir string) []profile.Task {
	data, err := idx.ReadFileLimited(rel, defaultReadLimit)
	if err != nil {
		return nil
	}
	var doc map[string]yaml.Node
	if err := yaml.Unmarshal(data, &doc); err != nil {
		return nil
	}
	var tasks []profile.Task
	for _, hookName := range sortedMapKeys(doc) {
		node := doc[hookName]
		if node.Kind != yaml.MappingNode {
			continue
		}
		var section struct {
			Commands map[string]any `yaml:"commands"`
			Scripts  map[string]any `yaml:"scripts"`
		}
		if err := node.Decode(&section); err != nil {
			continue
		}
		for _, name := range append(sortedMapKeys(section.Commands), sortedMapKeys(section.Scripts)...) {
			tasks = append(tasks, profile.Task{
				Name:       hookName + ":" + name,
				Kind:       classifyCommonTask(name),
				Runner:     "lefthook",
				Command:    "lefthook",
				Args:       []string{"run", hookName, "--commands", name},
				Dir:        dir,
				SourceFile: rel,
			})
		}
	}
	return tasks
}

func runnerToolSpecs(runner, dir string, targets []profile.Task) []ToolSpec {
	var tools []ToolSpec
	for _, t := range targets {
		phase, ok := taskKindToPhase(t.Kind)
		if !ok {
			continue
		}
		timeout := time.Minute
		if phase == profile.PhaseTest {
			timeout = 5 * time.Minute
		}
		args := []string{t.Name}
		if runner == "mise" {
			args = []string{"run", t.Name}
		}
		tools = append(tools, ToolSpec{
			Name:        runner + "-" + t.Name,
			Phase:       phase,
			Command:     runner,
			CheckArgs:   args,
			ChangedMode: ChangedNone,
			LockGroup:   runner,
			Timeout:     timeout,
			Dir:         dir,
			RequiredBy:  []string{runner},
		})
	}
	return tools
}

func sortedMapKeys[V any](m map[string]V) []string {
	if len(m) == 0 {
		return nil
	}
	out := make([]string, 0, len(m))
	for k := range m {
		out = append(out, k)
	}
	slices.Sort(out)
	return out
}
