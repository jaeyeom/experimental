package stack

import (
	"path"
	"strings"
	"time"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/repo"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/usercfg"
)

func applyUserConfig(idx *repo.Index, prof *profile.RepoProfile, unitMap map[string]*profile.Unit, tools []ToolSpec, cfg *usercfg.Config) []ToolSpec {
	if cfg == nil {
		return tools
	}
	surfaceConfigPath(idx, prof, cfg)
	tools = applyUnitOverrides(idx, prof, unitMap, tools, cfg)
	tools = filterDisabledTools(tools, cfg)
	applyInspectOverrides(prof, cfg)
	tools = appendConfiguredPhaseTools(tools, cfg)
	return tools
}

func surfaceConfigPath(idx *repo.Index, prof *profile.RepoProfile, cfg *usercfg.Config) {
	displayPath := cfg.DisplayPath(idx.Root())
	if displayPath == "" {
		return
	}
	prof.ConfigFiles["devcheck"] = displayPath
	if cfg.IsInsideRepo(idx.Root()) {
		prof.Guides = append(prof.Guides, displayPath)
	}
}

func applyUnitOverrides(idx *repo.Index, prof *profile.RepoProfile, unitMap map[string]*profile.Unit, tools []ToolSpec, cfg *usercfg.Config) []ToolSpec {
	if len(cfg.Units) == 0 {
		return tools
	}
	disabled := make(map[string]bool)
	for _, u := range cfg.Units {
		key := unitKey(u.Path)
		if u.Disable {
			disabled[key] = true
			delete(unitMap, key)
			continue
		}
		tools = mergeConfiguredUnit(idx, unitMap, tools, key, u.Languages)
	}
	if len(disabled) == 0 {
		return tools
	}
	prof.BuildSystems = filterDisabledBuildSystems(prof.BuildSystems, disabled)
	return filterDisabledUnitTools(tools, disabled)
}

func filterDisabledBuildSystems(systems []profile.BuildSystemInfo, disabled map[string]bool) []profile.BuildSystemInfo {
	if len(systems) == 0 {
		return nil
	}
	out := make([]profile.BuildSystemInfo, 0, len(systems))
	for _, bs := range systems {
		if disabled[unitKey(bs.Root)] {
			continue
		}
		out = append(out, bs)
	}
	return out
}

func filterDisabledUnitTools(tools []ToolSpec, disabled map[string]bool) []ToolSpec {
	out := make([]ToolSpec, 0, len(tools))
	for _, spec := range tools {
		if disabled[unitKey(spec.Dir)] {
			continue
		}
		out = append(out, spec)
	}
	return out
}

func mergeConfiguredUnit(idx *repo.Index, unitMap map[string]*profile.Unit, tools []ToolSpec, key string, langs []string) []ToolSpec {
	existing, ok := unitMap[key]
	if !ok {
		existing = &profile.Unit{Path: key}
		unitMap[key] = existing
	}
	for _, lang := range langs {
		count := countLanguageFilesInUnit(idx, key, lang)
		if !hasUnitLanguage(existing.Languages, lang) {
			existing.Languages = append(existing.Languages, profile.LanguageStat{
				Name:      lang,
				FileCount: count,
			})
		}
		if !hasToolForUnitLang(tools, key, lang) {
			tools = append(tools, synthesizeToolsForUnitLang(idx, key, lang, count)...)
		}
	}
	return tools
}

func hasUnitLanguage(stats []profile.LanguageStat, lang string) bool {
	for _, st := range stats {
		if profile.NormalizeLanguage(st.Name) == lang {
			return true
		}
	}
	return false
}

func hasToolForUnitLang(tools []ToolSpec, unitDir, lang string) bool {
	for _, spec := range tools {
		if unitKey(spec.Dir) == unitDir && profile.NormalizeLanguage(spec.Language) == lang {
			return true
		}
	}
	return false
}

func countLanguageFilesInUnit(idx *repo.Index, unitDir, lang string) int {
	exts := languageExtensions(lang)
	if len(exts) == 0 {
		return 0
	}
	extSet := make(map[string]struct{}, len(exts))
	for _, ext := range exts {
		extSet[ext] = struct{}{}
	}
	count := 0
	for _, f := range idx.FilesInDir(unitDir) {
		if _, ok := extSet[strings.ToLower(path.Ext(f))]; ok {
			count++
		}
	}
	return count
}

func languageExtensions(lang string) []string {
	switch lang {
	case "go":
		return []string{".go"}
	case "python":
		return []string{".py"}
	case "typescript":
		return []string{".ts", ".tsx", ".mts", ".cts"}
	case "javascript":
		return []string{".js", ".jsx", ".mjs", ".cjs"}
	case "rust":
		return []string{".rs"}
	case "shell":
		return []string{".sh", ".bash", ".zsh"}
	case "protobuf":
		return []string{".proto"}
	default:
		return nil
	}
}

func synthesizeToolsForUnitLang(idx *repo.Index, dir, lang string, fileCount int) []ToolSpec {
	switch lang {
	case "go":
		_, tools := buildGoUnit(idx, dir, fileCount, goLinterConfigNames())
		return tools
	case "python":
		_, tools := buildPythonUnit(idx, dir, fileCount, idx.HasFile("uv.lock"))
		return tools
	case "typescript":
		tsCount := max(fileCount, 1)
		_, tools := buildJSUnit(idx, dir, tsCount, 0)
		return tools
	case "javascript":
		jsCount := max(fileCount, 1)
		_, tools := buildJSUnit(idx, dir, 0, jsCount)
		return tools
	case "rust":
		_, tools := buildRustUnit(idx, dir, fileCount, nil)
		return tools
	case "shell":
		return synthesizeShellTools(dir)
	case "protobuf":
		_, tools := buildProtoUnit(idx, dir, fileCount)
		return tools
	default:
		return nil
	}
}

func goLinterConfigNames() []string {
	return []string{
		".golangci.yml",
		".golangci.yaml",
		".golangci.toml",
		".golangci.json",
		"golangci.yml",
		"golangci.yaml",
	}
}

func synthesizeShellTools(dir string) []ToolSpec {
	exts := []string{".sh", ".bash", ".zsh"}
	return []ToolSpec{
		{
			Name:        "shfmt",
			Phase:       profile.PhaseFormat,
			Language:    "shell",
			Command:     "shfmt",
			CheckArgs:   []string{"-l"},
			FixArgs:     []string{"-w"},
			ChangedMode: ChangedFiles,
			Extensions:  exts,
			Timeout:     30 * time.Second,
			ParserName:  "format-files",
			Dir:         dir,
			RequiredBy:  []string{"shell"},
		},
		{
			Name:        "shellcheck",
			Phase:       profile.PhaseLint,
			Language:    "shell",
			Command:     "shellcheck",
			CheckArgs:   []string{"-f", "json"},
			ChangedMode: ChangedFiles,
			Extensions:  exts,
			Timeout:     45 * time.Second,
			ParserName:  "shellcheck",
			Dir:         dir,
			RequiredBy:  []string{"shell"},
		},
	}
}

func filterDisabledTools(tools []ToolSpec, cfg *usercfg.Config) []ToolSpec {
	if len(cfg.DisableTools) == 0 {
		return tools
	}
	out := make([]ToolSpec, 0, len(tools))
	for _, spec := range tools {
		if cfg.IsToolDisabled(spec.Name, spec.Command) {
			continue
		}
		out = append(out, spec)
	}
	return out
}

func applyInspectOverrides(prof *profile.RepoProfile, cfg *usercfg.Config) {
	if len(cfg.Inspect.HideTasks) > 0 {
		for i := range prof.BuildSystems {
			prof.BuildSystems[i].Targets = filterHiddenTasks(prof.BuildSystems[i].Targets, cfg)
		}
		for i := range prof.Units {
			prof.Units[i].Tasks = filterHiddenTasks(prof.Units[i].Tasks, cfg)
		}
	}
	if len(cfg.Inspect.Notes) > 0 {
		prof.Notes = append(prof.Notes, cfg.Inspect.Notes...)
	}
}

func filterHiddenTasks(tasks []profile.Task, cfg *usercfg.Config) []profile.Task {
	if len(tasks) == 0 {
		return nil
	}
	out := make([]profile.Task, 0, len(tasks))
	for _, t := range tasks {
		if cfg.MatchesHiddenTask(t.Name) {
			continue
		}
		out = append(out, t)
	}
	return out
}

func appendConfiguredPhaseTools(tools []ToolSpec, cfg *usercfg.Config) []ToolSpec {
	addFromMap := func(phases map[profile.Phase]usercfg.PhaseConfig, dir string) {
		for phase, pc := range phases {
			for _, cmdArgs := range [][]string{pc.Check, pc.Fix} {
				if len(cmdArgs) == 0 || strings.Contains(cmdArgs[0], "/") {
					continue
				}
				tools = append(tools, ToolSpec{
					Name:       "config-" + string(phase),
					Phase:      phase,
					Command:    cmdArgs[0],
					Dir:        dir,
					RequiredBy: []string{".devcheck.yaml"},
				})
			}
		}
	}
	addFromMap(cfg.Phases, dotRoot)
	for _, u := range cfg.Units {
		if !u.Disable {
			addFromMap(u.Phases, unitKey(u.Path))
		}
	}
	return tools
}
