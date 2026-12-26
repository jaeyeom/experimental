package stack

import (
	"path"
	"strings"
	"time"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/repo"
)

type goPlugin struct{}

func (goPlugin) Name() string { return "go" }

func (goPlugin) Detect(idx *repo.Index, _ ToolProber) (Detection, error) {
	goFiles := collectFilesByExt(idx, []string{".go"})
	goMods := idx.FilesByBase("go.mod")
	goWorks := idx.FilesByBase("go.work")
	if len(goFiles) == 0 && len(goMods) == 0 && len(goWorks) == 0 {
		return Detection{}, nil
	}

	unitDirSet := make(map[string]struct{})
	for _, mod := range goMods {
		unitDirSet[dirOf(mod)] = struct{}{}
	}
	if len(unitDirSet) == 0 {
		unitDirSet[dotRoot] = struct{}{}
	}
	unitDirs := sortedKeys(unitDirSet)
	counts := assignFileCounts(goFiles, unitDirs)

	det := Detection{ConfigFiles: make(map[string]string)}
	golangciNames := []string{
		".golangci.yml",
		".golangci.yaml",
		".golangci.toml",
		".golangci.json",
		"golangci.yml",
		"golangci.yaml",
	}
	if len(goWorks) > 0 {
		det.ConfigFiles["go.work"] = goWorks[0]
	}
	for _, name := range golangciNames {
		if matches := idx.FilesByBase(name); len(matches) > 0 {
			det.ConfigFiles["golangci-lint"] = matches[0]
			break
		}
	}

	for _, dir := range unitDirs {
		unit, tools := buildGoUnit(idx, dir, counts[dir], golangciNames)
		det.Units = append(det.Units, unit)
		det.Tools = append(det.Tools, tools...)
	}
	if len(det.ConfigFiles) == 0 {
		det.ConfigFiles = nil
	}
	return det, nil
}

func buildGoUnit(idx *repo.Index, dir string, fileCount int, golangciNames []string) (profile.Unit, []ToolSpec) {
	configs := make(map[string]string)
	var version string
	var frameworks []string

	modRel := joinRel(dir, "go.mod")
	if idx.HasFile(modRel) {
		configs["go.mod"] = modRel
		if data, err := idx.ReadFileLimited(modRel, defaultReadLimit); err == nil {
			version, frameworks = parseGoMod(string(data))
		}
	}
	if workRel := joinRel(dir, "go.work"); idx.HasFile(workRel) {
		configs["go.work"] = workRel
	}
	golangciCfg := firstMatchingFile(idx, dir, golangciNames)
	if golangciCfg != "" {
		configs["golangci-lint"] = golangciCfg
	}
	if len(configs) == 0 {
		configs = nil
	}

	unit := profile.Unit{
		Path: dir,
		Languages: []profile.LanguageStat{
			{Name: "go", Version: version, FileCount: fileCount},
		},
		Frameworks: uniqueSorted(frameworks),
		Configs:    configs,
	}

	lintRequiredBy := []string{"go"}
	if golangciCfg != "" {
		lintRequiredBy = append(lintRequiredBy, path.Base(golangciCfg))
	}
	exts := []string{".go"}
	tools := []ToolSpec{
		{
			Name:        "gofumpt",
			Phase:       profile.PhaseFormat,
			Language:    "go",
			Command:     "gofumpt",
			CheckArgs:   []string{"-l", "."},
			FixArgs:     []string{"-w", "."},
			ChangedMode: ChangedFiles,
			Extensions:  exts,
			Timeout:     30 * time.Second,
			ParserName:  "format-files",
			Dir:         dir,
			RequiredBy:  []string{"go"},
		},
		{
			Name:        "gofmt",
			Phase:       profile.PhaseFormat,
			Language:    "go",
			Command:     "gofmt",
			CheckArgs:   []string{"-l", "."},
			FixArgs:     []string{"-w", "."},
			ChangedMode: ChangedFiles,
			Extensions:  exts,
			Timeout:     30 * time.Second,
			ParserName:  "format-files",
			Dir:         dir,
			RequiredBy:  []string{"go"},
		},
		{
			Name:         "golangci-lint",
			Phase:        profile.PhaseLint,
			Language:     "go",
			Command:      "golangci-lint",
			CheckArgs:    []string{"run", "--timeout=30s", "--output.json.path=stdout", "--show-stats=false"},
			FixArgs:      []string{"run", "--fix", "--timeout=30s", "--output.json.path=stdout", "--show-stats=false"},
			ChangedMode:  ChangedGoPkgs,
			Extensions:   exts,
			TriggerFiles: golangciNames,
			Timeout:      45 * time.Second,
			ParserName:   "golangci-lint",
			Dir:          dir,
			RequiredBy:   lintRequiredBy,
		},
		{
			Name:        "unnecessary-interface-assertion-linter",
			Phase:       profile.PhaseLint,
			Language:    "go",
			Command:     "unnecessary-interface-assertion-linter",
			CheckArgs:   []string{"--json"},
			ChangedMode: ChangedGoPkgs,
			Extensions:  exts,
			Timeout:     30 * time.Second,
			ParserName:  "unnecessary-interface-assertion-linter",
			Dir:         dir,
			RequiredBy:  []string{"go"},
		},
		{
			Name:        "go-vet",
			Phase:       profile.PhaseLint,
			Language:    "go",
			Command:     "go",
			CheckArgs:   []string{"vet", "./..."},
			ChangedMode: ChangedGoPkgs,
			Extensions:  exts,
			Timeout:     30 * time.Second,
			ParserName:  "go-vet",
			Dir:         dir,
			RequiredBy:  []string{"go"},
		},
		{
			Name:        "go-build",
			Phase:       profile.PhaseTypecheck,
			Language:    "go",
			Command:     "go",
			CheckArgs:   []string{"build", "./..."},
			ChangedMode: ChangedGoPkgs,
			Extensions:  exts,
			Timeout:     2 * time.Minute,
			ParserName:  "go-build",
			Dir:         dir,
			RequiredBy:  []string{"go"},
		},
		{
			Name:        "go-test",
			Phase:       profile.PhaseTest,
			Language:    "go",
			Command:     "go",
			CheckArgs:   []string{"test", "-json", "./..."},
			ChangedMode: ChangedGoPkgs,
			Extensions:  exts,
			Timeout:     3 * time.Minute,
			ParserName:  "go-test",
			Dir:         dir,
			RequiredBy:  []string{"go"},
		},
	}
	return unit, tools
}

func parseGoMod(content string) (string, []string) {
	var version string
	var toolchain string
	var deps []string
	inRequire := false

	for _, raw := range strings.Split(content, "\n") {
		line := strings.TrimSpace(raw)
		if line == "" || strings.HasPrefix(line, "//") {
			continue
		}
		if inRequire {
			if line == ")" {
				inRequire = false
				continue
			}
			if dep := parseGoRequireLine(line); dep != "" {
				deps = append(deps, dep)
			}
			continue
		}
		if strings.HasPrefix(line, "require (") || line == "require(" {
			inRequire = true
			continue
		}
		if after, ok := strings.CutPrefix(line, "require "); ok {
			if dep := parseGoRequireLine(after); dep != "" {
				deps = append(deps, dep)
			}
			continue
		}
		if after, ok := strings.CutPrefix(line, "go "); ok {
			version = strings.TrimSpace(after)
			continue
		}
		if after, ok := strings.CutPrefix(line, "toolchain go"); ok {
			toolchain = strings.TrimSpace(after)
		}
	}
	if version == "" {
		version = toolchain
	}
	return version, matchGoFrameworks(deps)
}

func parseGoRequireLine(line string) string {
	if strings.Contains(line, "// indirect") {
		return ""
	}
	if before, _, found := strings.Cut(line, "//"); found {
		line = before
	}
	fields := strings.Fields(line)
	if len(fields) == 0 {
		return ""
	}
	return fields[0]
}

func goKnownFrameworks() []struct {
	prefix string
	label  string
} {
	return []struct {
		prefix string
		label  string
	}{
		{"github.com/spf13/cobra", "cobra"},
		{"github.com/gin-gonic/gin", "gin"},
		{"github.com/labstack/echo", "echo"},
		{"github.com/go-chi/chi", "chi"},
		{"google.golang.org/grpc", "grpc"},
		{"google.golang.org/protobuf", "protobuf"},
		{"github.com/sqlc-dev/sqlc", "sqlc"},
		{"github.com/kyleconroy/sqlc", "sqlc"},
		{"entgo.io/ent", "ent"},
		{"github.com/charmbracelet/bubbletea", "bubbletea"},
		{"github.com/mattn/go-sqlite3", "sqlite"},
		{"modernc.org/sqlite", "sqlite"},
		{"github.com/ncruces/go-sqlite3", "sqlite"},
	}
}

func matchGoFrameworks(deps []string) []string {
	known := goKnownFrameworks()
	found := make(map[string]struct{})
	for _, dep := range deps {
		for _, k := range known {
			if dep == k.prefix || strings.HasPrefix(dep, k.prefix+"/") {
				found[k.label] = struct{}{}
			}
		}
	}
	return sortedKeys(found)
}

func collectFilesByExt(idx *repo.Index, exts []string) []string {
	extSet := make(map[string]struct{}, len(exts))
	for _, ext := range exts {
		extSet[strings.ToLower(ext)] = struct{}{}
	}
	var out []string
	for _, f := range idx.Files() {
		if _, ok := extSet[strings.ToLower(path.Ext(f))]; ok {
			out = append(out, f)
		}
	}
	return out
}
