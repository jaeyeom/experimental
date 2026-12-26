package stack

import (
	"encoding/json"
	"path"
	"slices"
	"strings"
	"time"

	"github.com/bmatcuk/doublestar/v4"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/repo"
	"gopkg.in/yaml.v3"
)

type jsPlugin struct{}

func (jsPlugin) Name() string { return "js" }

func (jsPlugin) Detect(idx *repo.Index, _ ToolProber) (Detection, error) {
	tsFiles := collectFilesByExt(idx, []string{".ts", ".tsx", ".mts", ".cts"})
	jsFiles := collectFilesByExt(idx, []string{".js", ".jsx", ".mjs", ".cjs"})
	pkgFiles := idx.FilesByBase("package.json")
	tsconfigFiles := idx.FilesByBase("tsconfig.json")
	pnpmWorkspaces := idx.FilesByBase("pnpm-workspace.yaml")

	if len(tsFiles) == 0 && len(jsFiles) == 0 && len(pkgFiles) == 0 && len(tsconfigFiles) == 0 && len(pnpmWorkspaces) == 0 {
		return Detection{}, nil
	}

	unitDirSet := discoverJSUnitDirs(idx, pkgFiles, tsconfigFiles, pnpmWorkspaces)
	if len(unitDirSet) == 0 {
		unitDirSet[dotRoot] = struct{}{}
	}
	unitDirs := sortedKeys(unitDirSet)
	tsCounts := assignFileCounts(tsFiles, unitDirs)
	jsCounts := assignFileCounts(jsFiles, unitDirs)

	det := Detection{ConfigFiles: make(map[string]string)}
	collectJSGlobalConfigs(idx, det.ConfigFiles)

	for _, dir := range unitDirs {
		unit, tools := buildJSUnit(idx, dir, tsCounts[dir], jsCounts[dir])
		det.Units = append(det.Units, unit)
		det.Tools = append(det.Tools, tools...)
	}
	if len(det.ConfigFiles) == 0 {
		det.ConfigFiles = nil
	}
	return det, nil
}

type packageJSON struct {
	PackageManager  string            `json:"packageManager"`
	Engines         map[string]string `json:"engines"`
	Scripts         map[string]string `json:"scripts"`
	Dependencies    map[string]string `json:"dependencies"`
	DevDependencies map[string]string `json:"devDependencies"`
	Workspaces      json.RawMessage   `json:"workspaces"`
}

type pnpmWorkspaceYAML struct {
	Packages []string `yaml:"packages"`
}

func discoverJSUnitDirs(idx *repo.Index, pkgFiles, tsconfigFiles, pnpmWorkspaces []string) map[string]struct{} {
	dirs := make(map[string]struct{})
	for _, f := range pkgFiles {
		dirs[dirOf(f)] = struct{}{}
	}
	for _, wsFile := range pnpmWorkspaces {
		wsDir := dirOf(wsFile)
		if data, err := idx.ReadFileLimited(wsFile, defaultReadLimit); err == nil {
			var ws pnpmWorkspaceYAML
			if yaml.Unmarshal(data, &ws) == nil {
				addMatchingWorkspaceDirs(idx, wsDir, ws.Packages, dirs)
			}
		}
	}
	for _, pkgFile := range pkgFiles {
		if data, err := idx.ReadFileLimited(pkgFile, defaultReadLimit); err == nil {
			var pkg packageJSON
			if json.Unmarshal(data, &pkg) == nil {
				addMatchingWorkspaceDirs(idx, dirOf(pkgFile), parseWorkspacesField(pkg.Workspaces), dirs)
			}
		}
	}
	existing := sortedKeys(dirs)
	for _, f := range tsconfigFiles {
		d := dirOf(f)
		if deepestUnitForFile(f, existing) == "" {
			dirs[d] = struct{}{}
		}
	}
	return dirs
}

func parseWorkspacesField(raw json.RawMessage) []string {
	if len(raw) == 0 {
		return nil
	}
	var list []string
	if json.Unmarshal(raw, &list) == nil {
		return list
	}
	var obj struct {
		Packages []string `json:"packages"`
	}
	if json.Unmarshal(raw, &obj) == nil {
		return obj.Packages
	}
	return nil
}

func addMatchingWorkspaceDirs(idx *repo.Index, baseDir string, globs []string, dst map[string]struct{}) {
	for _, raw := range globs {
		pat := strings.TrimSpace(raw)
		if pat == "" || strings.HasPrefix(pat, "!") {
			continue
		}
		pat = strings.TrimSuffix(pat, "/")
		fullPat := joinRel(baseDir, pat)
		for _, f := range idx.Files() {
			base := path.Base(f)
			if base != "package.json" && base != "tsconfig.json" {
				continue
			}
			d := dirOf(f)
			if matched, err := doublestar.Match(fullPat, d); err == nil && matched {
				dst[d] = struct{}{}
			}
		}
	}
}

func jsConfigCandidates() []struct {
	key   string
	names []string
} {
	return []struct {
		key   string
		names []string
	}{
		{key: "biome", names: []string{"biome.json", "biome.jsonc"}},
		{key: "eslint", names: []string{
			"eslint.config.js", "eslint.config.mjs", "eslint.config.cjs",
			"eslint.config.ts", "eslint.config.mts", "eslint.config.cts",
			".eslintrc", ".eslintrc.json", ".eslintrc.js", ".eslintrc.cjs",
			".eslintrc.yml", ".eslintrc.yaml",
		}},
		{key: "prettier", names: []string{
			".prettierrc", ".prettierrc.json", ".prettierrc.yml", ".prettierrc.yaml",
			".prettierrc.js", ".prettierrc.cjs", ".prettierrc.mjs",
			"prettier.config.js", "prettier.config.mjs", "prettier.config.cjs",
		}},
		{key: "typescript", names: []string{"tsconfig.json"}},
		{key: "pnpm-workspace", names: []string{"pnpm-workspace.yaml"}},
	}
}

func collectJSGlobalConfigs(idx *repo.Index, dst map[string]string) {
	for _, item := range jsConfigCandidates() {
		for _, name := range item.names {
			if matches := idx.FilesByBase(name); len(matches) > 0 {
				dst[item.key] = matches[0]
				break
			}
		}
	}
}

func buildJSUnit(idx *repo.Index, dir string, tsCount, jsCount int) (profile.Unit, []ToolSpec) {
	var pkg packageJSON
	hasPkg := false
	pkgRel := joinRel(dir, "package.json")
	if idx.HasFile(pkgRel) {
		if data, err := idx.ReadFileLimited(pkgRel, defaultReadLimit); err == nil {
			if json.Unmarshal(data, &pkg) == nil {
				hasPkg = true
			}
		}
	}

	configs := collectJSUnitConfigs(idx, dir, pkgRel, hasPkg)
	nodeVersion := resolveNodeVersion(idx, dir, pkg)
	pm := detectJSPackageManager(idx, dir, pkg.PackageManager, hasPkg)
	frameworks, tsVersion := extractJSDeps(&pkg)
	languages := buildJSLanguages(tsCount, jsCount, configs["typescript"] != "", hasPkg, nodeVersion, tsVersion)
	tasks := buildJSTasks(dir, pkgRel, pm, pkg.Scripts)

	unit := profile.Unit{
		Path:           dir,
		Languages:      languages,
		Frameworks:     frameworks,
		PackageManager: pm,
		Configs:        configs,
		Tasks:          tasks,
	}
	return unit, jsToolSpecs(dir, pm, configs, frameworks, pkg.Scripts, tsCount > 0 || configs["typescript"] != "")
}

func collectJSUnitConfigs(idx *repo.Index, dir, pkgRel string, hasPkg bool) map[string]string {
	configs := make(map[string]string)
	if hasPkg {
		configs["package.json"] = pkgRel
	}
	for _, item := range jsConfigCandidates() {
		if found := firstMatchingFile(idx, dir, item.names); found != "" {
			configs[item.key] = found
		}
	}
	if len(configs) == 0 {
		return nil
	}
	return configs
}

func resolveNodeVersion(idx *repo.Index, dir string, pkg packageJSON) string {
	if v := strings.TrimSpace(pkg.Engines["node"]); v != "" {
		return v
	}
	for _, name := range []string{".nvmrc", ".node-version"} {
		if v := readSimpleVersionFile(idx, joinRel(dir, name)); v != "" {
			return v
		}
		if dir != dotRoot {
			if v := readSimpleVersionFile(idx, name); v != "" {
				return v
			}
		}
	}
	return ""
}

func detectJSPackageManager(idx *repo.Index, dir, declared string, hasPkg bool) string {
	if name, _, ok := strings.Cut(strings.TrimSpace(declared), "@"); ok || declared != "" {
		switch name {
		case "bun", "pnpm", "yarn", "npm":
			return name
		}
	}
	searchDirs := []string{dir}
	if dir != dotRoot {
		searchDirs = append(searchDirs, dotRoot)
	}
	lockfiles := []struct {
		pm    string
		files []string
	}{
		{"bun", []string{"bun.lock", "bun.lockb"}},
		{"pnpm", []string{"pnpm-lock.yaml"}},
		{"yarn", []string{"yarn.lock"}},
		{"npm", []string{"package-lock.json"}},
	}
	for _, d := range searchDirs {
		for _, lf := range lockfiles {
			if firstMatchingFile(idx, d, lf.files) != "" {
				return lf.pm
			}
		}
	}
	if hasPkg {
		return "npm"
	}
	return ""
}

func jsKnownFrameworks() map[string]string {
	return map[string]string{
		"next":             "next",
		"react":            "react",
		"vue":              "vue",
		"svelte":           "svelte",
		"astro":            "astro",
		"vite":             "vite",
		"express":          "express",
		"@nestjs/core":     "nestjs",
		"vitest":           "vitest",
		"jest":             "jest",
		"@playwright/test": "playwright",
		"playwright":       "playwright",
		"tailwindcss":      "tailwindcss",
		"prisma":           "prisma",
		"@prisma/client":   "prisma",
		"drizzle-orm":      "drizzle",
		"drizzle-kit":      "drizzle",
	}
}

func extractJSDeps(pkg *packageJSON) ([]string, string) {
	known := jsKnownFrameworks()
	found := make(map[string]struct{})
	var tsVersion string
	for _, deps := range []map[string]string{pkg.Dependencies, pkg.DevDependencies} {
		for name, ver := range deps {
			if name == "typescript" && tsVersion == "" {
				tsVersion = strings.TrimSpace(ver)
			}
			if label, ok := known[name]; ok {
				found[label] = struct{}{}
			}
		}
	}
	return sortedKeys(found), tsVersion
}

func buildJSLanguages(tsCount, jsCount int, hasTSConfig, hasPkg bool, nodeVersion, tsVersion string) []profile.LanguageStat {
	var out []profile.LanguageStat
	hasTS := tsCount > 0 || hasTSConfig
	hasJS := jsCount > 0 || (hasPkg && !hasTS)
	if hasTS {
		ver := tsVersion
		if ver == "" && !hasJS {
			ver = nodeVersion
		}
		out = append(out, profile.LanguageStat{Name: "typescript", Version: ver, FileCount: tsCount})
	}
	if hasJS {
		out = append(out, profile.LanguageStat{Name: "javascript", Version: nodeVersion, FileCount: jsCount})
	}
	return out
}

func buildJSTasks(dir, pkgRel, pm string, scripts map[string]string) []profile.Task {
	if len(scripts) == 0 {
		return nil
	}
	runner := pm
	if runner == "" {
		runner = "npm"
	}
	names := make([]string, 0, len(scripts))
	for name := range scripts {
		names = append(names, name)
	}
	slices.Sort(names)

	tasks := make([]profile.Task, 0, len(names))
	for _, name := range names {
		args := []string{"run", name}
		if name == "test" {
			args = []string{"test"}
		}
		tasks = append(tasks, profile.Task{
			Name:       name,
			Kind:       classifyJSScript(name),
			Runner:     runner,
			Command:    runner,
			Args:       args,
			Dir:        dir,
			SourceFile: pkgRel,
		})
	}
	return tasks
}

func classifyJSScript(name string) profile.TaskKind {
	return classifyTaskName(name, []taskClassRule{
		{kind: profile.TaskKindFormat, exact: []string{"format", "fmt", "format:check", "prettier"}, prefixes: []string{"format:"}},
		{kind: profile.TaskKindLint, exact: []string{"lint", "eslint"}, prefixes: []string{"lint:"}},
		{kind: profile.TaskKindTypecheck, exact: []string{"typecheck", "type-check", "check-types", "types", "tsc"}},
		{kind: profile.TaskKindTest, exact: []string{"test", "vitest", "jest", "playwright"}, prefixes: []string{"test:"}},
		{kind: profile.TaskKindBuild, exact: []string{"build", "compile"}, prefixes: []string{"build:"}},
		{kind: profile.TaskKindGenerate, exact: []string{"gen", "generate", "codegen"}},
		{kind: profile.TaskKindCheck, exact: []string{"check", "verify", "ci"}},
	})
}

func jsToolSpecs(dir, pm string, configs map[string]string, frameworks []string, scripts map[string]string, hasTS bool) []ToolSpec {
	exts := []string{".js", ".jsx", ".mjs", ".cjs", ".ts", ".tsx", ".mts", ".cts"}
	lang := "javascript"
	if hasTS {
		lang = "typescript"
	}
	runner := pm
	if runner == "" {
		runner = "npm"
	}
	var tools []ToolSpec
	tools = append(tools, jsScriptToolSpecs(dir, lang, runner, exts, scripts)...)
	if biomeCfg := configs["biome"]; biomeCfg != "" {
		req := []string{lang, path.Base(biomeCfg)}
		tools = append(tools,
			ToolSpec{
				Name:        "biome-format",
				Phase:       profile.PhaseFormat,
				Language:    lang,
				Command:     "biome",
				CheckArgs:   []string{"format", "."},
				FixArgs:     []string{"format", "--write", "."},
				ChangedMode: ChangedFiles,
				Extensions:  exts,
				Timeout:     30 * time.Second,
				Dir:         dir,
				RequiredBy:  req,
			},
			ToolSpec{
				Name:        "biome-lint",
				Phase:       profile.PhaseLint,
				Language:    lang,
				Command:     "biome",
				CheckArgs:   []string{"lint", "--reporter=json", "."},
				FixArgs:     []string{"check", "--write", "."},
				ChangedMode: ChangedFiles,
				Extensions:  exts,
				Timeout:     30 * time.Second,
				ParserName:  "biome",
				Dir:         dir,
				RequiredBy:  req,
			},
		)
	}
	tools = append(tools,
		ToolSpec{
			Name:        "prettier",
			Phase:       profile.PhaseFormat,
			Language:    lang,
			Command:     "prettier",
			CheckArgs:   []string{"--check", "."},
			FixArgs:     []string{"--write", "."},
			ChangedMode: ChangedFiles,
			Extensions:  exts,
			Timeout:     30 * time.Second,
			Dir:         dir,
			RequiredBy:  []string{lang},
		},
		ToolSpec{
			Name:        "eslint",
			Phase:       profile.PhaseLint,
			Language:    lang,
			Command:     "eslint",
			CheckArgs:   []string{"--format", "json", "."},
			FixArgs:     []string{"--fix", "--format", "json", "."},
			ChangedMode: ChangedFiles,
			Extensions:  exts,
			Timeout:     45 * time.Second,
			ParserName:  "eslint",
			Dir:         dir,
			RequiredBy:  []string{lang},
		},
	)
	if hasTS {
		tools = append(tools, ToolSpec{
			Name:        "tsc",
			Phase:       profile.PhaseTypecheck,
			Language:    "typescript",
			Command:     "tsc",
			CheckArgs:   []string{"--noEmit"},
			ChangedMode: ChangedNone,
			Extensions:  []string{".ts", ".tsx", ".mts", ".cts"},
			Timeout:     time.Minute,
			ParserName:  "tsc",
			Dir:         dir,
			RequiredBy:  []string{"typescript"},
		})
	}
	tools = append(tools, jsTestToolSpecs(dir, lang, pm, exts, frameworks, scripts)...)
	return tools
}

func jsScriptToolSpecs(dir, lang, runner string, exts []string, scripts map[string]string) []ToolSpec {
	var tools []ToolSpec
	items := []struct {
		script string
		phase  profile.Phase
		args   []string
	}{
		{"format", profile.PhaseFormat, []string{"run", "format"}},
		{"lint", profile.PhaseLint, []string{"run", "lint"}},
		{"typecheck", profile.PhaseTypecheck, []string{"run", "typecheck"}},
		{"test", profile.PhaseTest, []string{"test"}},
	}
	for _, item := range items {
		if _, ok := scripts[item.script]; !ok {
			continue
		}
		timeout := 45 * time.Second
		if item.phase == profile.PhaseTest {
			timeout = 3 * time.Minute
		}
		tools = append(tools, ToolSpec{
			Name:        runner + "-" + item.script,
			Phase:       item.phase,
			Language:    lang,
			Command:     runner,
			CheckArgs:   item.args,
			ChangedMode: ChangedNone,
			Extensions:  exts,
			Timeout:     timeout,
			Dir:         dir,
			RequiredBy:  []string{lang, "package.json"},
		})
	}
	return tools
}

func jsTestToolSpecs(dir, lang, pm string, exts, frameworks []string, scripts map[string]string) []ToolSpec {
	var tools []ToolSpec
	if pm == "bun" {
		tools = append(tools, ToolSpec{
			Name:        "bun-test",
			Phase:       profile.PhaseTest,
			Language:    lang,
			Command:     "bun",
			CheckArgs:   []string{"test"},
			ChangedMode: ChangedNone,
			Extensions:  exts,
			Timeout:     3 * time.Minute,
			ParserName:  "js-test",
			Dir:         dir,
			RequiredBy:  []string{lang, "bun"},
		})
	}
	if slices.Contains(frameworks, "vitest") {
		tools = append(tools, ToolSpec{
			Name:        "vitest",
			Phase:       profile.PhaseTest,
			Language:    lang,
			Command:     "vitest",
			CheckArgs:   []string{"run"},
			ChangedMode: ChangedNone,
			Extensions:  exts,
			Timeout:     3 * time.Minute,
			ParserName:  "js-test",
			Dir:         dir,
			RequiredBy:  []string{lang, "vitest"},
		})
	}
	_, hasTestScript := scripts["test"]
	if slices.Contains(frameworks, "jest") || !hasTestScript {
		tools = append(tools, ToolSpec{
			Name:        "jest",
			Phase:       profile.PhaseTest,
			Language:    lang,
			Command:     "jest",
			ChangedMode: ChangedNone,
			Extensions:  exts,
			Timeout:     3 * time.Minute,
			ParserName:  "js-test",
			Dir:         dir,
			RequiredBy:  []string{lang},
		})
	}
	if !hasTestScript {
		tools = append(tools, ToolSpec{
			Name:        "mocha",
			Phase:       profile.PhaseTest,
			Language:    lang,
			Command:     "mocha",
			ChangedMode: ChangedNone,
			Extensions:  exts,
			Timeout:     3 * time.Minute,
			Dir:         dir,
			RequiredBy:  []string{lang},
		})
	}
	return tools
}
