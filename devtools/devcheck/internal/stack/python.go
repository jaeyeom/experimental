package stack

import (
	"path"
	"strings"
	"time"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/repo"
	"github.com/pelletier/go-toml/v2"
)

type pythonPlugin struct{}

func (pythonPlugin) Name() string { return "python" }

func (pythonPlugin) Detect(idx *repo.Index, _ ToolProber) (Detection, error) {
	pyFiles := collectFilesByExt(idx, []string{".py"})
	manifestNames := []string{"pyproject.toml", "uv.lock", "requirements.txt", "setup.py", "setup.cfg", "Pipfile"}
	unitDirSet := make(map[string]struct{})
	for _, name := range manifestNames {
		for _, f := range idx.FilesByBase(name) {
			unitDirSet[dirOf(f)] = struct{}{}
		}
	}
	if len(unitDirSet) == 0 && len(pyFiles) == 0 {
		return Detection{}, nil
	}
	if len(unitDirSet) == 0 {
		unitDirSet[dotRoot] = struct{}{}
	}

	unitDirs := sortedKeys(unitDirSet)
	counts := assignFileCounts(pyFiles, unitDirs)
	det := Detection{ConfigFiles: make(map[string]string)}
	ruffNames := []string{"ruff.toml", ".ruff.toml"}
	for _, name := range append(ruffNames, "pyproject.toml") {
		if matches := idx.FilesByBase(name); len(matches) > 0 {
			det.ConfigFiles["ruff"] = matches[0]
			break
		}
	}
	rootHasUV := idx.HasFile("uv.lock")

	for _, dir := range unitDirs {
		unit, tools := buildPythonUnit(idx, dir, counts[dir], rootHasUV)
		det.Units = append(det.Units, unit)
		det.Tools = append(det.Tools, tools...)
	}
	if len(det.ConfigFiles) == 0 {
		det.ConfigFiles = nil
	}
	return det, nil
}

type pyprojectTOML struct {
	Project struct {
		RequiresPython       string              `toml:"requires-python"`
		Dependencies         []string            `toml:"dependencies"`
		OptionalDependencies map[string][]string `toml:"optional-dependencies"`
	} `toml:"project"`
	DependencyGroups map[string][]any `toml:"dependency-groups"`
	Tool             struct {
		Ruff    map[string]any `toml:"ruff"`
		Mypy    map[string]any `toml:"mypy"`
		Pyright map[string]any `toml:"pyright"`
		Pytest  map[string]any `toml:"pytest"`
		Poetry  struct {
			Dependencies map[string]any `toml:"dependencies"`
			Group        map[string]struct {
				Dependencies map[string]any `toml:"dependencies"`
			} `toml:"group"`
		} `toml:"poetry"`
	} `toml:"tool"`
}

func buildPythonUnit(idx *repo.Index, dir string, fileCount int, rootHasUV bool) (profile.Unit, []ToolSpec) {
	configs := make(map[string]string)
	var version string
	var deps []string
	hasPoetry := false

	pyprojectRel := joinRel(dir, "pyproject.toml")
	if idx.HasFile(pyprojectRel) {
		configs["pyproject.toml"] = pyprojectRel
		if data, err := idx.ReadFileLimited(pyprojectRel, defaultReadLimit); err == nil {
			parsed := parsePyproject(data)
			version = parsed.version
			deps = append(deps, parsed.deps...)
			hasPoetry = parsed.hasPoetry
			for k := range parsed.toolConfigs {
				configs[k] = pyprojectRel
			}
		}
	}

	if ruffCfg := firstMatchingFile(idx, dir, []string{"ruff.toml", ".ruff.toml"}); ruffCfg != "" {
		configs["ruff"] = ruffCfg
	}
	if version == "" {
		version = readSimpleVersionFile(idx, joinRel(dir, ".python-version"))
	}
	if version == "" && dir != dotRoot {
		version = readSimpleVersionFile(idx, ".python-version")
	}

	reqRel := joinRel(dir, "requirements.txt")
	if idx.HasFile(reqRel) {
		if data, err := idx.ReadFileLimited(reqRel, defaultReadLimit); err == nil {
			deps = append(deps, parseRequirements(string(data))...)
		}
	}
	if pipRel := joinRel(dir, "Pipfile"); idx.HasFile(pipRel) {
		configs["pipfile"] = pipRel
	}
	if setupCfgRel := joinRel(dir, "setup.cfg"); idx.HasFile(setupCfgRel) {
		configs["setup.cfg"] = setupCfgRel
	}

	hasUV := idx.HasFile(joinRel(dir, "uv.lock")) || (dir != dotRoot && rootHasUV)
	pm := detectPythonPackageManager(idx, dir, hasUV, hasPoetry)
	if len(configs) == 0 {
		configs = nil
	}

	unit := profile.Unit{
		Path: dir,
		Languages: []profile.LanguageStat{
			{Name: "python", Version: version, FileCount: fileCount},
		},
		Frameworks:     matchPythonFrameworks(deps),
		PackageManager: pm,
		Configs:        configs,
	}
	return unit, pythonToolSpecs(dir, hasUV, configs)
}

type parsedPyproject struct {
	version     string
	deps        []string
	hasPoetry   bool
	toolConfigs map[string]struct{}
}

func parsePyproject(data []byte) parsedPyproject {
	var doc pyprojectTOML
	if err := toml.Unmarshal(data, &doc); err != nil {
		return parsedPyproject{}
	}
	out := parsedPyproject{
		version:     strings.TrimSpace(doc.Project.RequiresPython),
		toolConfigs: make(map[string]struct{}),
	}
	out.deps = append(out.deps, extractDepNames(doc.Project.Dependencies)...)
	for _, group := range doc.Project.OptionalDependencies {
		out.deps = append(out.deps, extractDepNames(group)...)
	}
	for _, group := range doc.DependencyGroups {
		for _, item := range group {
			if s, ok := item.(string); ok {
				if name := normalizePyDep(s); name != "" {
					out.deps = append(out.deps, name)
				}
			}
		}
	}
	collectPoetryData(&doc, &out)
	if len(doc.Tool.Ruff) > 0 {
		out.toolConfigs["ruff"] = struct{}{}
	}
	if len(doc.Tool.Mypy) > 0 {
		out.toolConfigs["mypy"] = struct{}{}
	}
	if len(doc.Tool.Pyright) > 0 {
		out.toolConfigs["pyright"] = struct{}{}
	}
	if len(doc.Tool.Pytest) > 0 {
		out.toolConfigs["pytest"] = struct{}{}
	}
	return out
}

func collectPoetryData(doc *pyprojectTOML, out *parsedPyproject) {
	if len(doc.Tool.Poetry.Dependencies) == 0 && len(doc.Tool.Poetry.Group) == 0 {
		return
	}
	out.hasPoetry = true
	for name, val := range doc.Tool.Poetry.Dependencies {
		if strings.EqualFold(name, "python") {
			if out.version == "" {
				if s, ok := val.(string); ok {
					out.version = strings.TrimSpace(s)
				}
			}
			continue
		}
		out.deps = append(out.deps, normalizePyName(name))
	}
	for _, group := range doc.Tool.Poetry.Group {
		for name := range group.Dependencies {
			out.deps = append(out.deps, normalizePyName(name))
		}
	}
}

func extractDepNames(specs []string) []string {
	var out []string
	for _, s := range specs {
		if name := normalizePyDep(s); name != "" {
			out = append(out, name)
		}
	}
	return out
}

func parseRequirements(content string) []string {
	var out []string
	for _, raw := range strings.Split(content, "\n") {
		line := strings.TrimSpace(raw)
		if line == "" || strings.HasPrefix(line, "#") || strings.HasPrefix(line, "-") {
			continue
		}
		if name := normalizePyDep(line); name != "" {
			out = append(out, name)
		}
	}
	return out
}

func normalizePyDep(spec string) string {
	s := strings.TrimSpace(spec)
	if before, _, found := strings.Cut(s, "#"); found {
		s = strings.TrimSpace(before)
	}
	if before, _, found := strings.Cut(s, ";"); found {
		s = strings.TrimSpace(before)
	}
	if s == "" {
		return ""
	}
	end := strings.IndexAny(s, " \t[<>=!~@")
	if end >= 0 {
		s = s[:end]
	}
	return normalizePyName(s)
}

func normalizePyName(name string) string {
	return strings.ReplaceAll(strings.ToLower(strings.TrimSpace(name)), "_", "-")
}

func readSimpleVersionFile(idx *repo.Index, rel string) string {
	if !idx.HasFile(rel) {
		return ""
	}
	data, err := idx.ReadFileLimited(rel, 256)
	if err != nil {
		return ""
	}
	for _, line := range strings.Split(string(data), "\n") {
		trimmed := strings.TrimSpace(line)
		if trimmed != "" && !strings.HasPrefix(trimmed, "#") {
			return trimmed
		}
	}
	return ""
}

func detectPythonPackageManager(idx *repo.Index, dir string, hasUV, hasPoetry bool) string {
	switch {
	case hasUV:
		return "uv"
	case idx.HasFile(joinRel(dir, "poetry.lock")) || hasPoetry:
		return "poetry"
	case idx.HasFile(joinRel(dir, "Pipfile")):
		return "pipenv"
	case idx.HasFile(joinRel(dir, "requirements.txt")) || idx.HasFile(joinRel(dir, "pyproject.toml")):
		return "pip"
	default:
		return ""
	}
}

func pythonKnownFrameworks() map[string]struct{} {
	return map[string]struct{}{
		"fastapi":    {},
		"django":     {},
		"flask":      {},
		"pydantic":   {},
		"pytest":     {},
		"sqlalchemy": {},
		"typer":      {},
		"click":      {},
		"ruff":       {},
		"mypy":       {},
		"pyright":    {},
	}
}

func matchPythonFrameworks(deps []string) []string {
	known := pythonKnownFrameworks()
	found := make(map[string]struct{})
	for _, dep := range deps {
		if _, ok := known[dep]; ok {
			found[dep] = struct{}{}
		}
	}
	return sortedKeys(found)
}

func pythonToolSpecs(dir string, hasUV bool, configs map[string]string) []ToolSpec {
	exts := []string{".py"}
	ruffReq := []string{"python"}
	if cfg := configs["ruff"]; cfg != "" {
		ruffReq = append(ruffReq, path.Base(cfg))
	}
	tools := []ToolSpec{
		{
			Name:         "ruff-format",
			Phase:        profile.PhaseFormat,
			Language:     "python",
			Command:      "ruff",
			CheckArgs:    []string{"format", "--check"},
			FixArgs:      []string{"format"},
			ChangedMode:  ChangedFiles,
			Extensions:   exts,
			TriggerFiles: []string{"ruff.toml", ".ruff.toml", "pyproject.toml"},
			Timeout:      30 * time.Second,
			Dir:          dir,
			RequiredBy:   ruffReq,
		},
		{
			Name:        "black",
			Phase:       profile.PhaseFormat,
			Language:    "python",
			Command:     "black",
			CheckArgs:   []string{"--check", "."},
			FixArgs:     []string{"."},
			ChangedMode: ChangedFiles,
			Extensions:  exts,
			Timeout:     30 * time.Second,
			Dir:         dir,
			RequiredBy:  []string{"python"},
		},
		{
			Name:         "ruff-check",
			Phase:        profile.PhaseLint,
			Language:     "python",
			Command:      "ruff",
			CheckArgs:    []string{"check", "--output-format", "json"},
			FixArgs:      []string{"check", "--fix", "--output-format", "json"},
			ChangedMode:  ChangedFiles,
			Extensions:   exts,
			TriggerFiles: []string{"ruff.toml", ".ruff.toml", "pyproject.toml"},
			Timeout:      30 * time.Second,
			ParserName:   "ruff",
			Dir:          dir,
			RequiredBy:   ruffReq,
		},
		{
			Name:        "flake8",
			Phase:       profile.PhaseLint,
			Language:    "python",
			Command:     "flake8",
			CheckArgs:   []string{"."},
			ChangedMode: ChangedFiles,
			Extensions:  exts,
			Timeout:     30 * time.Second,
			ParserName:  "flake8",
			Dir:         dir,
			RequiredBy:  []string{"python"},
		},
		{
			Name:        "mypy",
			Phase:       profile.PhaseTypecheck,
			Language:    "python",
			Command:     "mypy",
			CheckArgs:   []string{"."},
			ChangedMode: ChangedFiles,
			Extensions:  exts,
			Timeout:     time.Minute,
			ParserName:  "mypy",
			Dir:         dir,
			RequiredBy:  []string{"python"},
		},
		{
			Name:        "pyright",
			Phase:       profile.PhaseTypecheck,
			Language:    "python",
			Command:     "pyright",
			CheckArgs:   []string{"."},
			ChangedMode: ChangedFiles,
			Extensions:  exts,
			Timeout:     time.Minute,
			ParserName:  "pyright",
			Dir:         dir,
			RequiredBy:  []string{"python"},
		},
		{
			Name:        "ty",
			Phase:       profile.PhaseTypecheck,
			Language:    "python",
			Command:     "ty",
			CheckArgs:   []string{"check"},
			ChangedMode: ChangedFiles,
			Extensions:  exts,
			Timeout:     time.Minute,
			ParserName:  "ty",
			Dir:         dir,
			RequiredBy:  []string{"python"},
		},
		{
			Name:        "pytest",
			Phase:       profile.PhaseTest,
			Language:    "python",
			Command:     "pytest",
			CheckArgs:   []string{"--tb=short", "-q"},
			ChangedMode: ChangedPyTests,
			Extensions:  exts,
			Timeout:     3 * time.Minute,
			ParserName:  "pytest",
			Dir:         dir,
			RequiredBy:  []string{"python"},
		},
		{
			Name:        "unittest",
			Phase:       profile.PhaseTest,
			Language:    "python",
			Command:     "python3",
			CheckArgs:   []string{"-m", "unittest"},
			ChangedMode: ChangedNone,
			Extensions:  exts,
			Timeout:     3 * time.Minute,
			ParserName:  "unittest",
			Dir:         dir,
			RequiredBy:  []string{"python"},
		},
	}
	if hasUV {
		uvReq := []string{"python", "uv.lock"}
		tools = append(tools,
			ToolSpec{
				Name:        "uv-ruff-format",
				Phase:       profile.PhaseFormat,
				Language:    "python",
				Command:     "uv",
				CheckArgs:   []string{"run", "--no-sync", "ruff", "format", "--check"},
				FixArgs:     []string{"run", "--no-sync", "ruff", "format"},
				ChangedMode: ChangedFiles,
				Extensions:  exts,
				Timeout:     30 * time.Second,
				Dir:         dir,
				RequiredBy:  uvReq,
			},
			ToolSpec{
				Name:        "uv-ruff-check",
				Phase:       profile.PhaseLint,
				Language:    "python",
				Command:     "uv",
				CheckArgs:   []string{"run", "--no-sync", "ruff", "check", "--output-format", "json"},
				FixArgs:     []string{"run", "--no-sync", "ruff", "check", "--fix", "--output-format", "json"},
				ChangedMode: ChangedFiles,
				Extensions:  exts,
				Timeout:     30 * time.Second,
				ParserName:  "ruff",
				Dir:         dir,
				RequiredBy:  uvReq,
			},
			ToolSpec{
				Name:        "uv-mypy",
				Phase:       profile.PhaseTypecheck,
				Language:    "python",
				Command:     "uv",
				CheckArgs:   []string{"run", "--no-sync", "mypy", "."},
				ChangedMode: ChangedFiles,
				Extensions:  exts,
				Timeout:     time.Minute,
				ParserName:  "mypy",
				Dir:         dir,
				RequiredBy:  uvReq,
			},
			ToolSpec{
				Name:        "uv-pytest",
				Phase:       profile.PhaseTest,
				Language:    "python",
				Command:     "uv",
				CheckArgs:   []string{"run", "--no-sync", "pytest", "--tb=short", "-q"},
				ChangedMode: ChangedPyTests,
				Extensions:  exts,
				Timeout:     3 * time.Minute,
				ParserName:  "pytest",
				Dir:         dir,
				RequiredBy:  uvReq,
			},
		)
	}
	return tools
}
