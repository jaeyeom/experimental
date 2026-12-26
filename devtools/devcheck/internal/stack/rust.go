package stack

import (
	"strings"
	"time"

	"github.com/bmatcuk/doublestar/v4"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/repo"
	"github.com/pelletier/go-toml/v2"
)

type rustPlugin struct{}

func (rustPlugin) Name() string { return "rust" }

func (rustPlugin) Detect(idx *repo.Index, _ ToolProber) (Detection, error) {
	rsFiles := collectFilesByExt(idx, []string{".rs"})
	cargoFiles := idx.FilesByBase("Cargo.toml")
	toolchainFiles := idx.FilesByBase("rust-toolchain.toml")
	if len(rsFiles) == 0 && len(cargoFiles) == 0 && len(toolchainFiles) == 0 {
		return Detection{}, nil
	}

	unitDirSet, wsEditions := discoverRustUnitDirs(idx, cargoFiles, toolchainFiles)
	unitDirs := sortedKeys(unitDirSet)
	counts := assignFileCounts(rsFiles, unitDirs)

	det := Detection{ConfigFiles: collectRustGlobalConfigs(idx, toolchainFiles)}
	for _, dir := range unitDirs {
		unit, tools := buildRustUnit(idx, dir, counts[dir], wsEditions)
		det.Units = append(det.Units, unit)
		det.Tools = append(det.Tools, tools...)
	}
	if len(det.ConfigFiles) == 0 {
		det.ConfigFiles = nil
	}
	return det, nil
}

type cargoTOML struct {
	Package struct {
		Edition any `toml:"edition"`
	} `toml:"package"`
	Workspace struct {
		Members []string `toml:"members"`
		Exclude []string `toml:"exclude"`
		Package struct {
			Edition any `toml:"edition"`
		} `toml:"package"`
		Dependencies map[string]any `toml:"dependencies"`
	} `toml:"workspace"`
	Dependencies      map[string]any `toml:"dependencies"`
	DevDependencies   map[string]any `toml:"dev-dependencies"`
	BuildDependencies map[string]any `toml:"build-dependencies"`
}

type rustToolchainTOML struct {
	Toolchain struct {
		Channel string `toml:"channel"`
	} `toml:"toolchain"`
}

func discoverRustUnitDirs(idx *repo.Index, cargoFiles, toolchainFiles []string) (map[string]struct{}, map[string]string) {
	dirs := make(map[string]struct{})
	wsEditions := make(map[string]string)
	for _, cf := range cargoFiles {
		d := dirOf(cf)
		dirs[d] = struct{}{}
		doc, ok := readCargoTOML(idx, cf)
		if !ok {
			continue
		}
		if ed := tomlString(doc.Workspace.Package.Edition); ed != "" {
			wsEditions[d] = ed
		}
		addCargoWorkspaceMembers(idx, d, doc.Workspace.Members, doc.Workspace.Exclude, dirs)
	}
	if len(dirs) == 0 {
		for _, tf := range toolchainFiles {
			dirs[dirOf(tf)] = struct{}{}
		}
	}
	if len(dirs) == 0 {
		dirs[dotRoot] = struct{}{}
	}
	return dirs, wsEditions
}

func addCargoWorkspaceMembers(idx *repo.Index, baseDir string, members, excludes []string, dst map[string]struct{}) {
	cargoFiles := idx.FilesByBase("Cargo.toml")
	for _, raw := range members {
		pat := strings.TrimSuffix(strings.TrimSpace(raw), "/")
		if pat == "" {
			continue
		}
		fullPat := joinRel(baseDir, pat)
		for _, cf := range cargoFiles {
			d := dirOf(cf)
			if isCargoExcluded(baseDir, d, excludes) {
				continue
			}
			if matched, err := doublestar.Match(fullPat, d); err == nil && matched {
				dst[d] = struct{}{}
			}
		}
	}
}

func isCargoExcluded(baseDir, dir string, excludes []string) bool {
	for _, raw := range excludes {
		pat := strings.TrimSuffix(strings.TrimSpace(raw), "/")
		if pat == "" {
			continue
		}
		fullPat := joinRel(baseDir, pat)
		if matched, err := doublestar.Match(fullPat, dir); err == nil && matched {
			return true
		}
	}
	return false
}

func collectRustGlobalConfigs(idx *repo.Index, toolchainFiles []string) map[string]string {
	cfg := make(map[string]string)
	if len(toolchainFiles) > 0 {
		cfg["rust-toolchain"] = toolchainFiles[0]
	}
	for _, item := range []struct {
		key   string
		names []string
	}{
		{key: "rustfmt", names: []string{"rustfmt.toml", ".rustfmt.toml"}},
		{key: "clippy", names: []string{"clippy.toml", ".clippy.toml"}},
	} {
		for _, name := range item.names {
			if matches := idx.FilesByBase(name); len(matches) > 0 {
				cfg[item.key] = matches[0]
				break
			}
		}
	}
	return cfg
}

func buildRustUnit(idx *repo.Index, dir string, fileCount int, wsEditions map[string]string) (profile.Unit, []ToolSpec) {
	configs := make(map[string]string)
	var edition string
	var crates []string
	pm := ""

	cargoRel := joinRel(dir, "Cargo.toml")
	if idx.HasFile(cargoRel) {
		configs["Cargo.toml"] = cargoRel
		pm = "cargo"
		if doc, ok := readCargoTOML(idx, cargoRel); ok {
			edition = resolveRustEdition(doc, dir, wsEditions)
			crates = matchRustCrates(doc)
		}
	}

	toolchain := resolveRustToolchain(idx, dir, configs)
	if cfg := firstMatchingFile(idx, dir, []string{"rustfmt.toml", ".rustfmt.toml"}); cfg != "" {
		configs["rustfmt"] = cfg
	}
	if cfg := firstMatchingFile(idx, dir, []string{"clippy.toml", ".clippy.toml"}); cfg != "" {
		configs["clippy"] = cfg
	}
	if len(configs) == 0 {
		configs = nil
	}

	unit := profile.Unit{
		Path: dir,
		Languages: []profile.LanguageStat{
			{Name: "rust", Version: formatRustVersion(toolchain, edition), FileCount: fileCount},
		},
		Frameworks:     crates,
		PackageManager: pm,
		Configs:        configs,
	}
	return unit, rustToolSpecs(dir)
}

func readCargoTOML(idx *repo.Index, rel string) (cargoTOML, bool) {
	data, err := idx.ReadFileLimited(rel, defaultReadLimit)
	if err != nil {
		return cargoTOML{}, false
	}
	var doc cargoTOML
	if err := toml.Unmarshal(data, &doc); err != nil {
		return cargoTOML{}, false
	}
	return doc, true
}

func resolveRustEdition(doc cargoTOML, dir string, wsEditions map[string]string) string {
	if ed := tomlString(doc.Package.Edition); ed != "" {
		return ed
	}
	if ed := tomlString(doc.Workspace.Package.Edition); ed != "" {
		return ed
	}
	if !isWorkspaceInherit(doc.Package.Edition) {
		return ""
	}
	bestDir := ""
	for wsDir := range wsEditions {
		if !isWithinDir(dir, wsDir) {
			continue
		}
		if bestDir == "" || len(wsDir) > len(bestDir) || (wsDir != dotRoot && bestDir == dotRoot) {
			bestDir = wsDir
		}
	}
	return wsEditions[bestDir]
}

func isWorkspaceInherit(v any) bool {
	m, ok := v.(map[string]any)
	if !ok {
		return false
	}
	ws, ok := m["workspace"].(bool)
	return ok && ws
}

func resolveRustToolchain(idx *repo.Index, dir string, configs map[string]string) string {
	for _, candidate := range []string{dir, dotRoot} {
		rel := joinRel(candidate, "rust-toolchain.toml")
		if !idx.HasFile(rel) {
			continue
		}
		if candidate == dir {
			configs["rust-toolchain"] = rel
		}
		if ch := readRustToolchainChannel(idx, rel); ch != "" {
			return ch
		}
		if candidate == dotRoot {
			break
		}
	}
	return readSimpleVersionFile(idx, joinRel(dir, "rust-toolchain"))
}

func readRustToolchainChannel(idx *repo.Index, rel string) string {
	data, err := idx.ReadFileLimited(rel, defaultReadLimit)
	if err != nil {
		return ""
	}
	var tc rustToolchainTOML
	if err := toml.Unmarshal(data, &tc); err != nil {
		return ""
	}
	return strings.TrimSpace(tc.Toolchain.Channel)
}

func formatRustVersion(toolchain, edition string) string {
	switch {
	case toolchain != "" && edition != "":
		return toolchain + " (edition " + edition + ")"
	case toolchain != "":
		return toolchain
	case edition != "":
		return "edition " + edition
	default:
		return ""
	}
}

func rustKnownCrates() map[string]struct{} {
	return map[string]struct{}{
		"tokio":        {},
		"axum":         {},
		"actix-web":    {},
		"clap":         {},
		"serde":        {},
		"sqlx":         {},
		"wasm-bindgen": {},
	}
}

func matchRustCrates(doc cargoTOML) []string {
	known := rustKnownCrates()
	found := make(map[string]struct{})
	depMaps := []map[string]any{
		doc.Dependencies,
		doc.DevDependencies,
		doc.BuildDependencies,
		doc.Workspace.Dependencies,
	}
	for _, deps := range depMaps {
		for name, raw := range deps {
			if _, ok := known[name]; ok {
				found[name] = struct{}{}
			}
			if pkg := cargoRenamedPackage(raw); pkg != "" {
				if _, ok := known[pkg]; ok {
					found[pkg] = struct{}{}
				}
			}
		}
	}
	return sortedKeys(found)
}

func cargoRenamedPackage(raw any) string {
	m, ok := raw.(map[string]any)
	if !ok {
		return ""
	}
	return tomlString(m["package"])
}

func rustToolSpecs(dir string) []ToolSpec {
	exts := []string{".rs"}
	req := []string{"rust"}
	return []ToolSpec{
		{
			Name:        "cargo-fmt",
			Phase:       profile.PhaseFormat,
			Language:    "rust",
			Command:     "cargo",
			CheckArgs:   []string{"fmt", "--check"},
			FixArgs:     []string{"fmt"},
			ChangedMode: ChangedNone,
			Extensions:  exts,
			LockGroup:   "cargo",
			Timeout:     time.Minute,
			Dir:         dir,
			RequiredBy:  req,
		},
		{
			Name:        "cargo-clippy",
			Phase:       profile.PhaseLint,
			Language:    "rust",
			Command:     "cargo",
			CheckArgs:   []string{"clippy", "--all-targets", "--message-format=json"},
			ChangedMode: ChangedNone,
			Extensions:  exts,
			LockGroup:   "cargo",
			Timeout:     3 * time.Minute,
			ParserName:  "cargo-clippy",
			Dir:         dir,
			RequiredBy:  req,
		},
		{
			Name:        "cargo-check",
			Phase:       profile.PhaseTypecheck,
			Language:    "rust",
			Command:     "cargo",
			CheckArgs:   []string{"check", "--all-targets"},
			ChangedMode: ChangedNone,
			Extensions:  exts,
			LockGroup:   "cargo",
			Timeout:     3 * time.Minute,
			Dir:         dir,
			RequiredBy:  req,
		},
		{
			Name:        "cargo-test",
			Phase:       profile.PhaseTest,
			Language:    "rust",
			Command:     "cargo",
			CheckArgs:   []string{"test"},
			ChangedMode: ChangedNone,
			Extensions:  exts,
			LockGroup:   "cargo",
			Timeout:     5 * time.Minute,
			ParserName:  "cargo-test",
			Dir:         dir,
			RequiredBy:  req,
		},
	}
}
