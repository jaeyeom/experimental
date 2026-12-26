package stack

import (
	"path"
	"regexp"
	"strings"
	"time"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/repo"
)

var bazelNameRe = regexp.MustCompile(`name\s*=\s*["']([^"']+)["']`)

type bazelPlugin struct{}

func (bazelPlugin) Name() string { return "bazel" }

func (bazelPlugin) Detect(idx *repo.Index, prober ToolProber) (Detection, error) {
	rootSet := make(map[string]struct{})
	for _, name := range []string{"MODULE.bazel", "WORKSPACE", "WORKSPACE.bazel"} {
		for _, f := range idx.FilesByBase(name) {
			rootSet[dirOf(f)] = struct{}{}
		}
	}
	if len(rootSet) == 0 {
		return Detection{}, nil
	}

	cmd := selectBazelCommand(prober)
	var det Detection
	for _, dir := range sortedKeys(rootSet) {
		info, tools := buildBazelInfo(idx, dir, cmd)
		det.BuildSystems = append(det.BuildSystems, info)
		det.Tools = append(det.Tools, tools...)
	}
	return det, nil
}

func selectBazelCommand(prober ToolProber) string {
	if _, err := prober.LookPath("bazel"); err == nil {
		return "bazel"
	}
	if _, err := prober.LookPath("bazelisk"); err == nil {
		return "bazelisk"
	}
	return "bazel"
}

func buildBazelInfo(idx *repo.Index, dir, cmd string) (profile.BuildSystemInfo, []ToolSpec) {
	configs := collectBazelConfigs(idx, dir)
	formatLabels := []string{"//tools:format", "//:format"}
	lintLabels := []string{"//tools:lint", "//:lint"}

	var targets []profile.Task
	var tools []ToolSpec

	for _, label := range formatLabels {
		if src, ok := bazelLabelSource(idx, dir, label); ok {
			targets = append(targets, profile.Task{
				Name:       label,
				Kind:       profile.TaskKindFormat,
				Runner:     cmd,
				Command:    cmd,
				Args:       []string{"run", label},
				Dir:        dir,
				SourceFile: src,
			})
			tools = append(tools, ToolSpec{
				Name:        "bazel-format-" + sanitizeLabel(label),
				Phase:       profile.PhaseFormat,
				Command:     cmd,
				CheckArgs:   []string{"run", label},
				FixArgs:     []string{"run", label},
				ChangedMode: ChangedNone,
				LockGroup:   "bazel",
				Timeout:     5 * time.Minute,
				Dir:         dir,
				RequiredBy:  []string{"bazel"},
			})
		}
	}

	for _, label := range lintLabels {
		if src, ok := bazelLabelSource(idx, dir, label); ok {
			targets = append(targets, profile.Task{
				Name:       label,
				Kind:       profile.TaskKindLint,
				Runner:     cmd,
				Command:    cmd,
				Args:       []string{"run", label},
				Dir:        dir,
				SourceFile: src,
			})
			tools = append(tools, ToolSpec{
				Name:        "bazel-lint-" + sanitizeLabel(label),
				Phase:       profile.PhaseLint,
				Command:     cmd,
				CheckArgs:   []string{"run", label},
				ChangedMode: ChangedNone,
				LockGroup:   "bazel",
				Timeout:     5 * time.Minute,
				Dir:         dir,
				RequiredBy:  []string{"bazel"},
			})
		}
	}

	targets = append(targets,
		profile.Task{
			Name:    "//...",
			Kind:    profile.TaskKindBuild,
			Runner:  cmd,
			Command: cmd,
			Args:    []string{"build", "//..."},
			Dir:     dir,
		},
		profile.Task{
			Name:    "//...",
			Kind:    profile.TaskKindTest,
			Runner:  cmd,
			Command: cmd,
			Args:    []string{"test", "//..."},
			Dir:     dir,
		},
	)
	tools = append(tools, ToolSpec{
		Name:        "bazel-test",
		Phase:       profile.PhaseTest,
		Command:     cmd,
		CheckArgs:   []string{"test", "//..."},
		ChangedMode: ChangedBazelPkgs,
		LockGroup:   "bazel",
		Timeout:     10 * time.Minute,
		Dir:         dir,
		RequiredBy:  []string{"bazel"},
	})

	info := profile.BuildSystemInfo{
		Name:    "bazel",
		Kind:    cmd,
		Root:    dir,
		Targets: targets,
		Configs: configs,
	}
	return info, tools
}

func collectBazelConfigs(idx *repo.Index, dir string) map[string]string {
	configs := make(map[string]string)
	if mod := firstMatchingFile(idx, dir, []string{"MODULE.bazel"}); mod != "" {
		configs["module"] = mod
	}
	if ws := firstMatchingFile(idx, dir, []string{"WORKSPACE.bazel", "WORKSPACE"}); ws != "" {
		configs["workspace"] = ws
	}
	if build := firstMatchingFile(idx, dir, []string{"BUILD.bazel", "BUILD"}); build != "" {
		configs["build"] = build
	}
	if len(configs) == 0 {
		return nil
	}
	return configs
}

func bazelLabelSource(idx *repo.Index, rootDir, label string) (string, bool) {
	if !strings.HasPrefix(label, "//") {
		return "", false
	}
	pkg, name, ok := strings.Cut(strings.TrimPrefix(label, "//"), ":")
	if !ok || name == "" {
		return "", false
	}
	pkgDir := rootDir
	if pkg != "" {
		pkgDir = joinRel(rootDir, path.Clean(pkg))
	}
	for _, buildName := range []string{"BUILD.bazel", "BUILD"} {
		rel := joinRel(pkgDir, buildName)
		if !idx.HasFile(rel) {
			continue
		}
		data, err := idx.ReadFileLimited(rel, defaultReadLimit)
		if err != nil {
			continue
		}
		for _, match := range bazelNameRe.FindAllStringSubmatch(string(data), -1) {
			if match[1] == name {
				return rel, true
			}
		}
	}
	return "", false
}

func sanitizeLabel(label string) string {
	r := strings.NewReplacer("//", "", "/", "-", ":", "-")
	return strings.Trim(r.Replace(label), "-")
}
