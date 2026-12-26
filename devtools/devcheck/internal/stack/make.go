package stack

import (
	"path"
	"regexp"
	"strings"
	"time"

	"github.com/bmatcuk/doublestar/v4"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/repo"
)

var (
	makeTargetRe  = regexp.MustCompile(`^([A-Za-z0-9_./-]+(?:\s+[A-Za-z0-9_./-]+)*)\s*:(.*)$`)
	makeIncludeRe = regexp.MustCompile(`^\s*(?:[-s]?include)\s+(.+)$`)
)

type makePlugin struct{}

func (makePlugin) Name() string { return "make" }

func (makePlugin) Detect(idx *repo.Index, _ ToolProber) (Detection, error) {
	var makefiles []string
	for _, name := range []string{"Makefile", "makefile", "GNUmakefile"} {
		makefiles = append(makefiles, idx.FilesByBase(name)...)
	}
	if len(makefiles) == 0 {
		return Detection{}, nil
	}

	var det Detection
	seenDirs := make(map[string]struct{})
	for _, mf := range uniqueSorted(makefiles) {
		dir := dirOf(mf)
		if _, ok := seenDirs[dir]; ok {
			continue
		}
		seenDirs[dir] = struct{}{}

		targets := parseMakefileRecursive(idx, mf, dir)
		det.BuildSystems = append(det.BuildSystems, profile.BuildSystemInfo{
			Name:    "make",
			Kind:    "make",
			Root:    dir,
			Targets: targets,
			Configs: map[string]string{"makefile": mf},
		})
		det.Tools = append(det.Tools, makeToolSpecs(dir, targets)...)
	}
	return det, nil
}

func parseMakefileRecursive(idx *repo.Index, entryFile, rootDir string) []profile.Task {
	visited := make(map[string]struct{})
	var tasks []profile.Task
	seenTargets := make(map[string]struct{})

	var visit func(relFile string)
	visit = func(relFile string) {
		if _, ok := visited[relFile]; ok {
			return
		}
		visited[relFile] = struct{}{}

		data, err := idx.ReadFileLimited(relFile, defaultReadLimit)
		if err != nil {
			return
		}
		parsed, includes := parseMakefileContent(string(data), relFile, rootDir)
		for _, task := range parsed {
			if _, ok := seenTargets[task.Name]; ok {
				continue
			}
			seenTargets[task.Name] = struct{}{}
			tasks = append(tasks, task)
		}
		for _, inc := range resolveMakeIncludes(idx, dirOf(relFile), includes) {
			visit(inc)
		}
	}

	visit(entryFile)
	return tasks
}

func parseMakefileContent(content, sourceFile, rootDir string) ([]profile.Task, []string) {
	var tasks []profile.Task
	var includes []string
	var pendingDoc string

	for _, raw := range strings.Split(content, "\n") {
		line := strings.TrimRight(raw, "\r")
		trimmed := strings.TrimSpace(line)
		if trimmed == "" {
			pendingDoc = ""
			continue
		}
		if after, ok := strings.CutPrefix(trimmed, "##"); ok {
			pendingDoc = strings.TrimSpace(after)
			continue
		}
		if strings.HasPrefix(line, "\t") || strings.HasPrefix(trimmed, "#") {
			continue
		}
		if incMatch := makeIncludeRe.FindStringSubmatch(line); len(incMatch) == 2 {
			includes = append(includes, strings.Fields(incMatch[1])...)
			pendingDoc = ""
			continue
		}
		if parsed := parseMakeTargetLine(line, sourceFile, rootDir, pendingDoc); len(parsed) > 0 {
			tasks = append(tasks, parsed...)
		}
		pendingDoc = ""
	}
	return tasks, includes
}

func parseMakeTargetLine(line, sourceFile, rootDir, pendingDoc string) []profile.Task {
	match := makeTargetRe.FindStringSubmatch(line)
	if len(match) != 3 {
		return nil
	}
	rhs := match[2]
	// Reject Make variable assignments (:=, ::=) masquerading as targets.
	if strings.HasPrefix(rhs, "=") || strings.HasPrefix(rhs, ":=") {
		return nil
	}

	doc := pendingDoc
	if _, inline, found := strings.Cut(rhs, "##"); found {
		doc = strings.TrimSpace(inline)
	}

	var tasks []profile.Task
	for _, target := range strings.Fields(match[1]) {
		if strings.HasPrefix(target, ".") || strings.ContainsAny(target, "$%") {
			continue
		}
		tasks = append(tasks, profile.Task{
			Name:        target,
			Kind:        classifyMakeTarget(target),
			Runner:      "make",
			Command:     "make",
			Args:        []string{target},
			Dir:         rootDir,
			Description: doc,
			SourceFile:  sourceFile,
		})
	}
	return tasks
}

func resolveMakeIncludes(idx *repo.Index, curDir string, includes []string) []string {
	var resolved []string
	for _, raw := range includes {
		if strings.Contains(raw, "$(") || strings.Contains(raw, "${") {
			continue
		}
		target := path.Clean(joinRel(curDir, raw))
		if strings.ContainsAny(target, "*?[") {
			for _, f := range idx.Files() {
				if matched, err := doublestar.Match(target, f); err == nil && matched {
					resolved = append(resolved, f)
				}
			}
			continue
		}
		if idx.HasFile(target) {
			resolved = append(resolved, target)
		}
	}
	return resolved
}

func classifyMakeTarget(name string) profile.TaskKind {
	return classifyTaskName(name, []taskClassRule{
		{kind: profile.TaskKindFormat, exact: []string{"format", "fmt"}, prefixes: []string{"format-", "fmt-"}},
		{kind: profile.TaskKindLint, exact: []string{"lint"}, prefixes: []string{"lint-"}},
		{kind: profile.TaskKindTypecheck, exact: []string{"typecheck", "type-check", "types"}, prefixes: []string{"typecheck-", "type-check-"}},
		{kind: profile.TaskKindTest, exact: []string{"test"}, prefixes: []string{"test-"}},
		{kind: profile.TaskKindBuild, exact: []string{"build"}, prefixes: []string{"build-"}},
		{kind: profile.TaskKindGenerate, exact: []string{"generate", "gen", "codegen"}, prefixes: []string{"generate-", "gen-"}},
		{kind: profile.TaskKindCheck, exact: []string{"check", "verify", "ci"}, prefixes: []string{"check-"}},
	})
}

func makeToolSpecs(dir string, targets []profile.Task) []ToolSpec {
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
		tools = append(tools, ToolSpec{
			Name:        "make-" + t.Name,
			Phase:       phase,
			Command:     "make",
			CheckArgs:   []string{t.Name},
			ChangedMode: ChangedNone,
			LockGroup:   "make",
			Timeout:     timeout,
			Dir:         dir,
			RequiredBy:  []string{"make"},
		})
	}
	return tools
}

func taskKindToPhase(kind profile.TaskKind) (profile.Phase, bool) {
	switch kind {
	case profile.TaskKindFormat:
		return profile.PhaseFormat, true
	case profile.TaskKindLint:
		return profile.PhaseLint, true
	case profile.TaskKindTypecheck:
		return profile.PhaseTypecheck, true
	case profile.TaskKindTest:
		return profile.PhaseTest, true
	default:
		return "", false
	}
}
