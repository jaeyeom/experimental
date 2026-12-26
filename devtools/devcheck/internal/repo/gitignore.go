package repo

import (
	"fmt"
	"io/fs"
	"os"
	"path"
	"path/filepath"
	"strings"

	"github.com/bmatcuk/doublestar/v4"
)

type ignoreRule struct {
	pattern string
	negate  bool
	dirOnly bool
	anchor  bool
}

type ignoreMatcher struct {
	rules []ignoreRule
}

func defaultIgnoreDirs() []string {
	return []string{
		".git",
		"node_modules",
		"vendor",
		".venv",
		"bazel-*",
		"target",
		"dist",
		"build",
		"__pycache__",
		".pytest_cache",
		".mypy_cache",
		".ruff_cache",
		".tox",
	}
}

func loadIgnoreMatcher(root string) *ignoreMatcher {
	data, err := os.ReadFile(filepath.Join(root, ".gitignore"))
	if err != nil {
		return &ignoreMatcher{}
	}
	return parseGitignore(string(data))
}

func parseGitignore(content string) *ignoreMatcher {
	var rules []ignoreRule
	for _, raw := range strings.Split(content, "\n") {
		rule, ok := parseGitignoreLine(raw)
		if ok {
			rules = append(rules, rule)
		}
	}
	return &ignoreMatcher{rules: rules}
}

func parseGitignoreLine(raw string) (ignoreRule, bool) {
	line := strings.TrimRight(raw, "\r")
	if line == "" || strings.HasPrefix(line, "#") {
		return ignoreRule{}, false
	}

	var rule ignoreRule
	if strings.HasPrefix(line, "!") {
		rule.negate = true
		line = line[1:]
	} else if strings.HasPrefix(line, `\#`) || strings.HasPrefix(line, `\!`) {
		line = line[1:]
	}
	if line == "" {
		return ignoreRule{}, false
	}

	if strings.HasSuffix(line, "/") {
		rule.dirOnly = true
		line = strings.TrimRight(line, "/")
	}
	if strings.HasPrefix(line, "/") {
		rule.anchor = true
		line = strings.TrimLeft(line, "/")
	} else if strings.Contains(line, "/") {
		rule.anchor = true
	}
	if line == "" {
		return ignoreRule{}, false
	}

	rule.pattern = line
	return rule, true
}

func (m *ignoreMatcher) isIgnored(relPath string, isDir bool) bool {
	relPath = cleanSlash(relPath)
	if isDefaultIgnored(relPath) {
		return true
	}
	ignored := false
	for _, rule := range m.rules {
		if rule.dirOnly && !isDir {
			continue
		}
		if matchRule(rule, relPath) {
			ignored = !rule.negate
		}
	}
	return ignored
}

func isDefaultIgnored(relPath string) bool {
	base := path.Base(relPath)
	for _, pat := range defaultIgnoreDirs() {
		if matched, err := doublestar.Match(pat, base); err == nil && matched {
			return true
		}
	}
	return false
}

func matchRule(rule ignoreRule, relPath string) bool {
	if rule.anchor {
		matched, err := doublestar.Match(rule.pattern, relPath)
		return err == nil && matched
	}
	base := path.Base(relPath)
	if matched, err := doublestar.Match(rule.pattern, base); err == nil && matched {
		return true
	}
	matched, err := doublestar.Match("**/"+rule.pattern, relPath)
	return err == nil && matched
}

type userIgnoreRule struct {
	pattern string
	anchor  bool
}

func parseUserIgnoreRules(patterns []string) []userIgnoreRule {
	if len(patterns) == 0 {
		return nil
	}
	rules := make([]userIgnoreRule, 0, len(patterns))
	for _, raw := range patterns {
		pat := strings.TrimSpace(filepath.ToSlash(raw))
		if pat == "" {
			continue
		}
		pat = strings.TrimPrefix(pat, "./")
		pat = strings.TrimRight(pat, "/")
		anchor := false
		if strings.HasPrefix(pat, "/") {
			anchor = true
			pat = strings.TrimLeft(pat, "/")
		} else if strings.Contains(pat, "/") {
			anchor = true
		}
		if pat == "" {
			continue
		}
		rules = append(rules, userIgnoreRule{pattern: pat, anchor: anchor})
	}
	return rules
}

func filterIgnoredFiles(files []string, rules []userIgnoreRule) []string {
	if len(rules) == 0 || len(files) == 0 {
		return files
	}
	out := make([]string, 0, len(files))
	for _, f := range files {
		if matchesUserIgnore(rules, cleanSlash(f)) {
			continue
		}
		out = append(out, f)
	}
	return out
}

func matchesUserIgnore(rules []userIgnoreRule, relPath string) bool {
	if len(rules) == 0 {
		return false
	}
	for _, rule := range rules {
		if matchUserIgnoreWithAncestors(rule, relPath) {
			return true
		}
	}
	return false
}

func matchUserIgnoreWithAncestors(rule userIgnoreRule, relPath string) bool {
	r := ignoreRule{pattern: rule.pattern, anchor: rule.anchor}
	if matchRule(r, relPath) {
		return true
	}
	for dir := path.Dir(relPath); dir != "." && dir != ""; dir = path.Dir(dir) {
		if matchRule(r, dir) {
			return true
		}
	}
	return false
}

func walkRepoFiles(root string, extraIgnore []userIgnoreRule) ([]string, error) {
	matcher := loadIgnoreMatcher(root)
	var files []string
	err := filepath.WalkDir(root, func(absPath string, d fs.DirEntry, err error) error {
		if err != nil {
			return err
		}
		if absPath == root {
			return nil
		}
		rel, relErr := filepath.Rel(root, absPath)
		if relErr != nil {
			return fmt.Errorf("relative path for %s: %w", absPath, relErr)
		}
		relSlash := cleanSlash(rel)
		if d.Type()&fs.ModeSymlink != 0 {
			return nil
		}
		if matcher.isIgnored(relSlash, d.IsDir()) || matchesUserIgnore(extraIgnore, relSlash) {
			if d.IsDir() {
				return filepath.SkipDir
			}
			return nil
		}
		if d.IsDir() {
			return nil
		}
		files = append(files, relSlash)
		return nil
	})
	if err != nil {
		return nil, fmt.Errorf("walk repository %s: %w", root, err)
	}
	return files, nil
}
