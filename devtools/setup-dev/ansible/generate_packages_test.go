package main

import (
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"reflect"
	"runtime"
	"sort"
	"strings"
	"testing"

	"gopkg.in/yaml.v3"
)

// withTempDir creates a temporary directory, chdirs into it for the duration
// of the test, and restores the original working directory afterwards.
func withTempDir(t *testing.T) string {
	t.Helper()
	dir := t.TempDir()
	orig, err := os.Getwd()
	if err != nil {
		t.Fatalf("Getwd: %v", err)
	}
	if err := os.Chdir(dir); err != nil {
		t.Fatalf("Chdir: %v", err)
	}
	t.Cleanup(func() {
		if err := os.Chdir(orig); err != nil {
			t.Errorf("restore cwd: %v", err)
		}
	})
	return dir
}

func writeFile(t *testing.T, path, content string) {
	t.Helper()
	if err := os.MkdirAll(filepath.Dir(path), 0o755); err != nil {
		t.Fatalf("MkdirAll: %v", err)
	}
	if err := os.WriteFile(path, []byte(content), 0o600); err != nil {
		t.Fatalf("WriteFile %s: %v", path, err)
	}
}

func TestGetPlaybookImports(t *testing.T) {
	withTempDir(t)
	writeFile(t, "parent.yml", `---
- import_playbook: child.yml
- import_playbook: other.yml  # trailing comment
# - import_playbook: commented.yml
- name: Some play
  hosts: all
`)
	writeFile(t, "child.yml", "---\n")
	writeFile(t, "other.yml", "---\n")

	got, err := getPlaybookImports("parent")
	if err != nil {
		t.Fatalf("getPlaybookImports: %v", err)
	}
	want := []string{"child", "other"}
	if len(got) != len(want) {
		t.Fatalf("getPlaybookImports() = %v, want %v", got, want)
	}
	for i := range want {
		if got[i] != want[i] {
			t.Errorf("getPlaybookImports()[%d] = %q, want %q", i, got[i], want[i])
		}
	}
}

func TestGetPlaybookTaskIncludes(t *testing.T) {
	withTempDir(t)
	writeFile(t, "play.yml", `---
- name: demo
  hosts: all
  tasks:
    - name: include something
      ansible.builtin.include_tasks: tasks/github-release-info.yml
    # ansible.builtin.include_tasks: tasks/ignored.yml
    - name: another
      include_tasks: tasks/other.yml  # comment
`)

	got, err := getPlaybookTaskIncludes("play.yml")
	if err != nil {
		t.Fatalf("getPlaybookTaskIncludes: %v", err)
	}
	want := []string{"tasks/github-release-info.yml", "tasks/other.yml"}
	if len(got) != len(want) {
		t.Fatalf("getPlaybookTaskIncludes() = %v, want %v", got, want)
	}
	for i := range want {
		if got[i] != want[i] {
			t.Errorf("got[%d] = %q, want %q", i, got[i], want[i])
		}
	}
}

func TestGetAllDependencies(t *testing.T) {
	withTempDir(t)
	// a -> b -> c, a -> d; cycle b -> a should be ignored via visited.
	writeFile(t, "a.yml", "- import_playbook: b.yml\n- import_playbook: d.yml\n")
	writeFile(t, "b.yml", "- import_playbook: c.yml\n- import_playbook: a.yml\n")
	writeFile(t, "c.yml", "---\n")
	writeFile(t, "d.yml", "---\n")

	got, err := getAllDependencies("a", map[string]bool{})
	if err != nil {
		t.Fatalf("getAllDependencies: %v", err)
	}
	seen := make(map[string]bool)
	for _, d := range got {
		seen[d] = true
	}
	// Direct and transitive deps must appear. Through the b->a cycle, "a" may
	// also appear as a listed import of b; the important property is that
	// the cycle does not recurse forever (test would hang/stack overflow).
	for _, want := range []string{"b", "c", "d"} {
		if !seen[want] {
			t.Errorf("missing dependency %q in %v", want, got)
		}
	}
}

func TestGetAllYmlFiles(t *testing.T) {
	withTempDir(t)
	writeFile(t, "alpha.yml", "---\n")
	writeFile(t, "beta.yml", "---\n")
	writeFile(t, "subdir/nested.yml", "---\n") // should be ignored (contains /)
	writeFile(t, "notes.txt", "nope")

	got, err := getAllYmlFiles()
	if err != nil {
		t.Fatalf("getAllYmlFiles: %v", err)
	}
	if len(got) != 2 || got[0] != "alpha" || got[1] != "beta" {
		t.Errorf("getAllYmlFiles() = %v, want [alpha beta]", got)
	}
}

func TestReadManualContent(t *testing.T) {
	withTempDir(t)

	t.Run("missing file returns default", func(t *testing.T) {
		got, err := readManualContent("BUILD.bazel")
		if err != nil {
			t.Fatalf("readManualContent: %v", err)
		}
		if got != defaultManualContent {
			t.Errorf("expected defaultManualContent for missing file")
		}
	})

	t.Run("reads content before marker", func(t *testing.T) {
		writeFile(t, "BUILD.bazel", `load(":x.bzl", "x")

# GENERATED ANSIBLE TESTS - DO NOT EDIT BELOW THIS LINE
sh_test(name = "foo")
`)
		got, err := readManualContent("BUILD.bazel")
		if err != nil {
			t.Fatalf("readManualContent: %v", err)
		}
		want := "load(\":x.bzl\", \"x\")\n\n"
		if got != want {
			t.Errorf("readManualContent() = %q, want %q", got, want)
		}
	})

	t.Run("no marker returns default", func(t *testing.T) {
		writeFile(t, "BUILD.bazel", "just some content\n")
		got, err := readManualContent("BUILD.bazel")
		if err != nil {
			t.Fatalf("readManualContent: %v", err)
		}
		if got != defaultManualContent {
			t.Errorf("expected defaultManualContent when marker missing")
		}
	})
}

func TestGenerateTestRule(t *testing.T) {
	withTempDir(t)
	writeFile(t, "root.yml", `- import_playbook: dep.yml
- name: play
  hosts: all
  tasks:
    - ansible.builtin.include_tasks: tasks/helper.yml
`)
	writeFile(t, "dep.yml", "---\n")
	writeFile(t, "tasks/helper.yml", "---\n")

	got, err := generateTestRule("root")
	if err != nil {
		t.Fatalf("generateTestRule: %v", err)
	}
	for _, want := range []string{
		`name = "root_syntax_test"`,
		`args = ["root.yml"]`,
		`"root.yml"`,
		`"dep.yml"`,
		`"tasks/helper.yml"`,
		`"ansible"`,
		`"local"`,
	} {
		if !strings.Contains(got, want) {
			t.Errorf("generateTestRule missing %q\n%s", want, got)
		}
	}
}

func TestWriteGPGKeySetup(t *testing.T) {
	t.Run("base64 embedded key", func(t *testing.T) {
		var sb strings.Builder
		writeGPGKeySetup(&sb, &AptRepoInstallMethod{
			GPGKeyBase64: "QUJDRA==",
			GPGKeyPath:   "/etc/apt/trusted.gpg.d/tool.gpg",
		})
		got := sb.String()
		for _, want := range []string{
			"base64 -d << 'GPGKEY'",
			"QUJDRA==",
			"GPGKEY",
			"/etc/apt/trusted.gpg.d/tool.gpg",
		} {
			if !strings.Contains(got, want) {
				t.Errorf("missing %q in:\n%s", want, got)
			}
		}
		if strings.Contains(got, "curl") {
			t.Errorf("should not curl when base64 is set:\n%s", got)
		}
	})

	t.Run("curl download", func(t *testing.T) {
		var sb strings.Builder
		writeGPGKeySetup(&sb, &AptRepoInstallMethod{
			GPGKeyURL:  "https://example.com/key.gpg",
			GPGKeyPath: "/etc/apt/trusted.gpg.d/tool.gpg",
		})
		got := sb.String()
		want := "curl -fsSL 'https://example.com/key.gpg' | gpg --dearmor -o /etc/apt/trusted.gpg.d/tool.gpg\n"
		if got != want {
			t.Errorf("writeGPGKeySetup() = %q, want %q", got, want)
		}
	})
}

func TestGenerateQubesTemplatevmScript(t *testing.T) {
	withTempDir(t)

	pkgs := []AptPackageInfo{
		{PackageName: "curl", SourceType: AptSourceNone},
		{PackageName: "emacs", SourceType: AptSourcePPA, PPA: "ppa:ubuntuhandbook1/emacs"},
		{PackageName: "ripgrep", SourceType: AptSourceBackports},
		{
			PackageName: "gcloud-cli",
			SourceType:  AptSourceAptRepo,
			AptRepo: &AptRepoInstallMethod{
				Name:           "gcloud-cli",
				GPGKeyURL:      "https://example.com/key.gpg",
				GPGKeyPath:     "/etc/apt/trusted.gpg.d/google.gpg",
				RepoURL:        "https://packages.example.com/apt",
				RepoComponents: "main",
				Codename:       "stable",
				Arch:           "amd64",
			},
		},
	}

	if err := generateQubesTemplatevmScript("minimal", pkgs); err != nil {
		t.Fatalf("generateQubesTemplatevmScript: %v", err)
	}

	content, err := os.ReadFile("qubes-templatevm-minimal.sh")
	if err != nil {
		t.Fatalf("ReadFile: %v", err)
	}
	got := string(content)
	for _, want := range []string{
		"#!/bin/bash",
		"set -euo pipefail",
		"backports",
		"add-apt-repository -y ppa:ubuntuhandbook1/emacs",
		"curl -fsSL 'https://example.com/key.gpg'",
		"arch=amd64",
		"apt-get update",
		"apt-get install -y",
		"curl",
		"emacs",
		"ripgrep",
		"gcloud-cli",
	} {
		if !strings.Contains(got, want) {
			t.Errorf("missing %q in script:\n%s", want, got)
		}
	}
}

func TestValidatePlatformNames(t *testing.T) {
	// All current package data should use valid platform constants.
	if err := validatePlatformNames(); err != nil {
		t.Errorf("validatePlatformNames() = %v", err)
	}
}

func TestGetGeneratedRuleNames(t *testing.T) {
	names := getGeneratedRuleNames()
	if len(names) == 0 {
		t.Fatal("expected non-empty generated rule names")
	}
	// Sorted
	for i := 1; i < len(names); i++ {
		if names[i] < names[i-1] {
			t.Errorf("not sorted: %q before %q", names[i-1], names[i])
		}
	}
	// Spot-check known generated packages/tools.
	seen := make(map[string]bool, len(names))
	for _, n := range names {
		seen[n] = true
	}
	for _, want := range []string{"curl", "git", "gopls"} {
		if !seen[want] {
			// gopls might be named differently; only require common packages.
			if want == "curl" || want == "git" {
				t.Errorf("expected generated rule %q", want)
			}
		}
	}
}

func ansiblePlaybookDir(t *testing.T) string {
	t.Helper()
	var candidates []string
	_, file, _, ok := runtime.Caller(0)
	if ok {
		candidates = append(candidates, filepath.Dir(file))
	}
	candidates = append(candidates, ".")
	if srcdir := os.Getenv("TEST_SRCDIR"); srcdir != "" {
		ws := os.Getenv("TEST_WORKSPACE")
		if ws == "" {
			ws = "_main"
		}
		candidates = append(candidates, filepath.Join(srcdir, ws, "devtools/setup-dev/ansible"))
	}
	for _, dir := range candidates {
		if _, err := os.Stat(filepath.Join(dir, "setup-cicd.yml")); err != nil {
			continue
		}
		abs, err := filepath.Abs(dir)
		if err != nil {
			t.Fatal(err)
		}
		return abs
	}
	t.Fatal("setup-cicd.yml not found")
	return ""
}

func chdirAnsiblePlaybookDir(t *testing.T) {
	t.Helper()
	orig, err := os.Getwd()
	if err != nil {
		t.Fatal(err)
	}
	if err := os.Chdir(ansiblePlaybookDir(t)); err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() {
		if err := os.Chdir(orig); err != nil {
			t.Errorf("restore cwd: %v", err)
		}
	})
}

func TestJSProfilesDefaultToOxlintOxfmt(t *testing.T) {
	chdirAnsiblePlaybookDir(t)

	imports, err := getPlaybookImports("profile-cloudflare-dev")
	if err != nil {
		t.Fatalf("getPlaybookImports: %v", err)
	}
	got := make(map[string]bool, len(imports))
	for _, imp := range imports {
		got[imp] = true
	}
	for _, want := range []string{"oxlint", "oxfmt"} {
		if !got[want] {
			t.Errorf("profile-cloudflare-dev.yml missing import %s.yml; got %v", want, imports)
		}
	}
	for _, old := range []string{"eslint", "prettier", "biome"} {
		if got[old] {
			t.Errorf("profile-cloudflare-dev.yml imports %s.yml; JS default is oxlint+oxfmt", old)
		}
	}
}

func TestCloudflareProfileImportsCfAndWrangler(t *testing.T) {
	chdirAnsiblePlaybookDir(t)

	imports, err := getPlaybookImports("profile-cloudflare-dev")
	if err != nil {
		t.Fatalf("getPlaybookImports: %v", err)
	}
	got := make(map[string]bool, len(imports))
	for _, imp := range imports {
		got[imp] = true
	}
	for _, want := range []string{"cf", "wrangler", "setup-wrangler"} {
		if !got[want] {
			t.Errorf("profile-cloudflare-dev.yml missing import %s.yml; got %v", want, imports)
		}
	}
}

func TestCICDIncludesAllJSLintFormatTools(t *testing.T) {
	chdirAnsiblePlaybookDir(t)

	imports, err := getPlaybookImports("setup-cicd")
	if err != nil {
		t.Fatalf("getPlaybookImports: %v", err)
	}
	got := make(map[string]bool, len(imports))
	for _, imp := range imports {
		got[imp] = true
	}
	for _, want := range []string{"oxlint", "oxfmt", "biome", "eslint", "prettier"} {
		if !got[want] {
			t.Errorf("setup-cicd.yml missing import %s.yml; got %v", want, imports)
		}
	}
}

func TestSetupVibeCodingImportsSetupGrok(t *testing.T) {
	chdirAnsiblePlaybookDir(t)

	imports, err := getPlaybookImports("setup-vibe-coding")
	if err != nil {
		t.Fatalf("getPlaybookImports: %v", err)
	}
	got := make(map[string]bool, len(imports))
	for _, imp := range imports {
		got[imp] = true
	}
	if !got["setup-grok"] {
		t.Errorf("setup-vibe-coding.yml missing import setup-grok.yml; got %v", imports)
	}
	if got["grok"] {
		t.Error("setup-vibe-coding.yml should import setup-grok.yml, not grok.yml directly")
	}
	if !got["aside"] {
		t.Errorf("setup-vibe-coding.yml missing import aside.yml; got %v", imports)
	}
	if !got["opencode"] {
		t.Errorf("setup-vibe-coding.yml missing import opencode.yml; got %v", imports)
	}
}

func TestOpencodeSkippedOnTermuxAndImportedInVibeCoding(t *testing.T) {
	dir := ansiblePlaybookDir(t)
	read := func(name string) string {
		t.Helper()
		content, err := os.ReadFile(filepath.Join(dir, name))
		if err != nil {
			t.Fatal(err)
		}
		return string(content)
	}

	opencode := read("opencode.yml")
	for _, want := range []string{
		"import_playbook: setup-nvm.yml\n  when: " + WhenDebianLike,
		"name: anomalyco/tap",
		"name: opencode-v2",
		"npm install -g @opencode/cli",
	} {
		if !strings.Contains(opencode, want) {
			t.Errorf("opencode.yml missing %q", want)
		}
	}
	if strings.Contains(opencode, "Termux") {
		t.Error("opencode.yml should omit Termux tasks")
	}

	vibe := read("setup-vibe-coding.yml")
	wantVibe := "import_playbook: opencode.yml\n  when: ansible_facts['env']['TERMUX_VERSION'] is not defined"
	if !strings.Contains(vibe, wantVibe) {
		t.Errorf("setup-vibe-coding.yml missing %q", wantVibe)
	}
	if !strings.Contains(vibe, "opencode") {
		t.Error("setup-vibe-coding.yml missing opencode in completion message")
	}
}

func TestHerdrSkippedOnTermux(t *testing.T) {
	dir := ansiblePlaybookDir(t)
	read := func(name string) string {
		t.Helper()
		content, err := os.ReadFile(filepath.Join(dir, name))
		if err != nil {
			t.Fatal(err)
		}
		return string(content)
	}

	setup := read("setup-herdr.yml")
	for _, want := range []string{
		"import_playbook: gather-facts.yml",
		"import_playbook: herdr.yml\n  when: ansible_facts['env']['TERMUX_VERSION'] is not defined",
		"meta: end_play\n      when: ansible_facts['env']['TERMUX_VERSION'] is defined",
		"prefix = \"ctrl+]\"",
		"close_pane = \"\"",
		"previous_agent = \"prefix+up\"",
		"next_agent = \"prefix+down\"",
		"last_pane = \"prefix+;\"",
	} {
		if !strings.Contains(setup, want) {
			t.Errorf("setup-herdr.yml missing %q", want)
		}
	}

	vibe := read("setup-vibe-coding.yml")
	wantVibe := "import_playbook: setup-herdr.yml\n  when: ansible_facts['env']['TERMUX_VERSION'] is not defined"
	if !strings.Contains(vibe, wantVibe) {
		t.Errorf("setup-vibe-coding.yml missing %q", wantVibe)
	}

	prsync := read("prsync.yml")
	wantPrsync := "import_playbook: herdr.yml\n  when: ansible_facts['env']['TERMUX_VERSION'] is not defined"
	if !strings.Contains(prsync, wantPrsync) {
		t.Errorf("prsync.yml missing %q", wantPrsync)
	}
}

func TestHerdrSkillInstall(t *testing.T) {
	dir := ansiblePlaybookDir(t)
	content, err := os.ReadFile(filepath.Join(dir, "setup-herdr.yml"))
	if err != nil {
		t.Fatal(err)
	}
	got := string(content)
	for _, want := range []string{
		"herdr_skill_paths:",
		"{{ ansible_facts['env']['HOME'] }}/.claude/skills/herdr/SKILL.md",
		"ansible.builtin.shell: command -v herdr",
		"cmd: herdr --skill",
		"strip_empty_ends: false",
		"changed_when: false",
		"failed_when: false",
		"Skipping herdr skill install because herdr is not on PATH.",
		"exited {{ herdr_skill_output.rc | default('unknown') }}",
		"printed nothing",
		"path: \"{{ item | dirname }}\"",
		"apply-text",
		"herdr-skill",
		"Skipping herdr skill apply-text because ensure.sh will",
		"not (setup_dev_defer_skill_apply | default(false) | bool)",
		"register: herdr_skill_apply",
		"changed_when: (herdr_skill_apply.stdout | trim) == \"updated\"",
		"loop: \"{{ herdr_skill_paths }}\"",
	} {
		if !strings.Contains(got, want) {
			t.Errorf("setup-herdr.yml missing %q", want)
		}
	}
	if strings.Contains(got, "content: \"{{ herdr_skill_output.stdout }}\"") {
		t.Errorf("setup-herdr.yml still copies unreviewed herdr --skill stdout")
	}
	if strings.Contains(got, "changed_when: (stdout | trim) == \"updated\"") {
		t.Errorf("setup-herdr.yml still evaluates changed_when against bare stdout")
	}
}

func TestHerdrAgyManifestOverride(t *testing.T) {
	dir := ansiblePlaybookDir(t)
	content, err := os.ReadFile(filepath.Join(dir, "setup-herdr.yml"))
	if err != nil {
		t.Fatal(err)
	}
	got := string(content)

	for _, want := range []string{
		`dest: "{{ herdr_config_dir }}/agent-detection/agy.toml"`,
		"register: herdr_agy_manifest",
		"ansible.builtin.command: herdr server reload-agent-manifests",
		"when: herdr_agy_manifest is changed",
		"background-task rows",
		"2-line",
	} {
		if !strings.Contains(got, want) {
			t.Errorf("setup-herdr.yml missing %q", want)
		}
	}

	wantRuleRegions := map[string]string{
		"permission_prompt":         "bottom_non_empty_lines(10)",
		"question_prompt":           "bottom_non_empty_lines(10)",
		"trust_prompt":              "bottom_non_empty_lines(15)",
		"dialog_navigate_footer":    "bottom_non_empty_lines(10)",
		"file_access_prompt":        "bottom_non_empty_lines(15)",
		"legacy_permission_prompt":  "whole_recent",
		"esc_cancel_footer_working": "bottom_non_empty_lines(10)",
		"spinner_working":           "bottom_non_empty_lines(16)",
	}
	sections := strings.Split(got, "[[rules]]")[1:]
	if len(sections) == 0 {
		t.Fatal("setup-herdr.yml has no [[rules]] blocks in agy.toml override")
	}
	found := make(map[string]bool, len(wantRuleRegions))
	for _, sec := range sections {
		for ruleID, wantRegion := range wantRuleRegions {
			if strings.Contains(sec, fmt.Sprintf("id = %q", ruleID)) {
				found[ruleID] = true
				wantLine := fmt.Sprintf("region = %q", wantRegion)
				if !strings.Contains(sec, wantLine) {
					t.Errorf("rule %q missing %s in:\n%s", ruleID, wantLine, sec)
				}
			}
		}
	}
	for ruleID := range wantRuleRegions {
		if !found[ruleID] {
			t.Errorf("setup-herdr.yml agy.toml override missing rule %q", ruleID)
		}
	}
}

func TestFactorySkillInstall(t *testing.T) {
	dir := ansiblePlaybookDir(t)
	read := func(name string) string {
		t.Helper()
		content, err := os.ReadFile(filepath.Join(dir, name))
		if err != nil {
			t.Fatal(err)
		}
		return string(content)
	}

	got := read("setup-factory.yml")
	for _, want := range []string{
		"import_playbook: factory.yml",
		"setup_factory_playbook_imported",
		"command: go env GOPATH",
		"GOTOOLCHAIN: local",
		"factory_skill_env_path",
		"ansible.builtin.shell: command -v factory",
		"Skipping factory skill install because factory is not on PATH.",
		"Skipping factory skill install because no supported agents were found.",
		"'no supported agents found' in (factory_skill_dry_run.stderr | default(''))",
		"- factory",
		"- skill",
		"- install",
		"- --agent",
		"- all",
		"- --force",
		"- --dry-run",
		"- status",
		"- --json",
		"tags: [factory_skill]",
	} {
		if !strings.Contains(got, want) {
			t.Errorf("setup-factory.yml missing %q", want)
		}
	}
	if strings.Contains(got, "import_playbook: gather-facts.yml") {
		t.Error("setup-factory.yml must not import gather-facts.yml")
	}
	if strings.Contains(got, "import_playbook: factory.yml\n  when:") {
		t.Error("setup-factory.yml must import factory.yml on every platform")
	}
	for _, unwanted := range []string{
		"verified-run apply-text",
		"apply-text",
		"factory-skill",
		"factory_skill_paths",
		"setup_dev_defer_skill_apply",
		"ansible.builtin.copy",
		"factory.toml",
		"config.toml",
	} {
		if strings.Contains(got, unwanted) {
			t.Errorf("setup-factory.yml must not mention %q", unwanted)
		}
	}

	factory := read("factory.yml")
	for _, want := range []string{
		`command: go list -m -f "{{ '{{' }}.Version {{ '}}' }}" "github.com/chorong-sh/chorong@{{ chorong_ref | default('latest') }}"`,
		"- --installed-module",
		`- "{{ factory_module_path | default('') | trim }}"`,
		"- --target-module",
		"- github.com/chorong-sh/chorong",
		"command: go install github.com/chorong-sh/chorong/factory/cmd/factory@{{ chorong_ref | default('latest') }}",
	} {
		if !strings.Contains(factory, want) {
			t.Errorf("factory.yml missing %q", want)
		}
	}
	if strings.Contains(factory, `"{{ factory_module_path }}@`) {
		t.Error("factory.yml must not query go list -m against stale factory_module_path")
	}
	wantHerdr := "import_playbook: herdr.yml\n  when: ansible_facts['env']['TERMUX_VERSION'] is not defined"
	if !strings.Contains(factory, wantHerdr) {
		t.Errorf("factory.yml missing %q", wantHerdr)
	}
	if strings.Count(factory, "TERMUX_VERSION") != 1 {
		t.Errorf("factory.yml TERMUX_VERSION count = %d, want 1 (herdr import only)", strings.Count(factory, "TERMUX_VERSION"))
	}

	chorong := read("setup-chorong.yml")
	if !strings.Contains(chorong, "\n- import_playbook: setup-factory.yml\n") {
		t.Error("setup-chorong.yml missing unconditional setup-factory import")
	}
	if !strings.Contains(chorong, "factory, slackwatch, decide") {
		t.Error("setup-chorong.yml completion message missing factory")
	}
	vibe := read("setup-vibe-coding.yml")
	if !strings.Contains(vibe, "import_playbook: setup-chorong.yml") {
		t.Error("setup-vibe-coding.yml missing setup-chorong import")
	}
}

func TestSlackwatchSkillInstall(t *testing.T) {
	dir := ansiblePlaybookDir(t)
	read := func(name string) string {
		t.Helper()
		content, err := os.ReadFile(filepath.Join(dir, name))
		if err != nil {
			t.Fatal(err)
		}
		return string(content)
	}

	got := read("setup-slackwatch.yml")
	if !strings.Contains(got, "\n- import_playbook: slackwatch.yml\n\n") {
		t.Error("setup-slackwatch.yml must import slackwatch.yml on every platform")
	}
	for _, want := range []string{
		"setup_slackwatch_playbook_imported",
		"command: go env GOPATH",
		"GOTOOLCHAIN: local",
		"slackwatch_skill_env_path",
		"ansible.builtin.shell: command -v slackwatch",
		"Skipping slackwatch skill install because slackwatch is not on PATH.",
		"Skipping slackwatch skill install because no supported agents were found.",
		"'no supported agents found' in (slackwatch_skill_dry_run.stderr | default(''))",
		"- slackwatch",
		"- skill",
		"- install",
		"- --agent",
		"- all",
		"- --force",
		"- --dry-run",
		"- status",
		"- --json",
		"tags: [slackwatch_skill]",
	} {
		if !strings.Contains(got, want) {
			t.Errorf("setup-slackwatch.yml missing %q", want)
		}
	}
	for _, unwanted := range []string{
		"slackwatch serve",
		"launchctl",
		"systemctl",
		"token",
		"banner",
		"verified-run apply-text",
		"apply-text",
		"slackwatch-skill",
		"slackwatch-triage-skill",
		"slackwatch_skill_paths",
		"slackwatch_triage_skill_paths",
		"setup_dev_defer_skill_apply",
		"ansible.builtin.copy",
	} {
		if strings.Contains(got, unwanted) {
			t.Errorf("setup-slackwatch.yml must not mention %q", unwanted)
		}
	}

	slackwatch := read("slackwatch.yml")
	if !strings.Contains(slackwatch, "command: go install github.com/chorong-sh/chorong/slackwatch/cmd/slackwatch@{{ chorong_ref | default('main') }}") {
		t.Error("slackwatch.yml missing go install of slackwatch/cmd/slackwatch with chorong_ref")
	}

	chorong := read("setup-chorong.yml")
	if !strings.Contains(chorong, "- import_playbook: setup-factory.yml\n- import_playbook: setup-slackwatch.yml\n") {
		t.Error("setup-chorong.yml missing setup-slackwatch import after setup-factory")
	}
	if !strings.Contains(chorong, "factory, slackwatch, decide") {
		t.Error("setup-chorong.yml completion message missing slackwatch")
	}
	vibe := read("setup-vibe-coding.yml")
	if !strings.Contains(vibe, "import_playbook: setup-chorong.yml") {
		t.Error("setup-vibe-coding.yml missing setup-chorong import")
	}
}

func TestDecideSkillInstall(t *testing.T) {
	dir := ansiblePlaybookDir(t)
	read := func(name string) string {
		t.Helper()
		content, err := os.ReadFile(filepath.Join(dir, name))
		if err != nil {
			t.Fatal(err)
		}
		return string(content)
	}

	got := read("setup-decide.yml")
	if !strings.Contains(got, "\n- import_playbook: decide.yml\n\n") {
		t.Error("setup-decide.yml must import decide.yml on every platform")
	}
	for _, want := range []string{
		"setup_decide_playbook_imported",
		"command: go env GOPATH",
		"GOTOOLCHAIN: local",
		"decide_skill_env_path",
		"ansible.builtin.shell: command -v decide",
		"Skipping decide skill install because decide is not on PATH.",
		"Skipping decide skill install because no supported agents were found.",
		"'no supported agents found' in (decide_skill_dry_run.stderr | default(''))",
		"- decide",
		"- skill",
		"- install",
		"- --agent",
		"- all",
		"- --force",
		"- --dry-run",
		"- status",
		"- --json",
		"tags: [decide_skill]",
		"tags: [decide_skill, decide_emacs]",
		"Skipping decide emacs install because decide is not on PATH.",
		"- emacs",
		"decide_emacs_target_path",
		"decide_emacs_stat",
		"decide_emacs_installed",
		"decide_emacs_source",
		"tags: [decide_emacs]",
	} {
		if !strings.Contains(got, want) {
			t.Errorf("setup-decide.yml missing %q", want)
		}
	}
	for _, unwanted := range []string{
		"decide serve",
		"launchctl",
		"systemctl",
		"verified-run apply-text",
		"apply-text",
		"decide-skill",
		"decide_skill_paths",
		"setup_dev_defer_skill_apply",
		"ansible.builtin.copy",
		"devtools/decide/emacs",
	} {
		if strings.Contains(got, unwanted) {
			t.Errorf("setup-decide.yml must not mention %q", unwanted)
		}
	}

	decide := read("decide.yml")
	if !strings.Contains(decide, "command: go install github.com/chorong-sh/chorong/decide/cmd/decide@{{ chorong_ref | default('latest') }}") {
		t.Error("decide.yml missing go install of decide/cmd/decide with chorong_ref")
	}

	chorong := read("setup-chorong.yml")
	if !strings.Contains(chorong, "- import_playbook: setup-slackwatch.yml\n- import_playbook: setup-decide.yml\n") {
		t.Error("setup-chorong.yml missing setup-decide import after setup-slackwatch")
	}
	if !strings.Contains(chorong, "slackwatch, decide, quotapace") {
		t.Error("setup-chorong.yml completion message missing decide")
	}
	vibe := read("setup-vibe-coding.yml")
	if !strings.Contains(vibe, "import_playbook: setup-chorong.yml") {
		t.Error("setup-vibe-coding.yml missing setup-chorong import")
	}
}

func TestLocateDatabaseRefreshIsThrottled(t *testing.T) {
	dir := ansiblePlaybookDir(t)
	content, err := os.ReadFile(filepath.Join(dir, "locate.yml"))
	if err != nil {
		t.Fatal(err)
	}
	got := string(content)
	for _, want := range []string{
		"Check locate database age on non-macOS systems",
		"/var/lib/plocate/plocate.db",
		"/data/data/com.termux/files/usr/var/mlocate/mlocate.db",
		"Ensure locate DB is up-to-date on non-Termux, non-macOS systems",
		"--add-prunepaths",
		"- /mnt",
		"--add-prunefs",
		"- 9p drvfs",
		"locate_updatedb_max_age_seconds | default(7 * 24 * 60 * 60)",
		"Ensure locate DB is up-to-date on Termux",
		"command: updatedb",
		WhenDebianLike,
		WhenTermux,
	} {
		if !strings.Contains(got, want) {
			t.Errorf("locate.yml missing %q", want)
		}
	}
	if strings.Contains(got, "command: updatedb\n      become:") {
		t.Error("locate.yml still runs updatedb unconditionally on every non-macOS play")
	}
}

func TestGoPlaybookInstallsUpstreamToolchainOnDebian(t *testing.T) {
	dir := ansiblePlaybookDir(t)
	content, err := os.ReadFile(filepath.Join(dir, "go.yml"))
	if err != nil {
		t.Fatal(err)
	}
	got := string(content)
	for _, want := range []string{
		"https://go.dev/dl/?mode=json",
		"https://go.dev/dl/{{ go_archive.filename }}",
		"checksum: \"sha256:{{ go_archive.sha256 }}\"",
		"rm -rf /usr/local/go",
		"/usr/local/go/bin",
		"pkg install -y golang",
		"community.general.homebrew:",
	} {
		if !strings.Contains(got, want) {
			t.Errorf("go.yml missing %q", want)
		}
	}
	if strings.Contains(got, "name: golang") {
		t.Error("go.yml still installs apt package golang")
	}
}

func TestDiskwatchPlaybookInstallsRunner(t *testing.T) {
	dir := ansiblePlaybookDir(t)
	content, err := os.ReadFile(filepath.Join(dir, "diskwatch.yml"))
	if err != nil {
		t.Fatal(err)
	}
	got := string(content)
	for _, want := range []string{
		"go install github.com/jaeyeom/experimental/devtools/diskwatch/cmd/diskwatch@{{ experimental_ref | default('main') }}",
		"Type=oneshot",
		"OnUnitActiveSec=5min",
		"StartInterval",
		"<integer>300</integer>",
		"when: diskwatch_config.stat.exists",
		"when: not diskwatch_config.stat.exists",
		"systemctl --user enable --now diskwatch.timer",
		"launchctl bootstrap",
		"Library/Application Support",
		"}}/.config",
		"/diskwatch/config.toml",
		"TERMUX_VERSION",
	} {
		if !strings.Contains(got, want) {
			t.Errorf("diskwatch.yml missing %q", want)
		}
	}
}

func TestSetupGrokOptsOutOfTraining(t *testing.T) {
	dir := ansiblePlaybookDir(t)
	content, err := os.ReadFile(filepath.Join(dir, "setup-grok.yml"))
	if err != nil {
		t.Fatal(err)
	}
	got := string(content)
	for _, want := range []string{
		"import_playbook: grok.yml",
		"codingDataRetentionOptOut",
		"/privacy/coding-data-retention",
		"telemetry = false",
		"trace_upload = false",
	} {
		if !strings.Contains(got, want) {
			t.Errorf("setup-grok.yml missing %q", want)
		}
	}
}

func TestClaudeSandboxFormatsJSWithOxfmt(t *testing.T) {
	dir := ansiblePlaybookDir(t)
	content, err := os.ReadFile(filepath.Join(dir, "setup-claude-sandbox.yml"))
	if err != nil {
		t.Fatal(err)
	}
	got := string(content)
	if !strings.Contains(got, "oxfmt") {
		t.Error("setup-claude-sandbox.yml should format JS/TS/CSS with oxfmt")
	}
	if strings.Contains(got, "prettier") {
		t.Error("setup-claude-sandbox.yml still formats JS with prettier")
	}
}

func TestNoExperimentalModuleUsesLatest(t *testing.T) {
	const (
		expMod     = "github.com/jaeyeom/experimental"
		chorongMod = "github.com/chorong-sh/chorong"
	)

	for _, tool := range platformSpecificTools {
		for platform, method := range tool.platforms {
			g, ok := method.(GoInstallMethod)
			if !ok {
				continue
			}
			pkg, ver, _ := strings.Cut(g.PkgPath, "@")
			isExp := pkg == expMod || strings.HasPrefix(pkg, expMod+"/")
			if isExp {
				if ver == "latest" || ver == "" {
					t.Errorf("%s (%s) PkgPath = %q, must not use @latest", tool.command, platform, g.PkgPath)
				}
				rendered := g.RenderInstallTask(tool.command)
				if strings.Contains(rendered, "@latest") {
					t.Errorf("%s (%s) RenderInstallTask still contains @latest:\n%s", tool.command, platform, rendered)
				}
			}
		}
	}

	dir := ansiblePlaybookDir(t)
	entries, err := os.ReadDir(dir)
	if err != nil {
		t.Fatal(err)
	}
	for _, entry := range entries {
		if entry.IsDir() || !strings.HasSuffix(entry.Name(), ".yml") {
			continue
		}
		raw, err := os.ReadFile(filepath.Join(dir, entry.Name()))
		if err != nil {
			t.Fatal(err)
		}
		text := string(raw)
		for _, migrated := range []string{
			"/devtools/slackwatch",
			"/devtools/gh-nudge/",
			"/devtools/gh-outbox",
		} {
			if strings.Contains(text, expMod+migrated) {
				t.Errorf("%s still references %s, which moved to %s", entry.Name(), expMod+migrated, chorongMod)
			}
		}
		if strings.Contains(text, expMod) {
			for i, line := range strings.Split(text, "\n") {
				if strings.Contains(line, "go install") || strings.Contains(line, "go list") || strings.Contains(line, "hub_client_version") {
					if strings.Contains(line, "@latest") || strings.Contains(line, "default('latest')") {
						t.Errorf("%s:%d uses @latest for an experimental module: %s", entry.Name(), i+1, strings.TrimSpace(line))
					}
				}
			}
			if strings.Contains(text, "go install "+expMod) {
				for _, want := range []string{
					"{{ experimental_ref | default('main') }}",
					"go_version_compare.py",
				} {
					if !strings.Contains(text, want) {
						t.Errorf("%s installs an experimental module without %q", entry.Name(), want)
					}
				}
			}
		}
		if strings.Contains(text, "go install "+chorongMod) {
			ref := chorongVersion
			switch entry.Name() {
			case "gh-pr-review.yml", "slackwatch.yml":
				ref = chorongUnreleasedVersion
			}
			for _, want := range []string{
				"{{ chorong_ref | default('" + ref + "') }}",
				"go_version_compare.py",
			} {
				if !strings.Contains(text, want) {
					t.Errorf("%s installs a chorong module without %q", entry.Name(), want)
				}
			}
		}
		if entry.Name() == "setup-hub-client.yml" {
			for _, want := range []string{
				chorongMod,
				"chorong_ref | default('latest')",
				"go_version_compare.py",
			} {
				if !strings.Contains(text, want) {
					t.Errorf("%s missing %q", entry.Name(), want)
				}
			}
		}
	}

	// Third-party Go tools must keep using @latest.
	for _, thirdParty := range []string{"gopls.yml", "act.yml"} {
		raw, err := os.ReadFile(filepath.Join(dir, thirdParty))
		if err != nil {
			t.Fatal(err)
		}
		if !strings.Contains(string(raw), "@latest") {
			t.Errorf("%s (third-party Go tool) should keep using @latest", thirdParty)
		}
	}
}

func isTruthyNoLog(v any) bool {
	b, ok := v.(bool)
	return ok && b
}

func isFailOrDebugTask(taskMap map[string]any) bool {
	for _, key := range []string{"fail", "ansible.builtin.fail", "debug", "ansible.builtin.debug"} {
		if _, ok := taskMap[key]; ok {
			return true
		}
	}
	return false
}

func stringMentionsCredential(s string, allowTokenHint bool) bool {
	if strings.Contains(s, "Authorization") || strings.Contains(s, "Bearer ") {
		return true
	}
	if !strings.Contains(s, "GITHUB_TOKEN") {
		return false
	}
	if !allowTokenHint {
		return true
	}
	return strings.Contains(s, "lookup(") ||
		strings.Contains(s, "$GITHUB_TOKEN") ||
		strings.Contains(s, "${GITHUB_TOKEN")
}

func valueMentionsCredential(v any, allowTokenHint bool) bool {
	switch x := v.(type) {
	case string:
		return stringMentionsCredential(x, allowTokenHint)
	case []any:
		for _, elem := range x {
			if valueMentionsCredential(elem, allowTokenHint) {
				return true
			}
		}
	case map[string]any:
		for k, val := range x {
			if stringMentionsCredential(k, allowTokenHint) || valueMentionsCredential(val, allowTokenHint) {
				return true
			}
		}
	}
	return false
}

func taskMentionsCredential(taskMap map[string]any) bool {
	allowTokenHint := isFailOrDebugTask(taskMap)
	for k, v := range taskMap {
		switch k {
		case "block", "rescue", "always", "name", "when", "changed_when", "failed_when", "until":
			continue
		}
		if valueMentionsCredential(v, allowTokenHint) {
			return true
		}
	}
	return false
}

func collectUnloggedCredentialTasks(tasks []any, inheritedNoLog bool) []string {
	var violations []string
	for _, item := range tasks {
		taskMap, ok := item.(map[string]any)
		if !ok {
			continue
		}
		taskNoLog := inheritedNoLog || isTruthyNoLog(taskMap["no_log"])
		hasSubtasks := false
		for _, section := range []string{"block", "rescue", "always"} {
			if sub, ok := taskMap[section].([]any); ok {
				hasSubtasks = true
				violations = append(violations, collectUnloggedCredentialTasks(sub, taskNoLog)...)
			}
		}
		if !hasSubtasks && !taskNoLog && taskMentionsCredential(taskMap) {
			name, _ := taskMap["name"].(string)
			if name == "" {
				name = "(unnamed task)"
			}
			violations = append(violations, name)
		}
	}
	return violations
}

func findUnloggedCredentialTasks(yamlContent string) ([]string, error) {
	var doc any
	if err := yaml.Unmarshal([]byte(yamlContent), &doc); err != nil {
		return nil, fmt.Errorf("unmarshal yaml: %w", err)
	}
	if doc == nil {
		return nil, nil
	}
	items, ok := doc.([]any)
	if !ok {
		return nil, nil
	}
	var violations []string
	var topLevelTasks []any
	for _, item := range items {
		m, ok := item.(map[string]any)
		if !ok {
			continue
		}
		isPlay := false
		for _, section := range []string{"pre_tasks", "tasks", "post_tasks", "handlers"} {
			if sub, ok := m[section].([]any); ok {
				isPlay = true
				playNoLog := isTruthyNoLog(m["no_log"])
				violations = append(violations, collectUnloggedCredentialTasks(sub, playNoLog)...)
			}
		}
		if !isPlay {
			if _, hasImport := m["import_playbook"]; !hasImport {
				topLevelTasks = append(topLevelTasks, item)
			}
		}
	}
	violations = append(violations, collectUnloggedCredentialTasks(topLevelTasks, false)...)
	return violations, nil
}

func TestFindUnloggedCredentialTasksDetector(t *testing.T) {
	badPlaybook := `---
- name: Leaky play
  hosts: all
  tasks:
    - name: Leaky uri task
      uri:
        url: https://api.github.com/user
        headers:
          Authorization: "token {{ lookup('env', 'GITHUB_TOKEN') }}"
`
	violations, err := findUnloggedCredentialTasks(badPlaybook)
	if err != nil {
		t.Fatalf("findUnloggedCredentialTasks: %v", err)
	}
	if len(violations) != 1 || violations[0] != "Leaky uri task" {
		t.Fatalf("expected [Leaky uri task], got %v", violations)
	}
}

func TestAllYAMLTasksWithCredentialsSetNoLog(t *testing.T) {
	dir := ansiblePlaybookDir(t)
	var relPaths []string
	err := filepath.WalkDir(dir, func(path string, d fs.DirEntry, walkErr error) error {
		if walkErr != nil {
			return walkErr
		}
		if d.IsDir() || !strings.HasSuffix(d.Name(), ".yml") {
			return nil
		}
		rel, err := filepath.Rel(dir, path)
		if err != nil {
			return fmt.Errorf("rel %s: %w", path, err)
		}
		relPaths = append(relPaths, rel)
		return nil
	})
	if err != nil {
		t.Fatalf("walk %s: %v", dir, err)
	}
	if len(relPaths) == 0 {
		t.Fatal("expected at least one YAML file to be checked")
	}
	for _, rel := range relPaths {
		raw, err := os.ReadFile(filepath.Join(dir, rel))
		if err != nil {
			t.Fatalf("read %s: %v", rel, err)
		}
		violations, err := findUnloggedCredentialTasks(string(raw))
		if err != nil {
			t.Fatalf("parse %s: %v", rel, err)
		}
		for _, v := range violations {
			t.Errorf("%s: task %q mentions Authorization or GITHUB_TOKEN without no_log: true", rel, v)
		}
	}
}

func TestGeneratedReleaseTasksWithCredentialsSetNoLog(t *testing.T) {
	rendered := renderGitHubReleaseInfoTasks(
		"example",
		"https://example.com/releases/latest",
		"example_latest_release",
	)
	violations, err := findUnloggedCredentialTasks(rendered)
	if err != nil {
		t.Fatalf("findUnloggedCredentialTasks: %v", err)
	}
	for _, v := range violations {
		t.Errorf("generated task %q mentions Authorization or GITHUB_TOKEN without no_log: true", v)
	}
}

// devtoolsCommandSkipReasons documents devtools/*/cmd/* binaries that
// intentionally do not have a standalone <name>.yml setup-dev playbook.
var devtoolsCommandSkipReasons = map[string]string{
	"agent-pool":                             "standalone producer-consumer CLI installed via make install, not yet managed by setup-dev",
	"agent-poold":                            "central agent-pool broker daemon run manually on a broker host",
	"agents-md-size":                         "repo-internal linter run via Bazel tests, not installed system-wide",
	"authwatch":                              "standalone OAuth token expiry monitor installed via make install, not yet managed by setup-dev",
	"box-renderer":                           "experimental ASCII-art renderer run via bazel run, not installed by setup-dev",
	"contacts":                               "standalone personal contact store CLI installed via make install, not yet managed by setup-dev",
	"devcheck":                               "standalone repo check runner CLI installed via make install, not yet managed by setup-dev",
	"fork-keeper":                            "run on designated fork-keeper host (scheduled by setup-fork-keeper.yml), installed via make install",
	"gh-outbox":                              "standalone GitHub comment approval gate CLI installed via make install, not yet managed by setup-dev",
	"install-check":                          "standalone issue-watch cron CLI installed via make install, not yet managed by setup-dev",
	"memstore":                               "standalone personal memory store CLI installed via make install, not yet managed by setup-dev",
	"migration-immutability":                 "repo-internal CI linter run via Bazel, not installed system-wide",
	"org-lint-go":                            "experimental Go org-linter, not installed system-wide (org-lint is used instead)",
	"org-lint-parity":                        "manual repo-internal parity test harness (make org-lint-parity), not installed",
	"pkgvar":                                 "repo-internal Go analyzer run via Bazel nogo, not installed system-wide",
	"rename-jira-keys":                       "ad-hoc migration CLI installed via make install, not part of machine setup",
	"secretwatch":                            "systemd journal watcher (Linux-only service) installed via make install, not yet managed by setup-dev",
	"unnecessary-interface-assertion-linter": "repo-internal Go linter run via Bazel, not installed system-wide",
}

func discoverDevtoolsCommands(t *testing.T) []string {
	t.Helper()
	devtoolsDir := filepath.Clean(filepath.Join(ansiblePlaybookDir(t), "..", ".."))
	matches, err := filepath.Glob(filepath.Join(devtoolsDir, "*", "cmd", "*", "main.go"))
	if err != nil {
		t.Fatalf("glob devtools commands: %v", err)
	}
	var commands []string
	for _, match := range matches {
		commands = append(commands, filepath.Base(filepath.Dir(match)))
	}
	sort.Strings(commands)
	return commands
}

func checkDevtoolsCommandCoverage(commands []string, playbooks map[string]bool, skipReasons map[string]string) []string {
	var problems []string
	cmdSet := make(map[string]bool, len(commands))
	sortedCommands := append([]string(nil), commands...)
	sort.Strings(sortedCommands)

	for _, cmd := range sortedCommands {
		cmdSet[cmd] = true
		if playbooks[cmd] {
			continue
		}
		reason, skipped := skipReasons[cmd]
		if !skipped {
			problems = append(problems, fmt.Sprintf("devtools command %q has no playbook (<name>.yml) and is not in devtoolsCommandSkipReasons", cmd))
			continue
		}
		if strings.TrimSpace(reason) == "" {
			problems = append(problems, fmt.Sprintf("devtools command %q has an empty skip reason in devtoolsCommandSkipReasons", cmd))
		}
	}

	skipKeys := make([]string, 0, len(skipReasons))
	for cmd := range skipReasons {
		skipKeys = append(skipKeys, cmd)
	}
	sort.Strings(skipKeys)
	for _, cmd := range skipKeys {
		if !cmdSet[cmd] {
			problems = append(problems, fmt.Sprintf("stale skip entry %q: no matching devtools/*/cmd/* command exists", cmd))
			continue
		}
		if playbooks[cmd] {
			problems = append(problems, fmt.Sprintf("stale skip entry %q: playbook %s.yml already exists", cmd, cmd))
		}
	}

	return problems
}

func TestCheckDevtoolsCommandCoverageErrors(t *testing.T) {
	tests := []struct {
		name        string
		commands    []string
		playbooks   map[string]bool
		skipReasons map[string]string
		want        []string
	}{
		{
			name:        "all covered by playbooks or non-empty skip reasons",
			commands:    []string{"alpha", "beta"},
			playbooks:   map[string]bool{"alpha": true},
			skipReasons: map[string]string{"beta": "repo-internal tool"},
			want:        nil,
		},
		{
			name:        "uncovered command fails",
			commands:    []string{"alpha", "newtool"},
			playbooks:   map[string]bool{"alpha": true},
			skipReasons: map[string]string{},
			want:        []string{`devtools command "newtool" has no playbook (<name>.yml) and is not in devtoolsCommandSkipReasons`},
		},
		{
			name:        "empty skip reason fails",
			commands:    []string{"beta"},
			playbooks:   map[string]bool{},
			skipReasons: map[string]string{"beta": "   "},
			want:        []string{`devtools command "beta" has an empty skip reason in devtoolsCommandSkipReasons`},
		},
		{
			name:        "stale skip entry for missing command fails",
			commands:    []string{"alpha"},
			playbooks:   map[string]bool{"alpha": true},
			skipReasons: map[string]string{"removed": "old tool"},
			want:        []string{`stale skip entry "removed": no matching devtools/*/cmd/* command exists`},
		},
		{
			name:        "stale skip entry for command with playbook fails",
			commands:    []string{"alpha"},
			playbooks:   map[string]bool{"alpha": true},
			skipReasons: map[string]string{"alpha": "now has a playbook"},
			want:        []string{`stale skip entry "alpha": playbook alpha.yml already exists`},
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			got := checkDevtoolsCommandCoverage(tt.commands, tt.playbooks, tt.skipReasons)
			if !reflect.DeepEqual(got, tt.want) {
				t.Errorf("checkDevtoolsCommandCoverage() = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestAllDevtoolsCommandsHavePlaybooks(t *testing.T) {
	chdirAnsiblePlaybookDir(t)

	commands := discoverDevtoolsCommands(t)
	if len(commands) == 0 {
		t.Fatal("discoverDevtoolsCommands returned no commands")
	}

	ymlFiles, err := getAllYmlFiles()
	if err != nil {
		t.Fatalf("getAllYmlFiles: %v", err)
	}
	playbooks := make(map[string]bool, len(ymlFiles))
	for _, yml := range ymlFiles {
		playbooks[yml] = true
	}

	// Ensure every command in packages_data.go also has its generated playbook.
	for _, name := range getGeneratedRuleNames() {
		if !playbooks[name] {
			t.Errorf("generated rule %q is missing %s.yml", name, name)
		}
	}

	for _, problem := range checkDevtoolsCommandCoverage(commands, playbooks, devtoolsCommandSkipReasons) {
		t.Error(problem)
	}
}

func TestSetupVibeCodingImportsQuotapace(t *testing.T) {
	dir := ansiblePlaybookDir(t)
	rawChorong, err := os.ReadFile(filepath.Join(dir, "setup-chorong.yml"))
	if err != nil {
		t.Fatal(err)
	}
	chorong := string(rawChorong)

	wantImport := "import_playbook: quotapace.yml\n  when: ansible_facts['env']['TERMUX_VERSION'] is not defined"
	if !strings.Contains(chorong, wantImport) {
		t.Errorf("setup-chorong.yml missing %q", wantImport)
	}
	if !strings.Contains(chorong, "decide, quotapace") {
		t.Error("setup-chorong.yml completion message missing quotapace")
	}

	rawVibe, err := os.ReadFile(filepath.Join(dir, "setup-vibe-coding.yml"))
	if err != nil {
		t.Fatal(err)
	}
	if !strings.Contains(string(rawVibe), "import_playbook: setup-chorong.yml") {
		t.Error("setup-vibe-coding.yml missing import_playbook: setup-chorong.yml")
	}

	rawPlaybook, err := os.ReadFile(filepath.Join(dir, "quotapace.yml"))
	if err != nil {
		t.Fatal(err)
	}
	playbook := string(rawPlaybook)
	for _, want := range []string{
		`command: go list -m -f "{{ '{{' }}.Version {{ '}}' }}" "github.com/chorong-sh/chorong@{{ chorong_ref | default('latest') }}"`,
		"- github.com/chorong-sh/chorong",
		"command: go install github.com/chorong-sh/chorong/quotapace/cmd/quotapace@{{ chorong_ref | default('latest') }}",
	} {
		if !strings.Contains(playbook, want) {
			t.Errorf("quotapace.yml missing %q", want)
		}
	}
}

func TestSccachePlaybook(t *testing.T) {
	dir := ansiblePlaybookDir(t)
	raw, err := os.ReadFile(filepath.Join(dir, "sccache.yml"))
	if err != nil {
		t.Fatal(err)
	}
	got := string(raw)

	for _, want := range []string{
		"import_playbook: setup-cargo.yml\n  when: " + WhenDebianLike,
		"import_playbook: cargo-install-update.yml\n  when: " + WhenDebianLike,
		"name: sccache",
		"pkg install -y sccache",
		"cargo install --locked sccache",
		"cargo install-update --locked sccache",
	} {
		if !strings.Contains(got, want) {
			t.Errorf("sccache.yml missing %q", want)
		}
	}

	// RUSTC_WRAPPER must stay opt-in: neither sccache.yml nor setup-rust-tools.yml
	// should write rustc-wrapper or export RUSTC_WRAPPER in non-comment lines.
	for _, name := range []string{"sccache.yml", "setup-rust-tools.yml", "setup-cargo.yml"} {
		content, err := os.ReadFile(filepath.Join(dir, name))
		if err != nil {
			t.Fatal(err)
		}
		for i, line := range strings.Split(string(content), "\n") {
			trimmed := strings.TrimSpace(line)
			if strings.HasPrefix(trimmed, "#") {
				continue
			}
			for _, forbidden := range []string{"RUSTC_WRAPPER", "rustc-wrapper", "config.toml"} {
				if strings.Contains(trimmed, forbidden) {
					t.Errorf("%s:%d unexpectedly configures %q; RUSTC_WRAPPER must remain opt-in", name, i+1, forbidden)
				}
			}
		}
	}
}

func TestAllPlaybookAndSetupGroupings(t *testing.T) {
	chdirAnsiblePlaybookDir(t)

	allDeps, err := getAllDependencies("all", map[string]bool{})
	if err != nil {
		t.Fatalf("getAllDependencies(all): %v", err)
	}
	inAll := make(map[string]bool, len(allDeps))
	for _, dep := range allDeps {
		inAll[dep] = true
	}

	for _, want := range []string{
		"setup-agy",
		"setup-kotex",
		"setup-office-tools",
		"setup-pass",
		"setup-chorong",
		"setup-ops-tools",
		"setup-cli-extras",
		"shfmt",
		"gitleaks",
		"goreleaser",
		"cargo-add",
		"cargo-outdated",
		"kotlinc",
		"psql",
		"gemini",
		"graphify",
		"hugo",
		"mkdocs",
		"gws",
		"jira",
		"diskreclaim",
		"diskwatch",
		"healthsnap",
		"repo-sync",
		"cloudflared",
		"kubectl",
		"ag",
		"mediainfo",
		"tuir",
		"viddy",
		"w3m",
		"wget",
		"zip",
	} {
		if !inAll[want] {
			t.Errorf("all.yml missing transitive dependency %q", want)
		}
	}

	for _, optIn := range []string{"setup-godot", "setup-extra-langs", "antigravity"} {
		if inAll[optIn] {
			t.Errorf("all.yml unexpectedly imports opt-in playbook %q", optIn)
		}
	}

	optInGroups := map[string][]string{
		"setup-godot":       {"godot", "gdformat"},
		"setup-extra-langs": {"dart", "mono", "nix", "ucm"},
	}
	for group, wantTools := range optInGroups {
		deps, err := getAllDependencies(group, map[string]bool{})
		if err != nil {
			t.Fatalf("getAllDependencies(%s): %v", group, err)
		}
		depSet := make(map[string]bool, len(deps))
		for _, d := range deps {
			depSet[d] = true
		}
		for _, tool := range wantTools {
			if !depSet[tool] {
				t.Errorf("%s.yml missing dependency %q", group, tool)
			}
		}
	}
}
