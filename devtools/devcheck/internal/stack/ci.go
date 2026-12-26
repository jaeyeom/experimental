package stack

import (
	"path"
	"strings"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/repo"
	"gopkg.in/yaml.v3"
)

const maxCICommandLen = 100

type ciPlugin struct{}

func (ciPlugin) Name() string { return "ci" }

func (ciPlugin) Detect(idx *repo.Index, _ ToolProber) (Detection, error) {
	var det Detection
	for _, rel := range idx.FilesInDir(".github/workflows") {
		if path.Dir(rel) != ".github/workflows" {
			continue
		}
		ext := strings.ToLower(path.Ext(rel))
		if ext != ".yml" && ext != ".yaml" {
			continue
		}
		det.CI = append(det.CI, parseWorkflow(idx, rel)...)
	}
	return det, nil
}

type ghWorkflowYAML struct {
	Name string `yaml:"name"`
	Jobs map[string]struct {
		Name  string `yaml:"name"`
		Steps []struct {
			Run string `yaml:"run"`
		} `yaml:"steps"`
	} `yaml:"jobs"`
}

func parseWorkflow(idx *repo.Index, rel string) []profile.CIJob {
	data, err := idx.ReadFileLimited(rel, defaultReadLimit)
	if err != nil {
		return nil
	}
	var doc ghWorkflowYAML
	if err := yaml.Unmarshal(data, &doc); err != nil {
		return nil
	}
	wfName := strings.TrimSpace(doc.Name)
	if wfName == "" {
		wfName = strings.TrimSuffix(path.Base(rel), path.Ext(rel))
	}

	var jobs []profile.CIJob
	for _, jobID := range sortedMapKeys(doc.Jobs) {
		job := doc.Jobs[jobID]
		jobName := strings.TrimSpace(job.Name)
		if jobName == "" {
			jobName = jobID
		}
		var cmds []string
		seen := make(map[string]struct{})
		for _, step := range job.Steps {
			for _, cmd := range extractVerificationCommands(step.Run) {
				if _, dup := seen[cmd]; dup {
					continue
				}
				seen[cmd] = struct{}{}
				cmds = append(cmds, cmd)
			}
		}
		jobs = append(jobs, profile.CIJob{
			Workflow: wfName,
			Name:     jobName,
			File:     rel,
			Commands: cmds,
		})
	}
	return jobs
}

func extractVerificationCommands(script string) []string {
	if strings.TrimSpace(script) == "" {
		return nil
	}
	var cmds []string
	for _, line := range joinShellContinuations(script) {
		trimmed := strings.TrimSpace(line)
		if trimmed == "" || strings.HasPrefix(trimmed, "#") {
			continue
		}
		if !isVerificationCommand(trimmed) {
			continue
		}
		cmds = append(cmds, trimCICommand(trimmed))
	}
	return cmds
}

func joinShellContinuations(script string) []string {
	rawLines := strings.Split(script, "\n")
	var out []string
	var buf strings.Builder
	for _, raw := range rawLines {
		line := strings.TrimRight(raw, "\r")
		if after, ok := strings.CutSuffix(strings.TrimRight(line, " \t"), `\`); ok {
			buf.WriteString(strings.TrimSpace(after))
			buf.WriteByte(' ')
			continue
		}
		buf.WriteString(strings.TrimSpace(line))
		out = append(out, strings.TrimSpace(buf.String()))
		buf.Reset()
	}
	if buf.Len() > 0 {
		out = append(out, strings.TrimSpace(buf.String()))
	}
	return out
}

func isVerificationCommand(cmd string) bool {
	if isIgnoredCICommand(cmd) {
		return false
	}
	prefixes := []string{
		"make ", "make\t",
		"bazel ", "bazelisk ",
		"go test", "go vet", "go build", "go run ", "golangci-lint", "gofmt ", "gofumpt ",
		"pytest", "ruff ", "mypy ", "pyright", "ty check", "uv run ", "poetry run ",
		"npm run ", "npm test", "pnpm ", "yarn ", "bun ", "npx ",
		"vitest", "jest", "eslint", "prettier", "biome ", "tsc ", "tsc\t",
		"cargo test", "cargo check", "cargo clippy", "cargo fmt", "cargo build",
		"buf lint", "buf format", "buf breaking",
		"shellcheck", "shfmt ",
		"just ", "task ", "mise run ", "pre-commit ", "lefthook ",
		"semgrep", "gitleaks",
		"ansible-lint", "ansible-playbook", "terraform ", "helm lint", "nix flake check", "nix build", "pkl ",
	}
	if cmd == "make" || cmd == "pytest" || cmd == "tsc" || cmd == "eslint" {
		return true
	}
	for _, p := range prefixes {
		if strings.HasPrefix(cmd, p) {
			return true
		}
	}
	return false
}

func isIgnoredCICommand(cmd string) bool {
	ignored := []string{
		"npm install", "npm ci", "pnpm install", "yarn install", "bun install",
		"cargo fetch", "cargo install", "go install", "go env", "go version",
		"uv sync", "uv pip install", "bazel fetch", "bazel version",
		"echo ", "export ", "set ", "cd ", "mkdir ", "chmod ", "cp ", "mv ", "rm ",
		"curl ", "wget ", "apt-get ", "brew ", "pip install", "git ",
	}
	for _, p := range ignored {
		if strings.HasPrefix(cmd, p) {
			return true
		}
	}
	return false
}

func trimCICommand(cmd string) string {
	collapsed := strings.Join(strings.Fields(cmd), " ")
	if len(collapsed) <= maxCICommandLen {
		return collapsed
	}
	return collapsed[:maxCICommandLen-3] + "..."
}
