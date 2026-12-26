package stack

import (
	"path"
	"strings"
	"time"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/repo"
)

type shellPlugin struct{}

func (shellPlugin) Name() string { return "shell" }

func (shellPlugin) Detect(idx *repo.Index, _ ToolProber) (Detection, error) {
	shellFiles := collectShellFiles(idx)
	if len(shellFiles) == 0 {
		return Detection{}, nil
	}

	det := Detection{}
	var configs map[string]string
	var unitConfigs map[string]string
	if sc := idx.FilesByBase(".shellcheckrc"); len(sc) > 0 {
		configs = map[string]string{"shellcheck": sc[0]}
		if idx.HasFile(".shellcheckrc") {
			unitConfigs = map[string]string{"shellcheck": ".shellcheckrc"}
		}
	}

	det.ConfigFiles = configs
	det.Units = []profile.Unit{
		{
			Path: dotRoot,
			Languages: []profile.LanguageStat{
				{Name: "shell", FileCount: len(shellFiles)},
			},
			Configs: unitConfigs,
		},
	}
	exts := []string{".sh", ".bash", ".zsh"}
	det.Tools = []ToolSpec{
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
			Dir:         dotRoot,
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
			Dir:         dotRoot,
			RequiredBy:  []string{"shell"},
		},
	}
	return det, nil
}

func collectShellFiles(idx *repo.Index) []string {
	var out []string
	skipBase := nonScriptBasenames()
	for _, f := range idx.Files() {
		ext := strings.ToLower(path.Ext(f))
		if ext == ".sh" || ext == ".bash" || ext == ".zsh" {
			out = append(out, f)
			continue
		}
		if ext != "" {
			continue
		}
		if _, skip := skipBase[path.Base(f)]; skip {
			continue
		}
		if hasShellShebang(idx, f) {
			out = append(out, f)
		}
	}
	return out
}

func nonScriptBasenames() map[string]struct{} {
	return map[string]struct{}{
		"AUTHORS":       {},
		"BUILD":         {},
		"CODEOWNERS":    {},
		"COPYING":       {},
		"Containerfile": {},
		"Dockerfile":    {},
		"GNUmakefile":   {},
		"Justfile":      {},
		"LICENSE":       {},
		"Makefile":      {},
		"NOTICE":        {},
		"README":        {},
		"WORKSPACE":     {},
		"justfile":      {},
		"makefile":      {},
	}
}

func hasShellShebang(idx *repo.Index, rel string) bool {
	data, err := idx.ReadFileLimited(rel, 96)
	if err != nil || len(data) < 2 || data[0] != '#' || data[1] != '!' {
		return false
	}
	firstLine, _, _ := strings.Cut(string(data[2:]), "\n")
	fields := strings.Fields(strings.TrimSpace(firstLine))
	if len(fields) == 0 {
		return false
	}
	interp := path.Base(fields[0])
	if interp == "env" && len(fields) > 1 {
		for _, arg := range fields[1:] {
			if strings.HasPrefix(arg, "-") {
				continue
			}
			interp = path.Base(arg)
			break
		}
	}
	switch interp {
	case "sh", "bash", "zsh", "dash", "ksh":
		return true
	default:
		return false
	}
}
