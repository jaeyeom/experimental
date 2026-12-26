package stack

import (
	"bytes"
	"path"
	"strings"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/repo"
)

type infraPlugin struct{}

func (infraPlugin) Name() string { return "infra" }

func (infraPlugin) Detect(idx *repo.Index, _ ToolProber) (Detection, error) {
	found := make(map[string]struct{})
	for _, f := range idx.Files() {
		tag := classifyInfraFile(idx, f)
		if tag == "" {
			continue
		}
		found[tag+":"+dirOf(f)] = struct{}{}
	}
	if len(found) == 0 {
		return Detection{}, nil
	}
	return Detection{Infra: sortedKeys(found)}, nil
}

func classifyInfraFile(idx *repo.Index, rel string) string {
	base := path.Base(rel)
	lowerBase := strings.ToLower(base)
	ext := strings.ToLower(path.Ext(base))

	if tag := classifyInfraByExactName(lowerBase, ext); tag != "" {
		return tag
	}
	if isKubernetesManifest(idx, rel, ext) {
		return "kubernetes"
	}
	return ""
}

func classifyInfraByExactName(lowerBase, ext string) string {
	switch lowerBase {
	case "ansible.cfg", "playbook.yml", "playbook.yaml", "site.yml", "site.yaml":
		return "ansible"
	case ".terraform.lock.hcl":
		return "terraform"
	case "dockerfile", "containerfile", "docker-compose.yml", "docker-compose.yaml", "compose.yml", "compose.yaml":
		return "docker"
	case "chart.yaml", "chart.yml":
		return "helm"
	case "kustomization.yaml", "kustomization.yml":
		return "kubernetes"
	case "flake.nix", "default.nix", "shell.nix":
		return "nix"
	case "pklproject":
		return "pkl"
	}
	if strings.HasPrefix(lowerBase, "dockerfile.") || strings.HasPrefix(lowerBase, "containerfile.") {
		return "docker"
	}
	switch ext {
	case ".tf":
		return "terraform"
	case ".pkl":
		return "pkl"
	}
	return ""
}

func isKubernetesManifest(idx *repo.Index, rel, ext string) bool {
	if ext != ".yaml" && ext != ".yml" {
		return false
	}
	if !hasKubernetesDirSegment(rel) {
		return false
	}
	data, err := idx.ReadFileLimited(rel, 1024)
	if err != nil {
		return false
	}
	return bytes.Contains(data, []byte("apiVersion:")) && bytes.Contains(data, []byte("kind:"))
}

func hasKubernetesDirSegment(rel string) bool {
	for _, seg := range strings.Split(dirOf(rel), "/") {
		switch strings.ToLower(seg) {
		case "k8s", "kubernetes", "manifests":
			return true
		}
	}
	return false
}
