package diskreclaim

import (
	"os"
	"path/filepath"
	"runtime"
	"strings"
	"testing"
)

func TestDiskreclaimReadmeCoversContract(t *testing.T) {
	doc := readDiskreclaimReadme(t)
	for _, want := range []string{
		"go install ./devtools/diskreclaim/cmd/diskreclaim",
		"diskreclaim run --dry-run",
		"diskreclaim status",
		"diskreclaim watch",
		"would remove",
		"DisallowUnknownFields",
		"Exit code ~0~",
		"Exit code ~1~",
		"check_commands",
		"rule=growth-alarm",
		"systemctl --user enable --now diskreclaim.timer",
		"diskreclaim-watch.service",
		"DO_NOT_BUILD_HERE",
		"bazel --output_base=<path> clean --expunge",
	} {
		// Allow "unknown TOML keys" wording in README without literal Go method name.
		if want == "DisallowUnknownFields" {
			if !strings.Contains(doc, "Unknown TOML keys") {
				t.Errorf("README lacks unknown TOML key documentation")
			}
			continue
		}
		if !strings.Contains(doc, want) {
			t.Errorf("README lacks %q", want)
		}
	}
}

func readDiskreclaimReadme(t *testing.T) string {
	t.Helper()
	var candidates []string
	if _, file, _, ok := runtime.Caller(0); ok {
		candidates = append(candidates, filepath.Join(filepath.Dir(file), "README.org"))
	}
	if src := os.Getenv("TEST_SRCDIR"); src != "" {
		ws := os.Getenv("TEST_WORKSPACE")
		if ws == "" {
			ws = "_main"
		}
		candidates = append(candidates, filepath.Join(src, ws, "devtools", "diskreclaim", "README.org"))
	}
	for _, path := range candidates {
		body, err := os.ReadFile(path)
		if err != nil {
			continue
		}
		return string(body)
	}
	t.Fatal("README.org not found")
	return ""
}
