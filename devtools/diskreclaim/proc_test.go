package diskreclaim

import (
	"os"
	"path/filepath"
	"testing"
)

func TestHasBazelProcessForOutputBase(t *testing.T) {
	realDir := t.TempDir()
	linkDir := filepath.Join(t.TempDir(), "link")
	if err := os.Symlink(realDir, linkDir); err != nil {
		t.Fatal(err)
	}

	other := realDir + "-other"
	procs := [][]string{
		{"java", "--output_base=" + other, "bazel"},
		{"bazel", "--output_base", linkDir, "server"},
	}
	if !HasBazelProcessForOutputBase(procs, realDir) {
		t.Fatal("expected symlinked --output_base argument to match realDir")
	}
	if HasBazelProcessForOutputBase([][]string{{"java", "--output_base=" + other}}, realDir) {
		t.Fatal("prefix-similar output base must not match")
	}
	if !HasBazelProcessForOutputBase([][]string{{"java", "--output_base=" + realDir + "/"}}, realDir) {
		t.Fatal("trailing slash should match cleaned path")
	}
}
