package diskreclaim

import (
	"context"
	"path/filepath"
	"strings"
)

// ProcessLister returns argv slices for running processes.
type ProcessLister func(ctx context.Context) ([][]string, error)

// HasBazelProcessForOutputBase reports whether any running process command line
// references the given output base via --output_base=<path> or --output_base <path>.
func HasBazelProcessForOutputBase(processes [][]string, outputBase string) bool {
	targets := normalizedVariants(outputBase)
	for _, argv := range processes {
		if argvUsesOutputBase(argv, targets) {
			return true
		}
	}
	return false
}

func argvUsesOutputBase(argv []string, targets map[string]bool) bool {
	for i := 0; i < len(argv); i++ {
		arg := argv[i]
		if val, ok := strings.CutPrefix(arg, "--output_base="); ok {
			if matchesAnyVariant(val, targets) {
				return true
			}
			continue
		}
		if arg == "--output_base" && i+1 < len(argv) {
			if matchesAnyVariant(argv[i+1], targets) {
				return true
			}
			i++
		}
	}
	return false
}

func matchesAnyVariant(candidate string, targets map[string]bool) bool {
	if candidate == "" {
		return false
	}
	for variant := range normalizedVariants(candidate) {
		if targets[variant] {
			return true
		}
	}
	return false
}

func normalizedVariants(p string) map[string]bool {
	clean := filepath.Clean(p)
	variants := map[string]bool{clean: true}
	if resolved, err := filepath.EvalSymlinks(clean); err == nil {
		variants[filepath.Clean(resolved)] = true
	}
	return variants
}
