package diskreclaim

import (
	"fmt"
	"os"
	"path/filepath"
	"runtime"
	"strings"
)

// Paths holds the default config, state, and log paths for the current user.
type Paths struct {
	ConfigFile string
	StateFile  string
	LogFile    string
}

// LocatePaths resolves config, state, and log paths from env.
// On Linux (or when XDG_CONFIG_HOME/XDG_STATE_HOME are set), config is under
// $XDG_CONFIG_HOME/diskreclaim/config.toml (default ~/.config/...) and state
// and log are under $XDG_STATE_HOME/diskreclaim/ (default ~/.local/state/...).
// On macOS with XDG variables unset, ~/Library/Application Support/diskreclaim
// is used, matching diskwatch.
func LocatePaths(env []string) (Paths, error) {
	return locatePaths(runtime.GOOS, envMap(env))
}

func locatePaths(goos string, env map[string]string) (Paths, error) {
	home := env["HOME"]
	if home == "" {
		return Paths{}, fmt.Errorf("HOME is not set")
	}
	configRoot := env["XDG_CONFIG_HOME"]
	if configRoot == "" {
		if goos == "darwin" {
			configRoot = filepath.Join(home, "Library", "Application Support")
		} else {
			configRoot = filepath.Join(home, ".config")
		}
	}
	stateRoot := env["XDG_STATE_HOME"]
	if stateRoot == "" {
		if goos == "darwin" {
			stateRoot = filepath.Join(home, "Library", "Application Support")
		} else {
			stateRoot = filepath.Join(home, ".local", "state")
		}
	}
	stateDir := filepath.Join(stateRoot, "diskreclaim")
	return Paths{
		ConfigFile: filepath.Join(configRoot, "diskreclaim", "config.toml"),
		StateFile:  filepath.Join(stateDir, "state.json"),
		LogFile:    filepath.Join(stateDir, "diskreclaim.log"),
	}, nil
}

func envMap(env []string) map[string]string {
	out := make(map[string]string, len(env))
	for _, entry := range env {
		k, v, ok := strings.Cut(entry, "=")
		if ok {
			out[k] = v
		}
	}
	return out
}

func expandHome(path, home string) (string, error) {
	if path == "" {
		return "", nil
	}
	if path == "~" {
		if home == "" {
			return "", fmt.Errorf("cannot expand ~ in %q: HOME is not set", path)
		}
		return home, nil
	}
	if strings.HasPrefix(path, "~/") {
		if home == "" {
			return "", fmt.Errorf("cannot expand ~ in %q: HOME is not set", path)
		}
		return filepath.Join(home, path[2:]), nil
	}
	return path, nil
}

// UserEnv returns the current process environment.
func UserEnv() []string {
	return os.Environ()
}
