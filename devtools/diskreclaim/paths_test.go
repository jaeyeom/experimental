package diskreclaim

import (
	"path/filepath"
	"testing"
)

func TestLocatePathsLinuxDefaults(t *testing.T) {
	paths, err := locatePaths("linux", map[string]string{"HOME": "/home/me"})
	if err != nil {
		t.Fatal(err)
	}
	if want := filepath.Join("/home/me", ".config", "diskreclaim", "config.toml"); paths.ConfigFile != want {
		t.Errorf("ConfigFile = %q, want %q", paths.ConfigFile, want)
	}
	if want := filepath.Join("/home/me", ".local", "state", "diskreclaim", "state.json"); paths.StateFile != want {
		t.Errorf("StateFile = %q, want %q", paths.StateFile, want)
	}
	if want := filepath.Join("/home/me", ".local", "state", "diskreclaim", "diskreclaim.log"); paths.LogFile != want {
		t.Errorf("LogFile = %q, want %q", paths.LogFile, want)
	}
}

func TestLocatePathsDarwinDefaultsAndXDGOverride(t *testing.T) {
	darwinPaths, err := locatePaths("darwin", map[string]string{"HOME": "/Users/me"})
	if err != nil {
		t.Fatal(err)
	}
	wantDir := filepath.Join("/Users/me", "Library", "Application Support", "diskreclaim")
	if darwinPaths.ConfigFile != filepath.Join(wantDir, "config.toml") {
		t.Errorf("darwin ConfigFile = %q", darwinPaths.ConfigFile)
	}
	if darwinPaths.StateFile != filepath.Join(wantDir, "state.json") {
		t.Errorf("darwin StateFile = %q", darwinPaths.StateFile)
	}

	xdgPaths, err := locatePaths("darwin", map[string]string{
		"HOME":            "/Users/me",
		"XDG_CONFIG_HOME": "/xdg/cfg",
		"XDG_STATE_HOME":  "/xdg/state",
	})
	if err != nil {
		t.Fatal(err)
	}
	if want := filepath.Join("/xdg/cfg", "diskreclaim", "config.toml"); xdgPaths.ConfigFile != want {
		t.Errorf("XDG ConfigFile = %q, want %q", xdgPaths.ConfigFile, want)
	}
	if want := filepath.Join("/xdg/state", "diskreclaim", "diskreclaim.log"); xdgPaths.LogFile != want {
		t.Errorf("XDG LogFile = %q, want %q", xdgPaths.LogFile, want)
	}
}

func TestLocatePathsMissingHome(t *testing.T) {
	if _, err := locatePaths("linux", map[string]string{}); err == nil {
		t.Fatal("expected error when HOME is unset")
	}
}
