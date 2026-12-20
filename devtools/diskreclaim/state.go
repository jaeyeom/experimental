package diskreclaim

import (
	"encoding/json"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"time"

	"github.com/google/renameio/v2"
)

// State persists growth-alarm samples, alarm hysteresis, and cached PR lookups.
type State struct {
	Samples   []DiskSample            `json:"samples,omitempty"`
	Alarm     AlarmState              `json:"alarm"`
	PRCache   map[string]PRCacheEntry `json:"prCache,omitempty"`
	LastRunAt time.Time               `json:"lastRunAt,omitempty"`
	LastFree  uint64                  `json:"lastFree,omitempty"`
	LastTotal uint64                  `json:"lastTotal,omitempty"`
}

// DiskSample is one timestamped free-space reading.
type DiskSample struct {
	Time      time.Time `json:"time"`
	FreeBytes uint64    `json:"freeBytes"`
}

// AlarmState tracks whether the growth alarm has fired and its re-arm progress.
// Active == false means the alarm is armed and ready to notify once.
type AlarmState struct {
	Active              bool      `json:"active"`
	TriggeredAt         time.Time `json:"triggeredAt,omitempty"`
	BelowRearmSince     time.Time `json:"belowRearmSince,omitempty"`
	LastRateBytesPerMin float64   `json:"lastRateBytesPerMin,omitempty"`
	LastNotifyError     string    `json:"lastNotifyError,omitempty"`
}

// PRState summarizes whether a branch's pull requests are finished.
type PRState string

const (
	// PRStateFinished means at least one PR exists and every PR is merged or closed.
	PRStateFinished PRState = "finished"
	// PRStateNotFinished means a PR is open or no PR exists for the branch.
	PRStateNotFinished PRState = "not-finished"
)

// PRCacheEntry stores a cached gh pr list decision.
type PRCacheEntry struct {
	State     PRState   `json:"state"`
	Reason    string    `json:"reason"`
	CheckedAt time.Time `json:"checkedAt"`
}

// LoadState reads state.json. A missing file returns an empty initialized State.
func LoadState(path string) (State, error) {
	data, err := os.ReadFile(path) //nolint:gosec // G304: user's state file path
	if err != nil {
		if errors.Is(err, fs.ErrNotExist) {
			return State{}, nil
		}
		return State{}, fmt.Errorf("read state: %w", err)
	}
	var st State
	if err := json.Unmarshal(data, &st); err != nil {
		return State{}, fmt.Errorf("parse state: %w", err)
	}
	return st, nil
}

// SaveState atomically writes state.json.
func SaveState(path string, st State) error {
	if err := os.MkdirAll(filepath.Dir(path), 0o700); err != nil {
		return fmt.Errorf("create state dir: %w", err)
	}
	data, err := json.MarshalIndent(st, "", "  ")
	if err != nil {
		return fmt.Errorf("encode state: %w", err)
	}
	data = append(data, '\n')
	if err := renameio.WriteFile(path, data, 0o600); err != nil {
		return fmt.Errorf("write state: %w", err)
	}
	return nil
}

// UpdateState serializes a read-modify-write of state.json with an advisory lock
// so concurrent `diskreclaim run` and `diskreclaim watch` processes do not
// clobber each other's samples, alarm transitions, or PR cache entries.
func UpdateState(path string, fn func(*State) error) (State, error) {
	var updated State
	err := withStateLock(path+".lock", func() error {
		st, err := LoadState(path)
		if err != nil {
			return err
		}
		if err := fn(&st); err != nil {
			return err
		}
		if err := SaveState(path, st); err != nil {
			return err
		}
		updated = st
		return nil
	})
	if err != nil {
		return State{}, err
	}
	return updated, nil
}
