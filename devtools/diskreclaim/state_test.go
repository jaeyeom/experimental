package diskreclaim

import (
	"path/filepath"
	"testing"
	"time"
)

func TestStateLoadSaveAndUpdate(t *testing.T) {
	statePath := filepath.Join(t.TempDir(), "state", "state.json")
	st, err := LoadState(statePath)
	if err != nil {
		t.Fatal(err)
	}
	if len(st.Samples) != 0 || st.Alarm.Active {
		t.Fatalf("expected empty initial state, got %+v", st)
	}

	now := time.Date(2026, 12, 20, 12, 0, 0, 0, time.UTC)
	updated, err := UpdateState(statePath, func(s *State) error {
		s.Samples = append(s.Samples, DiskSample{Time: now, FreeBytes: 100 << 30})
		s.Alarm.Active = true
		s.PRCache = map[string]PRCacheEntry{
			"k": {State: PRStateFinished, Reason: "merged", CheckedAt: now},
		}
		return nil
	})
	if err != nil {
		t.Fatal(err)
	}
	if !updated.Alarm.Active || len(updated.Samples) != 1 || len(updated.PRCache) != 1 {
		t.Fatalf("unexpected updated state: %+v", updated)
	}

	loaded, err := LoadState(statePath)
	if err != nil {
		t.Fatal(err)
	}
	if !loaded.Alarm.Active || loaded.Samples[0].FreeBytes != 100<<30 || loaded.PRCache["k"].State != PRStateFinished {
		t.Fatalf("unexpected loaded state: %+v", loaded)
	}
}
