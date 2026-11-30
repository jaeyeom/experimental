package tui

import (
	"context"
	"strings"
	"testing"

	tea "github.com/charmbracelet/bubbletea"

	"github.com/jaeyeom/experimental/devtools/memstore"
)

type fakeBackend struct {
	policy  memstore.Policy
	pending []memstore.TriageItem
}

func (f *fakeBackend) Policy() memstore.Policy { return f.policy }
func (f *fakeBackend) ListTriage(context.Context, memstore.TriageFilter) ([]memstore.TriageItem, error) {
	return f.pending, nil
}

func (f *fakeBackend) ApproveTriage(context.Context, string, string, memstore.ApproveTriageOptions, memstore.Actor) error {
	return nil
}

func (f *fakeBackend) RejectTriage(context.Context, string, string, memstore.Actor) error {
	return nil
}

func (f *fakeBackend) ListEntities(context.Context, memstore.EntityFilter, memstore.Actor) ([]memstore.EntityListItem, error) {
	return nil, nil
}

func (f *fakeBackend) GetEntity(context.Context, string, string, memstore.Actor) (memstore.EntityView, error) {
	return memstore.EntityView{}, nil
}

func (f *fakeBackend) ListEvents(context.Context, memstore.EventFilter, memstore.Actor) ([]memstore.EpisodicEvent, error) {
	return nil, nil
}

func (f *fakeBackend) Search(context.Context, memstore.SearchQuery) ([]memstore.SearchHit, error) {
	return nil, nil
}

func newTestModel(t *testing.T) Model {
	t.Helper()
	cfg := memstore.Config{Profiles: map[string]memstore.ProfileConfig{
		"admin": {
			Vaults: []string{"work", "personal"}, Compartments: []string{"general"},
			MaxSensitivity: "normal", Capabilities: []memstore.Capability{"read"},
		},
	}}
	pol, err := memstore.ResolveProfile(cfg, "admin")
	if err != nil {
		t.Fatalf("ResolveProfile: %v", err)
	}
	fb := &fakeBackend{policy: pol, pending: []memstore.TriageItem{{ID: "a"}, {ID: "b"}}}
	return NewModel(fb, Options{})
}

func press(m Model, k string) (Model, tea.Cmd) {
	msg := tea.KeyMsg{Type: tea.KeyRunes, Runes: []rune(k)}
	switch k {
	case "tab":
		msg = tea.KeyMsg{Type: tea.KeyTab}
	case "ctrl+c":
		msg = tea.KeyMsg{Type: tea.KeyCtrlC}
	}
	next, cmd := m.Update(msg)
	return next.(Model), cmd
}

func TestInitLoadsPendingCountAndHeader(t *testing.T) {
	m := newTestModel(t)
	next, _ := m.Update(m.Init()())
	view := next.(Model).View()
	for _, want := range []string{"profile admin", "personal,work", "[1] Triage (2)", "[2] Browse"} {
		if !strings.Contains(view, want) {
			t.Errorf("view missing %q:\n%s", want, view)
		}
	}
}

func TestTabSwitching(t *testing.T) {
	m := newTestModel(t)
	m, _ = press(m, "2")
	if m.tab != TabBrowse {
		t.Fatalf("after 2: tab = %v", m.tab)
	}
	m, _ = press(m, "1")
	if m.tab != TabTriage {
		t.Fatalf("after 1: tab = %v", m.tab)
	}
	m, _ = press(m, "tab")
	if m.tab != TabBrowse {
		t.Fatalf("after tab: tab = %v", m.tab)
	}
	m, _ = press(m, "tab")
	if m.tab != TabTriage {
		t.Fatalf("tab should wrap, got %v", m.tab)
	}
}

func TestInitialTab(t *testing.T) {
	m := NewModel(newTestModel(t).backend, Options{Tab: TabBrowse})
	if m.tab != TabBrowse {
		t.Fatalf("tab = %v", m.tab)
	}
}

func TestHelpToggle(t *testing.T) {
	m := newTestModel(t)
	m, _ = press(m, "?")
	if !strings.Contains(m.View(), "quit") {
		t.Errorf("help not shown:\n%s", m.View())
	}
	m, _ = press(m, "?")
	if m.showHelp {
		t.Error("help should be hidden")
	}
}

func TestQuit(t *testing.T) {
	for _, k := range []string{"q", "ctrl+c"} {
		_, cmd := press(newTestModel(t), k)
		if cmd == nil {
			t.Fatalf("%s: no command", k)
		}
		if _, ok := cmd().(tea.QuitMsg); !ok {
			t.Errorf("%s: want QuitMsg", k)
		}
	}
}

func TestResize(t *testing.T) {
	for _, sz := range []struct{ w, h int }{{80, 24}, {120, 35}} {
		next, _ := newTestModel(t).Update(tea.WindowSizeMsg{Width: sz.w, Height: sz.h})
		m := next.(Model)
		if m.width != sz.w || m.height != sz.h {
			t.Fatalf("size = %dx%d", m.width, m.height)
		}
		lines := strings.Split(m.View(), "\n")
		if len(lines) > sz.h {
			t.Errorf("%dx%d: view has %d lines", sz.w, sz.h, len(lines))
		}
		for _, l := range lines {
			if w := len([]rune(l)); w > sz.w {
				t.Errorf("%dx%d: line too wide (%d)", sz.w, sz.h, w)
			}
		}
	}
}
