package tui

import (
	"context"
	"encoding/json"
	"path/filepath"
	"strings"
	"testing"

	tea "github.com/charmbracelet/bubbletea"

	"github.com/jaeyeom/experimental/devtools/memstore"
)

// newBrowseTestModel builds a Model over real temp SQLite vaults, seeded by an
// admin profile and browsed through the restricted "work" profile.
func newBrowseTestModel(t *testing.T) (Model, *memstore.Service) {
	t.Helper()
	ctx := context.Background()
	dir := t.TempDir()
	cfg := memstore.Config{
		Vaults: map[string]memstore.VaultConfig{
			"work":     {Name: "work", Path: filepath.Join(dir, "work.db"), Residency: memstore.ResidencyLocalOnly},
			"personal": {Name: "personal", Path: filepath.Join(dir, "personal.db"), Residency: memstore.ResidencyLocalOnly},
		},
		Profiles: map[string]memstore.ProfileConfig{
			"admin": {
				Name: "admin", Vaults: []string{"work", "personal"},
				Compartments:   []string{"general", "engineering", "finance"},
				MaxSensitivity: memstore.SensitivityRestricted,
				Capabilities:   []memstore.Capability{memstore.CapabilityRead, memstore.CapabilityWrite, memstore.CapabilityWriteEpisodic},
			},
			"work": {
				Name: "work", Vaults: []string{"work"}, Compartments: []string{"engineering"},
				MaxSensitivity: memstore.SensitivityNormal,
				Capabilities:   []memstore.Capability{memstore.CapabilityRead, memstore.CapabilityWrite},
			},
		},
		RetentionDays: memstore.DefaultRetentionDays,
	}
	for _, vc := range cfg.Vaults {
		v, err := memstore.InitVault(vc)
		if err != nil {
			t.Fatalf("InitVault: %v", err)
		}
		_ = v.Close()
	}
	admin, err := memstore.OpenService(cfg, "admin")
	if err != nil {
		t.Fatalf("OpenService admin: %v", err)
	}
	t.Cleanup(func() { _ = admin.Close() })
	actor := memstore.Actor{Caller: "test", Reason: "seed"}
	must := func(_ any, err error) {
		t.Helper()
		if err != nil {
			t.Fatalf("seed: %v", err)
		}
	}
	must(admin.PutEntity(ctx, "work", memstore.EntityInput{Kind: "person", Slug: "alice", Title: "Alice Smith", DefaultCompartment: "engineering", Summary: "platform engineer", Aliases: []string{"Al"}, PinnedL1: true}, actor))
	must(admin.PutEntity(ctx, "work", memstore.EntityInput{Kind: "project", Slug: "apollo", Title: "Apollo", DefaultCompartment: "engineering"}, actor))
	must(admin.PutEntity(ctx, "work", memstore.EntityInput{Kind: "person", Slug: "payroll", Title: "Payroll Zebra", DefaultCompartment: "finance"}, actor))
	must(admin.PutEntity(ctx, "personal", memstore.EntityInput{Kind: "person", Slug: "bob", Title: "Bob Zebra", DefaultCompartment: "general"}, actor))
	must(admin.SetFact(ctx, "work", memstore.FactInput{EntityID: "person:alice", Key: "role", ValueJSON: `"staff zebra"`, SourceType: "manual", Compartment: "engineering"}, actor))
	must(admin.SetFact(ctx, "work", memstore.FactInput{EntityID: "person:alice", Key: "salary", ValueJSON: `"zebra money"`, SourceType: "manual", Compartment: "finance"}, actor))
	must(admin.SetNoteBlock(ctx, "work", memstore.NoteBlockInput{EntityID: "person:alice", SectionKey: "bg", Heading: "Background", BodyMD: "likes graphs", Compartment: "engineering"}, actor))
	must(admin.SetNoteBlock(ctx, "work", memstore.NoteBlockInput{EntityID: "person:alice", SectionKey: "hr", Heading: "HR", BodyMD: "restricted zebra", Compartment: "engineering", Sensitivity: memstore.SensitivityRestricted}, actor))
	must(admin.AddEvent(ctx, "work", memstore.EventInput{EntityID: "person:alice", Summary: "kickoff meeting", DetailsMD: "agenda details", Channel: "meet", Reporter: "t", Compartment: "engineering"}, actor))
	must(admin.AddEvent(ctx, "personal", memstore.EventInput{Summary: "personal zebra event", Reporter: "t", Compartment: "general"}, actor))

	svc, err := memstore.OpenService(cfg, "work")
	if err != nil {
		t.Fatalf("OpenService work: %v", err)
	}
	t.Cleanup(func() { _ = svc.Close() })
	m := NewModel(NewServiceBackend(svc), Options{Tab: TabBrowse, Actor: actor})
	m.width, m.height = 140, 40
	m.browse.resize(140, 40)
	return settle(m, m.browse.load()), admin
}

func typeText(m Model, s string) Model {
	for _, r := range s {
		m = key2(m, string(r))
	}
	return m
}

func TestBrowseEntitiesScopedByProfile(t *testing.T) {
	m, _ := newBrowseTestModel(t)
	if got := len(m.browse.entities); got != 2 {
		t.Fatalf("entities = %d, want 2 (alice, apollo)", got)
	}
	view := m.View()
	for _, want := range []string{"person:alice", "Alice Smith", "platform engineer", "role", "staff zebra", "Background", "likes graphs", "kickoff meeting"} {
		if !strings.Contains(view, want) {
			t.Errorf("view missing %q:\n%s", want, view)
		}
	}
	for _, hidden := range []string{"Bob", "Payroll", "salary", "restricted zebra", "HR"} {
		if strings.Contains(view, hidden) {
			t.Errorf("view leaks %q:\n%s", hidden, view)
		}
	}
	if row := m.browse.row(0); !strings.Contains(row, "[work:engineering/normal] 1/1/1") {
		t.Errorf("row = %q", row)
	}
	if !strings.Contains(view, "*person:alice") {
		t.Errorf("pinned marker missing:\n%s", view)
	}
}

func TestBrowseKindFilterAndNavigation(t *testing.T) {
	m, _ := newBrowseTestModel(t)
	m = key2(m, "t") // all -> person
	if len(m.browse.entities) != 1 || m.browse.entities[0].Entity.Slug != "alice" {
		t.Fatalf("person filter = %+v", m.browse.entities)
	}
	m = key2(m, "t") // company
	if len(m.browse.entities) != 0 {
		t.Fatalf("company filter = %+v", m.browse.entities)
	}
	for range 6 {
		m = key2(m, "t")
	}
	m = key2(m, "t") // wraps to all
	if m.browse.kind != "" || len(m.browse.entities) != 2 {
		t.Fatalf("kind = %q, entities = %d", m.browse.kind, len(m.browse.entities))
	}
	m = key2(m, "j")
	if !strings.Contains(m.View(), "Apollo") || m.browse.cursor != 1 {
		t.Errorf("cursor = %d", m.browse.cursor)
	}
	m = key2(m, "w")
	if m.browse.vault != "work" {
		t.Errorf("vault filter = %q", m.browse.vault)
	}
}

func TestBrowseEpisodic(t *testing.T) {
	m, _ := newBrowseTestModel(t)
	m = key2(m, "d")
	view := m.View()
	for _, want := range []string{"kickoff meeting", "meet", "person:alice", "agenda details"} {
		if !strings.Contains(view, want) {
			t.Errorf("view missing %q:\n%s", want, view)
		}
	}
	if strings.Contains(view, "personal zebra") {
		t.Errorf("personal event leaked:\n%s", view)
	}
}

func TestBrowseSearchScopedAndOpen(t *testing.T) {
	m, _ := newBrowseTestModel(t)
	m = key2(m, "/")
	if !m.browse.typing {
		t.Fatal("not typing")
	}
	m = typeText(m, "zebra")
	m = key2c(m, tea.KeyMsg{Type: tea.KeyEnter})
	if len(m.browse.hits) != 1 || m.browse.hits[0].EntityID != "person:alice" {
		t.Fatalf("hits = %+v (only the permitted fact may match)", m.browse.hits)
	}
	if strings.Contains(m.View(), "Bob") || strings.Contains(m.View(), "Payroll") {
		t.Errorf("search leaks out-of-profile data:\n%s", m.View())
	}
	m = key2c(m, tea.KeyMsg{Type: tea.KeyEnter})
	if view := m.View(); !strings.Contains(view, "Alice Smith") || !strings.Contains(view, "platform engineer") {
		t.Errorf("entity detail not opened:\n%s", view)
	}
}

func TestBrowseSearchTypingDoesNotQuit(t *testing.T) {
	m, _ := newBrowseTestModel(t)
	m = key2(m, "/")
	m = key2(m, "q")
	m = key2(m, "2") // typed, not a tab switch
	if m.browse.query != "q2" || m.tab != TabBrowse {
		t.Fatalf("query = %q tab = %v", m.browse.query, m.tab)
	}
	m = key2c(m, tea.KeyMsg{Type: tea.KeyEsc})
	if m.browse.typing {
		t.Error("esc should stop typing")
	}
}

func TestBrowseRefreshAfterTriageApproval(t *testing.T) {
	m, admin := newBrowseTestModel(t)
	payload, err := json.Marshal(memstore.TriagePayload{
		Entity: &memstore.EntityInput{Kind: "company", Slug: "acme", Title: "Acme Corp", DefaultCompartment: "engineering"},
		Events: []memstore.EventInput{{Summary: "signed acme deal", Reporter: "t", Compartment: "engineering"}},
	})
	if err != nil {
		t.Fatal(err)
	}
	if _, err := admin.EnqueueTriage(context.Background(), "work", memstore.TriageInput{
		Source: "test", ProposedCompartment: "engineering", ProposedSensitivity: memstore.SensitivityNormal, PayloadJSON: string(payload),
	}); err != nil {
		t.Fatalf("EnqueueTriage: %v", err)
	}
	m = key2(m, "1")
	m = settle(m, m.triage.load())
	m = key2(m, "a")
	m = key2(m, "2")
	if !strings.Contains(m.View(), "Acme Corp") {
		t.Errorf("approved entity not shown after tab switch:\n%s", m.View())
	}
	m = key2(m, "d")
	if !strings.Contains(m.View(), "signed acme deal") {
		t.Errorf("approved event not shown:\n%s", m.View())
	}
}

func key2c(m Model, msg tea.KeyMsg) Model {
	next, cmd := m.Update(msg)
	return settle(next.(Model), cmd)
}
