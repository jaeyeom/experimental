package tui

import (
	"context"
	"flag"
	"fmt"
	"os"
	"path/filepath"
	"strings"
	"testing"
	"time"

	tea "github.com/charmbracelet/bubbletea"

	"github.com/jaeyeom/experimental/devtools/memstore"
)

func TestMain(m *testing.M) {
	flag.Bool("update", false, "rewrite testdata/*.golden files")
	flag.Parse()
	os.Exit(m.Run())
}

// goldenNow is the fixed timestamp every golden fixture uses.
func goldenNow() time.Time { return time.Date(2026, 6, 1, 12, 0, 0, 0, time.UTC) }

// goldenBackend serves fixed, deterministic data for snapshot rendering.
type goldenBackend struct {
	*fakeBackend
}

func (goldenBackend) ListTriage(_ context.Context, f memstore.TriageFilter) ([]memstore.TriageItem, error) {
	payload := `{"Entity":{"Kind":"person","Slug":"carol","Title":"Carol","Aliases":["C"],"Summary":"new hire"},` +
		`"Facts":[{"Key":"email","ValueJSON":"\"c@x\"","ValueType":"string"}],` +
		`"NoteBlocks":[{"Heading":"Intro","BodyMD":"hello body","SortOrder":1}],` +
		`"Events":[{"Channel":"mail","Summary":"met Carol","OccurredAt":"2026-06-01T12:00:00Z"}]}`
	items := []memstore.TriageItem{
		{ID: "tri_0001", Vault: "work", Source: "aside_import", ProposedCompartment: "general", ProposedSensitivity: "normal", Status: "pending", PayloadJSON: payload, CreatedAt: goldenNow()},
		{ID: "tri_0002", Vault: "work", Source: "md_external_edit", ProposedCompartment: "engineering", ProposedSensitivity: "normal", Status: "pending", PayloadJSON: `{}`, CreatedAt: goldenNow()},
		{ID: "tri_0003", Vault: "personal", Source: "aside_import", ProposedCompartment: "general", ProposedSensitivity: "normal", Status: "pending", PayloadJSON: `{}`, CreatedAt: goldenNow()},
	}
	var out []memstore.TriageItem
	for _, it := range items {
		if f.Status == "" || it.Status == f.Status {
			out = append(out, it)
		}
	}
	return out, nil
}

func goldenEntity() memstore.Entity {
	return memstore.Entity{
		ID: "person:ada", Kind: "person", Slug: "ada", Title: "Ada Lovelace",
		DefaultCompartment: "engineering", Sensitivity: "normal", Summary: "Analytical engine pioneer",
		PinnedL1: true, CreatedAt: goldenNow(), UpdatedAt: goldenNow(),
	}
}

func (goldenBackend) ListEntities(context.Context, memstore.EntityFilter, memstore.Actor) ([]memstore.EntityListItem, error) {
	return []memstore.EntityListItem{{Vault: "work", Entity: goldenEntity(), Aliases: []string{"Countess"}, FactCount: 1, NoteCount: 1, EventCount: 1}}, nil
}

func (goldenBackend) GetEntity(context.Context, string, string, memstore.Actor) (memstore.EntityView, error) {
	return memstore.EntityView{
		Vault: "work", Entity: goldenEntity(), Aliases: []string{"Countess"},
		Facts: []memstore.Fact{{
			ID: "fact_0001", EntityID: "person:ada", Key: "role", ValueJSON: `"Tech Lead"`, ValueType: "string",
			Compartment: "engineering", Sensitivity: "normal", SourceType: "manual", CreatedAt: goldenNow(), UpdatedAt: goldenNow(),
		}},
		NoteBlocks: []memstore.NoteBlock{{
			ID: "note_0001", EntityID: "person:ada", SectionKey: "bio", Heading: "Bio", BodyMD: "Writes analytical algorithms.",
			Compartment: "engineering", Sensitivity: "normal", UpdatedAt: goldenNow(),
		}},
	}, nil
}

func (goldenBackend) ListEvents(context.Context, memstore.EventFilter, memstore.Actor) ([]memstore.EpisodicEvent, error) {
	return []memstore.EpisodicEvent{{
		ID: "evt_0001", Vault: "work", EventDate: "2026-06-01", OccurredAt: goldenNow(), EntityID: "person:ada",
		Compartment: "engineering", Sensitivity: "normal", Channel: "chat", Summary: "Reviewed engine design",
		DetailsMD: "Walked through the analytical engine plan.", Reporter: "test", CreatedAt: goldenNow(),
	}}, nil
}

func (goldenBackend) Search(context.Context, memstore.SearchQuery) ([]memstore.SearchHit, error) {
	return []memstore.SearchHit{{
		Vault: "work", DocID: "person:ada", DocKind: "entity", EntityID: "person:ada",
		Compartment: "engineering", Sensitivity: "normal", Title: "Ada Lovelace", Snippet: "Analytical engine pioneer", Score: 0.8882,
	}}, nil
}

func newGoldenModel(t *testing.T, tab Tab, w, h int) Model {
	t.Helper()
	base := newTestModel(t).backend.(*fakeBackend)
	m := NewModel(goldenBackend{base}, Options{Tab: tab})
	m.width, m.height = w, h
	m.triage.resize(w, h)
	m.browse.resize(w, h)
	m = settle(m, m.Init())
	return settle(m, m.browse.load())
}

// normalizeGolden strips trailing spaces per line so files stay whitespace-clean.
func normalizeGolden(s string) string {
	lines := strings.Split(s, "\n")
	for i, l := range lines {
		lines[i] = strings.TrimRight(l, " ")
	}
	return strings.TrimRight(strings.Join(lines, "\n"), "\n") + "\n"
}

func assertGolden(t *testing.T, name, got string) {
	t.Helper()
	path := filepath.Join("testdata", name+".golden")
	got = normalizeGolden(got)
	if flag.Lookup("update").Value.String() == "true" {
		if err := os.MkdirAll("testdata", 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(path, []byte(got), 0o644); err != nil {
			t.Fatal(err)
		}
		return
	}
	want, err := os.ReadFile(path)
	if err != nil {
		t.Fatalf("read golden (run with -update): %v", err)
	}
	if string(want) != got {
		t.Errorf("%s differs from golden (run with -update to regenerate)\n--- got ---\n%s\n--- want ---\n%s", name, got, want)
	}
}

func TestGolden(t *testing.T) {
	sizes := []struct{ w, h int }{{120, 35}, {80, 24}}
	scenes := []struct {
		name string
		tab  Tab
		play func(Model) Model
	}{
		{"triage_pending", TabTriage, func(m Model) Model { return key2(m, " ") }},
		{"browse_entities", TabBrowse, func(m Model) Model { return m }},
		{"browse_episodic", TabBrowse, func(m Model) Model { return key2(m, "d") }},
		{"browse_search", TabBrowse, func(m Model) Model {
			m = typeText(key2(m, "/"), "ada")
			return key2c(m, tea.KeyMsg{Type: tea.KeyEnter})
		}},
	}
	for _, sc := range scenes {
		for _, sz := range sizes {
			t.Run(fmt.Sprintf("%s_%dx%d", sc.name, sz.w, sz.h), func(t *testing.T) {
				m := sc.play(newGoldenModel(t, sc.tab, sz.w, sz.h))
				m.triage.renderDetail()
				assertGolden(t, fmt.Sprintf("%s_%dx%d", sc.name, sz.w, sz.h), m.View())
			})
		}
	}
}
