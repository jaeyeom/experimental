package tui

import (
	"context"
	"errors"
	"strings"
	"testing"

	tea "github.com/charmbracelet/bubbletea"

	"github.com/jaeyeom/experimental/devtools/memstore"
)

type approveCall struct {
	vault, id string
	opts      memstore.ApproveTriageOptions
}

// recBackend serves items by status and records approvals and rejections.
type recBackend struct {
	*fakeBackend
	items     []memstore.TriageItem
	approvals []approveCall
	rejected  []string
	failID    string
}

func (r *recBackend) ListTriage(_ context.Context, f memstore.TriageFilter) ([]memstore.TriageItem, error) {
	var out []memstore.TriageItem
	for _, it := range r.items {
		if f.Status == "" || it.Status == f.Status {
			out = append(out, it)
		}
	}
	return out, nil
}

func (r *recBackend) ApproveTriage(_ context.Context, vault, id string, opts memstore.ApproveTriageOptions, _ memstore.Actor) error {
	if id == r.failID {
		return errors.New("forbidden: policy denied")
	}
	r.approvals = append(r.approvals, approveCall{vault, id, opts})
	r.markResolved(id, memstore.TriageStatusApproved)
	return nil
}

func (r *recBackend) RejectTriage(_ context.Context, _, id string, _ memstore.Actor) error {
	r.rejected = append(r.rejected, id)
	r.markResolved(id, memstore.TriageStatusRejected)
	return nil
}

func (r *recBackend) markResolved(id, status string) {
	for i := range r.items {
		if r.items[i].ID == id {
			r.items[i].Status = status
		}
	}
}

func newTriageTestModel(t *testing.T) (Model, *recBackend) {
	t.Helper()
	base := newTestModel(t).backend.(*fakeBackend)
	payload := `{"Entity":{"Kind":"person","Slug":"carol","Title":"Carol","Aliases":["C"]},` +
		`"Facts":[{"Key":"email","ValueJSON":"\"c@x\"","ValueType":"string"}],` +
		`"NoteBlocks":[{"Heading":"Intro","BodyMD":"hello body","SortOrder":1}],` +
		`"Events":[{"Channel":"mail","Summary":"met Carol"}]}`
	rb := &recBackend{fakeBackend: base, items: []memstore.TriageItem{
		{ID: "t1", Vault: "work", Source: "aside_import", ProposedCompartment: "general", ProposedSensitivity: "normal", Status: "pending", PayloadJSON: payload},
		{ID: "t2", Vault: "work", Source: "md_external_edit", ProposedCompartment: "general", ProposedSensitivity: "normal", Status: "pending", PayloadJSON: `{}`},
		{ID: "t3", Vault: "personal", Source: "aside_import", ProposedCompartment: "general", ProposedSensitivity: "normal", Status: "pending", PayloadJSON: `{}`},
		{ID: "t4", Vault: "work", Source: "x", ProposedCompartment: "general", ProposedSensitivity: "normal", Status: "approved", PayloadJSON: `{}`},
	}}
	m := NewModel(rb, Options{})
	return settle(m, m.Init()), rb
}

// settle feeds cmd's message back into the model, following follow-up commands.
func settle(m Model, cmd tea.Cmd) Model {
	for cmd != nil {
		next, c := m.Update(cmd())
		m, cmd = next.(Model), c
	}
	return m
}

// key sends k and runs any resulting commands to completion.
func key2(m Model, k string) Model {
	m, cmd := press(m, k)
	return settle(m, cmd)
}

func TestTriageListAndPreview(t *testing.T) {
	m, _ := newTriageTestModel(t)
	m.width, m.height = 140, 40
	m.triage.resize(140, 40)
	m.triage.renderDetail()
	view := m.View()
	for _, want := range []string{"t1", "t3", "[work:general/normal]", "Carol", "email", "Intro", "hello body", "met Carol", "[1] Triage (3)"} {
		if !strings.Contains(view, want) {
			t.Errorf("view missing %q:\n%s", want, view)
		}
	}
	if strings.Contains(view, "t4") {
		t.Error("approved item shown in pending view")
	}
}

func TestTriageStatusFilter(t *testing.T) {
	m, _ := newTriageTestModel(t)
	m = key2(m, "A")
	if got := m.triage.visible(); len(got) != 1 || got[0].ID != "t4" {
		t.Fatalf("approved = %+v", got)
	}
	m = key2(m, "0")
	if got := len(m.triage.visible()); got != 4 {
		t.Fatalf("all = %d", got)
	}
	m = key2(m, "p")
	if got := len(m.triage.visible()); got != 3 {
		t.Fatalf("pending = %d", got)
	}
}

func TestTriageTextFilter(t *testing.T) {
	m, _ := newTriageTestModel(t)
	m = key2(m, "/")
	for _, r := range "personal" {
		m = key2(m, string(r))
	}
	if got := m.triage.visible(); len(got) != 1 || got[0].ID != "t3" {
		t.Fatalf("filtered = %+v", got)
	}
	if m.triage.filtering != true {
		t.Fatal("should still be filtering")
	}
	m, _ = press(m, "q") // typed into the filter, not quit
	if m.triage.filter != "personalq" {
		t.Fatalf("filter = %q", m.triage.filter)
	}
	next, _ := m.Update(tea.KeyMsg{Type: tea.KeyEsc})
	m = next.(Model)
	if m.triage.filter != "" || m.triage.filtering || len(m.triage.visible()) != 3 {
		t.Fatalf("esc did not clear filter: %+v", m.triage.filter)
	}
}

func TestTriageApproveCurrent(t *testing.T) {
	m, rb := newTriageTestModel(t)
	m = key2(m, "a")
	if len(rb.approvals) != 1 || rb.approvals[0].id != "t1" {
		t.Fatalf("approvals = %+v", rb.approvals)
	}
	want := memstore.ApproveTriageOptions{TargetVault: "work", Compartment: "general", Sensitivity: "normal"}
	if rb.approvals[0].opts != want {
		t.Fatalf("opts = %+v", rb.approvals[0].opts)
	}
	if m.triage.toast != "approved 1 item(s)" {
		t.Errorf("toast = %q", m.triage.toast)
	}
	if len(m.triage.visible()) != 2 || m.pendingCount != 2 {
		t.Errorf("visible = %d, pending = %d", len(m.triage.visible()), m.pendingCount)
	}
}

func TestTriageCrossVaultReclassify(t *testing.T) {
	m, rb := newTriageTestModel(t)
	m = key2(m, "v") // work -> next in [personal work] wraps to personal
	m = key2(m, "s") // normal is the max, so it wraps to public
	m = key2(m, "c")
	if got := m.triage.effective(m.triage.visible()[0]); got.vault != "personal" || got.sensitivity != "public" {
		t.Fatalf("effective = %+v", got)
	}
	m = key2(m, "a")
	if len(rb.approvals) != 1 {
		t.Fatalf("approvals = %+v", rb.approvals)
	}
	got := rb.approvals[0]
	if got.vault != "work" || got.opts.TargetVault != "personal" || got.opts.Sensitivity != "public" {
		t.Fatalf("approval = %+v", got)
	}
}

func TestTriageBulkApproveAndReject(t *testing.T) {
	m, rb := newTriageTestModel(t)
	m = key2(m, "V")
	if len(m.triage.selected) != 3 {
		t.Fatalf("selected = %d", len(m.triage.selected))
	}
	m = key2(m, "V")
	if len(m.triage.selected) != 0 {
		t.Fatalf("V should toggle off, selected = %d", len(m.triage.selected))
	}
	m = key2(m, " ")
	m = key2(m, "j")
	m = key2(m, " ")
	m = key2(m, "a")
	if len(rb.approvals) != 2 || m.triage.toast != "approved 2 item(s)" {
		t.Fatalf("approvals = %+v toast = %q", rb.approvals, m.triage.toast)
	}
	if len(m.triage.selected) != 0 {
		t.Error("selection not cleared")
	}
	m = key2(m, "r")
	if len(rb.rejected) != 1 || rb.rejected[0] != "t3" || m.triage.toast != "rejected 1 item(s)" {
		t.Fatalf("rejected = %v toast = %q", rb.rejected, m.triage.toast)
	}
	if m.pendingCount != 0 {
		t.Errorf("pending = %d", m.pendingCount)
	}
}

func TestTriageApproveErrorShownNotFatal(t *testing.T) {
	m, rb := newTriageTestModel(t)
	rb.failID = "t1"
	m = key2(m, "a")
	if !strings.Contains(m.View(), "policy denied") {
		t.Errorf("error not shown:\n%s", m.View())
	}
	if len(rb.approvals) != 0 || len(m.triage.visible()) != 3 {
		t.Errorf("unexpected state: %+v", rb.approvals)
	}
}

func TestTriageNavigation(t *testing.T) {
	m, _ := newTriageTestModel(t)
	m = key2(m, "G")
	if m.triage.cursor != 2 {
		t.Fatalf("G cursor = %d", m.triage.cursor)
	}
	m = key2(m, "j")
	if m.triage.cursor != 2 {
		t.Fatalf("cursor passed end: %d", m.triage.cursor)
	}
	m = key2(m, "g")
	m = key2(m, "k")
	if m.triage.cursor != 0 {
		t.Fatalf("cursor = %d", m.triage.cursor)
	}
}
