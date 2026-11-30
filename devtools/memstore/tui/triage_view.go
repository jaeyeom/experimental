package tui

import (
	"context"
	"fmt"
	"strings"

	"github.com/charmbracelet/bubbles/key"
	"github.com/charmbracelet/bubbles/viewport"
	tea "github.com/charmbracelet/bubbletea"
	"github.com/charmbracelet/lipgloss"

	"github.com/jaeyeom/experimental/devtools/memstore"
)

const numTriageStatuses = 4

// triageStatuses is the order the status filter cycles through. The empty
// string means all statuses.
func triageStatuses() [numTriageStatuses]string {
	return [numTriageStatuses]string{memstore.TriageStatusPending, memstore.TriageStatusApproved, memstore.TriageStatusRejected, ""}
}

// sensitivityLevels lists sensitivities from least to most sensitive.
func sensitivityLevels() [4]memstore.Sensitivity {
	return [4]memstore.Sensitivity{
		memstore.SensitivityPublic, memstore.SensitivityNormal,
		memstore.SensitivityPrivate, memstore.SensitivityRestricted,
	}
}

// override holds unsaved reclassification of a triage item. Empty fields mean
// "keep the staged value".
type override struct {
	vault       string
	compartment string
	sensitivity memstore.Sensitivity
}

type triageLoadedMsg struct {
	status string
	items  []memstore.TriageItem
	err    error
}

type triageActionMsg struct {
	verb string
	n    int
	err  error
}

type existingMsg struct {
	key  string
	view memstore.EntityView
	err  error
}

// triageTab is the state of the Triage tab.
type triageTab struct {
	backend   Backend
	opts      Options
	keys      triageKeys
	styles    styles
	status    int // index into triageStatuses
	items     []memstore.TriageItem
	filter    string
	filtering bool
	cursor    int
	selected  map[string]bool
	overrides map[string]override
	existing  map[string]*memstore.EntityView // nil value means not found
	inflight  map[string]bool
	vp        viewport.Model
	toast     string
	err       error
}

func newTriageTab(backend Backend, opts Options, st styles) *triageTab {
	return &triageTab{
		backend: backend, opts: opts, keys: newTriageKeys(), styles: st,
		selected: map[string]bool{}, overrides: map[string]override{},
		existing: map[string]*memstore.EntityView{}, inflight: map[string]bool{},
		vp: viewport.New(1, 1),
	}
}

func itemKey(it memstore.TriageItem) string { return it.Vault + "/" + it.ID }

func (t *triageTab) statusName() string { return triageStatuses()[t.status] }

func (t *triageTab) load() tea.Cmd {
	status := t.statusName()
	return func() tea.Msg {
		items, err := t.backend.ListTriage(context.Background(), memstore.TriageFilter{
			Vault: t.opts.Vault, Status: status,
		})
		return triageLoadedMsg{status: status, items: items, err: err}
	}
}

// visible returns the items matching the text filter.
func (t *triageTab) visible() []memstore.TriageItem {
	if t.filter == "" {
		return t.items
	}
	needle := strings.ToLower(t.filter)
	var out []memstore.TriageItem
	for _, it := range t.items {
		hay := strings.ToLower(strings.Join([]string{
			it.ID, it.TargetEntityID, it.Source, it.Vault, it.ProposedCompartment,
		}, "\n"))
		if strings.Contains(hay, needle) {
			out = append(out, it)
		}
	}
	return out
}

func (t *triageTab) current() (memstore.TriageItem, bool) {
	vis := t.visible()
	if t.cursor < 0 || t.cursor >= len(vis) {
		return memstore.TriageItem{}, false
	}
	return vis[t.cursor], true
}

// effective returns the vault, compartment and sensitivity an item would be
// approved with.
func (t *triageTab) effective(it memstore.TriageItem) override {
	ov := t.overrides[itemKey(it)]
	if ov.vault == "" {
		ov.vault = it.Vault
	}
	if ov.compartment == "" {
		ov.compartment = it.ProposedCompartment
	}
	if ov.sensitivity == "" {
		ov.sensitivity = it.ProposedSensitivity
	}
	return ov
}

func (t *triageTab) clamp() {
	t.cursor = max(min(t.cursor, len(t.visible())-1), 0)
}

// update handles tab-specific messages and keys. Key messages are only routed
// here when the Triage tab is active.
func (t *triageTab) update(msg tea.Msg) tea.Cmd {
	switch msg := msg.(type) {
	case triageLoadedMsg:
		if msg.status != t.statusName() {
			return nil // stale response for a previous filter
		}
		if msg.err != nil {
			t.err = msg.err
			return nil
		}
		t.items = msg.items
		t.clamp()
		return t.refreshDetail()
	case triageActionMsg:
		t.selected = map[string]bool{}
		if msg.err != nil {
			t.err = msg.err
		}
		if msg.n > 0 {
			t.toast = fmt.Sprintf("%s %d item(s)", msg.verb, msg.n)
		}
		return t.load()
	case existingMsg:
		delete(t.inflight, msg.key)
		if msg.err != nil {
			t.existing[msg.key] = nil
		} else {
			t.existing[msg.key] = &msg.view
		}
		t.renderDetail()
	case tea.KeyMsg:
		return t.handleKey(msg)
	}
	return nil
}

func (t *triageTab) handleKey(msg tea.KeyMsg) tea.Cmd {
	t.toast, t.err = "", nil
	if t.filtering {
		return t.handleFilterKey(msg)
	}
	if t.scrollPreview(msg) {
		return nil
	}
	if cmd, ok := t.handleStatusKey(msg); ok {
		return cmd
	}
	k := t.keys
	switch {
	case key.Matches(msg, k.Down):
		t.cursor++
	case key.Matches(msg, k.Up):
		t.cursor--
	case key.Matches(msg, k.Top):
		t.cursor = 0
	case key.Matches(msg, k.Bottom):
		t.cursor = len(t.visible()) - 1
	case key.Matches(msg, k.Search):
		t.filtering = true
		return nil
	case key.Matches(msg, k.Select):
		t.toggleCurrent()
	case key.Matches(msg, k.SelectAll):
		t.toggleAllPending()
	case key.Matches(msg, k.Vault), key.Matches(msg, k.Compartment), key.Matches(msg, k.Sensitivity):
		t.reclassify(msg)
	case key.Matches(msg, k.Approve):
		return t.approve()
	case key.Matches(msg, k.Reject):
		return t.reject()
	default:
		return nil
	}
	t.clamp()
	return t.refreshDetail()
}

// scrollPreview scrolls the detail viewport and reports whether msg did so.
func (t *triageTab) scrollPreview(msg tea.KeyMsg) bool {
	k := t.keys
	switch {
	case key.Matches(msg, k.ScrollDown):
		t.vp.ScrollDown(1)
	case key.Matches(msg, k.ScrollUp):
		t.vp.ScrollUp(1)
	case key.Matches(msg, k.PageDown):
		t.vp.PageDown()
	case key.Matches(msg, k.PageUp):
		t.vp.PageUp()
	default:
		return false
	}
	return true
}

// handleStatusKey switches the status filter and reports whether msg did so.
func (t *triageTab) handleStatusKey(msg tea.KeyMsg) (tea.Cmd, bool) {
	k := t.keys
	switch {
	case key.Matches(msg, k.Pending):
		return t.setStatus(0), true
	case key.Matches(msg, k.Approved):
		return t.setStatus(1), true
	case key.Matches(msg, k.Rejected):
		return t.setStatus(2), true
	case key.Matches(msg, k.All):
		return t.setStatus(3), true
	case key.Matches(msg, k.CycleStatus):
		return t.setStatus((t.status + 1) % numTriageStatuses), true
	}
	return nil, false
}

func (t *triageTab) handleFilterKey(msg tea.KeyMsg) tea.Cmd {
	switch msg.Type { //nolint:exhaustive // other keys are ignored
	case tea.KeyEsc:
		t.filter, t.filtering = "", false
	case tea.KeyEnter:
		t.filtering = false
	case tea.KeyBackspace:
		if r := []rune(t.filter); len(r) > 0 {
			t.filter = string(r[:len(r)-1])
		}
	case tea.KeyRunes, tea.KeySpace:
		t.filter += string(msg.Runes)
		if msg.Type == tea.KeySpace {
			t.filter += " "
		}
	default:
		return nil
	}
	t.clamp()
	return t.refreshDetail()
}

func (t *triageTab) setStatus(i int) tea.Cmd {
	t.status = i
	t.selected = map[string]bool{}
	t.cursor = 0
	return t.load()
}

func (t *triageTab) toggleCurrent() {
	if it, ok := t.current(); ok {
		k := itemKey(it)
		if t.selected[k] {
			delete(t.selected, k)
		} else {
			t.selected[k] = true
		}
	}
}

// toggleAllPending selects every visible pending item, or clears the
// selection when they are all selected already.
func (t *triageTab) toggleAllPending() {
	all := true
	var keys []string
	for _, it := range t.visible() {
		if it.Status == memstore.TriageStatusPending {
			keys = append(keys, itemKey(it))
			all = all && t.selected[itemKey(it)]
		}
	}
	for _, k := range keys {
		if all {
			delete(t.selected, k)
		} else {
			t.selected[k] = true
		}
	}
}

// targets returns the selected items, or the current item when nothing is
// selected.
func (t *triageTab) targets() []memstore.TriageItem {
	var out []memstore.TriageItem
	for _, it := range t.visible() {
		if t.selected[itemKey(it)] {
			out = append(out, it)
		}
	}
	if len(out) == 0 {
		if it, ok := t.current(); ok {
			out = append(out, it)
		}
	}
	return out
}

// reclassify cycles the vault, compartment or sensitivity of every target.
func (t *triageTab) reclassify(msg tea.KeyMsg) {
	pol := t.backend.Policy()
	for _, it := range t.targets() {
		k := itemKey(it)
		eff := t.effective(it)
		ov := t.overrides[k]
		switch {
		case key.Matches(msg, t.keys.Vault):
			ov.vault = cycle(pol.AllowedVaults(), eff.vault)
		case key.Matches(msg, t.keys.Compartment):
			ov.compartment = cycle(pol.AllowedCompartments(), eff.compartment)
		default:
			ov.sensitivity = memstore.Sensitivity(cycle(allowedSensitivities(pol.MaxSensitivity()), string(eff.sensitivity)))
		}
		t.overrides[k] = ov
	}
}

// cycle returns the value after cur in values, or the first value when cur is
// absent. It returns cur when values is empty.
func cycle(values []string, cur string) string {
	if len(values) == 0 {
		return cur
	}
	for i, v := range values {
		if v == cur {
			return values[(i+1)%len(values)]
		}
	}
	return values[0]
}

func allowedSensitivities(maxSens memstore.Sensitivity) []string {
	var out []string
	for _, s := range sensitivityLevels() {
		out = append(out, string(s))
		if s == maxSens {
			break
		}
	}
	return out
}

func (t *triageTab) approve() tea.Cmd {
	items := t.targets()
	actor := t.opts.Actor
	opts := make([]memstore.ApproveTriageOptions, len(items))
	for i, it := range items {
		eff := t.effective(it)
		opts[i] = memstore.ApproveTriageOptions{
			TargetVault: eff.vault, Compartment: eff.compartment, Sensitivity: eff.sensitivity,
		}
	}
	return func() tea.Msg {
		n := 0
		for i, it := range items {
			if err := t.backend.ApproveTriage(context.Background(), it.Vault, it.ID, opts[i], actor); err != nil {
				return triageActionMsg{verb: "approved", n: n, err: err}
			}
			n++
		}
		return triageActionMsg{verb: "approved", n: n}
	}
}

func (t *triageTab) reject() tea.Cmd {
	items := t.targets()
	actor := t.opts.Actor
	return func() tea.Msg {
		n := 0
		for _, it := range items {
			if err := t.backend.RejectTriage(context.Background(), it.Vault, it.ID, actor); err != nil {
				return triageActionMsg{verb: "rejected", n: n, err: err}
			}
			n++
		}
		return triageActionMsg{verb: "rejected", n: n}
	}
}

// refreshDetail re-renders the preview and fetches the existing entity the
// current item would update, if it is not cached yet.
func (t *triageTab) refreshDetail() tea.Cmd {
	t.renderDetail()
	it, ok := t.current()
	if !ok || it.TargetEntityID == "" {
		return nil
	}
	vault := t.effective(it).vault
	k := vault + "/" + it.TargetEntityID
	if _, done := t.existing[k]; done || t.inflight[k] {
		return nil
	}
	t.inflight[k] = true
	id, actor := it.TargetEntityID, t.opts.Actor
	return func() tea.Msg {
		view, err := t.backend.GetEntity(context.Background(), vault, id, actor)
		return existingMsg{key: k, view: view, err: err}
	}
}

// paneSize holds the text widths and heights of the list and detail panes.
type paneSize struct {
	listW, listH, detW, detH int
	stacked                  bool
}

func triageLayout(width, height int) paneSize {
	body := max(height-3, 1)
	if width < narrowWidth {
		w := max(width-4, 1)
		top := max((body-4)/2, 1)
		return paneSize{listW: w, listH: top, detW: w, detH: max(body-4-top, 1), stacked: true}
	}
	left := max(width/3-2, 1)
	right := max(width-left-6, 1)
	h := max(body-2, 1)
	return paneSize{listW: left, listH: h, detW: right, detH: h}
}

func (t *triageTab) resize(width, height int) {
	ps := triageLayout(width, height)
	t.vp.Width, t.vp.Height = max(ps.detW-2, 1), ps.detH
	t.renderDetail()
}

func (t *triageTab) render(width, height int) string {
	ps := triageLayout(width, height)
	list := t.styles.pane.Width(ps.listW).Height(ps.listH).MaxHeight(ps.listH + 2).Render(t.renderList(ps.listW-2, ps.listH))
	detail := t.styles.pane.Width(ps.detW).Height(ps.detH).MaxHeight(ps.detH + 2).Render(t.vp.View())
	if ps.stacked {
		return lipgloss.JoinVertical(lipgloss.Left, list, detail)
	}
	return lipgloss.JoinHorizontal(lipgloss.Top, list, detail)
}

func (t *triageTab) renderList(w, h int) string {
	filter := t.filter
	if t.filtering {
		filter += "_"
	}
	name := t.statusName()
	if name == "" {
		name = "all"
	}
	vis := t.visible()
	head := fmt.Sprintf("%s  /%s  %d shown, %d selected", name, filter, len(vis), len(t.selected))
	lines := []string{truncate(head, w)}
	rows := max(h-1, 1)
	off := max(min(t.cursor-rows+1, len(vis)-rows), 0)
	for i := off; i < len(vis) && i < off+rows; i++ {
		line := truncate(t.row(vis[i], i == t.cursor), w)
		if i == t.cursor {
			line = t.styles.activeTab.Padding(0).Render(line)
		}
		lines = append(lines, line)
	}
	if len(vis) == 0 {
		lines = append(lines, "(no items)")
	}
	return strings.Join(lines, "\n")
}

func (t *triageTab) row(it memstore.TriageItem, cur bool) string {
	cursor, box := " ", "[ ]"
	if cur {
		cursor = ">"
	}
	if t.selected[itemKey(it)] {
		box = "[x]"
	}
	target := it.TargetEntityID
	if target == "" {
		target = "-"
	}
	eff := t.effective(it)
	mark := ""
	if t.overrides[itemKey(it)] != (override{}) {
		mark = "*"
	}
	badge := ""
	if t.statusName() == "" {
		badge = it.Status + " "
	}
	return fmt.Sprintf("%s%s %s%s [%s:%s/%s]%s %s %s", cursor, box, badge, it.ID,
		eff.vault, eff.compartment, eff.sensitivity, mark, target, it.Source)
}

func truncate(s string, w int) string {
	r := []rune(s)
	if len(r) <= w {
		return s
	}
	return string(r[:max(w, 0)])
}
