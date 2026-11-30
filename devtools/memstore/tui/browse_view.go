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

type browseMode int

const (
	browseEntities browseMode = iota
	browseEvents
	browseSearch
)

const (
	eventListLimit  = 200
	searchLimit     = 50
	detailEventsMax = 5
)

// entityKinds is the order the kind filter cycles through. The empty string
// means all kinds.
func entityKinds() []string {
	return []string{"", "person", "company", "site", "project", "concept", "routine", "user", "agent"}
}

type browseLoadedMsg struct {
	entities []memstore.EntityListItem
	events   []memstore.EpisodicEvent
	hits     []memstore.SearchHit
	err      error
}

type searchMsg struct {
	query string
	hits  []memstore.SearchHit
	err   error
}

type entityDetail struct {
	view   memstore.EntityView
	events []memstore.EpisodicEvent
	err    error
}

type entityDetailMsg struct {
	key string
	d   entityDetail
}

// browseTab is the state of the Browse tab.
type browseTab struct {
	backend   Backend
	opts      Options
	keys      browseKeys
	styles    styles
	mode      browseMode
	kind      string
	vault     string // empty means all permitted vaults
	entities  []memstore.EntityListItem
	events    []memstore.EpisodicEvent
	hits      []memstore.SearchHit
	query     string
	typing    bool
	cursor    int
	detailKey string
	details   map[string]entityDetail
	inflight  map[string]bool
	vp        viewport.Model
	err       error
}

func newBrowseTab(backend Backend, opts Options, st styles) *browseTab {
	return &browseTab{
		backend: backend, opts: opts, keys: newBrowseKeys(), styles: st,
		vault: opts.Vault, details: map[string]entityDetail{}, inflight: map[string]bool{},
		vp: viewport.New(1, 1),
	}
}

func (b *browseTab) listLen() int {
	switch b.mode {
	case browseEvents:
		return len(b.events)
	case browseSearch:
		return len(b.hits)
	}
	return len(b.entities)
}

func (b *browseTab) currentEvent() (memstore.EpisodicEvent, bool) {
	if b.cursor < 0 || b.cursor >= len(b.events) {
		return memstore.EpisodicEvent{}, false
	}
	return b.events[b.cursor], true
}

// load reloads approved entities and events, and reruns the active search, so
// newly approved triage items show up.
func (b *browseTab) load() tea.Cmd {
	kind, vault, query, actor := b.kind, b.vault, b.query, b.opts.Actor
	return func() tea.Msg {
		ctx := context.Background()
		var msg browseLoadedMsg
		msg.entities, msg.err = b.backend.ListEntities(ctx, memstore.EntityFilter{Vault: vault, Kind: kind}, actor)
		if msg.err == nil {
			msg.events, msg.err = b.backend.ListEvents(ctx, memstore.EventFilter{Vault: vault, Limit: eventListLimit}, actor)
		}
		if msg.err == nil && query != "" {
			msg.hits, msg.err = b.backend.Search(ctx, memstore.SearchQuery{Query: query, Vault: vault, Limit: searchLimit, Actor: actor})
		}
		return msg
	}
}

func (b *browseTab) search() tea.Cmd {
	query, vault, actor := b.query, b.vault, b.opts.Actor
	return func() tea.Msg {
		hits, err := b.backend.Search(context.Background(), memstore.SearchQuery{Query: query, Vault: vault, Limit: searchLimit, Actor: actor})
		return searchMsg{query: query, hits: hits, err: err}
	}
}

func (b *browseTab) update(msg tea.Msg) tea.Cmd {
	switch msg := msg.(type) {
	case browseLoadedMsg:
		if msg.err != nil {
			b.err = msg.err
			return nil
		}
		b.entities, b.events = msg.entities, msg.events
		if b.query != "" {
			b.hits = msg.hits
		}
		clear(b.details) // data may have changed
		b.clamp()
		return b.refreshDetail()
	case searchMsg:
		if msg.query != b.query {
			return nil // stale
		}
		if msg.err != nil {
			b.err = msg.err
			return nil
		}
		b.hits = msg.hits
		b.cursor = 0
		return b.refreshDetail()
	case entityDetailMsg:
		delete(b.inflight, msg.key)
		b.details[msg.key] = msg.d
		if msg.key == b.detailKey {
			b.renderDetail()
		}
	case tea.KeyMsg:
		return b.handleKey(msg)
	}
	return nil
}

func (b *browseTab) clamp() {
	b.cursor = max(min(b.cursor, b.listLen()-1), 0)
}

func (b *browseTab) handleKey(msg tea.KeyMsg) tea.Cmd {
	b.err = nil
	if b.typing {
		return b.handleTypingKey(msg)
	}
	if b.scrollDetail(msg) {
		return nil
	}
	k := b.keys
	switch {
	case key.Matches(msg, k.Entities):
		return b.setMode(browseEntities)
	case key.Matches(msg, k.Episodic):
		return b.setMode(browseEvents)
	case key.Matches(msg, k.Search):
		b.mode, b.typing, b.cursor = browseSearch, true, 0
		return b.refreshDetail()
	case key.Matches(msg, k.Kind):
		b.kind, b.cursor = cycle(entityKinds(), b.kind), 0
		return b.load()
	case key.Matches(msg, k.Vault):
		vaults := append([]string{""}, b.backend.Policy().AllowedVaults()...)
		b.vault, b.cursor = cycle(vaults, b.vault), 0
		return b.load()
	case key.Matches(msg, k.Refresh):
		return b.load()
	}
	if cmd, ok := b.handleListKey(msg); ok {
		return cmd
	}
	return nil
}

func (b *browseTab) handleListKey(msg tea.KeyMsg) (tea.Cmd, bool) {
	k := b.keys
	switch {
	case key.Matches(msg, k.Down):
		b.cursor++
	case key.Matches(msg, k.Up):
		b.cursor--
	case key.Matches(msg, k.Top):
		b.cursor = 0
	case key.Matches(msg, k.Bottom):
		b.cursor = b.listLen() - 1
	case key.Matches(msg, k.Open) && b.mode == browseSearch:
		return b.openHit(), true
	default:
		return nil, false
	}
	b.clamp()
	if b.mode == browseSearch {
		return nil, true // detail only changes on enter
	}
	return b.refreshDetail(), true
}

func (b *browseTab) scrollDetail(msg tea.KeyMsg) bool {
	k := b.keys
	switch {
	case key.Matches(msg, k.ScrollDown):
		b.vp.ScrollDown(1)
	case key.Matches(msg, k.ScrollUp):
		b.vp.ScrollUp(1)
	case key.Matches(msg, k.PageDown):
		b.vp.PageDown()
	case key.Matches(msg, k.PageUp):
		b.vp.PageUp()
	default:
		return false
	}
	return true
}

func (b *browseTab) handleTypingKey(msg tea.KeyMsg) tea.Cmd {
	switch msg.Type { //nolint:exhaustive // other keys are ignored
	case tea.KeyEsc:
		b.typing = false
	case tea.KeyEnter:
		b.typing = false
		if b.query == "" {
			b.hits = nil
			return nil
		}
		return b.search()
	case tea.KeyBackspace:
		if r := []rune(b.query); len(r) > 0 {
			b.query = string(r[:len(r)-1])
		}
	case tea.KeyRunes:
		b.query += string(msg.Runes)
	case tea.KeySpace:
		b.query += " "
	}
	return nil
}

func (b *browseTab) setMode(m browseMode) tea.Cmd {
	b.mode, b.cursor = m, 0
	return b.refreshDetail()
}

// openHit shows the entity of the selected search hit.
func (b *browseTab) openHit() tea.Cmd {
	if b.cursor >= len(b.hits) {
		return nil
	}
	h := b.hits[b.cursor]
	id := h.EntityID
	if id == "" && h.DocKind == memstore.DocKindEntity {
		id = h.DocID
	}
	if id == "" {
		b.detailKey = ""
		b.renderDetail()
		return nil
	}
	return b.showEntity(h.Vault, id)
}

// refreshDetail updates the detail pane for the current selection.
func (b *browseTab) refreshDetail() tea.Cmd {
	switch b.mode {
	case browseEntities:
		if b.cursor < len(b.entities) {
			it := b.entities[b.cursor]
			return b.showEntity(it.Vault, it.Entity.ID)
		}
		b.detailKey = ""
	case browseSearch:
		if vault, id, ok := strings.Cut(b.detailKey, "/"); ok {
			return b.showEntity(vault, id) // keep the opened hit across reloads
		}
	}
	b.renderDetail()
	return nil
}

func (b *browseTab) showEntity(vault, id string) tea.Cmd {
	k := vault + "/" + id
	b.detailKey = k
	b.renderDetail()
	if _, done := b.details[k]; done || b.inflight[k] {
		return nil
	}
	b.inflight[k] = true
	actor := b.opts.Actor
	return func() tea.Msg {
		ctx := context.Background()
		var d entityDetail
		d.view, d.err = b.backend.GetEntity(ctx, vault, id, actor)
		if d.err == nil {
			d.events, _ = b.backend.ListEvents(ctx, memstore.EventFilter{Vault: vault, EntityID: id, Limit: detailEventsMax}, actor)
		}
		return entityDetailMsg{key: k, d: d}
	}
}

func (b *browseTab) resize(width, height int) {
	ps := triageLayout(width, height)
	b.vp.Width, b.vp.Height = max(ps.detW-2, 1), ps.detH
	b.renderDetail()
}

func (b *browseTab) render(width, height int) string {
	ps := triageLayout(width, height)
	list := b.styles.pane.Width(ps.listW).Height(ps.listH).MaxHeight(ps.listH + 2).Render(b.renderList(ps.listW-2, ps.listH))
	detail := b.styles.pane.Width(ps.detW).Height(ps.detH).MaxHeight(ps.detH + 2).Render(b.vp.View())
	if ps.stacked {
		return lipgloss.JoinVertical(lipgloss.Left, list, detail)
	}
	return lipgloss.JoinHorizontal(lipgloss.Top, list, detail)
}

func (b *browseTab) renderList(w, h int) string {
	names := [...]string{"entities", "episodic", "search"}
	vault, kind := b.vault, b.kind
	if vault == "" {
		vault = "all"
	}
	if kind == "" {
		kind = "all"
	}
	head := fmt.Sprintf("%s  vault:%s kind:%s  %d shown", names[b.mode], vault, kind, b.listLen())
	if b.mode == browseSearch {
		q := b.query
		if b.typing {
			q += "_"
		}
		head = fmt.Sprintf("search  vault:%s  /%s  %d hits", vault, q, b.listLen())
	}
	lines := []string{truncate(head, w)}
	rows := max(h-1, 1)
	n := b.listLen()
	off := max(min(b.cursor-rows+1, n-rows), 0)
	for i := off; i < n && i < off+rows; i++ {
		line := truncate(b.row(i), w)
		if i == b.cursor {
			line = b.styles.activeTab.Padding(0).Render(line)
		}
		lines = append(lines, line)
	}
	if n == 0 {
		lines = append(lines, "(no items)")
	}
	return strings.Join(lines, "\n")
}

func (b *browseTab) row(i int) string {
	cursor := " "
	if i == b.cursor {
		cursor = ">"
	}
	switch b.mode {
	case browseEvents:
		ev := b.events[i]
		ref := ""
		if ev.EntityID != "" {
			ref = " " + ev.EntityID
		}
		return fmt.Sprintf("%s%s %s%s %s", cursor, ev.EventDate, ev.Channel, ref, ev.Summary)
	case browseSearch:
		h := b.hits[i]
		return fmt.Sprintf("%s%s %s %s %s %s", cursor, h.Vault, h.DocKind, h.EntityID, h.Title, h.Snippet)
	}
	it := b.entities[i]
	pin := " "
	if it.Entity.PinnedL1 {
		pin = "*"
	}
	return fmt.Sprintf("%s%s%s:%s %s [%s:%s/%s] %d/%d/%d", cursor, pin, it.Entity.Kind, it.Entity.Slug,
		it.Entity.Title, it.Vault, it.Entity.DefaultCompartment, it.Entity.Sensitivity,
		it.FactCount, it.NoteCount, it.EventCount)
}
