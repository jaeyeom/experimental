package tui

import (
	"fmt"
	"strings"

	"github.com/charmbracelet/bubbles/key"
	tea "github.com/charmbracelet/bubbletea"
	"github.com/charmbracelet/lipgloss"

	"github.com/jaeyeom/experimental/devtools/memstore"
)

// Tab identifies a top-level tab.
type Tab int

// Tabs.
const (
	TabTriage Tab = iota
	TabBrowse
	numTabs
)

// narrowWidth is the width below which the panes are stacked vertically.
const narrowWidth = 100

// Options configures NewModel.
type Options struct {
	Tab   Tab
	Vault string
	Actor memstore.Actor
}

// Model is the root Bubble Tea model.
type Model struct {
	backend      Backend
	opts         Options
	keys         keyMap
	styles       styles
	tab          Tab
	showHelp     bool
	width        int
	height       int
	pendingCount int
	triage       *triageTab
	browse       *browseTab
	err          error
}

// NewModel returns a Model reading from backend.
func NewModel(backend Backend, opts Options) Model {
	tab := opts.Tab
	if tab < 0 || tab >= numTabs {
		tab = TabTriage
	}
	st := newStyles()
	m := Model{
		backend: backend, opts: opts, keys: newKeyMap(), styles: st,
		tab: tab, width: 80, height: 24, pendingCount: -1,
		triage: newTriageTab(backend, opts, st), browse: newBrowseTab(backend, opts, st),
	}
	m.triage.resize(m.width, m.height)
	m.browse.resize(m.width, m.height)
	return m
}

// Init loads the pending triage items, and the approved data when starting on
// the Browse tab.
func (m Model) Init() tea.Cmd {
	if m.tab == TabBrowse {
		return tea.Batch(m.triage.load(), m.browse.load())
	}
	return m.triage.load()
}

// Update handles messages.
func (m Model) Update(msg tea.Msg) (tea.Model, tea.Cmd) {
	switch msg := msg.(type) {
	case tea.WindowSizeMsg:
		m.width, m.height = msg.Width, msg.Height
		m.triage.resize(m.width, m.height)
		m.browse.resize(m.width, m.height)
	case triageLoadedMsg, triageActionMsg, existingMsg:
		cmd := m.triage.update(msg)
		if l, ok := msg.(triageLoadedMsg); ok && l.err == nil && l.status == memstore.TriageStatusPending && m.opts.Vault == "" {
			m.pendingCount = len(l.items)
		}
		return m, cmd
	case browseLoadedMsg, searchMsg, entityDetailMsg:
		return m, m.browse.update(msg)
	case tea.KeyMsg:
		return m.handleKey(msg)
	}
	return m, nil
}

func (m Model) handleKey(msg tea.KeyMsg) (tea.Model, tea.Cmd) {
	if !m.showHelp && m.inTextInput() {
		return m, m.activeTabUpdate(msg)
	}
	switch {
	case key.Matches(msg, m.keys.Quit):
		return m, tea.Quit
	case key.Matches(msg, m.keys.Help):
		m.showHelp = !m.showHelp
	case key.Matches(msg, m.keys.Tab1):
		return m.switchTab(TabTriage)
	case key.Matches(msg, m.keys.Tab2):
		return m.switchTab(TabBrowse)
	case key.Matches(msg, m.keys.Next):
		return m.switchTab((m.tab + 1) % numTabs)
	case !m.showHelp:
		return m, m.activeTabUpdate(msg)
	}
	return m, nil
}

// inTextInput reports whether the active tab is capturing typed text.
func (m Model) inTextInput() bool {
	return (m.tab == TabTriage && m.triage.filtering) || (m.tab == TabBrowse && m.browse.typing)
}

func (m Model) activeTabUpdate(msg tea.Msg) tea.Cmd {
	if m.tab == TabTriage {
		return m.triage.update(msg)
	}
	return m.browse.update(msg)
}

// switchTab activates t. Entering the Browse tab reloads approved data so items
// approved on the Triage tab show up immediately.
func (m Model) switchTab(t Tab) (tea.Model, tea.Cmd) {
	entering := t == TabBrowse && m.tab != TabBrowse
	m.tab = t
	if entering {
		return m, m.browse.load()
	}
	return m, nil
}

// View renders the UI.
func (m Model) View() string {
	body := m.renderBody()
	status := m.renderStatus()
	// Reserve header (2 lines) and status (1 line).
	bodyHeight := max(m.height-3, 1)
	body = lipgloss.NewStyle().Height(bodyHeight).MaxHeight(bodyHeight).Render(body)
	return lipgloss.JoinVertical(lipgloss.Left, m.renderHeader(), body, status)
}

func (m Model) renderHeader() string {
	pol := m.backend.Policy()
	info := fmt.Sprintf("profile %s  vaults %s", pol.Name(), strings.Join(pol.AllowedVaults(), ","))
	triage := "[1] Triage"
	if m.pendingCount >= 0 {
		triage = fmt.Sprintf("[1] Triage (%d)", m.pendingCount)
	}
	labels := []string{triage, "[2] Browse"}
	tabs := make([]string, len(labels))
	for i, l := range labels {
		st := m.styles.tab
		if Tab(i) == m.tab {
			st = m.styles.activeTab
		}
		tabs[i] = st.Render(l)
	}
	return m.styles.header.Render(info) + "\n" + lipgloss.JoinHorizontal(lipgloss.Top, tabs...)
}

func (m Model) renderBody() string {
	if m.showHelp {
		return m.renderHelp()
	}
	if m.tab == TabTriage {
		return m.triage.render(m.width, m.height)
	}
	return m.browse.render(m.width, m.height)
}

func (m Model) renderHelp() string {
	bindings := m.keys.all()
	if m.tab == TabTriage {
		bindings = append(bindings, m.triage.keys.all()...)
	} else {
		bindings = append(bindings, m.browse.keys.all()...)
	}
	lines := make([]string, 0, len(bindings))
	for _, b := range bindings {
		h := b.Help()
		lines = append(lines, fmt.Sprintf("%-6s %s", h.Key, h.Desc))
	}
	return m.styles.pane.Render(strings.Join(lines, "\n"))
}

func (m Model) renderStatus() string {
	if m.err != nil {
		return m.styles.err.Render("error: " + m.err.Error())
	}
	if m.tab == TabTriage {
		if m.triage.err != nil {
			return m.styles.err.Render("error: " + m.triage.err.Error())
		}
		if m.triage.toast != "" {
			return m.styles.status.Render(m.triage.toast)
		}
	}
	if m.tab == TabBrowse && m.browse.err != nil {
		return m.styles.err.Render("error: " + m.browse.err.Error())
	}
	return m.styles.status.Render("? help  q quit")
}
