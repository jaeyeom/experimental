package tui

import "github.com/charmbracelet/bubbles/key"

type triageKeys struct {
	Up, Down, Top, Bottom                  key.Binding
	ScrollUp, ScrollDown, PageUp, PageDown key.Binding
	Search                                 key.Binding
	Pending, Approved, Rejected, All       key.Binding
	CycleStatus                            key.Binding
	Select, SelectAll                      key.Binding
	Vault, Compartment, Sensitivity        key.Binding
	Approve, Reject                        key.Binding
}

func newTriageKeys() triageKeys {
	b := func(h, d string, keys ...string) key.Binding {
		return key.NewBinding(key.WithKeys(keys...), key.WithHelp(h, d))
	}
	return triageKeys{
		Up:          b("k/up", "move up", "k", "up"),
		Down:        b("j/down", "move down", "j", "down"),
		Top:         b("g", "top", "g"),
		Bottom:      b("G", "bottom", "G"),
		ScrollUp:    b("K", "scroll preview up", "K"),
		ScrollDown:  b("J", "scroll preview down", "J"),
		PageUp:      b("pgup", "preview page up", "pgup"),
		PageDown:    b("pgdn", "preview page down", "pgdown"),
		Search:      b("/", "filter (esc clears, enter keeps)", "/"),
		Pending:     b("p", "show pending", "p"),
		Approved:    b("A", "show approved", "A"),
		Rejected:    b("R", "show rejected", "R"),
		All:         b("0", "show all", "0"),
		CycleStatus: b("f", "cycle status filter", "f"),
		Select:      b("space", "toggle selection", " "),
		SelectAll:   b("V", "select all visible pending", "V"),
		Vault:       b("v", "cycle target vault", "v"),
		Compartment: b("c", "cycle compartment", "c"),
		Sensitivity: b("s", "cycle sensitivity", "s"),
		Approve:     b("a", "approve current/selected", "a"),
		Reject:      b("r", "reject current/selected", "r"),
	}
}

func (k triageKeys) all() []key.Binding {
	return []key.Binding{
		k.Down, k.Up, k.Top, k.Bottom, k.ScrollDown, k.ScrollUp, k.PageDown, k.PageUp, k.Search,
		k.Pending, k.Approved, k.Rejected, k.All, k.CycleStatus, k.Select, k.SelectAll,
		k.Vault, k.Compartment, k.Sensitivity, k.Approve, k.Reject,
	}
}
