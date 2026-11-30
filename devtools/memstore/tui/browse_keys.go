package tui

import "github.com/charmbracelet/bubbles/key"

type browseKeys struct {
	Up, Down, Top, Bottom                  key.Binding
	ScrollUp, ScrollDown, PageUp, PageDown key.Binding
	Entities, Episodic, Search             key.Binding
	Kind, Vault, Refresh, Open             key.Binding
}

func newBrowseKeys() browseKeys {
	b := func(h, d string, keys ...string) key.Binding {
		return key.NewBinding(key.WithKeys(keys...), key.WithHelp(h, d))
	}
	return browseKeys{
		Up:         b("k/up", "move up", "k", "up"),
		Down:       b("j/down", "move down", "j", "down"),
		Top:        b("g", "top", "g"),
		Bottom:     b("G", "bottom", "G"),
		ScrollUp:   b("K", "scroll detail up", "K"),
		ScrollDown: b("J", "scroll detail down", "J"),
		PageUp:     b("pgup", "detail page up", "pgup"),
		PageDown:   b("pgdn", "detail page down", "pgdown"),
		Entities:   b("e", "entities", "e"),
		Episodic:   b("d", "episodic events", "d"),
		Search:     b("/", "search (enter runs, esc cancels)", "/"),
		Kind:       b("t", "cycle entity kind filter", "t"),
		Vault:      b("w", "cycle vault filter", "w"),
		Refresh:    b("R", "refresh", "R"),
		Open:       b("enter", "open search hit", "enter"),
	}
}

func (k browseKeys) all() []key.Binding {
	return []key.Binding{
		k.Down, k.Up, k.Top, k.Bottom, k.ScrollDown, k.ScrollUp, k.PageDown, k.PageUp,
		k.Entities, k.Episodic, k.Search, k.Open, k.Kind, k.Vault, k.Refresh,
	}
}
