package tui

import "github.com/charmbracelet/bubbles/key"

type keyMap struct {
	Tab1 key.Binding
	Tab2 key.Binding
	Next key.Binding
	Help key.Binding
	Quit key.Binding
}

func newKeyMap() keyMap {
	return keyMap{
		Tab1: key.NewBinding(key.WithKeys("1"), key.WithHelp("1", "triage tab")),
		Tab2: key.NewBinding(key.WithKeys("2"), key.WithHelp("2", "browse tab")),
		Next: key.NewBinding(key.WithKeys("tab"), key.WithHelp("tab", "next tab")),
		Help: key.NewBinding(key.WithKeys("?"), key.WithHelp("?", "toggle help")),
		Quit: key.NewBinding(key.WithKeys("q", "ctrl+c"), key.WithHelp("q", "quit")),
	}
}

func (k keyMap) all() []key.Binding {
	return []key.Binding{k.Tab1, k.Tab2, k.Next, k.Help, k.Quit}
}
