package tui

import "github.com/charmbracelet/lipgloss"

type styles struct {
	header    lipgloss.Style
	tab       lipgloss.Style
	activeTab lipgloss.Style
	pane      lipgloss.Style
	status    lipgloss.Style
	err       lipgloss.Style
}

func newStyles() styles {
	return styles{
		header:    lipgloss.NewStyle().Bold(true),
		tab:       lipgloss.NewStyle().Padding(0, 1).Faint(true),
		activeTab: lipgloss.NewStyle().Padding(0, 1).Bold(true).Reverse(true),
		pane:      lipgloss.NewStyle().Border(lipgloss.RoundedBorder()).Padding(0, 1),
		status:    lipgloss.NewStyle().Faint(true),
		err:       lipgloss.NewStyle().Bold(true).Foreground(lipgloss.Color("1")),
	}
}
