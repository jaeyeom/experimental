package tui

import (
	"fmt"
	"strings"

	"github.com/charmbracelet/lipgloss"

	"github.com/jaeyeom/experimental/devtools/memstore"
)

func (b *browseTab) renderDetail() {
	b.vp.SetContent(lipgloss.NewStyle().Width(b.vp.Width).Render(b.detailText()))
	b.vp.GotoTop()
}

func (b *browseTab) detailText() string {
	if b.mode == browseEvents {
		if ev, ok := b.currentEvent(); ok {
			return eventText(ev)
		}
		return ""
	}
	if b.detailKey == "" {
		return ""
	}
	d, ok := b.details[b.detailKey]
	switch {
	case !ok:
		return "loading..."
	case d.err != nil:
		return "error: " + d.err.Error()
	}
	return entityText(d)
}

func eventText(ev memstore.EpisodicEvent) string {
	var s strings.Builder
	fmt.Fprintf(&s, "Event %s\nWhen: %s\nVault: %s  [%s/%s]\nChannel: %s\nSource ref: %s\nEntity: %s\n\n%s\n",
		ev.ID, ev.OccurredAt.Format("2006-01-02 15:04"), ev.Vault, ev.Compartment, ev.Sensitivity,
		ev.Channel, ev.SourceRef, ev.EntityID, ev.Summary)
	if ev.DetailsMD != "" {
		s.WriteString("\n" + ev.DetailsMD + "\n")
	}
	return s.String()
}

func entityText(d entityDetail) string {
	e := d.view.Entity
	var s strings.Builder
	fmt.Fprintf(&s, "%s\nID: %s\nVault: %s  [%s/%s]\nAliases: %s\nPinned L1: %t\n\n%s\n",
		e.Title, e.ID, d.view.Vault, e.DefaultCompartment, e.Sensitivity,
		strings.Join(d.view.Aliases, ", "), e.PinnedL1, e.Summary)
	if len(d.view.Links) > 0 {
		s.WriteString("\nLinks\n")
		for _, l := range d.view.Links {
			fmt.Fprintf(&s, "  %s -[%s]-> %s\n", l.FromEntityID, l.Relation, l.ToEntityID)
		}
	}
	writeFacts(&s, d.view.Facts)
	if len(d.view.NoteBlocks) > 0 {
		s.WriteString("\nNote blocks\n")
		for _, n := range d.view.NoteBlocks {
			fmt.Fprintf(&s, "  %d. %s [%s/%s]\n%s\n", n.SortOrder, n.Heading, n.Compartment, n.Sensitivity, indent(n.BodyMD))
		}
	}
	if len(d.events) > 0 {
		s.WriteString("\nRecent events\n")
		for _, ev := range d.events {
			fmt.Fprintf(&s, "  %s [%s] %s\n", ev.EventDate, ev.Channel, ev.Summary)
		}
	}
	return s.String()
}

func writeFacts(s *strings.Builder, facts []memstore.Fact) {
	active := 0
	for _, f := range facts {
		if f.SupersededBy != "" {
			continue
		}
		if active == 0 {
			s.WriteString("\nFacts\n")
		}
		active++
		ttl := ""
		if f.ValidUntil != nil {
			ttl = " until " + f.ValidUntil.Format("2006-01-02")
		}
		fmt.Fprintf(s, "  %s = %s [%s/%s] src %s%s%s\n", f.Key, f.ValueJSON, f.Compartment, f.Sensitivity,
			f.SourceType, ifNotEmpty(" ", f.SourceRef), ttl)
	}
}

func ifNotEmpty(prefix, s string) string {
	if s == "" {
		return ""
	}
	return prefix + s
}
