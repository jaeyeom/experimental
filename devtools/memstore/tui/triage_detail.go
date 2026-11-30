package tui

import (
	"encoding/json"
	"fmt"
	"strings"

	"github.com/charmbracelet/lipgloss"

	"github.com/jaeyeom/experimental/devtools/memstore"
)

const detailPreviewRunes = 400

// renderDetail rebuilds the preview viewport content for the current item.
func (t *triageTab) renderDetail() {
	it, ok := t.current()
	if !ok {
		t.vp.SetContent("")
		return
	}
	content := t.detailText(it)
	t.vp.SetContent(lipgloss.NewStyle().Width(t.vp.Width).Render(content))
	t.vp.GotoTop()
}

func (t *triageTab) detailText(it memstore.TriageItem) string {
	eff := t.effective(it)
	var b strings.Builder
	fmt.Fprintf(&b, "ID: %s\nSource: %s\nCreated: %s\nStatus: %s\n",
		it.ID, it.Source, it.CreatedAt.Format("2006-01-02 15:04"), it.Status)
	fmt.Fprintf(&b, "Target: %s / %s / %s", eff.vault, eff.compartment, eff.sensitivity)
	if t.overrides[itemKey(it)] != (override{}) {
		fmt.Fprintf(&b, "  (unsaved override; staged %s / %s / %s)", it.Vault, it.ProposedCompartment, it.ProposedSensitivity)
	}
	b.WriteString("\n")

	var p memstore.TriagePayload
	if err := json.Unmarshal([]byte(it.PayloadJSON), &p); err != nil {
		fmt.Fprintf(&b, "\n(invalid payload: %v)\n", err)
		return b.String()
	}
	if p.Entity != nil {
		e := p.Entity
		fmt.Fprintf(&b, "\nEntity\n  kind: %s\n  slug: %s\n  title: %s\n  aliases: %s\n  pinned L1: %t\n  summary: %s\n",
			e.Kind, e.Slug, e.Title, strings.Join(e.Aliases, ", "), e.PinnedL1, e.Summary)
	}
	if it.TargetEntityID != "" {
		b.WriteString(t.existingText(it))
	}
	if len(p.Facts) > 0 {
		b.WriteString("\nFacts\n")
		for _, f := range p.Facts {
			ttl := ""
			if f.ValidUntil != nil {
				ttl = " until " + f.ValidUntil.Format("2006-01-02")
			}
			fmt.Fprintf(&b, "  %s = %s (%s)%s\n", f.Key, f.ValueJSON, f.ValueType, ttl)
		}
	}
	if len(p.NoteBlocks) > 0 {
		b.WriteString("\nNote blocks\n")
		for _, n := range p.NoteBlocks {
			fmt.Fprintf(&b, "  %d. %s\n%s\n", n.SortOrder, n.Heading, indent(preview(n.BodyMD)))
		}
	}
	if len(p.Events) > 0 {
		b.WriteString("\nEpisodic events\n")
		for _, e := range p.Events {
			fmt.Fprintf(&b, "  %s [%s] %s\n%s\n", e.OccurredAt.Format("2006-01-02 15:04"), e.Channel, e.Summary, indent(preview(e.DetailsMD)))
		}
	}
	return b.String()
}

func (t *triageTab) existingText(it memstore.TriageItem) string {
	k := t.effective(it).vault + "/" + it.TargetEntityID
	view, cached := t.existing[k]
	switch {
	case !cached:
		return "\nExisting in DB: loading...\n"
	case view == nil:
		return "\nExisting in DB: not found\n"
	}
	return fmt.Sprintf("\nExisting in DB (%s)\n  title: %s\n  summary: %s\n  facts: %d, note blocks: %d\n",
		view.Entity.ID, view.Entity.Title, view.Entity.Summary, len(view.Facts), len(view.NoteBlocks))
}

func preview(s string) string {
	r := []rune(strings.TrimSpace(s))
	if len(r) > detailPreviewRunes {
		return string(r[:detailPreviewRunes]) + "..."
	}
	return string(r)
}

func indent(s string) string {
	if s == "" {
		return ""
	}
	return "    " + strings.ReplaceAll(s, "\n", "\n    ")
}
