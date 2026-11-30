package slackwatch

import (
	"database/sql"
	"fmt"
	"time"
)

// Triage outcomes a notice can be marked with.
const (
	OutcomeNoAction  = "no-action"
	OutcomeHandled   = "handled"
	OutcomeEscalated = "escalated"
)

// ValidOutcome reports whether s is a known triage outcome.
func ValidOutcome(s string) bool {
	return s == OutcomeNoAction || s == OutcomeHandled || s == OutcomeEscalated
}

// MarkedNotice is an inbound notice carrying a triage outcome. MarkedAt
// is when the outcome was last recorded.
type MarkedNotice struct {
	ID       int64
	Channel  string
	TS       string
	Author   string
	Text     string
	Outcome  string
	Note     string
	MarkedAt time.Time
}

// noticeID is the id of the inbound notice stored for channel and ts.
func (s *Store) noticeID(channel, ts string) (int64, error) {
	var id int64
	if err := s.db.QueryRow(`SELECT id FROM inbound WHERE channel = ? AND ts = ?`, channel, ts).Scan(&id); err != nil {
		return 0, fmt.Errorf("find notice %s/%s: %w", channel, ts, err)
	}
	return id, nil
}

// MarkNotice records outcome and note on notice id, replacing any earlier
// outcome and recording now as when it was marked.
func (s *Store) MarkNotice(id int64, outcome, note string, now time.Time) error {
	if !ValidOutcome(outcome) {
		return fmt.Errorf("unknown outcome %q", outcome)
	}
	res, err := s.db.Exec(`UPDATE inbound SET outcome = ?, outcome_note = ?, outcome_at = ? WHERE id = ?`,
		outcome, note, now.Unix(), id)
	if err != nil {
		return fmt.Errorf("mark notice %d: %w", id, err)
	}
	if n, err := res.RowsAffected(); err != nil || n == 0 {
		return fmt.Errorf("no notice %d", id)
	}
	return nil
}

// ListMarked returns the notices posted at or after since that are marked
// with outcome, in ts order. A zero since returns them all.
func (s *Store) ListMarked(since time.Time, outcome string) ([]MarkedNotice, error) {
	var from int64
	if !since.IsZero() {
		from = since.Unix()
	}
	out := []MarkedNotice{}
	err := s.queryEach(func(rows *sql.Rows) error {
		var m MarkedNotice
		var at int64
		if err := rows.Scan(&m.ID, &m.Channel, &m.TS, &m.Author, &m.Text, &m.Outcome, &m.Note, &at); err != nil {
			return err //nolint:wrapcheck // Wrapped by queryEach.
		}
		m.MarkedAt = time.Unix(at, 0)
		out = append(out, m)
		return nil
	}, `SELECT id, channel, ts, author, text, outcome, outcome_note, outcome_at FROM inbound
WHERE outcome = ? AND CAST(ts AS REAL) >= ? ORDER BY channel, `+tsOrder, outcome, from)
	if err != nil {
		return nil, fmt.Errorf("list marked notices: %w", err)
	}
	return out, nil
}
