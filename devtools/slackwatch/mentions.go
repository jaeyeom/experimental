package slackwatch

import (
	"context"
	"fmt"
	"strings"
	"unicode"
	"unicode/utf8"
)

// PlainAtMentionError refuses a draft because its text contains
// plain-text @mentions instead of Slack <@U…> tokens.
type PlainAtMentionError struct {
	Mentions []string
}

// Error describes the plain-text @mentions found and how to fix or override.
func (e *PlainAtMentionError) Error() string {
	return fmt.Sprintf("plain-text @mention found (%s): use a Slack mention (<@U…>) so the person is notified, or pass --allow-plain-at", strings.Join(e.Mentions, ", "))
}

// FindPlainAtMentions returns any plain-text @Name mentions in text where @
// is followed by a capitalized word and is not inside a Slack <@U…> token,
// code span/block, URL, email address, or special mention (@here, @channel,
// @everyone).
func FindPlainAtMentions(text string) []string {
	var found []string
	seen := map[string]struct{}{}
	for _, i := range scanAtOffsets(text) {
		w1 := readMentionWord(text[i+1:])
		if w1 == "" || isSpecialMention(w1) {
			continue
		}
		first, _ := utf8.DecodeRuneInString(w1)
		if !unicode.IsUpper(first) {
			continue
		}
		mention := "@" + w1
		if w2 := nextCapitalizedWord(text[i+1+len(w1):]); w2 != "" {
			mention += " " + w2
		}
		if _, dup := seen[mention]; dup {
			continue
		}
		seen[mention] = struct{}{}
		found = append(found, mention)
	}
	return found
}

func nextCapitalizedWord(rest string) string {
	if !strings.HasPrefix(rest, " ") {
		return ""
	}
	w2 := readMentionWord(rest[1:])
	if w2 == "" || isSpecialMention(w2) {
		return ""
	}
	r, _ := utf8.DecodeRuneInString(w2)
	if !unicode.IsUpper(r) {
		return ""
	}
	return w2
}

type mentionSpot struct {
	at  int
	w1  string
	w2  string
	end int // byte index after w1 (or w2 when w2 != "")
}

// resolveTextMentions replaces plain @name mentions with <@U…> using lookup.
// Unmatched, ambiguous, or failed lookups leave those tokens untouched.
func resolveTextMentions(ctx context.Context, lookup *UserLookup, text string) (string, error) {
	if lookup == nil || !strings.Contains(text, "@") {
		return text, nil
	}
	spots, candidates := collectMentionSpots(text)
	if len(candidates) == 0 {
		return text, nil
	}
	resolved, err := lookup.ResolveNames(ctx, candidates)
	if len(resolved) == 0 {
		return text, err
	}
	return replaceResolvedMentions(text, spots, resolved), err
}

func collectMentionSpots(text string) ([]mentionSpot, []string) {
	var spots []mentionSpot
	var candidates []string
	for _, i := range scanAtOffsets(text) {
		w1 := readMentionWord(text[i+1:])
		if w1 == "" || isSpecialMention(w1) {
			continue
		}
		spot := mentionSpot{at: i, w1: w1, end: i + 1 + len(w1)}
		if strings.HasPrefix(text[spot.end:], " ") {
			if w2 := readMentionWord(text[spot.end+1:]); w2 != "" {
				spot.w2 = w2
				spot.end += 1 + len(w2)
				candidates = append(candidates, w1+" "+w2)
			}
		}
		candidates = append(candidates, w1)
		spots = append(spots, spot)
	}
	return spots, candidates
}

func replaceResolvedMentions(text string, spots []mentionSpot, resolved map[string]string) string {
	var b strings.Builder
	pos := 0
	for _, s := range spots {
		if s.at < pos {
			continue
		}
		id, end, ok := matchResolvedSpot(s, resolved)
		if !ok {
			continue
		}
		b.WriteString(text[pos:s.at])
		b.WriteString("<@" + id + ">")
		pos = end
	}
	if pos == 0 {
		return text
	}
	b.WriteString(text[pos:])
	return b.String()
}

func matchResolvedSpot(s mentionSpot, resolved map[string]string) (id string, end int, ok bool) {
	if s.w2 != "" {
		if id, found := resolved[strings.ToLower(s.w1+" "+s.w2)]; found {
			return id, s.end, true
		}
	}
	if id, found := resolved[strings.ToLower(s.w1)]; found {
		return id, s.at + 1 + len(s.w1), true
	}
	return "", 0, false
}

// scanAtOffsets returns the byte offsets of '@' characters in text that are
// in mention position (not inside code blocks/spans, Slack <...> tokens,
// URLs, or preceded by email/identifier characters).
func scanAtOffsets(text string) []int {
	var offsets []int
	for i := 0; i < len(text); {
		if next, skipped := skipSpecialSpan(text, i); skipped {
			i = next
			continue
		}
		if text[i] == '@' && !isEmailPreceded(text, i) {
			offsets = append(offsets, i)
		}
		_, size := utf8.DecodeRuneInString(text[i:])
		i += size
	}
	return offsets
}

func skipSpecialSpan(text string, i int) (int, bool) {
	if strings.HasPrefix(text[i:], "```") {
		if end := strings.Index(text[i+3:], "```"); end >= 0 {
			return i + 3 + end + 3, true
		}
		return 0, false
	}
	if text[i] == '`' {
		return skipInlineCode(text, i)
	}
	if text[i] == '<' {
		return skipSlackToken(text, i)
	}
	if strings.HasPrefix(text[i:], "http://") || strings.HasPrefix(text[i:], "https://") {
		return skipURL(text, i), true
	}
	return 0, false
}

func skipInlineCode(text string, i int) (int, bool) {
	for j := i + 1; j < len(text); j++ {
		if text[j] == '\n' {
			return 0, false
		}
		if text[j] == '`' {
			return j + 1, true
		}
	}
	return 0, false
}

func skipSlackToken(text string, i int) (int, bool) {
	for j := i + 1; j < len(text); j++ {
		switch text[j] {
		case '\n', '<':
			return 0, false
		case '>':
			return j + 1, true
		}
	}
	return 0, false
}

func skipURL(text string, i int) int {
	for i < len(text) {
		r, size := utf8.DecodeRuneInString(text[i:])
		if unicode.IsSpace(r) || strings.ContainsRune(`>)]"'`, r) {
			return i
		}
		i += size
	}
	return i
}

func isEmailPreceded(text string, i int) bool {
	if i == 0 {
		return false
	}
	prev, _ := utf8.DecodeLastRuneInString(text[:i])
	return unicode.IsLetter(prev) || unicode.IsDigit(prev) || strings.ContainsRune(`._%+-/\@`, prev)
}

func readMentionWord(s string) string {
	if s == "" {
		return ""
	}
	first, size := utf8.DecodeRuneInString(s)
	if !unicode.IsLetter(first) && !unicode.IsDigit(first) {
		return ""
	}
	end := size
	for end < len(s) {
		r, sz := utf8.DecodeRuneInString(s[end:])
		if unicode.IsLetter(r) || unicode.IsDigit(r) || r == '_' || r == '-' || r == '.' {
			end += sz
			continue
		}
		break
	}
	// If immediately followed by '@', this is an email-like token (@user@domain).
	if end < len(s) && s[end] == '@' {
		return ""
	}
	return strings.TrimRight(s[:end], "._-")
}

func isSpecialMention(w string) bool {
	switch strings.ToLower(w) {
	case "here", "channel", "everyone":
		return true
	default:
		return false
	}
}
