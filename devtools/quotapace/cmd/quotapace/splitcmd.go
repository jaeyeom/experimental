package main

import (
	"strings"
)

// splitter accumulates the words of splitCommand.
type splitter struct {
	words   []string
	cur     strings.Builder
	inWord  bool
	quote   rune
	escaped bool
}

func (sp *splitter) flush() {
	if sp.inWord {
		sp.words = append(sp.words, sp.cur.String())
		sp.cur.Reset()
		sp.inWord = false
	}
}

func (sp *splitter) step(r rune) {
	switch {
	case sp.escaped:
		sp.cur.WriteRune(r)
		sp.escaped = false
	case sp.quote == '\'':
		if r == '\'' {
			sp.quote = 0
		} else {
			sp.cur.WriteRune(r)
		}
	case sp.quote == '"':
		sp.stepDouble(r)
	case r == '\\':
		sp.escaped, sp.inWord = true, true
	case r == '\'' || r == '"':
		sp.quote, sp.inWord = r, true
	case r == ' ' || r == '\t' || r == '\n':
		sp.flush()
	default:
		sp.cur.WriteRune(r)
		sp.inWord = true
	}
}

func (sp *splitter) stepDouble(r rune) {
	switch r {
	case '"':
		sp.quote = 0
	case '\\':
		sp.escaped = true
	default:
		sp.cur.WriteRune(r)
	}
}

// splitCommand splits s into words the way a POSIX shell would for quotes
// and backslashes, without expanding anything: single quotes are literal,
// double quotes honor \" and \\, and a backslash outside quotes escapes the
// next character. Unbalanced quotes or a trailing backslash are usage errors.
func splitCommand(s string) ([]string, error) {
	var sp splitter
	for _, r := range s {
		sp.step(r)
	}
	switch {
	case sp.quote != 0:
		return nil, usageErr("notify command: unterminated %c quote in %q", sp.quote, s)
	case sp.escaped:
		return nil, usageErr("notify command: trailing backslash in %q", s)
	}
	sp.flush()
	return sp.words, nil
}

// notifyArgv resolves --notify-cmd, falling back to $QUOTAPACE_NOTIFY_CMD,
// and splits it into argv. An empty command gives nil.
func notifyArgv(flagValue string, e env) ([]string, error) {
	cmd := flagValue
	if cmd == "" {
		cmd = e.getenv("QUOTAPACE_NOTIFY_CMD")
	}
	return splitCommand(cmd)
}
