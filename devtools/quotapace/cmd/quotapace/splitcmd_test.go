package main

import (
	"errors"
	"slices"
	"testing"
)

func TestSplitCommand(t *testing.T) {
	tests := []struct {
		in   string
		want []string
	}{
		{"", nil},
		{"   ", nil},
		{"notify-me --urgent", []string{"notify-me", "--urgent"}},
		{`mail -s "quota alert" you@example.com`, []string{"mail", "-s", "quota alert", "you@example.com"}},
		{`echo 'a "b" c'`, []string{"echo", `a "b" c`}},
		{`echo "say \"hi\""`, []string{"echo", `say "hi"`}},
		{`echo a\ b`, []string{"echo", "a b"}},
		{`echo ""`, []string{"echo", ""}},
		{`echo a"b c"d`, []string{"echo", "ab cd"}},
	}
	for _, tt := range tests {
		got, err := splitCommand(tt.in)
		if err != nil || !slices.Equal(got, tt.want) {
			t.Errorf("splitCommand(%q) = %q, %v; want %q", tt.in, got, err, tt.want)
		}
	}
	for _, bad := range []string{`echo "oops`, `echo 'oops`, `echo oops\`} {
		if _, err := splitCommand(bad); !errors.Is(err, errUsage) {
			t.Errorf("splitCommand(%q) err = %v, want usage error", bad, err)
		}
	}
}

func TestNotifyCmdMalformedQuoteExitsUsage(t *testing.T) {
	h := newHarness(t)
	h.must(64, "", "check", "--notify-cmd", `mail -s "oops`)
	h.must(64, "", "gate", "--profile", "work", "--window", "7d", "--min-gap", "1", "--watch", "--notify-cmd", `mail -s 'oops`)
}
