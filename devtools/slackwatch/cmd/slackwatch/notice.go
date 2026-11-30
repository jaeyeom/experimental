package main

import (
	"context"
	"errors"
	"fmt"
	"io"
	"strconv"
	"strings"
	"time"

	"github.com/jaeyeom/experimental/devtools/slackwatch"
)

// digestSnippetLimit is the most characters of a notice text a digest
// line shows.
const digestSnippetLimit = 80

func cmdNotice(configPath string, args []string, stdout, stderr io.Writer) int {
	if len(args) == 0 || args[0] != "mark" {
		return usageErr(stderr, errors.New("notice needs mark"))
	}
	return cmdNoticeMark(configPath, args[1:], stdout, stderr)
}

func cmdNoticeMark(configPath string, args []string, stdout, stderr io.Writer) int {
	fs := newFlagSet("notice mark", stderr)
	noAction := fs.Bool("no-action", false, "mark the notice as needing no action")
	handled := fs.Bool("handled", false, "mark the notice as handled")
	escalated := fs.Bool("escalated", false, "mark the notice as escalated")
	note := fs.String("note", "", "free text kept with the outcome")
	pos, err := parseInterspersed(fs, args)
	if err != nil {
		return 2
	}
	if len(pos) != 1 {
		return usageErr(stderr, errors.New("notice mark takes one notice id"))
	}
	id, err := strconv.ParseInt(pos[0], 10, 64)
	if err != nil || id <= 0 {
		return usageErr(stderr, fmt.Errorf("invalid notice id %q", pos[0]))
	}
	var outcomes []string
	for flagSet, outcome := range map[*bool]string{
		noAction: slackwatch.OutcomeNoAction, handled: slackwatch.OutcomeHandled, escalated: slackwatch.OutcomeEscalated,
	} {
		if *flagSet {
			outcomes = append(outcomes, outcome)
		}
	}
	if len(outcomes) != 1 {
		return usageErr(stderr, errors.New("notice mark needs exactly one of --no-action, --handled, --escalated"))
	}
	_, store, err := openStore(configPath)
	if err != nil {
		return fail(stderr, err)
	}
	defer store.Close()
	if err := store.MarkNotice(id, outcomes[0], *note, time.Now()); err != nil {
		return fail(stderr, err)
	}
	fmt.Fprintf(stdout, "notice %d marked %s\n", id, outcomes[0])
	return 0
}

// digestNotice is one line of the digest JSON.
type digestNotice struct {
	ID         int64  `json:"id"`
	TS         string `json:"ts"`
	Time       string `json:"time"`
	Author     string `json:"author"`
	AuthorName string `json:"authorName,omitempty"`
	Snippet    string `json:"snippet"`
	Permalink  string `json:"permalink,omitempty"`
	Note       string `json:"note,omitempty"`
	MarkedAt   string `json:"markedAt"`
}

type digestChannel struct {
	Channel string         `json:"channel"`
	Notices []digestNotice `json:"notices"`
}

// digestOutput is the documented --json shape of slackwatch digest.
type digestOutput struct {
	Outcome  string          `json:"outcome"`
	Channels []digestChannel `json:"channels"`
}

func cmdDigest(configPath string, args []string, stdout, stderr io.Writer) int {
	fs := newFlagSet("digest", stderr)
	sinceFlag := fs.String("since", "", "only notices at or after this time (required)")
	outcome := fs.String("outcome", slackwatch.OutcomeNoAction, "outcome to list: no-action, handled, or escalated")
	asJSON := fs.Bool("json", false, "print JSON")
	pos, err := parseInterspersed(fs, args)
	if err != nil {
		return 2
	}
	if len(pos) != 0 {
		return usageErr(stderr, errors.New("digest takes no arguments"))
	}
	if *sinceFlag == "" {
		return usageErr(stderr, errors.New("digest needs --since"))
	}
	since, err := parseSince(*sinceFlag, time.Now())
	if err != nil {
		return usageErr(stderr, err)
	}
	if !slackwatch.ValidOutcome(*outcome) {
		return usageErr(stderr, fmt.Errorf("invalid --outcome %q: want no-action, handled, or escalated", *outcome))
	}
	cfg, store, err := openStore(configPath)
	if err != nil {
		return fail(stderr, err)
	}
	defer store.Close()
	marked, err := store.ListMarked(since, *outcome)
	if err != nil {
		return fail(stderr, err)
	}
	teamURL, err := store.TeamURL()
	if err != nil {
		return fail(stderr, err)
	}
	out := buildDigest(store, cfg, marked, teamURL, *outcome)
	if *asJSON {
		return writeJSON(stdout, stderr, out)
	}
	printDigest(stdout, out)
	return 0
}

// buildDigest groups marked, which is ordered by channel, into the
// digest output.
func buildDigest(store *slackwatch.Store, cfg slackwatch.Config, marked []slackwatch.MarkedNotice, teamURL, outcome string) digestOutput {
	// The digest shows cached names only; it never calls Slack or the
	// resolver command.
	names := slackwatch.NewNames(cfg.Names, store, nil, nil)
	names.Command = nil
	ctx := context.Background()
	out := digestOutput{Outcome: outcome, Channels: []digestChannel{}}
	for _, m := range marked {
		n := digestNotice{
			ID: m.ID, TS: m.TS, Time: tsRFC3339(m.TS), Author: m.Author, AuthorName: names.Name(ctx, m.Author),
			Snippet:   snippet(names.Mentions(ctx, m.Text)),
			Permalink: slackwatch.Permalink(teamURL, m.Channel, m.TS, ""),
			Note:      m.Note, MarkedAt: m.MarkedAt.UTC().Format(time.RFC3339),
		}
		if last := len(out.Channels) - 1; last >= 0 && out.Channels[last].Channel == m.Channel {
			out.Channels[last].Notices = append(out.Channels[last].Notices, n)
		} else {
			out.Channels = append(out.Channels, digestChannel{Channel: m.Channel, Notices: []digestNotice{n}})
		}
	}
	return out
}

func printDigest(stdout io.Writer, out digestOutput) {
	for _, c := range out.Channels {
		fmt.Fprintln(stdout, c.Channel)
		for _, n := range c.Notices {
			author := n.Author
			if n.AuthorName != "" {
				author = n.AuthorName
			}
			line := fmt.Sprintf("  %s  %s  %s", tsTime(n.TS), author, n.Snippet)
			if n.Permalink != "" {
				line += "  " + n.Permalink
			}
			if n.Note != "" {
				line += "  note: " + n.Note
			}
			fmt.Fprintln(stdout, line)
		}
	}
}

// snippet is text on one line, cut to digestSnippetLimit characters.
func snippet(text string) string {
	s := strings.Join(strings.Fields(text), " ")
	if r := []rune(s); len(r) > digestSnippetLimit {
		return string(r[:digestSnippetLimit]) + "…"
	}
	return s
}

// tsRFC3339 is a Slack ts as a UTC RFC 3339 time, or ts when it is not
// a time.
func tsRFC3339(ts string) string {
	sec, _, _ := strings.Cut(ts, ".")
	n, err := strconv.ParseInt(sec, 10, 64)
	if err != nil {
		return ts
	}
	return time.Unix(n, 0).UTC().Format(time.RFC3339)
}
