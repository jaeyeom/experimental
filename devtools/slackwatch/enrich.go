package slackwatch

import (
	"bytes"
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"os"
	"os/exec"
	"regexp"
	"strings"
	"sync"
	"time"
)

const (
	// enrichOutputLimit caps the stdout kept from one enrichment command.
	enrichOutputLimit = 2048
	// DefaultEnrichTimeout applies when an enrich entry sets no
	// timeoutSeconds.
	DefaultEnrichTimeout = 10 * time.Second
)

// EnrichConfig is one entry of the "enrich" config list. When Match
// matches a notice's text or its links, Command runs with no shell and
// receives the notice as JSON on stdin.
type EnrichConfig struct {
	Match          Regexp  `json:"match"`
	Command        Command `json:"command"`
	TimeoutSeconds int     `json:"timeoutSeconds"`
}

func validateEnrich(entries []EnrichConfig) error {
	for i, e := range entries {
		switch {
		case e.Match.Regexp == nil:
			return fmt.Errorf("enrich[%d].match is required", i)
		case len(e.Command) == 0:
			return fmt.Errorf("enrich[%d].command is required", i)
		case e.TimeoutSeconds < 0:
			return fmt.Errorf("enrich[%d].timeoutSeconds must not be negative", i)
		}
	}
	return nil
}

func (e EnrichConfig) timeout() time.Duration {
	if e.TimeoutSeconds <= 0 {
		return DefaultEnrichTimeout
	}
	return time.Duration(e.TimeoutSeconds) * time.Second
}

var linkPattern = regexp.MustCompile(`https?://[^\s<>|]+`)

// enrichInput is the JSON written to an enrichment command's stdin.
type enrichInput struct {
	Channel   string            `json:"channel"`
	TS        string            `json:"ts"`
	Author    string            `json:"author"`
	Text      string            `json:"text"`
	Links     []string          `json:"links"`
	Permalink string            `json:"permalink"`
	Captures  []string          `json:"captures"`
	Named     map[string]string `json:"named"`
}

// enrichable reports whether note is a Slack message notice.
func enrichable(note Notification) bool {
	return note.Message == "" && note.Text != "" && note.Event != EventThreadDeleted
}

// enrichInputs returns the stdin payload for each entry that matches
// note, keyed by entry index.
func (c Config) enrichInputs(note Notification) map[int]enrichInput {
	if len(c.Enrich) == 0 || !enrichable(note) {
		return nil
	}
	links := linkPattern.FindAllString(note.Text, -1)
	haystack := strings.Join(append([]string{note.Text}, links...), "\n")
	ts, permalink := note.ReplyTS, note.ReplyLink
	if ts == "" {
		ts = note.TS
	}
	if note.Permalink != "" {
		permalink = note.Permalink
	}
	out := map[int]enrichInput{}
	for i, e := range c.Enrich {
		m := e.Match.FindStringSubmatchIndex(haystack)
		if m == nil {
			continue
		}
		in := enrichInput{
			Channel: note.Channel, TS: ts, Author: note.Author, Text: note.Text,
			Links: append([]string{}, links...), Permalink: permalink,
			Captures: []string{}, Named: map[string]string{},
		}
		for g := 0; g < len(m)/2; g++ {
			s := ""
			if m[2*g] >= 0 {
				s = haystack[m[2*g]:m[2*g+1]]
			}
			in.Captures = append(in.Captures, s)
			if name := e.Match.SubexpNames()[g]; name != "" {
				in.Named[name] = s
			}
		}
		out[i] = in
	}
	return out
}

// runEnrich runs every matching entry concurrently and returns their
// blocks in config order. A failed entry yields one failure line.
func (c Config) runEnrich(ctx context.Context, inputs map[int]enrichInput) string {
	blocks := make([]string, len(c.Enrich))
	var wg sync.WaitGroup
	for i, in := range inputs {
		wg.Add(1)
		go func() {
			defer wg.Done()
			blocks[i] = runEnrichEntry(ctx, c.Enrich[i], in)
		}()
	}
	wg.Wait()
	var kept []string
	for _, b := range blocks {
		if b != "" {
			kept = append(kept, b)
		}
	}
	return strings.Join(kept, "\n")
}

func runEnrichEntry(ctx context.Context, e EnrichConfig, in enrichInput) string {
	payload, err := json.Marshal(in)
	if err != nil {
		return "enrichment failed: " + err.Error()
	}
	timeout := e.timeout()
	ctx, cancel := context.WithTimeout(ctx, timeout)
	defer cancel()
	// nosemgrep: go.lang.security.audit.dangerous-exec-command.dangerous-exec-command
	cmd := exec.CommandContext(ctx, e.Command[0], e.Command[1:]...) //nolint:gosec // G204: argv is operator config; notice data goes only to stdin
	cmd.Env = os.Environ()
	cmd.Stdin = bytes.NewReader(payload)
	out := &limitedBuffer{limit: enrichOutputLimit}
	cmd.Stdout = out
	// A child that keeps the output pipe open must not outlive the timeout.
	cmd.WaitDelay = time.Second
	err = cmd.Run()
	switch {
	case errors.Is(ctx.Err(), context.DeadlineExceeded):
		return fmt.Sprintf("enrichment failed: timed out after %v", timeout)
	case err != nil:
		return "enrichment failed: " + err.Error()
	}
	text := strings.TrimSpace(out.String())
	if out.dropped {
		text += " [truncated]"
	}
	return text
}
