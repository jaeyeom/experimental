package slackwatch

import (
	"bytes"
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"os/exec"
	"slices"
	"strings"
	"time"
	"unicode/utf8"
)

const hubForwardTimeout = 2 * time.Minute

// ForwardedDraft is the JSON payload sent from a satellite in hub mode
// to `slackwatch post --forwarded --json` on the hub.
type ForwardedDraft struct {
	To             string   `json:"to"`
	Text           string   `json:"text,omitempty"`
	SHA256         string   `json:"sha256,omitempty"`
	Canned         string   `json:"canned,omitempty"`
	Owner          string   `json:"owner"`
	OwnerUnchecked bool     `json:"ownerUnchecked,omitempty"`
	Purpose        string   `json:"purpose"`
	Refs           []string `json:"refs,omitempty"`
	Supersedes     int64    `json:"supersedes,omitempty"`
	AllowDuplicate bool     `json:"allowDuplicate,omitempty"`
	AllowPlainAt   bool     `json:"allowPlainAt,omitempty"`
}

// HubError reports a non-zero exit from the configured hub transport
// command so the satellite CLI can preserve the hub's exit code.
type HubError struct {
	ExitCode int
	Stderr   string
	Err      error
}

// Error describes the hub transport failure.
func (e *HubError) Error() string {
	if e.Stderr != "" {
		return e.Stderr
	}
	return fmt.Sprintf("hub command failed (exit %d): %v", e.ExitCode, e.Err)
}

// Unwrap returns the underlying execution error.
func (e *HubError) Unwrap() error { return e.Err }

// ValidatePostText checks that text is non-empty and valid UTF-8.
func ValidatePostText(text string) error {
	switch {
	case strings.TrimSpace(text) == "":
		return errors.New("post text is empty")
	case !utf8.ValidString(text):
		return errors.New("post text is not valid UTF-8")
	default:
		return nil
	}
}

// DecodeForwardedDraft parses and validates a forwarded draft JSON payload,
// including checking that non-canned text matches its SHA-256 digest.
func DecodeForwardedDraft(r io.Reader) (ForwardedDraft, error) {
	dec := json.NewDecoder(r)
	dec.DisallowUnknownFields()
	var d ForwardedDraft
	if err := dec.Decode(&d); err != nil {
		return ForwardedDraft{}, fmt.Errorf("parse forwarded draft: %w", err)
	}
	if err := dec.Decode(&struct{}{}); !errors.Is(err, io.EOF) {
		return ForwardedDraft{}, errors.New("parse forwarded draft: trailing data after JSON object")
	}
	if err := validateForwardedDraft(d); err != nil {
		return ForwardedDraft{}, err
	}
	return d, nil
}

func validateForwardedDraft(d ForwardedDraft) error {
	switch {
	case strings.TrimSpace(d.To) == "":
		return errors.New("forwarded draft needs destination")
	case strings.TrimSpace(d.Purpose) == "":
		return errors.New("forwarded draft needs purpose")
	case strings.TrimSpace(d.Owner) == "":
		return errors.New("forwarded draft needs owner")
	}
	if d.Canned != "" {
		if d.Text != "" || d.SHA256 != "" {
			return errors.New("canned forwarded draft must not include text or sha256")
		}
		return nil
	}
	if err := ValidatePostText(d.Text); err != nil {
		return err
	}
	if d.SHA256 == "" {
		return errors.New("forwarded draft needs sha256")
	}
	if got := TextHash(d.Text); got != d.SHA256 {
		return fmt.Errorf("forwarded draft sha256 mismatch: got %q, computed %q", d.SHA256, got)
	}
	return nil
}

// ForwardDraft sends d to the hub by invoking command followed by
// `post --forwarded --json` with d encoded as JSON on stdin.
func ForwardDraft(ctx context.Context, command []string, d ForwardedDraft) (OutboxRecord, error) {
	if len(command) == 0 || strings.TrimSpace(command[0]) == "" {
		return OutboxRecord{}, errors.New("post.hubCommand is not set")
	}
	if d.Canned == "" {
		if err := ValidatePostText(d.Text); err != nil {
			return OutboxRecord{}, err
		}
		hash := TextHash(d.Text)
		if d.SHA256 == "" {
			d.SHA256 = hash
		} else if d.SHA256 != hash {
			return OutboxRecord{}, fmt.Errorf("sha256 mismatch: expected %q, got %q", d.SHA256, hash)
		}
	}
	if err := validateForwardedDraft(d); err != nil {
		return OutboxRecord{}, err
	}
	var payload bytes.Buffer
	enc := json.NewEncoder(&payload)
	enc.SetEscapeHTML(false)
	if err := enc.Encode(d); err != nil {
		return OutboxRecord{}, fmt.Errorf("encode forwarded draft: %w", err)
	}
	return execHubPost(ctx, command, payload.Bytes())
}

func execHubPost(ctx context.Context, command []string, payload []byte) (OutboxRecord, error) {
	ctx, cancel := context.WithTimeout(ctx, hubForwardTimeout)
	defer cancel()
	args := append(slices.Clip(command[1:]), "post", "--forwarded", "--json")
	// nosemgrep: go.lang.security.audit.dangerous-exec-command.dangerous-exec-command
	cmd := exec.CommandContext(ctx, command[0], args...) //nolint:gosec // G204: operator-configured hub transport command.
	cmd.Stdin = bytes.NewReader(payload)
	var stdout, stderr bytes.Buffer
	cmd.Stdout = &stdout
	cmd.Stderr = &stderr
	cmd.WaitDelay = time.Second
	if err := cmd.Run(); err != nil {
		if ctx.Err() != nil && errors.Is(ctx.Err(), context.DeadlineExceeded) {
			return OutboxRecord{}, fmt.Errorf("hubCommand %q timed out after %v", command[0], hubForwardTimeout)
		}
		if exitErr, ok := errors.AsType[*exec.ExitError](err); ok {
			code := exitErr.ExitCode()
			if code <= 0 {
				code = 1
			}
			return OutboxRecord{}, &HubError{ExitCode: code, Stderr: strings.TrimSpace(stderr.String()), Err: err}
		}
		return OutboxRecord{}, fmt.Errorf("run hubCommand %q: %w", command[0], err)
	}
	var rec OutboxRecord
	if err := json.Unmarshal(stdout.Bytes(), &rec); err != nil {
		return OutboxRecord{}, fmt.Errorf("parse hub response: %w", err)
	}
	if rec.ID <= 0 {
		return OutboxRecord{}, errors.New("hub returned invalid outbox record: missing id")
	}
	return rec, nil
}
