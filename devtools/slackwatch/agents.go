package slackwatch

import (
	"bytes"
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"os/exec"
	"slices"
	"strings"
	"time"
)

// agentbusListTimeout and ownerCheckTimeout bound external bus queries.
const (
	agentbusListTimeout = 5 * time.Second
	ownerCheckTimeout   = 5 * time.Second
)

// AgentbusNames runs `agentbus list --json` and returns the agent names.
// The error does not include command output beyond a short stderr summary.
func AgentbusNames(ctx context.Context) ([]string, error) {
	path, err := exec.LookPath("agentbus")
	if err != nil {
		return nil, errors.New("agentbus not on PATH")
	}
	ctx, cancel := context.WithTimeout(ctx, agentbusListTimeout)
	defer cancel()
	// nosemgrep: go.lang.security.audit.dangerous-exec-command.dangerous-exec-command
	cmd := exec.CommandContext(ctx, path, "list", "--json") //nolint:gosec // G204: fixed argv, path from LookPath.
	var stdout, stderr bytes.Buffer
	cmd.Stdout = &stdout
	cmd.Stderr = &stderr
	if err := cmd.Run(); err != nil {
		msg := strings.TrimSpace(stderr.String())
		if msg == "" {
			msg = err.Error()
		}
		return nil, fmt.Errorf("agentbus list: %s", msg)
	}
	var rows []struct {
		Name string `json:"name"`
	}
	if err := json.Unmarshal(stdout.Bytes(), &rows); err != nil {
		return nil, fmt.Errorf("agentbus list: parse output: %w", err)
	}
	names := make([]string, 0, len(rows))
	for _, row := range rows {
		if row.Name != "" {
			names = append(names, row.Name)
		}
	}
	return names, nil
}

// OwnerRefusalError reports that the requested or omitted --owner is
// disallowed, which the CLI surfaces with exit code 2.
type OwnerRefusalError struct {
	Msg string
}

// Error returns the refusal message.
func (e *OwnerRefusalError) Error() string { return e.Msg }

// HeldOwnerNames runs command with sh -c and parses the names the caller
// holds. Empty command returns nil without running a subprocess.
func HeldOwnerNames(ctx context.Context, command string) ([]string, error) {
	cmdStr := strings.TrimSpace(command)
	if cmdStr == "" {
		return nil, nil
	}
	ctx, cancel := context.WithTimeout(ctx, ownerCheckTimeout)
	defer cancel()
	// nosemgrep: go.lang.security.audit.dangerous-exec-command.dangerous-exec-command
	cmd := exec.CommandContext(ctx, "sh", "-c", cmdStr) //nolint:gosec // G204: command is operator config.
	var stdout, stderr bytes.Buffer
	cmd.Stdout = &stdout
	cmd.Stderr = &stderr
	cmd.WaitDelay = time.Second
	if err := cmd.Run(); err != nil {
		if ctx.Err() != nil && errors.Is(ctx.Err(), context.DeadlineExceeded) {
			return nil, fmt.Errorf("ownerCheckCommand %q timed out after %v", cmdStr, ownerCheckTimeout)
		}
		msg := strings.TrimSpace(stderr.String())
		if msg == "" {
			msg = err.Error()
		}
		return nil, fmt.Errorf("ownerCheckCommand %q: %s", cmdStr, msg)
	}
	return ParseHeldNames(stdout.Bytes())
}

// ParseHeldNames parses the stdout of agentbus whoami or a compatible
// ownerCheckCommand into held agent names. It supports JSON arrays/objects
// and line-based agentbus whoami output (including "when:" lines and raw
// herdr handles when no names are registered).
func ParseHeldNames(raw []byte) ([]string, error) {
	trimmed := bytes.TrimSpace(raw)
	if len(trimmed) == 0 {
		return nil, nil
	}
	if trimmed[0] == '[' || trimmed[0] == '{' {
		return parseHeldNamesJSON(trimmed)
	}
	return parseHeldNamesLines(string(trimmed)), nil
}

func parseHeldNamesJSON(raw []byte) ([]string, error) {
	if raw[0] == '[' {
		return parseHeldNamesJSONArray(raw)
	}
	var obj struct {
		Name  string          `json:"name"`
		Names json.RawMessage `json:"names"`
	}
	if err := json.Unmarshal(raw, &obj); err != nil {
		return nil, fmt.Errorf("parse owner check JSON: %w", err)
	}
	if namesRaw := bytes.TrimSpace(obj.Names); len(namesRaw) > 0 && !bytes.Equal(namesRaw, []byte("null")) {
		return parseHeldNamesJSONArray(namesRaw)
	}
	if obj.Name != "" {
		return cleanHeldNames([]string{obj.Name}), nil
	}
	return nil, nil
}

func parseHeldNamesJSONArray(raw []byte) ([]string, error) {
	var strs []string
	if err := json.Unmarshal(raw, &strs); err == nil {
		return cleanHeldNames(strs), nil
	}
	var rows []struct {
		Name string `json:"name"`
	}
	if err := json.Unmarshal(raw, &rows); err == nil {
		names := make([]string, 0, len(rows))
		for _, r := range rows {
			names = append(names, r.Name)
		}
		return cleanHeldNames(names), nil
	}
	return nil, errors.New("parse owner check JSON: expected array of names or objects with \"name\"")
}

func parseHeldNamesLines(s string) []string {
	lines := strings.Split(s, "\n")
	var names []string
	for _, line := range lines {
		line = strings.TrimSpace(line)
		if line == "" {
			continue
		}
		lower := strings.ToLower(line)
		if strings.HasPrefix(lower, "when:") || strings.HasPrefix(lower, "handle:") {
			continue
		}
		if isRawHandle(line) {
			continue
		}
		names = append(names, line)
	}
	return cleanHeldNames(names)
}

func isRawHandle(line string) bool {
	scheme, rest, ok := strings.Cut(line, ":")
	if !ok || scheme == "" {
		return false
	}
	return scheme == "herdr" || strings.Count(rest, "/") >= 2
}

func cleanHeldNames(in []string) []string {
	out := make([]string, 0, len(in))
	for _, name := range in {
		name = strings.TrimSpace(name)
		if name == "" || slices.Contains(out, name) {
			continue
		}
		out = append(out, name)
	}
	return out
}

// ResolveOwner validates --owner against the caller's held names from
// cfg.OwnerCheckCommand, or defaults to the single held name when --owner
// is omitted. When unchecked is true, --owner is required and accepted
// without running OwnerCheckCommand. When OwnerCheckCommand is disabled
// (empty), an omitted --owner errors if required is true and otherwise
// returns hasOwner false.
func ResolveOwner(ctx context.Context, cfg Config, owner string, ownerSet, unchecked, required bool) (string, bool, error) {
	trimmed := strings.TrimSpace(owner)
	if unchecked {
		if !ownerSet || trimmed == "" {
			return "", false, &OwnerRefusalError{Msg: "--owner is required when --owner-unchecked is set"}
		}
		return trimmed, true, nil
	}
	if ownerSet && trimmed == "" {
		return "", false, &OwnerRefusalError{Msg: "--owner must not be empty"}
	}
	cmd := strings.TrimSpace(cfg.OwnerCheckCommand)
	if cmd == "" {
		if ownerSet {
			return trimmed, true, nil
		}
		if required {
			return "", false, &OwnerRefusalError{Msg: "post needs --owner when ownerCheckCommand is disabled"}
		}
		return "", false, nil
	}
	held, err := HeldOwnerNames(ctx, cmd)
	if err != nil {
		return "", false, fmt.Errorf("%w (pass --owner with --owner-unchecked to skip)", err)
	}
	return matchHeldOwner(trimmed, ownerSet, held)
}

func matchHeldOwner(owner string, ownerSet bool, held []string) (string, bool, error) {
	if ownerSet {
		if slices.Contains(held, owner) {
			return owner, true, nil
		}
		heldList := "(none)"
		if len(held) > 0 {
			heldList = strings.Join(held, ", ")
		}
		return "", false, &OwnerRefusalError{
			Msg: fmt.Sprintf("owner %q is not held by caller; held names: %s (pass --owner-unchecked to override)", owner, heldList),
		}
	}
	switch len(held) {
	case 1:
		return held[0], true, nil
	case 0:
		return "", false, &OwnerRefusalError{
			Msg: "cannot determine default --owner: caller holds no names (pass --owner with --owner-unchecked to override)",
		}
	default:
		return "", false, &OwnerRefusalError{
			Msg: fmt.Sprintf("cannot determine default --owner: caller holds multiple names (%s); pass --owner to choose one", strings.Join(held, ", ")),
		}
	}
}
