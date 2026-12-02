package main

import (
	"bytes"
	"context"
	"errors"
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
	"regexp"
	"sort"
	"strings"
	"time"

	"github.com/jaeyeom/experimental/devtools/quotapace"
	"github.com/jaeyeom/experimental/devtools/quotapace/internal/collect/claude"
)

const (
	pluginPrefix  = "quotapace-collect-"
	pluginTimeout = 60 * time.Second
	// pluginMaxOutput bounds what a plugin may write to stdout.
	pluginMaxOutput = 1 << 20
	pluginMaxStderr = 64 << 10
)

var collectorNameRE = regexp.MustCompile(`^[a-z0-9][a-z0-9-]*$`)

// errOutputTooLarge is returned by capWriter past its cap.
var errOutputTooLarge = errors.New("plugin output too large")

// capWriter buffers up to max bytes and fails past that.
type capWriter struct {
	buf  bytes.Buffer
	max  int
	over bool
}

func (w *capWriter) Write(p []byte) (int, error) {
	if w.buf.Len()+len(p) > w.max {
		w.over = true
		return 0, errOutputTooLarge
	}
	n, err := w.buf.Write(p)
	if err != nil {
		return n, fmt.Errorf("buffer plugin output: %w", err)
	}
	return n, nil
}

// findPlugin resolves quotapace-collect-<name> on PATH. The name must be a
// single safe token, so it can neither traverse nor inject arguments.
func findPlugin(name string, e env) (string, error) {
	if !collectorNameRE.MatchString(name) {
		return "", usageErr("bad collector name %q (want [a-z0-9][a-z0-9-]*)", name)
	}
	for _, dir := range filepath.SplitList(e.getenv("PATH")) {
		if dir == "" || !filepath.IsAbs(dir) {
			continue
		}
		p := filepath.Join(dir, pluginPrefix+name)
		if isExecutable(p) {
			return p, nil
		}
	}
	return "", usageErr("unknown collector %q (want claude, or put %s%s on PATH; see collect --list)", name, pluginPrefix, name)
}

func isExecutable(p string) bool {
	info, err := os.Stat(p)
	return err == nil && info.Mode().IsRegular() && info.Mode().Perm()&0o111 != 0
}

// listCollectors prints the built-in collector and PATH plugins.
func listCollectors(args []string, e env) (int, error) {
	if len(args) != 0 {
		return 0, usageErr("collect --list takes no arguments")
	}
	seen := map[string]string{}
	for _, dir := range filepath.SplitList(e.getenv("PATH")) {
		if dir == "" || !filepath.IsAbs(dir) {
			continue
		}
		entries, err := os.ReadDir(dir)
		if err != nil {
			continue
		}
		for _, ent := range entries {
			name, ok := strings.CutPrefix(ent.Name(), pluginPrefix)
			p := filepath.Join(dir, ent.Name())
			if _, dup := seen[name]; ok && !dup && collectorNameRE.MatchString(name) && name != "claude" && isExecutable(p) {
				seen[name] = p
			}
		}
	}
	names := make([]string, 0, len(seen))
	for n := range seen {
		names = append(names, n)
	}
	sort.Strings(names)
	fmt.Fprintln(e.stdout, "claude\tbuilt-in")
	for _, n := range names {
		fmt.Fprintf(e.stdout, "%s\t%s\n", n, seen[n])
	}
	return 0, nil
}

// runCollectPlugin runs quotapace-collect-<name>, which prints reading
// JSON lines on stdout (diagnostics on stderr). Exit 2 from the plugin
// means no usage data and is propagated.
func runCollectPlugin(name string, args []string, store quotapace.Store, e env) (int, error) {
	path, err := findPlugin(name, e)
	if err != nil {
		return 0, err
	}
	opts, err := parseCollectClaudeOpts(name, args, e)
	if err != nil {
		return 0, err
	}
	if opts.format == claude.OutputJSON {
		return 0, usageErr("collect %s: --json is only for the claude collector; use --jsonl", name)
	}
	out, code, err := execPlugin(path, name, e)
	if err != nil || code != 0 {
		return code, err
	}
	profile := opts.profile
	if profile == "" {
		profile = name
	}
	now := e.now()
	readings, err := quotapace.ParseReadingsJSONL(bytes.NewReader(out), profile, "plugin:"+name, now)
	if err != nil {
		return 0, fmt.Errorf("collect %s: bad plugin output: %w", name, err)
	}
	recordOut := e.stdout
	if opts.format != claude.OutputHuman {
		recordOut = e.stderr
	}
	if opts.profile != "" {
		for _, r := range readings {
			if err := recordOne(store, r, opts.autoStart, recordOut); err != nil {
				return 0, err
			}
		}
	}
	if opts.format == claude.OutputHuman {
		for _, r := range readings {
			fmt.Fprintf(e.stdout, "%s %s %.0f%% resets %s\n", r.Profile, r.Window, r.Percent, r.ResetsAt.UTC().Format("2006-01-02 15:04 MST"))
		}
		return 0, nil
	}
	if _, err := e.stdout.Write(out); err != nil {
		return 0, fmt.Errorf("collect %s: %w", name, err)
	}
	return 0, nil
}

// execPlugin runs the plugin directly (no shell, no arguments) with a
// timeout and bounded output, forwarding its stderr.
func execPlugin(path, name string, e env) ([]byte, int, error) {
	ctx := e.ctx
	if ctx == nil {
		ctx = context.Background()
	}
	ctx, cancel := context.WithTimeout(ctx, pluginTimeout)
	defer cancel()
	stdout := &capWriter{max: pluginMaxOutput}
	stderr := &capWriter{max: pluginMaxStderr}
	// path was resolved from a validated name on PATH; no shell, no args.
	// nosemgrep: go.lang.security.audit.dangerous-exec-command.dangerous-exec-command
	cmd := exec.CommandContext(ctx, path)
	cmd.Stdout = stdout
	cmd.Stderr = stderr
	cmd.WaitDelay = time.Second
	runErr := cmd.Run()
	// Forward whatever diagnostics fit.
	_, _ = e.stderr.Write(stderr.buf.Bytes())
	var exitErr *exec.ExitError
	switch {
	case runErr == nil:
		return stdout.buf.Bytes(), 0, nil
	case stdout.over:
		return nil, 0, fmt.Errorf("collect %s: output over %d bytes", name, pluginMaxOutput)
	case ctx.Err() != nil:
		return nil, 0, fmt.Errorf("collect %s: %w (timeout %s)", name, ctx.Err(), pluginTimeout)
	case errors.As(runErr, &exitErr) && exitErr.ExitCode() == exitCollectNoData:
		fmt.Fprintf(e.stderr, "no usage data (%s%s exited %d)\n", pluginPrefix, name, exitCollectNoData)
		return nil, exitCollectNoData, nil
	default:
		return nil, 0, fmt.Errorf("collect %s: %w", name, runErr)
	}
}
