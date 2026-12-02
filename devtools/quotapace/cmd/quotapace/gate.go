package main

import (
	"context"
	"encoding/json"
	"fmt"
	"strconv"
	"time"

	"github.com/jaeyeom/experimental/devtools/quotapace"
)

func runGate(args []string, store quotapace.Store, e env) (int, error) {
	fs := newFlags("gate", e)
	profile := fs.String("profile", "", "profile (reads only this profile)")
	window := fs.String("window", "7d", "window, such as 7d or 5h")
	minGap := fs.Float64("min-gap", 0, "minimum headroom gap in percentage points")
	minGapLine := fs.String("min-gap-line", "", "minimum gap against the plan line; with --min-gap-amber, all given thresholds must hold")
	minGapAmber := fs.String("min-gap-amber", "", "minimum gap against the amber line")
	reopenGap := fs.Float64("reopen-gap", 0, "once closed, reopen only when every gap is this much above its threshold")
	recentFlag := fs.String("recent", "6h", "span for the recent pace in the hours-until-closed estimate")
	against := fs.String("against", quotapace.AgainstLine, "reference line to measure headroom against: line or amber")
	staleFlag := fs.String("stale", "6h", "fail closed when reading is older than this (0 disables)")
	asJSON := fs.Bool("json", false, "print gate result as JSON")
	watch := fs.Bool("watch", false, "poll periodically and notify when gap crosses --min-gap")
	everyFlag := fs.String("every", "1m", "poll interval in --watch mode")
	notifyCmd := fs.String("notify-cmd", "", "command run on crossing with gate JSON on stdin; split like a shell with quotes, but no shell is run (default $QUOTAPACE_NOTIFY_CMD)")
	if err := parse(fs, args); err != nil {
		return 0, err
	}
	if *profile == "" {
		return 0, usageErr("gate needs --profile")
	}
	if err := quotapace.CheckProfileName(*profile); err != nil {
		return 0, usageErr("%v", err)
	}
	if _, err := quotapace.WindowLength(*window); err != nil {
		return 0, usageErr("--window: %v", err)
	}
	if *against != quotapace.AgainstLine && *against != quotapace.AgainstAmber {
		return 0, usageErr("--against %q: want line or amber", *against)
	}
	var stale time.Duration
	if *staleFlag != "0" {
		d, err := quotapace.ParseDuration(*staleFlag)
		if err != nil {
			return 0, usageErr("--stale: %v", err)
		}
		stale = d
	}
	every, err := quotapace.ParseDuration(*everyFlag)
	if err != nil {
		return 0, usageErr("--every: %v", err)
	}

	opts := quotapace.GateOptions{
		Profile:   *profile,
		Window:    *window,
		MinGap:    *minGap,
		Stale:     stale,
		Against:   *against,
		ReopenGap: *reopenGap,
	}
	if err := parseMinGaps(&opts, *minGapLine, *minGapAmber, *recentFlag); err != nil {
		return 0, err
	}
	if !*watch {
		now := e.now()
		res, err := store.Gate(opts, now)
		if err != nil {
			return 0, fmt.Errorf("gate: %w", err)
		}
		if err := writeGateOutput(e, res, now, *asJSON); err != nil {
			return 0, err
		}
		return res.Exit, nil
	}

	argv, err := notifyArgv(*notifyCmd, e)
	if err != nil {
		return 0, err
	}
	return watchGate(store, opts, every, argv, *asJSON, e)
}

func watchGate(store quotapace.Store, opts quotapace.GateOptions, every time.Duration, argv []string, asJSON bool, e env) (int, error) {
	ctx := e.ctx
	if ctx == nil {
		ctx = context.Background()
	}
	after := e.after
	if after == nil {
		after = time.After
	}
	var watcher quotapace.GateWatcher
	for {
		now := e.now()
		res, err := store.Gate(opts, now)
		if err != nil {
			return 0, fmt.Errorf("gate: %w", err)
		}
		if watcher.Step(res) {
			if err := writeGateOutput(e, res, now, asJSON); err != nil {
				return 0, err
			}
			if len(argv) > 0 {
				payload, err := json.Marshal(res)
				if err != nil {
					return 0, fmt.Errorf("encode gate: %w", err)
				}
				if err := e.notify(argv, string(payload)+"\n"); err != nil {
					return 0, err
				}
			}
		}
		select {
		case <-ctx.Done():
			return 0, nil
		case <-after(every):
		}
	}
}

func writeGateOutput(e env, res quotapace.GateResult, now time.Time, asJSON bool) error {
	if asJSON {
		data, err := json.MarshalIndent(res, "", "  ")
		if err != nil {
			return fmt.Errorf("encode gate: %w", err)
		}
		fmt.Fprintln(e.stdout, string(data))
		return nil
	}
	fmt.Fprintln(e.stdout, res.Line(now))
	return nil
}

func parseMinGaps(opts *quotapace.GateOptions, line, amber, recentFlag string) error {
	for _, f := range []struct {
		name string
		val  string
		dst  **float64
	}{{"min-gap-line", line, &opts.MinGapLine}, {"min-gap-amber", amber, &opts.MinGapAmber}} {
		if f.val == "" {
			continue
		}
		v, err := strconv.ParseFloat(f.val, 64)
		if err != nil {
			return usageErr("--%s: %v", f.name, err)
		}
		*f.dst = &v
	}
	recent, err := quotapace.ParseDuration(recentFlag)
	if err != nil {
		return usageErr("--recent: %v", err)
	}
	opts.Recent = recent
	if opts.ReopenGap < 0 {
		return usageErr("--reopen-gap must not be negative")
	}
	return nil
}
