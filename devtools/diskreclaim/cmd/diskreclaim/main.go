// Command diskreclaim keeps free disk space above a floor by removing only
// safe, rebuildable caches and running an always-on disk-growth alarm.
package main

import (
	"context"
	"flag"
	"fmt"
	"io"
	"os"
	"os/signal"
	"time"

	"github.com/jaeyeom/experimental/devtools/diskreclaim"
	"golang.org/x/sys/unix"
)

func main() {
	ctx, stop := signal.NotifyContext(context.Background(), os.Interrupt, unix.SIGTERM)
	code := run(ctx, os.Args[1:], os.Stdout, os.Stderr, os.Environ(), diskreclaim.Dependencies{})
	stop()
	os.Exit(code)
}

func run(ctx context.Context, args []string, stdout, stderr io.Writer, env []string, deps diskreclaim.Dependencies) int {
	if code, ok := newDiskreclaimTool().Handle(ctx, args, stdout, stderr); ok {
		return code
	}
	if len(args) == 0 {
		fmt.Fprintln(stderr, "usage: diskreclaim run|status|watch")
		return 2
	}
	if deps.BaseEnv == nil {
		deps.BaseEnv = env
	}
	switch args[0] {
	case "run":
		return cmdRun(ctx, args[1:], stdout, stderr, env, deps)
	case "status":
		return cmdStatus(args[1:], stdout, stderr, env, deps)
	case "watch":
		return cmdWatch(ctx, args[1:], stdout, stderr, env, deps)
	default:
		fmt.Fprintf(stderr, "diskreclaim: unknown command %q\n", args[0])
		return 2
	}
}

func cmdRun(ctx context.Context, args []string, stdout, stderr io.Writer, env []string, deps diskreclaim.Dependencies) int {
	fs := flag.NewFlagSet("diskreclaim run", flag.ContinueOnError)
	fs.SetOutput(stderr)
	dry := fs.Bool("dry-run", false, "force dry-run even if config mode is live")
	configPath := fs.String("config", "", "config file path")
	if err := fs.Parse(args); err != nil {
		return 2
	}
	cfg, statePath, logPath, code := loadRuntimeConfig(stderr, env, *configPath)
	if code != 0 {
		return code
	}
	report, err := diskreclaim.Run(ctx, cfg, diskreclaim.RunOptions{
		ForceDryRun: *dry,
		StatePath:   statePath,
		LogPath:     logPath,
	}, deps)
	printRunReport(stdout, stderr, report)
	if err != nil {
		fmt.Fprintf(stderr, "diskreclaim: %v\n", err)
		return 1
	}
	return 0
}

func cmdStatus(args []string, stdout, stderr io.Writer, env []string, deps diskreclaim.Dependencies) int {
	fs := flag.NewFlagSet("diskreclaim status", flag.ContinueOnError)
	fs.SetOutput(stderr)
	asJSON := fs.Bool("json", false, "print JSON")
	configPath := fs.String("config", "", "config file path")
	if err := fs.Parse(args); err != nil {
		return 2
	}
	cfg, statePath, _, code := loadRuntimeConfig(stderr, env, *configPath)
	if code != 0 {
		return code
	}
	st, err := diskreclaim.LoadState(statePath)
	if err != nil {
		fmt.Fprintf(stderr, "diskreclaim: %v\n", err)
		return 1
	}
	rep := diskreclaim.BuildStatus(cfg, st, deps.Stat)
	text, err := diskreclaim.FormatStatus(rep, *asJSON)
	if err != nil {
		fmt.Fprintf(stderr, "diskreclaim: %v\n", err)
		return 1
	}
	fmt.Fprint(stdout, text)
	if rep.ReadError != "" {
		return 1
	}
	return 0
}

func cmdWatch(ctx context.Context, args []string, stdout, stderr io.Writer, env []string, deps diskreclaim.Dependencies) int {
	fs := flag.NewFlagSet("diskreclaim watch", flag.ContinueOnError)
	fs.SetOutput(stderr)
	configPath := fs.String("config", "", "config file path")
	if err := fs.Parse(args); err != nil {
		return 2
	}
	cfg, statePath, _, code := loadRuntimeConfig(stderr, env, *configPath)
	if code != 0 {
		return code
	}
	if err := watchLoop(ctx, cfg, statePath, stdout, stderr, deps); err != nil {
		fmt.Fprintf(stderr, "diskreclaim: %v\n", err)
		return 1
	}
	return 0
}

func watchLoop(ctx context.Context, cfg diskreclaim.Config, statePath string, stdout, stderr io.Writer, deps diskreclaim.Dependencies) error {
	sample := func() {
		outcome, _, err := diskreclaim.SampleAlarm(ctx, cfg, statePath, deps)
		if err != nil {
			fmt.Fprintf(stderr, "diskreclaim: alarm sample error: %v\n", err)
			return
		}
		if outcome.Triggered {
			fmt.Fprintln(stdout, outcome.NotifyArgMsg)
		} else if outcome.Rearmed {
			fmt.Fprintln(stdout, "diskreclaim: growth-alarm rearmed")
		}
	}
	sample()
	ticker := time.NewTicker(cfg.Alarm.SampleInterval)
	defer ticker.Stop()
	for {
		select {
		case <-ctx.Done():
			return nil
		case <-ticker.C:
			sample()
		}
	}
}

func loadRuntimeConfig(stderr io.Writer, env []string, configPath string) (diskreclaim.Config, string, string, int) {
	paths, err := diskreclaim.LocatePaths(env)
	if err != nil {
		fmt.Fprintf(stderr, "diskreclaim: %v\n", err)
		return diskreclaim.Config{}, "", "", 1
	}
	home := envValue(env, "HOME")
	if configPath == "" {
		configPath = paths.ConfigFile
	}
	cfg, err := diskreclaim.LoadConfig(configPath, home)
	if err != nil {
		fmt.Fprintf(stderr, "diskreclaim: %v\n", err)
		return diskreclaim.Config{}, "", "", 2
	}
	statePath := paths.StateFile
	if cfg.StateFile != "" {
		statePath = cfg.StateFile
	}
	logPath := paths.LogFile
	if cfg.LogFile != "" {
		logPath = cfg.LogFile
	}
	return cfg, statePath, logPath, 0
}

func printRunReport(stdout, stderr io.Writer, report diskreclaim.RunReport) {
	if report.Alarm.Triggered && report.Alarm.NotifyArgMsg != "" {
		fmt.Fprintln(stderr, report.Alarm.NotifyArgMsg)
	}
	for _, entry := range report.Entries {
		switch entry.Decision {
		case diskreclaim.DecisionWouldRemove:
			fmt.Fprintf(stdout, "would remove %s (%s, %s)\n", entry.Path, diskreclaim.FormatBytes(entry.EstimatedBytes), entry.Reason)
		case diskreclaim.DecisionRemoved:
			fmt.Fprintf(stdout, "removed %s (%s freed, %s)\n", entry.Path, diskreclaim.FormatBytes(entry.BytesFreed), entry.Reason)
		case diskreclaim.DecisionKeep:
			fmt.Fprintf(stdout, "keep %s (%s)\n", entry.Path, entry.Reason)
		case diskreclaim.DecisionError:
			fmt.Fprintf(stderr, "error %s (%s)\n", entry.Path, entry.Reason)
		}
	}
	if report.SummaryLine != "" {
		fmt.Fprintln(stdout, report.SummaryLine)
	}
}

func envValue(env []string, key string) string {
	prefix := key + "="
	for _, item := range env {
		if len(item) >= len(prefix) && item[:len(prefix)] == prefix {
			return item[len(prefix):]
		}
	}
	return ""
}
