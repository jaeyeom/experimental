package main

import (
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"log/slog"
	"os"
	"os/signal"
	"strings"
	"sync/atomic"

	"github.com/jaeyeom/experimental/devtools/slackwatch"
	"golang.org/x/sys/unix"
)

func cmdReloadConfig(configPath string, args []string, stdout, stderr io.Writer) int {
	fs := newFlagSet("reload-config", stderr)
	asJSON := fs.Bool("json", false, "print JSON")
	pos, err := parseInterspersed(fs, args)
	if err != nil {
		return 2
	}
	if len(pos) != 0 {
		return usageErr(stderr, errors.New("reload-config takes no arguments"))
	}
	sockPath, loadErr := reloadSocketPath(configPath)
	res, err := slackwatch.SendReload(sockPath)
	if err != nil {
		if loadErr != nil && errors.Is(err, slackwatch.ErrDaemonNotRunning) {
			err = fmt.Errorf("config is invalid (%w) and %w", loadErr, err)
		}
		if *asJSON {
			_ = writeJSON(stdout, stderr, slackwatch.ReloadResult{
				OK:           false,
				Applied:      []string{},
				NeedsRestart: []string{},
				Error:        err.Error(),
			})
			return 1
		}
		return fail(stderr, fmt.Errorf("reload-config: %w", err))
	}
	if *asJSON {
		if code := writeJSON(stdout, stderr, res); code != 0 {
			return code
		}
		if !res.OK {
			return 1
		}
		return 0
	}
	if !res.OK {
		return fail(stderr, fmt.Errorf("reload-config: %s", res.Error))
	}
	printReloadResult(stdout, res)
	return 0
}

func printReloadResult(w io.Writer, res slackwatch.ReloadResult) {
	switch {
	case len(res.Applied) == 0 && len(res.NeedsRestart) == 0:
		fmt.Fprintln(w, "config reloaded: no changes")
	case len(res.Applied) > 0:
		fmt.Fprintf(w, "config reloaded: applied %s\n", strings.Join(res.Applied, ", "))
	default:
		fmt.Fprintln(w, "config reloaded: no live changes")
	}
	if len(res.NeedsRestart) > 0 {
		fmt.Fprintf(w, "needs restart: %s\n", strings.Join(res.NeedsRestart, ", "))
	}
}

// reloadSocketPath locates the daemon's control socket even when the
// config file has validation or syntax errors so the daemon still
// receives and logs the failed reload.
func reloadSocketPath(configPath string) (string, error) {
	cfg, loadErr := slackwatch.LoadConfig(configPath)
	if loadErr == nil {
		return slackwatch.ControlSocketPath(cfg.DBPath), nil
	}
	if data, err := os.ReadFile(configPath); err == nil {
		var partial struct {
			DBPath string `json:"dbPath"`
		}
		if json.Unmarshal(data, &partial) == nil && partial.DBPath != "" {
			return slackwatch.ControlSocketPath(partial.DBPath), loadErr
		}
	}
	return slackwatch.ControlSocketPath(slackwatch.DefaultDBPath()), loadErr
}

func notifyPinReload(dbPath string, stderr io.Writer) {
	res, err := slackwatch.SendReload(slackwatch.ControlSocketPath(dbPath))
	if err != nil {
		if !errors.Is(err, slackwatch.ErrDaemonNotRunning) {
			fmt.Fprintf(stderr, "slackwatch: warning: pin saved, but config reload failed: %v\n", err)
		}
		return
	}
	if !res.OK {
		fmt.Fprintf(stderr, "slackwatch: warning: pin saved, but config reload failed: %s\n", res.Error)
	}
}

// liveDecider builds a Decider from the current live config on each call
// so decideCommand, post.decideOwner, and post.decideNotifyPane reload live.
type liveDecider struct {
	get func() slackwatch.Config
}

func (d liveDecider) Ask(ctx context.Context, owner, question, verbatim string) (string, error) {
	return newDecider(d.get()).Ask(ctx, owner, question, verbatim) //nolint:wrapcheck // Preserves underlying decider error.
}

func (d liveDecider) Show(ctx context.Context, id string) (slackwatch.DecideItem, error) {
	return newDecider(d.get()).Show(ctx, id) //nolint:wrapcheck // Preserves underlying decider error.
}

func (d liveDecider) Done(ctx context.Context, id, outcome string) error {
	return newDecider(d.get()).Done(ctx, id, outcome) //nolint:wrapcheck // Preserves underlying decider error.
}

func (d liveDecider) DoneQuiet(ctx context.Context, id, outcome string) error {
	return newDecider(d.get()).DoneQuiet(ctx, id, outcome) //nolint:wrapcheck // Preserves underlying decider error.
}

func (d liveDecider) Reply(ctx context.Context, id, text string) error {
	return newDecider(d.get()).Reply(ctx, id, text) //nolint:wrapcheck // Preserves underlying decider error.
}

func (d liveDecider) ReplyOptions(ctx context.Context, id, text, verbatim string) error {
	return newDecider(d.get()).ReplyOptions(ctx, id, text, verbatim) //nolint:wrapcheck // Preserves underlying decider error.
}

func startConfigReload(
	ctx context.Context,
	configPath string,
	live *slackwatch.LiveConfig,
	liveNames *atomic.Pointer[slackwatch.Names],
	store *slackwatch.Store,
	info slackwatch.UserInfoGetter,
	intervalChanged chan<- struct{},
	logger *slog.Logger,
) (func(), error) {
	reloader := &slackwatch.ConfigReloader{
		Path:   configPath,
		Live:   live,
		Logger: logger,
		OnApply: func(effective slackwatch.Config) {
			if liveNames != nil {
				liveNames.Store(slackwatch.NewNames(effective.Names, store, info, logger))
			}
			if intervalChanged != nil {
				select {
				case intervalChanged <- struct{}{}:
				default:
				}
			}
		},
	}
	ctl, err := slackwatch.StartControlServer(slackwatch.ControlSocketPath(live.Get().DBPath), reloader.Reload, logger)
	if err != nil {
		return nil, fmt.Errorf("start control server: %w", err)
	}
	hup := make(chan os.Signal, 1)
	signal.Notify(hup, unix.SIGHUP)
	hupCtx, cancelHup := context.WithCancel(ctx)
	done := make(chan struct{})
	go func() {
		defer close(done)
		for {
			select {
			case <-hupCtx.Done():
				return
			case <-hup:
				reloader.Reload()
			}
		}
	}()
	return func() {
		signal.Stop(hup)
		cancelHup()
		<-done
		if err := ctl.Close(); err != nil {
			logger.Warn("slackwatch serve: close control socket", "error", err)
		}
	}, nil
}
