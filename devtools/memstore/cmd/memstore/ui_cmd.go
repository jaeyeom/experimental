package main

import (
	"fmt"

	tea "github.com/charmbracelet/bubbletea"

	"github.com/jaeyeom/experimental/devtools/memstore"
	"github.com/jaeyeom/experimental/devtools/memstore/tui"
)

func (a *app) cmdUI(args []string) int {
	return a.runUI("ui", "memstore ui [--tab triage|browse] [--vault V] [--profile P] [--by C] [--reason R]", "triage", args)
}

func (a *app) cmdBrowse(args []string) int {
	return a.runUI("browse", "memstore browse [--vault V] [--profile P] [--by C] [--reason R]", "browse", args)
}

func (a *app) runUI(name, usage, defaultTab string, args []string) int {
	fs := a.flags(name, usage)
	var tab, vaultName string
	var opts commonOpts
	fs.StringVar(&tab, "tab", defaultTab, "initial tab (triage or browse)")
	fs.StringVar(&vaultName, "vault", "", "vault filter")
	a.addCommonFlags(fs, &opts)
	if _, ok := a.parse(fs, args, 0, 0); !ok {
		return exitUsage
	}
	var initial tui.Tab
	switch tab {
	case "triage":
		initial = tui.TabTriage
	case "browse":
		initial = tui.TabBrowse
	default:
		a.errorf("invalid --tab %q (want triage or browse)", tab)
		return exitUsage
	}

	// Refuse before touching the terminal if the profile is missing or invalid.
	cfg, err := a.loadConfig()
	if err != nil {
		a.errorf("%v", err)
		return exitError
	}
	profile, _ := a.resolveActor(opts)
	if _, err := memstore.ResolveProfile(cfg, profile); err != nil {
		a.errorf("%v", err)
		return exitUsage
	}
	svc, actor, code := a.openService(opts)
	if code != exitOK {
		return code
	}
	defer svc.Close()

	model := tui.NewModel(tui.NewServiceBackend(svc), tui.Options{Tab: initial, Vault: vaultName, Actor: actor})
	if _, err := tea.NewProgram(model, tea.WithAltScreen()).Run(); err != nil {
		a.errorf("%v", fmt.Errorf("run ui: %w", err))
		return exitError
	}
	return exitOK
}
