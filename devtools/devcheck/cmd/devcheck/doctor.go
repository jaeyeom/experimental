package main

import (
	"context"
	"errors"
	"flag"
	"fmt"
	"io"
	"slices"
	"strings"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/plan"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/render"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/repo"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/stack"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/usercfg"
)

type doctorFlags struct {
	offline    bool
	jsonOut    bool
	configPath string
	targetPath string
}

func runDoctor(ctx context.Context, args []string, stdout, stderr io.Writer) int {
	df, err := parseDoctorArgs(args, stderr)
	if err != nil {
		if errors.Is(err, flag.ErrHelp) {
			return 0
		}
		return 2
	}

	prof, specs, cfg, cfgErr, err := inspectForDoctor(ctx, df.targetPath, df.configPath)
	if err != nil {
		fmt.Fprintf(stderr, "Error: %v\n", err)
		return 1
	}

	doc, err := buildDoctorReport(prof, specs, df.offline, stack.OSProber{}, cfg, cfgErr)
	if err != nil {
		fmt.Fprintf(stderr, "Error: %v\n", err)
		return 1
	}
	if err := render.WriteDoctor(stdout, doc, df.jsonOut); err != nil {
		fmt.Fprintf(stderr, "Error: %v\n", err)
		return 1
	}
	if doc.Status == render.DoctorStatusFail {
		return 1
	}
	return 0
}

func inspectForDoctor(ctx context.Context, targetPath, configPath string) (*profile.RepoProfile, []stack.ToolSpec, *usercfg.Config, error, error) {
	dir, err := resolveDir(targetPath)
	if err != nil {
		return nil, nil, nil, nil, err
	}
	resolvedCfg, err := resolveOptionalConfigPath(configPath)
	if err != nil {
		return nil, nil, nil, nil, err
	}
	cfg, cfgErr := usercfg.Load(dir, resolvedCfg)
	var ignore []string
	var activeCfg *usercfg.Config
	if cfgErr != nil {
		cfgErr = fmt.Errorf("load config: %w", cfgErr)
	} else if cfg != nil {
		ignore = cfg.Ignore
		activeCfg = cfg
	}
	idx, err := repo.Open(ctx, dir, repo.Options{IgnorePatterns: ignore})
	if err != nil {
		return nil, nil, nil, nil, fmt.Errorf("open repository: %w", err)
	}
	prof, specs, err := stack.DefaultRegistry().InspectWithConfig(idx, stack.OSProber{}, activeCfg)
	if err != nil {
		return nil, nil, nil, nil, fmt.Errorf("inspect repository: %w", err)
	}
	return prof, specs, activeCfg, cfgErr, nil
}

func parseDoctorArgs(args []string, stderr io.Writer) (doctorFlags, error) {
	fs := flag.NewFlagSet("devcheck doctor", flag.ContinueOnError)
	fs.SetOutput(stderr)
	fs.Usage = func() {
		fmt.Fprintf(stderr, "Usage: devcheck doctor [OPTIONS] [PATH]\n\n")
		fmt.Fprintf(stderr, "Check repo-relevant stacks, configs, available tools, and missing tools.\n\n")
		fmt.Fprintf(stderr, "Options:\n")
		fs.PrintDefaults()
	}
	var df doctorFlags
	fs.BoolVar(&df.offline, "offline", false, "Skip network-dependent checks (preserved for toolcli compatibility)")
	fs.BoolVar(&df.jsonOut, "json", false, "Emit JSON report compatible with toolcli conventions")
	fs.StringVar(&df.configPath, "config", "", "Path to .devcheck.yaml configuration file")

	if err := fs.Parse(args); err != nil {
		if errors.Is(err, flag.ErrHelp) {
			return doctorFlags{}, flag.ErrHelp
		}
		return doctorFlags{}, fmt.Errorf("parse doctor flags: %w", err)
	}
	if fs.NArg() > 1 {
		extraErr := fmt.Errorf("unexpected extra arguments: %s", strings.Join(fs.Args()[1:], " "))
		fmt.Fprintln(stderr, extraErr)
		return doctorFlags{}, extraErr
	}
	if fs.NArg() == 1 {
		df.targetPath = fs.Arg(0)
	}
	return df, nil
}

func buildDoctorReport(prof *profile.RepoProfile, specs []stack.ToolSpec, offline bool, prober stack.ToolProber, cfg *usercfg.Config, cfgErr error) (*render.DoctorReport, error) {
	directPlan, err := plan.Build(prof, specs, plan.Options{
		Mode:   plan.ModeCheck,
		Direct: true,
		Prober: prober,
		Config: cfg,
	})
	if err != nil {
		return nil, fmt.Errorf("build doctor plan: %w", err)
	}

	neededMissing := collectUncoveredTools(directPlan)
	rootBuildCmds := collectRootBuildCommands(prof)

	var available []profile.ToolStatus
	var missing []profile.ToolStatus
	for _, ts := range prof.ToolHealth {
		if ts.Available {
			available = append(available, ts)
			continue
		}
		if neededMissing[ts.Name] || isExplicitlyRequired(ts, rootBuildCmds) {
			missing = append(missing, ts)
		}
	}

	stacks := collectStackNames(prof)
	configs := collectAllConfigs(prof)
	status := render.DoctorStatusOK
	if len(missing) > 0 || cfgErr != nil {
		status = render.DoctorStatusFail
	}

	checks := buildDoctorChecks(prof.Root, stacks, configs, available, missing, offline, cfg, cfgErr)
	return &render.DoctorReport{
		Tool:      "devcheck",
		Status:    status,
		Offline:   offline,
		Root:      prof.Root,
		Name:      prof.Name,
		Stacks:    stacks,
		Configs:   configs,
		Available: available,
		Missing:   missing,
		Checks:    checks,
	}, nil
}

func collectUncoveredTools(p *plan.ExecutionPlan) map[string]bool {
	needed := make(map[string]bool)
	for _, stage := range p.Stages {
		for _, step := range stage.Steps {
			if step.Skipped && len(step.MissingTools) > 0 {
				needed[step.MissingTools[0]] = true
			}
		}
	}
	return needed
}

func collectRootBuildCommands(prof *profile.RepoProfile) map[string]bool {
	cmds := make(map[string]bool)
	for _, bs := range prof.BuildSystems {
		if bs.Root != "" && bs.Root != "." {
			continue
		}
		switch bs.Name {
		case "make", "just", "bazel":
			cmds[bs.Name] = true
			if bs.Kind != "" {
				cmds[bs.Kind] = true
			}
		}
	}
	return cmds
}

func isExplicitlyRequired(ts profile.ToolStatus, rootBuildCmds map[string]bool) bool {
	if rootBuildCmds[ts.Name] {
		return true
	}
	for _, req := range ts.RequiredBy {
		if req == "package.json" {
			continue
		}
		if strings.Contains(req, ".") {
			return true
		}
	}
	return false
}

func collectStackNames(prof *profile.RepoProfile) []string {
	set := make(map[string]struct{})
	for _, bs := range prof.BuildSystems {
		set[bs.Name] = struct{}{}
	}
	for _, u := range prof.Units {
		for _, lang := range u.Languages {
			set[lang.Name] = struct{}{}
		}
	}
	out := make([]string, 0, len(set))
	for name := range set {
		out = append(out, name)
	}
	slices.Sort(out)
	return out
}

func collectAllConfigs(prof *profile.RepoProfile) map[string]string {
	out := make(map[string]string)
	for k, v := range prof.ConfigFiles {
		out[k] = v
	}
	for _, bs := range prof.BuildSystems {
		for k, v := range bs.Configs {
			if strings.HasPrefix(k, "tool.") {
				continue
			}
			if _, exists := out[k]; !exists {
				out[k] = v
			}
		}
	}
	for _, u := range prof.Units {
		for k, v := range u.Configs {
			if _, exists := out[k]; !exists {
				out[k] = v
			}
		}
	}
	if len(out) == 0 {
		return nil
	}
	return out
}

func buildDoctorChecks(root string, stacks []string, configs map[string]string, available, missing []profile.ToolStatus, offline bool, cfg *usercfg.Config, cfgErr error) []render.DoctorCheck {
	checks := []render.DoctorCheck{
		{
			Name:   "stacks",
			Status: render.DoctorStatusOK,
			Detail: joinOrDefault(stacks, "none detected"),
		},
		{
			Name:   "configs",
			Status: render.DoctorStatusOK,
			Detail: fmt.Sprintf("%d detected", len(configs)),
		},
	}
	if cfgErr != nil {
		checks = append(checks, render.DoctorCheck{
			Name:   "config",
			Status: render.DoctorStatusFail,
			Detail: cfgErr.Error(),
			Hint:   "fix .devcheck.yaml schema or --config path",
		})
	} else if cfg != nil {
		checks = append(checks, render.DoctorCheck{
			Name:   "config",
			Status: render.DoctorStatusOK,
			Detail: cfg.DisplayPath(root) + " (valid)",
		})
	}
	if offline {
		checks = append(checks, render.DoctorCheck{
			Name:   "revision",
			Status: render.DoctorStatusOK,
			Detail: "skipped (--offline)",
		})
	}
	if len(missing) > 0 {
		names := make([]string, len(missing))
		for i, ts := range missing {
			names[i] = ts.Name
		}
		checks = append(checks, render.DoctorCheck{
			Name:   "repo-tools",
			Status: render.DoctorStatusFail,
			Detail: "missing: " + strings.Join(names, ", "),
			Hint:   "install missing tools and ensure they are on PATH",
		})
		return checks
	}
	availNames := make([]string, len(available))
	for i, ts := range available {
		availNames[i] = ts.Name
	}
	checks = append(checks, render.DoctorCheck{
		Name:   "repo-tools",
		Status: render.DoctorStatusOK,
		Detail: joinOrDefault(availNames, "none required"),
	})
	return checks
}

func joinOrDefault(items []string, fallback string) string {
	if len(items) == 0 {
		return fallback
	}
	return strings.Join(items, ", ")
}
