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
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/stack"
)

func runDoctor(ctx context.Context, args []string, stdout, stderr io.Writer) int {
	offline, jsonOut, targetPath, err := parseDoctorArgs(args, stderr)
	if err != nil {
		if errors.Is(err, flag.ErrHelp) {
			return 0
		}
		return 2
	}

	prof, specs, _, err := inspectRepository(ctx, targetPath)
	if err != nil {
		fmt.Fprintf(stderr, "Error: %v\n", err)
		return 1
	}

	doc, err := buildDoctorReport(prof, specs, offline, stack.OSProber{})
	if err != nil {
		fmt.Fprintf(stderr, "Error: %v\n", err)
		return 1
	}
	if err := render.WriteDoctor(stdout, doc, jsonOut); err != nil {
		fmt.Fprintf(stderr, "Error: %v\n", err)
		return 1
	}
	if len(doc.Missing) > 0 {
		return 1
	}
	return 0
}

func parseDoctorArgs(args []string, stderr io.Writer) (offline, jsonOut bool, targetPath string, err error) {
	fs := flag.NewFlagSet("devcheck doctor", flag.ContinueOnError)
	fs.SetOutput(stderr)
	fs.Usage = func() {
		fmt.Fprintf(stderr, "Usage: devcheck doctor [OPTIONS] [PATH]\n\n")
		fmt.Fprintf(stderr, "Check repo-relevant stacks, configs, available tools, and missing tools.\n\n")
		fmt.Fprintf(stderr, "Options:\n")
		fs.PrintDefaults()
	}
	fs.BoolVar(&offline, "offline", false, "Skip network-dependent checks (preserved for toolcli compatibility)")
	fs.BoolVar(&jsonOut, "json", false, "Emit JSON report compatible with toolcli conventions")

	if err := fs.Parse(args); err != nil {
		if errors.Is(err, flag.ErrHelp) {
			return false, false, "", flag.ErrHelp
		}
		return false, false, "", fmt.Errorf("parse doctor flags: %w", err)
	}
	if fs.NArg() > 1 {
		extraErr := fmt.Errorf("unexpected extra arguments: %s", strings.Join(fs.Args()[1:], " "))
		fmt.Fprintln(stderr, extraErr)
		return false, false, "", extraErr
	}
	if fs.NArg() == 1 {
		targetPath = fs.Arg(0)
	}
	return offline, jsonOut, targetPath, nil
}

func buildDoctorReport(prof *profile.RepoProfile, specs []stack.ToolSpec, offline bool, prober stack.ToolProber) (*render.DoctorReport, error) {
	directPlan, err := plan.Build(prof, specs, plan.Options{
		Mode:   plan.ModeCheck,
		Direct: true,
		Prober: prober,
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
	if len(missing) > 0 {
		status = render.DoctorStatusFail
	}

	checks := buildDoctorChecks(stacks, configs, available, missing, offline)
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

func buildDoctorChecks(stacks []string, configs map[string]string, available, missing []profile.ToolStatus, offline bool) []render.DoctorCheck {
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
