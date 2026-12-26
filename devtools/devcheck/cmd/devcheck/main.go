// Command devcheck inspects repositories and executes staged plan, check, fix, and doctor workflows.
package main

import (
	"context"
	"errors"
	"flag"
	"fmt"
	"io"
	"os"
	"path/filepath"
	"strings"

	devexec "github.com/jaeyeom/experimental/devtools/devcheck/internal/exec"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/plan"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/profile"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/render"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/repo"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/stack"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/usercfg"
	executor "github.com/jaeyeom/go-cmdexec"
)

func main() {
	os.Exit(realMain())
}

func realMain() int {
	signalExec := executor.NewWithSignalHandling()
	ctx, err := signalExec.Start()
	if err != nil {
		fmt.Fprintf(os.Stderr, "Error: %v\n", err)
		return 1
	}
	defer signalExec.Stop()
	return run(ctx, os.Args[1:], os.Stdout, os.Stderr, signalExec)
}

func run(ctx context.Context, args []string, stdout, stderr io.Writer, exec executor.Executor) int {
	if len(args) == 0 {
		printUsage(stdout)
		return 0
	}
	switch args[0] {
	case "-h", "--help", "help":
		printUsage(stdout)
		return 0
	case "--version":
		code, _ := newDevcheckTool().Handle(ctx, []string{"version"}, stdout, stderr)
		return code
	case "version", "update", "skill":
		code, _ := newDevcheckTool().Handle(ctx, args, stdout, stderr)
		return code
	case "inspect":
		return runInspect(ctx, args[1:], stdout, stderr)
	case "plan":
		return runPlan(ctx, args[1:], stdout, stderr)
	case "check":
		return runExecute(ctx, plan.ModeCheck, args[1:], stdout, stderr, exec)
	case "fix":
		return runExecute(ctx, plan.ModeFix, args[1:], stdout, stderr, exec)
	case "doctor":
		return runDoctor(ctx, args[1:], stdout, stderr)
	default:
		fmt.Fprintf(stderr, "unknown subcommand %q\n\n", args[0])
		printUsage(stderr)
		return 2
	}
}

func printUsage(w io.Writer) {
	fmt.Fprintf(w, "Usage: devcheck <command> [OPTIONS] [PATH]\n\n")
	fmt.Fprintf(w, "Commands:\n")
	fmt.Fprintf(w, "  inspect   Inspect a repository and emit a compact or JSON profile\n")
	fmt.Fprintf(w, "  plan      Show the staged execution plan without running tools\n")
	fmt.Fprintf(w, "  check     Run read-only format, lint, typecheck, and test stages\n")
	fmt.Fprintf(w, "  fix       Run mutating formatters and lint autofixers\n")
	fmt.Fprintf(w, "  doctor    Check repo-relevant tool availability\n")
	fmt.Fprintf(w, "  version   Print version information\n")
	fmt.Fprintf(w, "  update    Update devcheck\n")
	fmt.Fprintf(w, "  skill     Manage embedded agent skill\n")
}

type scopeFlags struct {
	only       phaseListFlag
	langs      stringListFlag
	units      stringListFlag
	configPath string
	direct     bool
	changed    bool
	staged     bool
	baseRef    string
	jsonOut    bool
	fixMode    bool
	failFast   bool
	verbose    bool
	maxIssues  int
	showAll    bool
	path       string
}

func (s *scopeFlags) gitScope() (plan.GitScope, error) {
	count := 0
	scope := plan.GitScopeNone
	if s.changed {
		count++
		scope = plan.GitScopeChanged
	}
	if s.staged {
		count++
		scope = plan.GitScopeStaged
	}
	if strings.TrimSpace(s.baseRef) != "" {
		count++
		scope = plan.GitScopeBase
	}
	if count > 1 {
		return "", fmt.Errorf("--changed, --staged, and --base are mutually exclusive")
	}
	return scope, nil
}

func registerCommonScopeFlags(fs *flag.FlagSet, sf *scopeFlags) {
	fs.Var(&sf.only, "only", "Run only specific phases (format,lint,typecheck,test); repeatable or comma-separated")
	fs.Var(&sf.langs, "lang", "Filter by language (e.g. go,python,typescript,rust); repeatable or comma-separated")
	fs.Var(&sf.units, "unit", "Filter by unit path; repeatable or comma-separated")
	fs.BoolVar(&sf.direct, "direct", false, "Skip build-system wrappers and run language tools directly")
	fs.BoolVar(&sf.changed, "changed", false, "Scope to working tree changes vs HEAD plus untracked files")
	fs.BoolVar(&sf.staged, "staged", false, "Scope to staged index changes vs HEAD")
	fs.StringVar(&sf.baseRef, "base", "", "Scope to merge-base diff vs ref")
	fs.StringVar(&sf.configPath, "config", "", "Path to .devcheck.yaml configuration file")
	fs.BoolVar(&sf.jsonOut, "json", false, "Emit JSON output")
}

func parseSubcommandArgs(name, desc string, args []string, stderr io.Writer, allowFix, allowExec bool) (scopeFlags, error) {
	fs := flag.NewFlagSet("devcheck "+name, flag.ContinueOnError)
	fs.SetOutput(stderr)
	fs.Usage = func() {
		fmt.Fprintf(stderr, "Usage: devcheck %s [OPTIONS] [PATH]\n\n%s\n\nOptions:\n", name, desc)
		fs.PrintDefaults()
	}

	var sf scopeFlags
	registerCommonScopeFlags(fs, &sf)
	if allowFix {
		fs.BoolVar(&sf.fixMode, "fix", false, "Plan mutating fix mode instead of read-only check mode")
	}
	if allowExec {
		fs.BoolVar(&sf.failFast, "fail-fast", false, "Halt remaining stages when an earlier stage fails")
		fs.BoolVar(&sf.verbose, "verbose", false, "Show full tool output")
		fs.BoolVar(&sf.verbose, "v", false, "Show full tool output")
		fs.IntVar(&sf.maxIssues, "max-issues", render.DefaultMaxIssues, "Maximum diagnostics to display (0 for default)")
		fs.BoolVar(&sf.showAll, "all", false, "Display all diagnostics without grouping or truncation")
	}

	if err := fs.Parse(args); err != nil {
		if errors.Is(err, flag.ErrHelp) {
			return scopeFlags{}, flag.ErrHelp
		}
		return scopeFlags{}, fmt.Errorf("parse %s flags: %w", name, err)
	}
	if sf.maxIssues < 0 {
		err := fmt.Errorf("--max-issues must be >= 0")
		fmt.Fprintln(stderr, err)
		return scopeFlags{}, err
	}
	if _, err := sf.gitScope(); err != nil {
		fmt.Fprintln(stderr, err)
		return scopeFlags{}, err
	}
	if fs.NArg() > 1 {
		err := fmt.Errorf("unexpected extra arguments: %s", strings.Join(fs.Args()[1:], " "))
		fmt.Fprintln(stderr, err)
		return scopeFlags{}, err
	}
	if fs.NArg() == 1 {
		sf.path = fs.Arg(0)
	}
	return sf, nil
}

func runPlan(ctx context.Context, args []string, stdout, stderr io.Writer) int {
	sf, err := parseSubcommandArgs("plan", "Show the staged execution plan without running tools.", args, stderr, true, false)
	if err != nil {
		if errors.Is(err, flag.ErrHelp) {
			return 0
		}
		return 2
	}
	mode := plan.ModeCheck
	if sf.fixMode {
		mode = plan.ModeFix
	}
	execPlan, err := buildExecutionPlan(ctx, mode, sf)
	if err != nil {
		fmt.Fprintf(stderr, "Error: %v\n", err)
		return 1
	}
	if err := render.WritePlan(stdout, execPlan, sf.jsonOut); err != nil {
		fmt.Fprintf(stderr, "Error: %v\n", err)
		return 1
	}
	return 0
}

func runExecute(ctx context.Context, mode plan.Mode, args []string, stdout, stderr io.Writer, exec executor.Executor) int {
	desc := "Run read-only format, lint, typecheck, and test stages."
	if mode == plan.ModeFix {
		desc = "Run mutating formatters and lint autofixers."
	}
	sf, err := parseSubcommandArgs(string(mode), desc, args, stderr, false, true)
	if err != nil {
		if errors.Is(err, flag.ErrHelp) {
			return 0
		}
		return 2
	}
	execPlan, err := buildExecutionPlan(ctx, mode, sf)
	if err != nil {
		fmt.Fprintf(stderr, "Error: %v\n", err)
		return 1
	}
	report := devexec.Run(ctx, execPlan, devexec.Options{
		Executor: exec,
		FailFast: sf.failFast,
		Verbose:  sf.verbose,
	})
	if err := render.WriteReportWithOptions(stdout, report, render.ReportOptions{
		Verbose:   sf.verbose,
		JSON:      sf.jsonOut,
		MaxIssues: sf.maxIssues,
		ShowAll:   sf.showAll,
	}); err != nil {
		fmt.Fprintf(stderr, "Error: %v\n", err)
		return 1
	}
	if report.HasFailures() {
		return 1
	}
	return 0
}

func buildExecutionPlan(ctx context.Context, mode plan.Mode, sf scopeFlags) (*plan.ExecutionPlan, error) {
	prof, specs, files, cfg, err := inspectRepository(ctx, sf.path, sf.configPath)
	if err != nil {
		return nil, err
	}
	gitScope, err := sf.gitScope()
	if err != nil {
		return nil, err
	}
	var changedFiles []string
	if gitScope != plan.GitScopeNone {
		if !prof.HasGit {
			return nil, fmt.Errorf("--%s requires a git repository", gitScope)
		}
		changedFiles, err = plan.ResolveChangedFiles(ctx, prof.Root, gitScope, sf.baseRef, nil)
		if err != nil {
			return nil, fmt.Errorf("resolve changed files: %w", err)
		}
	}
	execPlan, err := plan.Build(prof, specs, plan.Options{
		Mode:         mode,
		Only:         []profile.Phase(sf.only),
		Languages:    []string(sf.langs),
		Units:        []string(sf.units),
		Direct:       sf.direct,
		GitScope:     gitScope,
		ChangedFiles: changedFiles,
		RepoFiles:    files,
		Prober:       stack.OSProber{},
		Config:       cfg,
	})
	if err != nil {
		return nil, fmt.Errorf("build execution plan: %w", err)
	}
	return execPlan, nil
}

func inspectRepository(ctx context.Context, targetPath, configPath string) (*profile.RepoProfile, []stack.ToolSpec, []string, *usercfg.Config, error) {
	dir, err := resolveDir(targetPath)
	if err != nil {
		return nil, nil, nil, nil, err
	}
	resolvedCfg, err := resolveOptionalConfigPath(configPath)
	if err != nil {
		return nil, nil, nil, nil, err
	}
	cfg, err := usercfg.Load(dir, resolvedCfg)
	if err != nil {
		return nil, nil, nil, nil, fmt.Errorf("load config: %w", err)
	}
	var ignorePatterns []string
	if cfg != nil {
		ignorePatterns = cfg.Ignore
	}
	idx, err := repo.Open(ctx, dir, repo.Options{IgnorePatterns: ignorePatterns})
	if err != nil {
		return nil, nil, nil, nil, fmt.Errorf("open repository: %w", err)
	}
	prof, specs, err := stack.DefaultRegistry().InspectWithConfig(idx, stack.OSProber{}, cfg)
	if err != nil {
		return nil, nil, nil, nil, fmt.Errorf("inspect repository: %w", err)
	}
	return prof, specs, idx.Files(), cfg, nil
}

func resolveOptionalConfigPath(configPath string) (string, error) {
	if strings.TrimSpace(configPath) == "" {
		return "", nil
	}
	return resolveDir(configPath)
}

func resolveDir(target string) (string, error) {
	if wd := os.Getenv("BUILD_WORKING_DIRECTORY"); wd != "" {
		if target == "" {
			target = wd
		} else if !filepath.IsAbs(target) {
			target = filepath.Join(wd, target)
		}
	}
	if target == "" {
		wd, err := os.Getwd()
		if err != nil {
			return "", fmt.Errorf("get current directory: %w", err)
		}
		target = wd
	}
	abs, err := filepath.Abs(target)
	if err != nil {
		return "", fmt.Errorf("resolve path: %w", err)
	}
	return abs, nil
}

type stringListFlag []string

func (f *stringListFlag) String() string {
	return strings.Join(*f, ",")
}

func (f *stringListFlag) Set(value string) error {
	for _, part := range strings.Split(value, ",") {
		trimmed := strings.TrimSpace(part)
		if trimmed == "" {
			continue
		}
		*f = append(*f, trimmed)
	}
	return nil
}

type phaseListFlag []profile.Phase

func (f *phaseListFlag) String() string {
	parts := make([]string, len(*f))
	for i, phase := range *f {
		parts[i] = string(phase)
	}
	return strings.Join(parts, ",")
}

func (f *phaseListFlag) Set(value string) error {
	for _, part := range strings.Split(value, ",") {
		trimmed := strings.ToLower(strings.TrimSpace(part))
		if trimmed == "" {
			continue
		}
		phase := profile.Phase(trimmed)
		if !phase.Valid() {
			return fmt.Errorf("invalid phase %q (want format, lint, typecheck, or test)", trimmed)
		}
		*f = append(*f, phase)
	}
	return nil
}
