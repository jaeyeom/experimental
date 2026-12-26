package main

import (
	"context"
	"errors"
	"flag"
	"fmt"
	"io"
	"strings"

	"github.com/jaeyeom/experimental/devtools/devcheck/internal/render"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/repo"
	"github.com/jaeyeom/experimental/devtools/devcheck/internal/stack"
)

func runInspect(ctx context.Context, args []string, stdout, stderr io.Writer) int {
	opts, targetPath, err := parseInspectArgs(args, stderr)
	if err != nil {
		if errors.Is(err, flag.ErrHelp) {
			return 0
		}
		return 2
	}

	dir, err := resolveDir(targetPath)
	if err != nil {
		fmt.Fprintf(stderr, "Error: %v\n", err)
		return 1
	}

	idx, err := repo.Open(ctx, dir, repo.Options{})
	if err != nil {
		fmt.Fprintf(stderr, "Error: %v\n", err)
		return 1
	}

	prof, _, err := stack.DefaultRegistry().Inspect(idx, stack.OSProber{})
	if err != nil {
		fmt.Fprintf(stderr, "Error: %v\n", err)
		return 1
	}

	if err := render.WriteProfile(stdout, prof, opts); err != nil {
		fmt.Fprintf(stderr, "Error: %v\n", err)
		return 1
	}
	return 0
}

func parseInspectArgs(args []string, stderr io.Writer) (render.Options, string, error) {
	fs := flag.NewFlagSet("devcheck inspect", flag.ContinueOnError)
	fs.SetOutput(stderr)
	fs.Usage = func() {
		fmt.Fprintf(stderr, "Usage: devcheck inspect [OPTIONS] [PATH]\n\n")
		fmt.Fprintf(stderr, "Inspect a repository and emit a compact or JSON profile.\n\n")
		fmt.Fprintf(stderr, "Options:\n")
		fs.PrintDefaults()
	}

	var opts render.Options
	var rawSections string
	var rawDepth string
	fs.BoolVar(&opts.JSON, "json", false, "Emit deterministic JSON encoding of RepoProfile")
	fs.StringVar(&rawSections, "sections", "", "Comma-separated sections to emit (stack,tasks,ci,layout,configs,guides)")
	fs.StringVar(&rawDepth, "depth", string(render.DepthSummary), "Output detail level (summary or full)")

	if err := fs.Parse(args); err != nil {
		if errors.Is(err, flag.ErrHelp) {
			return render.Options{}, "", flag.ErrHelp
		}
		return render.Options{}, "", fmt.Errorf("parse inspect flags: %w", err)
	}

	sections, err := render.ParseSections(rawSections)
	if err != nil {
		fmt.Fprintln(stderr, err)
		return render.Options{}, "", fmt.Errorf("parse sections: %w", err)
	}
	depth, err := render.ParseDepth(rawDepth)
	if err != nil {
		fmt.Fprintln(stderr, err)
		return render.Options{}, "", fmt.Errorf("parse depth: %w", err)
	}
	if fs.NArg() > 1 {
		err := fmt.Errorf("unexpected extra arguments: %s", strings.Join(fs.Args()[1:], " "))
		fmt.Fprintln(stderr, err)
		return render.Options{}, "", err
	}

	opts.Sections = sections
	opts.Depth = depth
	targetPath := ""
	if fs.NArg() == 1 {
		targetPath = fs.Arg(0)
	}
	return opts, targetPath, nil
}
