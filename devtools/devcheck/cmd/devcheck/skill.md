---
name: devcheck
description: Inspect repository stacks and run staged format, lint, typecheck, and test workflows with minimal tokens.
---

# devcheck

`devcheck` gives coding agents a single compact CLI to understand an unfamiliar repository and run targeted or full verification checks without wasting tokens on exploratory file reads or unfiltered log dumps.

## Recommended Agent Workflow

1. **Inspect an unfamiliar repository once (`devcheck inspect`)**
   - Run `devcheck inspect` when entering a repo instead of chaining `ls`, `cat`, and CI workflow file reads.
   - Use `--sections stack,tasks` or `--depth full` if you need extra detail, or `--json` for structured parsing.

2. **Preview and scope checks while iterating (`devcheck plan` / `devcheck check`)**
   - Run `devcheck plan --changed` to see which stages and tools will run for your working tree edits without executing anything.
   - Run `devcheck check --changed` for fast read-only verification on modified/untracked files (`--staged` for index changes, `--base origin/main` for branch diffs).
   - Add `--direct` (optionally with `--only format,lint`, `--lang go`, or `--unit path`) when a top-level `Makefile` or wrapper runs too broadly and you want direct file/package-level feedback.

3. **Autofix, then run the full read-only check (`devcheck fix` -> `devcheck check`)**
   - Run `devcheck fix --changed` to apply formatters and lint autofixers on changed files.
   - Before committing or opening a PR, run `devcheck check` (without `--changed` or `--direct`) to verify the full repository suite passes.

4. **Consume structured output and diagnose missing tools (`--json`, `devcheck doctor`)**
   - Pass `--json` to `inspect`, `plan`, `check`, `fix`, or `doctor` for machine-readable output.
   - In compact text mode, `check` caps diagnostics at 25 (`--max-issues N`) and groups repeated rule violations; pass `--all` or `--verbose` only when triaging truncated failures.
   - If a step is skipped or fails due to a missing binary or invalid `.devcheck.yaml`, run `devcheck doctor` to see what the repo expects and what is missing from `PATH`.
