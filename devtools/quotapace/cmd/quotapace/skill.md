---
name: quotapace
description: CLI that records quota readings and projects them against a pacing plan.
---

# quotapace

`quotapace` records usage readings of rolling quota windows and projects them against a pacing plan.

Common commands:
- `quotapace` (or `quotapace dashboard [--profile P] [--recent D] [--stale D] [--watch D]`)
- `quotapace collect claude [--json | --jsonl] [--profile P [--auto-start]]`
- `quotapace collect NAME [--jsonl] [--profile P [--auto-start]]` runs the plugin `quotapace-collect-NAME` from PATH
- `quotapace collect --list`
- `quotapace record --profile P --window 7d --percent 27 --resets-in 6d5h`
- `quotapace record --profile remote --stdin`
- `quotapace plan start --profile P --window 7d`
- `quotapace plan set --profile P --window 7d --reset "Thu 15:00" --tz America/Los_Angeles --rate 0.55 --offset 8`
- `quotapace status [--profile P] [--json]`
- `quotapace report [--profile P] [--window W] [--json]`
- `quotapace check [--profile P]`
- `quotapace gate --profile P --window 7d --min-gap 5 [--against line|amber] [--min-gap-line X] [--min-gap-amber Y] [--reopen-gap N] [--recent 6h] [--stale 6h] [--json]`
- `quotapace gate --profile P --window 7d --min-gap 5 --watch --every 1m --notify-cmd CMD`

Tracking a non-Claude agent: put an executable `quotapace-collect-NAME` on PATH (NAME is `[a-z0-9][a-z0-9-]*`). It takes no arguments and prints reading JSON lines to stdout, such as `{"window":"7d","percent":27,"resetsIn":"6d5h"}`, with diagnostics on stderr. Exit 2 means no usage data; other non-zero exits are errors. Then run `quotapace collect NAME --profile P --auto-start`. `quotapace collect --list` shows what is found.
