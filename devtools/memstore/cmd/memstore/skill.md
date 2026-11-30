---
name: memstore
description: Compartmentalized personal memory store CLI for coding agents.
---

# memstore

`memstore` stores entities, structured facts, markdown note blocks, and episodic events across compartmentalized SQLite vaults with default-deny profile policies and FTS5 BM25 search.

Common commands:
- `memstore init --vault <name>` — initialize a configured vault.
- `memstore profile check <name> [--json]` — inspect a profile's access policy.
- `memstore resolve <query> [--json]` — resolve an entity by ID, alias, slug, or prefix.
- `memstore entity get <ref> [--json]` — inspect an entity and its permitted facts/notes/links.
- `memstore entity list [--vault V] [--kind K] [--compartment C] [--pinned] [--query Q] [--limit N] [--json]` — list permitted entities with fact/note/event counts.
- `memstore search <query> [--kind K] [--limit N] [--json]` — scoped FTS5 search.
- `memstore export --profile P --out <dir>` — deterministically project permitted data to Markdown.
- `memstore event add --vault V --channel CH --summary S [--entity E]` — record an episodic event.
- `memstore import-aside --src <dir> --vault V [--rules <file>] [--dry-run] [--json]` — import Aside Markdown directory.
- `memstore sync-check --profile P --dir <dir> [--stage] [--json]` — detect external Markdown edits and optionally stage diffs to triage.
- `memstore age --vault V [--retention-days N] [--dry-run] [--drop] [--json]` — (admin) expire facts, compact old events, prune old revisions/access log.
- `memstore backup --vault V --out <path> [--encrypt-cmd CMD] [--require-encrypted] [--json]` — (admin) consistent 0600 snapshot, optionally encrypted via an external command.
- `memstore triage list|approve|reject ...` — review and resolve staged triage items.
- `memstore triage approve <id> --target-vault V` — apply a staged item to another permitted vault.
- `memstore routine list|status|run|tick|runs|state|launchd-plist` — manage and run deterministic TOML routines.
- `memstore sync push|pull (--inbox-dir <dir>|--inbox-url <url>)` — exchange envelopes with a scoped inbox.
- `memstore ui` / `memstore browse` / `memstore triage ui` — interactive review UI for humans only; agents must keep using the non-interactive `--json` subcommands.
