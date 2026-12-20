---
name: diskreclaim
description: CLI that keeps free disk space above a floor by removing only safe, rebuildable caches and running a disk-growth alarm.
---

# diskreclaim

`diskreclaim` removes only configured rebuildable caches (plain caches, eligible Bazel output bases, and the Bazel disk cache) when free disk space drops below a floor, and runs an always-on disk-growth alarm.

Common commands:
- `diskreclaim run [--dry-run] [--config path]` — run one growth-alarm sample and cleanup pass (dry-run by default).
- `diskreclaim status [--json] [--config path]` — show free space, mode, growth alarm, and cache counts.
- `diskreclaim watch [--config path]` — continuously sample free space for the growth alarm.
