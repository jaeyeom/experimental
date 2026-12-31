# pkg

Shared Go packages used by the repository’s developer tools.

This directory contains incubator packages (`baseline`, `ghauth`, `ghtest`,
`notify`). Graduated shared packages (`genfiles`, `ghcli`, `ghlimit`,
`herdrtest`, `hubcall`, `outbox`, `procinfo`, `remotecall`, `sqlitedb`, `toolcli`,
`version`) now live in [`chorong-sh/chorong`](https://github.com/chorong-sh/chorong/tree/main/pkg).

## Packages

- `baseline` — Shared JSON baseline loading and transition checks for repository linters.
- `ghauth` — GitHub authentication token source chain.
- `ghtest` — GitHub CLI mock executor and test helpers.
- `notify` — Shared direct-argv notification command builder and runner used by `authwatch` and `secretwatch`.
