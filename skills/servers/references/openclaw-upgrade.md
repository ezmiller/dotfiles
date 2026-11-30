# botserver — upgrading OpenClaw

Read only when upgrading OpenClaw. Day-to-day OpenClaw is in `openclaw.md`.

## Why this version

> **On the beta line deliberately** (upgraded 2026-08-08 from 6.11). The "see attached
> image" placeholder fix landed ONLY in the 7.2 beta — neither `latest` (2026.7.1-2) nor
> `extended-stable` (2026.6.34) has it. Pin the **exact** version; never track the `beta`
> dist-tag. Full record: `~/org/techwork/tracking/general/openclaw_upgrade_2026_7_2_beta_7.org`.
>
> ⚠️ **Node floor.** 2026.7.2-beta.x requires node `>=22.22.3`, and the main nixpkgs pin
> ships 22.22.2. `nodejs_22` therefore comes from the **`nixpkgs-agents`** pin via the
> overlay in `flake.nix` (22.23.2). Don't "tidy" it back onto the main pin — the gateway
> will crash-loop on a version check.

### Upgrading OpenClaw (procedure proven 2026-08-08, 6.11 → 7.2-beta.7)

Install is **imperative**: git checkout a tag + `pnpm build` → `dist/`. Nix does not pin the
version. Past write-ups: `~/org/techwork/tracking/{general,botserver-nix}/openclaw_upgrade_*.org` — read the most recent one first,
each upgrade has left a distinct trap behind.

```
0. Node floor  — check target's engines.node vs `node --version`. If short, bump via the
                 nixpkgs-agents overlay in flake.nix, NOT the main pin.
1. Baseline    — `doctor --lint` (NOT --dry-run, doesn't exist) and save the output, so
                 afterwards you can tell new breakage from pre-existing findings.
2. Backup      — STOP the gateway first, then `openclaw backup create --output <dir> --verify`.
                 ⚠️ Always pass --output: the default writes INSIDE the checkout, which
                 step 4 rebuilds. Also tar `dist dist-runtime` for a rebuild-free rollback.
3. Checkout    — `git checkout <tag>`; wipe `dist dist-runtime .artifacts/tsgo-cache`
                 (incremental builds have shipped stale hashed chunks).
4. Build       — `pnpm install --frozen-lockfile` then `pnpm build` (~7 min). pnpm
                 self-provisions the version in `packageManager`; no nix change needed.
5. Unit FIRST  — `openclaw gateway install --force`, THEN `doctor --fix`.
6. Verify      — version, `models auth list`, channels, EGRESS_DENIED, and the actual
                 behaviour you upgraded for.
```

⚠️ **Ordering matters.** `doctor --fix` restarts the gateway when it finishes. If the unit
still hardcodes the old node store path, every start dies on the version check and systemd
hits its start-limit after 5 tries — alarming, harmless, and avoided by regenerating the
unit first. Use `doctor --fix`, **never** `doctor --force` (overwrites custom service config,
i.e. your drop-ins). `doctor --non-interactive` alone only runs "safe" migrations and will
just tell you to run `--fix`.

⚠️ **Agent DB migrations are a hard gate, not advice.** New versions refuse to use agent
SQLite stores until persisted media is migrated
(`OpenClawAgentDatabaseMediaMigrationRequiredError: ... uses schema version 1`). Until
`--fix` runs, config validation fails hard on legacy keys and most doctor checks are skipped.

