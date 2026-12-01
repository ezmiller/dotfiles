# botserver — Multica (board server + agent daemon)

## Multica (self-hosted tracker + agent daemon)

Two halves: the **server** (three containers, `modules/multica.nix`) and the **daemon**
(`multicad` user, `modules/multicad.nix` + `home/multicad.nix`) that runs Claude/Codex
agents. Three things are pinned *independently* — know which one you're looking at:

| Thing | Pinned in |
|---|---|
| `claude-code`, `codex` | `nixpkgs-agents` flake input + overlay in `flake.nix` |
| `multica` CLI | `version` + sha256 in `modules/multicad.nix` |
| server containers | `version` in `modules/multica.nix` |

> **⚠️ The dashboard's "Update" button can never work here (cost a detour 2026-08-07).**
> Runtime → Diagnostics shows `CLI Version: 0.3.17 → v0.4.21` with an Update button. It
> always errors, and there is nothing to fix: every binary it wants to replace lives in the
> **read-only Nix store**, and nixpkgs builds the `claude` wrapper with
> `DISABLE_AUTOUPDATER=1` besides. Also note that panel means the **`multica` CLI** — *not*
> Claude Code. Misreading it sends you upgrading the wrong package.

**Bumping the agent CLIs** — `nix flake update nixpkgs-agents`, **never** a bare
`nix flake update` (that moves the whole system off its main pin: Caddy, dnsmasq, Docker,
Postgres). Then rebuild, then restart the daemon so it re-registers versions:

```bash
# check nothing is mid-run first — the restart kills in-flight sessions
ssh ethan@botserver 'pgrep -u multicad -a -f "claude|codex" | grep -v "daemon start"'
ssh ethan@botserver 'sudo -u multicad XDG_RUNTIME_DIR=/run/user/$(id -u multicad) \
  systemctl --user restart multica-daemon'
# confirm: look for `agent version detected … name=claude version="…"`
```

Daemon logs live in `~multicad/.multica/daemon.log` (rotated `.gz` beside it), **not** the
journal — the journal only shows sudo lines. They are drowned in `heartbeat:` lines, so
always `grep -v "heartbeat:"` first.

**The CLI and the server must move together** — never bump the CLI alone. Read the newest
runbook in the repo first (`docs/multica-upgrade-*.md`). The usual trigger is the desktop app
self-updating past the server.

**⚠️ Known-broken: PK repo cache fetches.** `pk-shopify-theme`, `pk-workers-monorepo` and
`pk-skills` are registered with **HTTPS** URLs, but `multicad` only holds an SSH key
(`~/.ssh/id_ed25519_ezmiller`). Every fetch dies with `could not read Username for
'https://github.com'` and the daemon logs `agent will see possibly stale code` — agents
then work against an old checkout with no visible failure. Ongoing since ≥2026-08-04.
Fix: SSH URLs in the workspace config, or `url.<ssh>.insteadOf` in multicad's gitconfig.

### Data Agent — read-only Snowflake (added 2026-11-16, PRs #342/#343)

primarykids agent `888646d1-3ddd-4194-8592-f032929ca86f`; instructions in
`agents/data-agent.md`, skill `multica-skills/snowflake/SKILL.md` (live id
`94909adf-465b-4ca9-a884-ebf7b6cd2621`, attached in the dashboard — not scriptable).

- **Snowflake side:** service user `DATA_AGENT` (key-pair auth), only role
  `DATA_AGENT_READ` = SELECT on all tables/views in `PRIMARYDB` + USAGE on `COMPUTE_WH`.
  Grants cover tables existing on 2026-11-16 only (no future grants) — new tables need
  the GRANT re-run as `SECURITYADMIN`.
- **Key:** base64 of the private key in the agent's `custom_env` as
  `SNOWFLAKE_PRIVATE_KEY_B64` (+ `SNOWFLAKE_ACCOUNT`, `SNOWFLAKE_USER`). No copy on disk.
  `snow` will NOT read a key from a pipe/`<(...)` (IsADirectoryError), so the skill
  decodes it to a mktemp file with an EXIT/INT/TERM trap.
- **Soft isolation:** every agent runs as `multicad` and has `snow`; only the Data Agent
  has the key. Same-uid processes could still read its env while it runs — acceptable
  only because the login is read-only.
- **Egress:** exact account hosts (`yf91230-ui36489.snowflakecomputing.com`,
  `ui36489.us-east-1…`), the result bucket `sfc-va-ds1-customer-stage.s3…`, and
  `ocsp.snowflakecomputing.com`. Never the `snowflakecomputing.com` suffix (any account).
  Source of the list: `SELECT SYSTEM$ALLOWLIST()`.
- **⚠️ Build trap:** `pkgs.snowflake-cli` is NOT cached on the current pin — `aioboto3`'s
  tests fail ("Duplicate 'Server' header found"), so a rebuild fails with "1 dependency
  failed". `modules/kingkong-manager.nix` overrides it with `aioboto3` `doCheck = false`;
  drop the override once the upstream package is cached again.

