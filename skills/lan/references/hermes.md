# botserver — hermes (Saul, WhatsApp)

## hermes (agent gateway)

Separate agent gateway under its own **`hermes`** user (uid 1003) — a different codebase
from OpenClaw. Runs the **WhatsApp** agent (**Saul**) that replaced the retired openclaw
`family` bot. Model: `openai-codex/gpt-5.6-luna`. **Hermes v0.23.0 stable since 2026-11-08** —
`hermes` is the launcher `~/src/hermes-agent/.hermes/bin/hermes` (pinned Python in `~/.hermes/tools`;
old venv retired). Run CLI as `ssh hermes@botserver 'SSL_CERT_FILE=/etc/ssl/certs/ca-certificates.crt ~/src/hermes-agent/.hermes/bin/hermes …'`.
Upgrades: botserver-nix `docs/hermes-upgrade-2026-11.md` — never a bare `hermes update` without reading it.

- **Connection:** `ssh hermes@botserver` directly for `systemctl --user` (same rule as
  openclaw — `su -`/`sudo -u` don't get a systemd session). `ethan` (sudo) can read state
  but the config dir is `0700 hermes`.
- **Services (user):** `hermes-gateway.service` (WhatsApp + cron scheduler),
  `hermes-dashboard.service` (web UI on `127.0.0.1:9119`).
  - Status/restart: `ssh hermes@botserver systemctl --user status|restart hermes-gateway.service`
  - Logs: `ssh hermes@botserver journalctl --user -u hermes-gateway.service -n 50 --no-pager`
- **Config dir:** `/home/hermes/.hermes/` — `config.yaml` (agent, channels, toolsets),
  `.env` (secrets). Both `0600`; edit as the `hermes` user. Config is versioned by
  timestamped `.bak` copies in place (no git repo).
- **WhatsApp allowlist lives in TWO spots — keep them in sync:** `.env`
  `WHATSAPP_ALLOWED_USERS` and `config.yaml` `whatsapp.allow_from` (both are
  comma-separated phone numbers + LIDs). Restart the gateway after editing either.
- **Groups:** `whatsapp.group_allow_from` ends in `,*` (wildcard since 2026-11-01), so any group
  works; strangers are kept out because the *sender* must be in `WHATSAPP_ALLOWED_USERS`. Family
  groups live in the "The Family Game" Community (formerly "Wacky World"). When Saul speaks in a
  group is decided by `SOUL.md` ("In the group chat", replies `NO_REPLY` to stay silent), not by
  config. ⚠️ `.env` overrides YAML for `WHATSAPP_FREE_RESPONSE_CHATS`.
- **Egress:** WhatsApp/Meta reachability rides the retained broad WhatsApp CIDRs (see
  `egress-dns.md`); hermes also needs `models.dev` — both restored after the Phase-4 tighten.
- **Model accounts rotate (credential pool, added 2026-10-02):** `openai-codex` holds THREE
  ChatGPT logins (Nov 2026: `premium` priority 0, `openai-codex-oauth-1`, `eitanveleah`). When one hits its
  limit, hermes moves to the next. Fallback after that is OpenRouter (`minimax/minimax-m3`).
  The dashboard can't show or edit this; use the CLI (keep `~` inside the quotes):
  - See state: `ssh hermes@botserver 'SSL_CERT_FILE=/etc/ssl/certs/ca-certificates.crt ~/src/hermes-agent/.hermes/bin/hermes auth list'` —
    shows `rate-limited … (Xd left)` per account; `←` marks the one in use.
  - Also `auth reset|remove openai-codex [label]`. `auth status` only says logged in/out.
  - **Add an account:** `auth add openai-codex --type oauth --label <name> --no-browser`
    is a device-code login. Run it under `PYTHONUNBUFFERED=1 nohup … > /tmp/x.log &`
    and read the code from the log (without the env var the log stays empty), then
    restart the gateway. Don't `pkill -f "hermes auth add"` over ssh — it kills the
    ssh shell itself (exit 255).
- **v0.23 tuning (2026-11-08):** settings Ethan chose on purpose — read them live in
  `config.yaml` (backup `config.yaml.bak-20261108-v023-tuning`) before changing any:
  curator `stale_after_days: 30` / `archive_after_days: 90` (keeps seasonal skills over
  winter), `curator.consolidate: true` (preview: `hermes curator run --consolidate --dry-run`),
  `auth.adopt_external_logins: false`, `cron.catch_up_missed: false`.
  `connections` is off (`hermes tools disable --platform whatsapp connections`); updates
  re-add it, and it auto-creates a Nous account and needs blocked hosts — check after each update.
  Watch: `web.keyless_rescue`/`keyless_fallback` may retry a failed Brave call on other search
  hosts (only Exa is allow-listed) — turn off if `EGRESS_DENIED` shows them.
- **Handy:** `hermes sessions refresh-prompts` applies SOUL.md/skill edits to running chats
  without `/new`; `hermes curator rollback` undoes a merge run. Don't use `hermes curator
  lock` — it also blocks Saul's own learning.
- **Known gap:** `cua-driver` (computer-use) won't install — needs `libX11`, absent under nix-ld.
- **"Saul is silent" first check:** gateway logs for `429 … quota exhausted`. The ChatGPT
  usage page's *5-hour* bar can read 100% while the *weekly* bar is 0% — the weekly one
  is what's blocking. `openai-api` showing "logged out" is irrelevant (unused API-key
  provider).

