# botserver (ThinkCentre M75q Gen 2)

**Primary server.** Runs the OpenClaw and hermes agent gateways plus supporting services.

### Connection
- `ssh ethan@192.168.86.122` (LAN) or `ssh ethan@100.117.184.4` (Tailscale) — admin, sudo
- `ssh openclaw@192.168.86.122` — for user services (systemctl --user). Must SSH directly, `su -` doesn't get a systemd session.
- The LAN IP `192.168.86.122` is a fixed reservation on popcorn (since 2026-09-10).
  `SRC=192.168.86.122` in EGRESS_DENIED logs is botserver's own traffic, not another machine's.

### NixOS Config
- **Repo:** `~/Projects/botserver-nix` (private, github.com/ezmiller/botserver-nix)
- **On server:** `/etc/nixos` (git clone of repo)
- **Apply changes:** `cd /etc/nixos && git pull && sudo nixos-rebuild switch` — pull as
  `ethan`, **never** `sudo git pull` (it leaves root-owned files and the next pull stops
  half-applied). Run the rebuild under `nohup`.
- **Edit secrets:** `sudo sops /etc/nixos/secrets/botserver.yaml`

### Google Workspace CLI (gws)

Shared by both the openclaw and hermes agents (scopes: Docs, Sheets, Tasks, Calendar, userinfo).

- **Install:** pinned in `botserver-nix` `modules/gws.nix`, system-wide at
  `/run/current-system/sw/bin/gws` (upgrade: bump `version` + `hash`, rebuild). Never
  `npm install -g` it — that old method is retired. Per-user config in `~/.config/gws/`; each user holds its **own** grant, so
  neither agent rotates the other's token. The OAuth client is one sops secret,
  `gws-credentials-json`, decrypted per user (`modules/secrets.nix`).
- **Check auth:** `ssh <user>@botserver gws auth status` — `auth_method: oauth2` = good;
  `none` = needs a grant. Quick API smoke test: `gws tasks tasklists list`.
- **⚠️ Headless `gws auth` gotcha:** the flow opens a loopback callback on
  `botserver:<port>`, but the browser redirect targets *your* machine's `localhost` and
  can't reach it. Two fixes: (a) `ssh -L <port>:localhost:<port> <user>@botserver` before
  running, so the redirect tunnels through; or (b) let the browser fail, copy the full
  redirect URL (with `?code=…&scope=…`), and `curl` it **on botserver** while `gws auth`
  is still waiting — the callback server returns "Success" and the flow completes.

### Health Check
```bash
ssh ethan@botserver << 'EOF'
# `sudo -u openclaw bash -l -c "systemctl --user …"` does NOT work (no systemd session); use XDG_RUNTIME_DIR as below.
sudo -u openclaw XDG_RUNTIME_DIR=/run/user/1001 systemctl --user status openclaw-gateway --no-pager
sudo -u hermes   XDG_RUNTIME_DIR=/run/user/1003 systemctl --user is-active hermes-gateway.service
systemctl status openclaw-egress --no-pager
tailscale status
uptime
df -h /
free -h
EOF
```

### Topic files

| Topic | File |
|---|---|
| OpenClaw gateway, KingKong/hope/thoth, model fallbacks, IPv6, KK skills, Telegram groups, cron, openclaw user services | `openclaw.md` |
| Upgrading OpenClaw | `openclaw-upgrade.md` |
| Friendly links, Caddy, internal CA, Control UI login | `links.md` |
| Multica server + daemon, Data Agent | `multica.md` |
| hermes / Saul / WhatsApp | `hermes.md` |
| Egress firewall, `EGRESS_DENIED`, dnsmasq, allow-listing a domain | `egress-dns.md` |

⚠️ **botserver has no IPv6 default route**, yet DNS returns AAAA — some clients fail with
`ENETUNREACH`, and `curl -6` misleads. Details in `openclaw.md`.
