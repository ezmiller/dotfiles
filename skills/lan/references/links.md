# botserver — friendly links, Caddy, Control UI login

## Friendly links (Caddy reverse proxy + internal CA)

Internal services answer to friendly hostnames over HTTPS. Caddy owns `:443` directly on
both the Tailscale IP and the LAN IP, with its own internal CA (`tls internal`);
`tailscale serve` is no longer used. Declared in `botserver-nix` `modules/proxy.nix`.
Design notes: `docs/internal-dns-tls.md`.

| Friendly link | Proxies to | Notes |
|---|---|---|
| `openclaw.dashboard` | `127.0.0.1:18789` | OpenClaw Control UI — **needs a token login**, see below |
| `hermes.dashboard` | `127.0.0.1:9119` | needs `header_up Host localhost` + `Origin` rewrite or the chat WebSocket fails |
| `family.board` | `127.0.0.1:3456` | |
| `editor.lan` | `127.0.0.1:3457` | openclaw file-editor skill. **Tailscale IP only** (no app login, can save files); the editor itself listens on 127.0.0.1 |
| `botserver.tail86a93e.ts.net` | `:8091` (`/api/*`) + `:3001` | Multica — kept at this name so its baked-in COOKIE_DOMAIN/CORS keep working |

Each link needs **three** independent layers — resolution, proxy, and app auth:

1. **DNS:** a rewrite in AdGuard on farsika (`dns.rewrites` in `AdGuardHome.yaml`) →
   `100.117.184.4`. ⚠️ These live **only** in that file, which is a manual install in no
   git repo — rebuilding farsika loses every friendly name at once. The laptop also keeps
   `/etc/hosts` fallbacks, which matter because its Tailscale has MagicDNS **off** —
   without a hosts entry a name resolves **only** on the home LAN.
   **Away from home (phone):** Tailscale admin → DNS has split-DNS nameservers
   `lan`, `board`, `dashboard` → `100.70.53.80` (added 2026-12-03). Without them the phone
   never asks AdGuard off-LAN (tailnet had no resolvers). A new TLD needs a new split entry.
2. **Caddy vhost** in `modules/proxy.nix`.
3. **App auth** — separate, and the layer that most looks like a network fault.

> **⚠️ The ephemeral-route trap (cost a session 2026-08-04).** A route pushed into Caddy's
> **admin API** (`localhost:2019`) works instantly and looks perfectly healthy, but is
> **absent from `/etc/caddy/caddy_config`** — so the next `reload caddy` /
> `nixos-rebuild switch` / reboot silently deletes it, with nothing pointing at the cause.
> `openclaw.dashboard` had lived that way since ~Jul 21.
> **Always diff live vs file:** `curl -s localhost:2019/config/` against
> `grep '^<host> {' /etc/caddy/caddy_config`. In the first but not the second = ephemeral;
> declare it in `proxy.nix`. If one friendly link mysteriously dies, check this first.

### Debugging a broken friendly link

Every vhost writes its own access log at `/var/log/caddy/access-<host>.log` (root-only).
The decisive first question is whether the **browser's** request even arrived:

```bash
ssh ethan@botserver 'sudo grep -c Mozilla /var/log/caddy/access-openclaw.dashboard.log; \
  sudo grep -c "curl/" /var/log/caddy/access-openclaw.dashboard.log'
```

- **No `Mozilla` entries** → the request never reached Caddy: DNS, a stale service worker
  (these UIs are PWAs and ship `sw.js`), or QUIC — see the HTTP/3 trap immediately below.
- **`200`s plus a `101` WebSocket upgrade** → proxy and TLS are fine; the fault is app-level
  auth. Look for a `401`.

> **First check the URL scheme (cost a session 2026-11-11).** A screenshot showing
> `http://<host>/` + `ERR_SOCKET_NOT_CONNECTED` (or an endless spinner) is just plain HTTP:
> `:80` listens on the LAN IP only (`auto_https disable_redirects`), and the laptop's
> `/etc/hosts` and the phone both resolve these names to the Tailscale IP. Chrome
> autocompletes the bare name to `http://`. Fix = type `https://`.

> **HTTP/3 is off on purpose.** QUIC never worked over this tailnet, and Chrome hard-failed
> (`ERR_SOCKET_NOT_CONNECTED`, no server log at all) after caching Caddy's `Alt-Svc: h3`.
> `modules/proxy.nix` now limits Caddy to `protocols h1 h2`, and each vhost sends
> `header Alt-Svc clear` — leaving the header out does **not** evict a cached `h3`, and a hard
> reload doesn't either. Don't re-enable h3. Verify: `curl -sD - https://<host>/ | grep -i alt-svc`
> shows `clear`, never `h3=`; `sudo ss -ulnp | grep :443` is empty.

### OpenClaw Control UI auth

`gateway.bind = loopback`, `gateway.auth.mode = token`, `gateway.auth.token` (48 chars) in
`~openclaw/.openclaw/openclaw.json`. A **`401` on `/control-ui-config.json` is normal when
unauthenticated** — it returns 401 even over plain loopback, so it is *not* a proxy bug; the
UI renders an "Auth required" screen. Only `Authorization: Bearer <token>` is accepted
(`?token=` and `?access_token=` both 401).

```bash
# print the gateway token (run as the openclaw user)
ssh openclaw@botserver 'python3 -c "import json;print(json.load(open(\"/home/openclaw/.openclaw/openclaw.json\"))[\"gateway\"][\"auth\"][\"token\"])"'
```

Paste it into the Gateway Token field and press Connect. **One login per browser and
hostname** — the UI then keeps its own durable credential. Log in again only after clearing
site data, on a new browser or device, or after the gateway token is rotated.

