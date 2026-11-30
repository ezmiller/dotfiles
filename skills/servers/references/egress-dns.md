# botserver — egress firewall and DNS

## Egress Firewall (DNS-driven allowlist, reworked 2026-07-21)
- Default deny outbound at nft L3; the allowlist is now **DNS-driven**: a local
  **dnsmasq** (127.0.0.1:53, the host resolver) injects each allow-listed
  domain's resolved IPs into the nft `allowed_hosts`/`allowed_hosts_v6` timeout
  sets as they resolve (30m self-expiring, refreshed on use). No more dig loop,
  no 6h re-resolve, no manual CIDR widening — IP rotation self-heals.
- **The allowlist = the domain list** in `modules/dnsmasq.nix` (`egressDomains`).
  To allow a new domain: add it there, `nixos-rebuild switch`.
- **dnsmasq upstream:** farsika's AdGuard on its LAN address `192.168.86.26`
  (blocklist + query log + the `.dashboard`/`.board` rewrites), failover to Quad9
  `9.9.9.10` (strict-order). `.ts.net` → MagicDNS `100.100.100.100`. Tailscale
  `accept-dns` is OFF (dnsmasq owns resolv.conf).
  ⚠️ Use farsika's **LAN** address, never the router `192.168.86.1` (a new router does not
  forward to AdGuard: filtering and the friendly names silently vanish) and never its
  tailnet address `100.70.53.80` (known AdGuard bind fragility).
- **Static CIDRs** (things with no clean domain to inject): tailscale CGNAT,
  github SSH, vercel, plus the broad **WhatsApp/Meta** CIDRs (v4 incl. `57.144.0.0/14`
  + v6) — WhatsApp rotation is too opaque to inject, so it stays on broad CIDRs (the
  one exception; restored in Phase 4 for hermes/Saul). In `modules/firewall.nix`.
- **Status:** `sudo nft list table inet egress_filter` (watch `allowed_hosts`
  fill with `expires` entries); dnsmasq: `systemctl status dnsmasq`.
- **Denied connections:** `sudo journalctl -k | grep EGRESS_DENIED`.
  ⚠️ **`SRC=192.168.86.122` is botserver ITSELF**, not another host — treating it as noise
  has cost real investigations. The ~100/min baseline is **tailscaled retrying DERP relays**
  over TCP 443 (`derp*.tailscale.com`), which are not allow-listed, so Tailscale relaying
  over TCP 443 does not work while `tailscale netcheck` still looks healthy. Smaller
  contributors: SSDP/UPnP (`:1900`) and DHCP renewal (`192.168.86.1:67`).
  Also note the log rule is rate-limited, so what you see is a **sample**, not
  the volume — check the `counter` on the drop rule for real totals.
- **Containers resolve via the host dnsmasq** on the multica bridge gateway
  (`--dns=172.18.0.1`), NOT the router — backend and frontend both. Resolving *through* dnsmasq is load-bearing, not a
  convenience: dnsmasq's nftset bindings inject each answer's IPs into the egress
  allowlist, so a container resolving anywhere else gets addresses the filter then
  rejects — a working lookup and a dead connection.
  ⚠️ A container pointed at the router instead broke Multica sign-in emails silently for
  ~3 weeks in 2026-08. Design + history:
  `~/org/techwork/tracking/botserver-nix/botserver_egress_dns_allowlist.org`.
- **Disable (emergency):** `sudo systemctl stop openclaw-egress && sudo nft delete table inet egress_filter`
- **Rollback the DNS rework:** `sudo tailscale set --accept-dns=true && sudo nixos-rebuild switch --rollback`

