# shellcheck shell=bash
# Renders Private Internet Access NetworkManager profiles (WireGuard + OpenVPN) into /run.
#
# Plain-English summary:
# - WireGuard: logs in to PIA's API, registers a fresh WireGuard key with the lowest-latency server
#   of each region, and writes a runtime `.nmconnection` keyfile (RAM only, mode 0600).
# - OpenVPN: writes one profile per region from the pinned PIA CA + region host list.
# - Active connections are never touched, so a live tunnel is not broken by a refresh.
#
# Usage: pia-refresh [--render-only] [all|<region-key>...]
#
# Environment:
#   PIA_CONFIG          JSON: {defaultRegion, ca, regions:{key:{name,wgId,ovpnRemote}}}  (required)
#   PIA_CRED_FILE       credentials file with PIA_USER= / PIA_PASS= lines (default: $CREDENTIALS_DIRECTORY/pia)
#   PIA_OUT_DIR         keyfile output directory (default: /run/NetworkManager/system-connections)
#   PIA_TOKEN_URL       token endpoint (default: official PIA v2 endpoint)
#   PIA_SERVERLIST_URL  server list endpoint (default: official PIA v6 list)
#   PIA_FIXTURE_DIR     offline fixtures (token.json, serverlist.json, addkey.json): no network, no nmcli
#   PIA_WG_IFACE        WireGuard interface name (default: wgpia0)
set -euo pipefail

render_only=0
if [[ ${1:-} == "--render-only" ]]; then
  render_only=1
  shift
fi

: "${PIA_CONFIG:?PIA_CONFIG is required}"
out_dir="${PIA_OUT_DIR:-/run/NetworkManager/system-connections}"
token_url="${PIA_TOKEN_URL:-https://www.privateinternetaccess.com/api/client/v2/token}"
serverlist_url="${PIA_SERVERLIST_URL:-https://serverlist.piaservers.net/vpninfo/servers/v6}"
fixture_dir="${PIA_FIXTURE_DIR:-}"
wg_iface="${PIA_WG_IFACE:-wgpia0}"
cred_file="${PIA_CRED_FILE:-${CREDENTIALS_DIRECTORY:-}/pia}"
ca_file="$(jq -r '.ca' "$PIA_CONFIG")"

if [[ -n $fixture_dir ]]; then
  render_only=1
fi

umask 0077
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
mkdir -p "$out_dir"

log() { printf 'pia-refresh: %s\n' "$*" >&2; }

# Parse KEY=VALUE without sourcing the file (values may contain shell metacharacters).
cred_get() {
  local key="$1" line
  line="$(grep -m1 -E "^${key}=" "$cred_file" || true)"
  line="${line#"${key}="}"
  line="${line%$'\r'}"
  if [[ ${line} == \"*\" || ${line} == \'*\' ]]; then
    line="${line:1:${#line}-2}"
  fi
  printf '%s' "$line"
}

if [[ ! -r $cred_file ]]; then
  log "credentials file not readable: $cred_file"
  exit 1
fi
pia_user="$(cred_get PIA_USER)"
pia_pass="$(cred_get PIA_PASS)"
if [[ -z $pia_user ]]; then
  log "PIA_USER missing in $cred_file"
  exit 1
fi

# Names of currently active connections (never overwrite a live tunnel's profile).
active=""
if [[ $render_only -eq 0 ]]; then
  active="$(nmcli -g NAME connection show --active 2>/dev/null || true)"
fi
is_active() { [[ -n $active ]] && grep -Fxq -- "$1" <<<"$active"; }

uuid_for() { uuidgen --sha1 --namespace @dns --name "nixdots-pia-$1.invalid"; }

write_profile() {
  local file="$1" content="$2" tmp
  tmp="$(mktemp "$out_dir/.pia-tmp.XXXXXX")"
  printf '%s\n' "$content" >"$tmp"
  chmod 0600 "$tmp"
  mv -f "$tmp" "$out_dir/$file"
}

want_regions=("$@")
if [[ ${#want_regions[@]} -eq 0 || ${want_regions[0]} == "all" ]]; then
  mapfile -t want_regions < <(jq -r '.regions | keys[]' "$PIA_CONFIG")
fi
for key in "${want_regions[@]}"; do
  if ! jq -e --arg k "$key" '.regions | has($k)' "$PIA_CONFIG" >/dev/null; then
    log "unknown region key: $key"
    exit 2
  fi
done

# ---------- OpenVPN (no network needed) ----------
render_openvpn() {
  local key="$1" name remote id
  name="$(jq -r --arg k "$key" '.regions[$k].name' "$PIA_CONFIG")"
  remote="$(jq -r --arg k "$key" '.regions[$k].ovpnRemote' "$PIA_CONFIG")"
  id="PIA OVPN ${name}"
  if is_active "$id"; then
    log "skip active profile: $id"
    return 0
  fi
  write_profile "pia-ovpn-${key}.nmconnection" "[connection]
id=${id}
uuid=$(uuid_for "ovpn-${key}")
type=vpn
autoconnect=false
dns-over-tls=0

[vpn]
service-type=org.freedesktop.NetworkManager.openvpn
connection-type=password
username=${pia_user}
password-flags=0
remote=${remote}:1197:udp
dev=tun
ca=${ca_file}
cipher=AES-256-CBC
data-ciphers=AES-256-GCM:AES-256-CBC
data-ciphers-fallback=AES-256-CBC
auth=SHA256
remote-cert-tls=server
reneg-seconds=0
compress=yes

[vpn-secrets]
password=${pia_pass}

[ipv4]
method=auto
dns-search=~;
dns-priority=-50

[ipv6]
method=ignore"
}

# ---------- WireGuard ----------
fetch_token() {
  if [[ -n $fixture_dir ]]; then
    jq -r '.token // empty' "$fixture_dir/token.json"
    return
  fi
  printf '%s' "$pia_user" >"$work/u"
  printf '%s' "$pia_pass" >"$work/p"
  curl -fsS --max-time 20 --request POST \
    --form "username=<$work/u" --form "password=<$work/p" \
    "$token_url" | jq -r '.token // empty'
}

fetch_serverlist() {
  if [[ -n $fixture_dir ]]; then
    cp "$fixture_dir/serverlist.json" "$work/servers.json"
    return
  fi
  curl -fsS --max-time 30 -o "$work/servers.raw" "$serverlist_url"
  head -n1 "$work/servers.raw" >"$work/servers.json"
}

# Print "<ip> <cn>" of the lowest-latency WireGuard server in the region.
pick_wg_server() {
  local wg_id="$1" best_ip="" best_cn="" best_t="999" ip cn t
  while read -r ip cn; do
    if [[ -n $fixture_dir ]]; then
      t="0"
    else
      t="$(curl -s -o /dev/null --connect-timeout 1 -w '%{time_connect}' "http://${ip}:443" 2>/dev/null || true)"
      [[ ${t:-0} == "0.000000" || -z $t ]] && t="999"
    fi
    if awk -v a="$t" -v b="$best_t" 'BEGIN{exit !(a<b)}' || [[ -z $best_ip ]]; then
      best_ip="$ip"
      best_cn="$cn"
      best_t="$t"
    fi
  done < <(jq -r --arg id "$wg_id" '.regions[] | select(.id == $id) | .servers.wg[] | "\(.ip) \(.cn)"' "$work/servers.json")
  [[ -n $best_ip ]] || return 1
  printf '%s %s\n' "$best_ip" "$best_cn"
}

register_key() {
  local ip="$1" cn="$2" pub="$3"
  if [[ -n $fixture_dir ]]; then
    cat "$fixture_dir/addkey.json"
    return
  fi
  printf '%s' "$token" >"$work/pt"
  curl -fsS -G --max-time 20 \
    --connect-to "${cn}::${ip}:" --cacert "$ca_file" \
    --data-urlencode "pt@$work/pt" --data-urlencode "pubkey=${pub}" \
    "https://${cn}:1337/addKey"
}

render_wireguard() {
  local key="$1" name wg_id id pick ip cn priv pub reply status peer_ip server_key server_port dns
  name="$(jq -r --arg k "$key" '.regions[$k].name' "$PIA_CONFIG")"
  wg_id="$(jq -r --arg k "$key" '.regions[$k].wgId' "$PIA_CONFIG")"
  id="PIA WG ${name}"
  if is_active "$id"; then
    log "skip active profile: $id"
    return 0
  fi
  if ! pick="$(pick_wg_server "$wg_id")"; then
    log "no WireGuard server for region ${wg_id}"
    return 1
  fi
  read -r ip cn <<<"$pick"
  priv="$(wg genkey)"
  pub="$(printf '%s' "$priv" | wg pubkey)"
  if ! reply="$(register_key "$ip" "$cn" "$pub")"; then
    log "addKey request failed for ${name}"
    return 1
  fi
  status="$(jq -r '.status // empty' <<<"$reply")"
  if [[ $status != "OK" ]]; then
    log "addKey rejected for ${name}: status=${status:-<none>}"
    return 1
  fi
  peer_ip="$(jq -r '.peer_ip' <<<"$reply")"
  server_key="$(jq -r '.server_key' <<<"$reply")"
  server_port="$(jq -r '.server_port' <<<"$reply")"
  dns="$(jq -r '.dns_servers[0] // empty' <<<"$reply")"
  if [[ -z $peer_ip || -z $server_key || -z $server_port || $peer_ip == null || $server_key == null ]]; then
    log "incomplete addKey reply for ${name}"
    return 1
  fi
  write_profile "pia-wg-${key}.nmconnection" "[connection]
id=${id}
uuid=$(uuid_for "wg-${key}")
type=wireguard
interface-name=${wg_iface}
autoconnect=false
dns-over-tls=0

[wireguard]
private-key=${priv}
private-key-flags=0

[wireguard-peer.${server_key}]
endpoint=${ip}:${server_port}
allowed-ips=0.0.0.0/0;::/0;
persistent-keepalive=25

[ipv4]
method=manual
address1=${peer_ip}/32
${dns:+dns=${dns};}
dns-search=~;
dns-priority=-50

[ipv6]
# PIA has no IPv6: a dummy ULA makes ::/0 route into the tunnel so IPv6 is blackholed, not leaked.
method=manual
address1=fd00:7069:61::2/128"
  log "rendered ${id} via ${cn} (${ip})"
}

token="$(fetch_token || true)"

rc=0
for key in "${want_regions[@]}"; do
  render_openvpn "$key" || rc=1
done

if [[ -z $token ]]; then
  log "no PIA token (login failed): WireGuard profiles not refreshed"
  rc=1
else
  fetch_serverlist
  for key in "${want_regions[@]}"; do
    render_wireguard "$key" || rc=1
  done
fi

if [[ $render_only -eq 0 ]]; then
  nmcli connection reload
fi
exit "$rc"
