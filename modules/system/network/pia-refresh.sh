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
while [[ $# -gt 0 ]]; do
  case "$1" in
    --render-only)
      render_only=1
      shift
      ;;
    --)
      shift
      break
      ;;
    *) break ;;
  esac
done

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
  if [[ ${#line} -ge 2 && (${line} == \"*\" || ${line} == \'*\') ]]; then
    line="${line:1:${#line}-2}"
  fi
  printf '%s' "$line"
}

# Escape a string for GLib KeyFile (.nmconnection) so literal `\`, tabs, or leading spaces parse losslessly.
kf_escape() {
  local s="$1"
  s="${s//\\/\\\\}"
  s="${s//$'\t'/\\t}"
  if [[ $s == " "* ]]; then
    s="\\s${s# }"
  fi
  printf '%s' "$s"
}

if [[ ! -r $cred_file ]]; then
  log "credentials file not readable: $cred_file"
  exit 1
fi
pia_user="$(cred_get PIA_USER)"
pia_pass="$(cred_get PIA_PASS)"
if [[ -z $pia_user || -z $pia_pass ]]; then
  log "PIA_USER and PIA_PASS must both be non-empty in $cred_file"
  exit 1
fi
pia_user_kf="$(kf_escape "$pia_user")"
pia_pass_kf="$(kf_escape "$pia_pass")"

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
  # Ensure NetworkManager sees root:root even when invoked under Group=pia-refresh.
  if [[ $(id -u) -eq 0 ]]; then
    chown 0:0 "$tmp"
  fi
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
username=${pia_user_kf}
password-flags=0
remote=${remote}:1197:udp
dev=tun
ca=${ca_file}
data-ciphers=AES-256-GCM:AES-256-CBC
data-ciphers-fallback=AES-256-CBC
auth=SHA256
remote-cert-tls=server
reneg-seconds=0

[vpn-secrets]
password=${pia_pass_kf}

[ipv4]
method=auto
ignore-auto-dns=false
dns-search=~.;
dns-priority=-50

[ipv6]
# Disables IPv6 on tun0 only; unlike WireGuard's dummy ULA ::/0 route, host
# dual-stack IPv6 requires the PIA killswitch (or per-link disable) to block.
method=disabled"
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
      t="$(curl -s -o /dev/null --connect-timeout 1 --max-time 1 -w '%{time_connect}' "https://${ip}:443" 2>/dev/null || true)"
      [[ ${t:-0} == "0.000000" || -z $t ]] && t="999"
    fi
    if awk -v a="$t" -v b="$best_t" 'BEGIN{exit !(a<b)}' || [[ -z $best_ip ]]; then
      best_ip="$ip"
      best_cn="$cn"
      best_t="$t"
    fi
  done < <(jq -r --arg id "$wg_id" '.regions[] | select(.id == $id) | (.servers.wg // [])[] | "\(.ip) \(.cn)"' "$work/servers.json")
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
  peer_ip="$(jq -r '.peer_ip // empty' <<<"$reply")"
  server_key="$(jq -r '.server_key // empty' <<<"$reply")"
  server_port="$(jq -r '.server_port // empty' <<<"$reply")"
  dns="$(jq -r '[(.dns_servers // [])[:2][] | select(type == "string")] | join(";")' <<<"$reply")"
  local ipv4_re='^([0-9]{1,3}\.){3}[0-9]{1,3}$'
  local wgkey_re='^[A-Za-z0-9+/]{43}=$'
  if [[ ! $ip =~ $ipv4_re || ! $peer_ip =~ $ipv4_re || ! $server_key =~ $wgkey_re || ! $server_port =~ ^[0-9]+$ ]] || ((server_port < 1 || server_port > 65535)); then
    log "invalid addKey reply fields for ${name}"
    return 1
  fi
  if [[ -n $dns ]]; then
    local d
    IFS=';' read -ra dns_arr <<<"$dns"
    for d in "${dns_arr[@]}"; do
      if [[ ! $d =~ $ipv4_re ]]; then
        log "invalid DNS IP in addKey reply for ${name}"
        return 1
      fi
    done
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
dns-search=~.;
dns-priority=-50

[ipv6]
# PIA has no IPv6: a dummy ULA makes ::/0 route into the tunnel so IPv6 is blackholed, not leaked.
# Use stable-privacy link-local addressing so NetworkManager does not fail every 10s trying
# EUI-64 MAC derivation on a MAC-less L3 WireGuard device (linklocal6: failed to get interface identifier).
method=manual
addr-gen-mode=stable-privacy
address1=fd00:7069:61::2/128"
  log "rendered ${id} via ${cn} (${ip})"
}

# Collect strictly validated IPv4 endpoint addresses for all configured regions (`wg` + `ovpnudp`)
# plus any currently active WireGuard or OpenVPN peer IP so refreshing never cuts an active tunnel.
collect_endpoint_ips() {
  local ipv4_strict_re='^((25[0-5]|2[0-4][0-9]|1[0-9]{2}|[1-9]?[0-9])\.){3}(25[0-5]|2[0-4][0-9]|1[0-9]{2}|[1-9]?[0-9])$'
  {
    jq -r --slurpfile cfg "$PIA_CONFIG" --arg re "$ipv4_strict_re" '
      ($cfg[0].regions | [.[].wgId]) as $ids
      | .regions[]
      | select(.id as $id | $ids | index($id))
      | ((.servers.wg // [])[], (.servers.ovpnudp // [])[])
      | .ip
      | select(type == "string" and test($re))
    ' "$work/servers.json"
    if [[ $render_only -eq 0 ]] && command -v wg >/dev/null 2>&1; then
      local ep
      while read -r ep; do
        [[ $ep =~ $ipv4_strict_re ]] && printf '%s\n' "$ep"
      done < <(wg show "$wg_iface" endpoints 2>/dev/null | awk '{sub(/:[0-9]+$/, "", $2); print $2}')
    fi
    # Assisted-by: Antigravity:gemini-4-argon (2026-12-11)
    if [[ $render_only -eq 0 ]] && command -v ss >/dev/null 2>&1; then
      local ovpn_ep
      while read -r ovpn_ep; do
        [[ $ovpn_ep =~ $ipv4_strict_re ]] && printf '%s\n' "$ovpn_ep"
      done < <(ss -Hnu state established '( dport = :1197 )' 2>/dev/null | awk '{sub(/:[0-9]+$/, "", $5); print $5}')
    fi
  } | sort -u
}

# Atomically replace @pia_endpoints_v4 when the opt-in nftables killswitch table is loaded.
sync_killswitch_endpoints() {
  [[ $render_only -eq 0 ]] || return 0
  [[ -r $work/servers.json ]] || return 0
  command -v nft >/dev/null 2>&1 || return 0
  nft list set inet nixdots-vpn-killswitch pia_endpoints_v4 >/dev/null 2>&1 || return 0
  local -a ips=()
  mapfile -t ips < <(collect_endpoint_ips)
  if [[ ${#ips[@]} -eq 0 ]]; then
    log "killswitch set not updated: no valid PIA endpoint IPs found"
    return 0
  fi
  local joined
  joined="$(IFS=','; printf '%s' "${ips[*]}")"
  nft -f - <<EOF
flush set inet nixdots-vpn-killswitch pia_endpoints_v4
add element inet nixdots-vpn-killswitch pia_endpoints_v4 { ${joined} }
EOF
  log "updated killswitch pia_endpoints_v4 (${#ips[@]} IPs)"
}

token="$(fetch_token || true)"

rc=0
for key in "${want_regions[@]}"; do
  render_openvpn "$key" || rc=1
done

# Always try fetching the public server list so OpenVPN fallback still populates @pia_endpoints_v4
# even when PIA token login fails.
if fetch_serverlist; then
  sync_killswitch_endpoints || log "warning: failed to update killswitch pia_endpoints_v4"
else
  log "failed to fetch PIA server list"
  rc=1
fi

if [[ -z $token ]]; then
  log "no PIA token (login failed): WireGuard profiles not refreshed"
  rc=1
elif [[ -r $work/servers.json ]]; then
  for key in "${want_regions[@]}"; do
    render_wireguard "$key" || rc=1
  done
fi

if [[ $render_only -eq 0 ]]; then
  nmcli connection reload
fi
exit "$rc"
