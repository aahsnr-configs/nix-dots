# shellcheck shell=bash
# NetworkManager dispatcher hook: suppress parallel global DoT + VPN DNS query fan-out
# (systemd/systemd#33579) while a full-tunnel commercial VPN interface is active.
#
# When global `Domains=~.` and a VPN link's `Domains=~.` are both present, systemd-resolved
# treats them as equal-length routing matches and queries BOTH in parallel. Dropping global
# `Domains=` via a runtime drop-in under /run/systemd/resolved.conf.d/ while a VPN tunnel is
# up routes queries exclusively to the VPN DNS, and removing it on disconnect restores strict
# global DoT routing. Uses SIGHUP / reload so live per-link D-Bus DNS registrations stay intact.
set -euo pipefail

iface="${1:-}"
action="${2:-}"
vpn_iface="${VPN_IP_IFACE:-}"

case "$action" in
  up | down | vpn-up | vpn-down) ;;
  *) exit 0 ;;
esac

dropin_dir="${RESOLVED_DROPIN_DIR:-/run/systemd/resolved.conf.d}"
dropin_file="${dropin_dir}/90-vpn-no-global-routing.conf"
lock_file="${RESOLVED_LOCK_FILE:-${dropin_dir}/.vpn-dns-fanout.lock}"

mkdir -p "$dropin_dir"
exec 9>"$lock_file"
flock -x 9

is_vpn_iface() {
  case "$1" in
    wgpia* | tun* | proton* | pvpn*) return 0 ;;
    *) return 1 ;;
  esac
}

# Assisted-by: Antigravity:gemini-4-argon (2026-12-11)
# Only suppress global `Domains=~.` when the VPN interface actually carries a catch-all `~.`
# routing domain, so split-tunnel `tun*` links do not disable strict global DoT on aevora.
is_full_tunnel_vpn_iface() {
  local link="$1" domains
  is_vpn_iface "$link" || return 1
  if [[ -z ${RESOLVED_DROPIN_DIR:-} ]] && command -v resolvectl >/dev/null 2>&1; then
    domains="$(resolvectl domain "$link" 2>/dev/null || true)"
    if [[ -n $domains ]]; then
      grep -Eq '(^|[[:space:]])~\.([[:space:]]|$)' <<<"$domains"
      return $?
    fi
  fi
  return 0
}

vpn_active=0
if [[ $action == "vpn-up" ]] && { [[ -z $vpn_iface ]] || is_full_tunnel_vpn_iface "$vpn_iface"; }; then
  vpn_active=1
elif [[ $action == "up" ]] && is_full_tunnel_vpn_iface "$iface"; then
  vpn_active=1
else
  while read -r link; do
    link="${link%%@*}"
    [[ -n $link ]] || continue
    if [[ $action == "down" || $action == "vpn-down" ]]; then
      [[ $link == "$iface" || (-n $vpn_iface && $link == "$vpn_iface") ]] && continue
    fi
    if is_full_tunnel_vpn_iface "$link"; then
      vpn_active=1
      break
    fi
  done < <(ip -o link show up 2>/dev/null | awk -F': ' '{print $2}')
fi

changed=0
if [[ $vpn_active -eq 1 ]]; then
  if [[ ! -f $dropin_file ]]; then
    mkdir -p "$dropin_dir"
    tmp="$(mktemp "${dropin_dir}/.vpn-dns-fanout.XXXXXX")"
    cat >"$tmp" <<'EOF'
# Managed by NetworkManager dispatcher (vpn-dns-fanout):
# Clear global `Domains=~.` while a VPN tunnel is active to prevent parallel DNS fan-out.
[Resolve]
Domains=
EOF
    chmod 0644 "$tmp"
    mv -f "$tmp" "$dropin_file"
    changed=1
  fi
else
  if [[ -e $dropin_file ]]; then
    rm -f "$dropin_file"
    changed=1
  fi
fi

if [[ $changed -eq 1 ]] && command -v systemctl >/dev/null 2>&1; then
  if systemctl is-active --quiet systemd-resolved.service 2>/dev/null; then
    systemctl reload systemd-resolved.service 2>/dev/null \
      || systemctl kill -s HUP --kill-whom=main systemd-resolved.service 2>/dev/null \
      || true
  fi
fi
