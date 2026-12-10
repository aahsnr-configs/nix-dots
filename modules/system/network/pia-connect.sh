# shellcheck shell=bash
# One-shot PIA connect: WireGuard by default, OpenVPN as fallback.
# Usage: pia-connect [region-key] [wireguard|openvpn]
# Environment: PIA_CONFIG (JSON from vpn-pia.nix: defaultRegion, defaultProtocol, regions).
set -euo pipefail

: "${PIA_CONFIG:?PIA_CONFIG is required}"

notify() {
  local urgency="$1" body="$2" icon="${3:-network-vpn}"
  if [[ -n ${DISPLAY:-}${WAYLAND_DISPLAY:-} ]] && command -v notify-send >/dev/null 2>&1; then
    notify-send -a "PIA VPN" -u "$urgency" -i "$icon" "PIA VPN" "$body" 2>/dev/null || true
  fi
}

region="${1:-$(jq -r '.defaultRegion' "$PIA_CONFIG")}"
proto="${2:-$(jq -r '.defaultProtocol' "$PIA_CONFIG")}"

if ! jq -e --arg k "$region" '.regions | has($k)' "$PIA_CONFIG" >/dev/null; then
  echo "pia-connect: unknown region '$region'. Available: $(jq -r '.regions | keys | join(", ")' "$PIA_CONFIG")" >&2
  exit 2
fi
case "$proto" in
  wireguard | openvpn) ;;
  *)
    echo "pia-connect: protocol must be 'wireguard' or 'openvpn'" >&2
    exit 2
    ;;
esac

name="$(jq -r --arg k "$region" '.regions[$k].name' "$PIA_CONFIG")"
wg_id="PIA WG ${name}"
ovpn_id="PIA OVPN ${name}"

# Assisted-by: Antigravity:gemini-4-argon (2026-12-11)
is_connection_active() {
  grep -Fxq -- "$1" < <(nmcli -g NAME connection show --active)
}

drop_active_pia() {
  local active
  while read -r active; do
    [[ -n $active ]] || continue
    nmcli connection down id "$active" >/dev/null || true
  done < <(nmcli -g NAME connection show --active | { grep -E '^PIA (WG|OVPN) ' || true; })
}

refreshed=0

try_wireguard() {
  # PIA expires WireGuard keys after inactivity: always register a fresh key before connecting.
  # Keep any other active PIA tunnel up while refreshing so a refresh failure does not drop VPN.
  echo "pia-connect: registering a fresh WireGuard key for ${name}..."
  if is_connection_active "$wg_id"; then
    # Same-region re-key requires dropping the active profile so pia-refresh will rewrite it.
    nmcli connection down id "$wg_id" >/dev/null || true
  fi
  refreshed=1
  systemctl start "pia-refresh@${region}.service" || return 1
  if ! grep -Fxq -- "$wg_id" < <(nmcli -g NAME connection show); then
    echo "pia-connect: profile '${wg_id}' was not generated (check PIA credentials)" >&2
    return 1
  fi
  drop_active_pia
  nmcli --wait 30 connection up id "$wg_id"
}

try_openvpn() {
  # Skip redundant refresh if try_wireguard already ran it (pia-refresh renders OpenVPN even if token login fails).
  if [[ $refreshed -eq 0 ]] || ! grep -Fxq -- "$ovpn_id" < <(nmcli -g NAME connection show); then
    systemctl start "pia-refresh@${region}.service" || true
  fi
  if ! grep -Fxq -- "$ovpn_id" < <(nmcli -g NAME connection show); then
    echo "pia-connect: profile '${ovpn_id}' was not generated (check PIA credentials)" >&2
    return 1
  fi
  drop_active_pia
  nmcli --wait 60 connection up id "$ovpn_id"
}

if [[ $proto == "wireguard" ]]; then
  if try_wireguard; then
    echo "pia-connect: connected via WireGuard (${name})"
    notify normal "Connected to ${name} (WireGuard)"
  else
    echo "pia-connect: WireGuard failed, falling back to OpenVPN (${name})" >&2
    if try_openvpn; then
      echo "pia-connect: connected via OpenVPN (${name})"
      notify normal "Connected to ${name} (OpenVPN fallback)"
    else
      notify critical "Failed to connect to ${name} (WireGuard and OpenVPN failed)" network-vpn-disconnected
      exit 1
    fi
  fi
else
  if try_openvpn; then
    echo "pia-connect: connected via OpenVPN (${name})"
    notify normal "Connected to ${name} (OpenVPN)"
  else
    notify critical "Failed to connect to ${name} (OpenVPN failed)" network-vpn-disconnected
    exit 1
  fi
fi
