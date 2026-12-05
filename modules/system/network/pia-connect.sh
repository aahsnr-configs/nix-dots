# shellcheck shell=bash
# One-shot PIA connect: WireGuard by default, OpenVPN as fallback.
# Usage: pia-connect [region-key] [wireguard|openvpn]
# Environment: PIA_CONFIG (JSON from vpn-pia.nix: defaultRegion, defaultProtocol, regions).
set -euo pipefail

: "${PIA_CONFIG:?PIA_CONFIG is required}"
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

# Drop any other active PIA tunnel first (a live tunnel is never rewritten by the refresh).
nmcli -g NAME connection show --active | { grep -E '^PIA (WG|OVPN) ' || true; } | while read -r active; do
  nmcli connection down id "$active" >/dev/null || true
done

try_wireguard() {
  # PIA expires WireGuard keys after inactivity: always register a fresh key before connecting.
  echo "pia-connect: registering a fresh WireGuard key for ${name}..."
  systemctl start "pia-refresh@${region}.service" || return 1
  nmcli --wait 30 connection up id "$wg_id"
}

try_openvpn() {
  systemctl start "pia-refresh@${region}.service" || true
  nmcli --wait 60 connection up id "$ovpn_id"
}

if [[ $proto == "wireguard" ]]; then
  if try_wireguard; then
    echo "pia-connect: connected via WireGuard (${name})"
  else
    echo "pia-connect: WireGuard failed, falling back to OpenVPN (${name})" >&2
    try_openvpn
    echo "pia-connect: connected via OpenVPN (${name})"
  fi
else
  try_openvpn
  echo "pia-connect: connected via OpenVPN (${name})"
fi
