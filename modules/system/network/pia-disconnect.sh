# shellcheck shell=bash
# Disconnect any active Private Internet Access NetworkManager tunnel.
set -euo pipefail

notify() {
  local urgency="$1" body="$2"
  if [[ -n ${DISPLAY:-}${WAYLAND_DISPLAY:-} ]] && command -v notify-send >/dev/null 2>&1; then
    notify-send -a "PIA VPN" -u "$urgency" -i network-vpn-disconnected "PIA VPN" "$body" 2>/dev/null || true
  fi
}

disconnected=()
while read -r active; do
  [[ -n $active ]] || continue
  nmcli connection down id "$active"
  disconnected+=("$active")
done < <(nmcli -g NAME connection show --active | { grep -E '^PIA (WG|OVPN) ' || true; })

if [[ ${#disconnected[@]} -eq 0 ]]; then
  echo "pia-disconnect: no active PIA connection"
  notify low "No active PIA connection"
else
  notify normal "Disconnected: ${disconnected[*]}"
fi
