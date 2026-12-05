# shellcheck shell=bash
# Disconnect any active Private Internet Access NetworkManager tunnel.
set -euo pipefail
found=0
while read -r active; do
  [[ -n $active ]] || continue
  found=1
  nmcli connection down id "$active"
done < <(nmcli -g NAME connection show --active | { grep -E '^PIA (WG|OVPN) ' || true; })
if [[ $found -eq 0 ]]; then
  echo "pia-disconnect: no active PIA connection"
fi
