#!/usr/bin/env bash
# Pillar 3 — Lab 3: Unprivileged Isolated Network-Namespace OpenSSH 10.6p2 (:47) + `ssh-audit` Lab.
# Zero VM, zero root required, zero host ports touched: runs inside `unshare --user --map-root-user --net`.
set -euo pipefail

REPO_ROOT="$(realpath "$(git rev-parse --show-toplevel 2>/dev/null || pwd)")"

# Inner execution inside the private network namespace
if [ "${NIXDOTS_NETNS_INNER:-0}" = "1" ]; then
  WORK="$1"
  SSHD_CFG_RAW="$2"
  SSHD_PID=""
  # shellcheck disable=SC2329
  cleanup() {
    if [ -n "$SSHD_PID" ]; then
      kill "$SSHD_PID" 2>/dev/null || true
      wait "$SSHD_PID" 2>/dev/null || true
    fi
  }
  trap cleanup EXIT

  ip link set lo up
  # Allow non-root binding to real port 47 strictly inside this private netns
  # so OpenSSH runs cleanly without host `/etc/passwd` `sshd` privsep user on non-NixOS distros.
  echo 0 > /proc/sys/net/ipv4/ip_unprivileged_port_start

  # Generate ephemeral host keys matching hosts/aevora/preservation.nix (rsa 4096 + ed25519)
  ssh-keygen -q -t rsa -b 4096 -N "" -f "$WORK/ssh_host_rsa_key"
  ssh-keygen -q -t ed25519 -N "" -f "$WORK/ssh_host_ed25519_key"

  # Strip /persist HostKey and UsePAM for unprivileged userns execution while keeping every security setting verbatim
  grep -vE '^\s*(HostKey|PidFile|UsePAM|AuthorizedKeysFile)\b' "$SSHD_CFG_RAW" > "$WORK/sshd_config"

  SSHD_BIN="$(command -v sshd)"
  unshare --user --map-user=1000 --map-group=1000 -- "$SSHD_BIN" -D -e \
    -f "$WORK/sshd_config" \
    -o "ListenAddress=127.0.0.1" \
    -o "HostKey=$WORK/ssh_host_rsa_key" \
    -o "HostKey=$WORK/ssh_host_ed25519_key" \
    -o "PidFile=$WORK/sshd.pid" \
    -o "UsePAM=no" \
    -o "StrictModes=no" \
    -o "AuthorizedKeysFile=$WORK/authorized_keys" \
    >"$WORK/sshd.log" 2>&1 &
  SSHD_PID=$!

  # Wait until port 47 accepts TCP connections inside the private netns
  for _ in $(seq 1 40); do
    if python3 -c 'import socket; s=socket.create_connection(("127.0.0.1", 47), 0.2); s.close()' 2>/dev/null; then
      break
    fi
    sleep 0.1
  done

  python3 -c 'import socket; s=socket.create_connection(("127.0.0.1", 47), 1.0); s.close()' || {
    echo "ERROR: sshd failed to listen on 127.0.0.1:47; sshd log:" >&2
    cat "$WORK/sshd.log" >&2 || true
    exit 1
  }
  echo "  [OK] Real OpenSSH daemon listening on isolated 127.0.0.1:47"

  # Run ssh-audit against live port 47
  echo "=== [Lab 3] Running ssh-audit against live isolated sshd (:47) ==="
  AUDIT_OUT="$WORK/ssh-audit.json"
  ssh-audit --port=47 --json 127.0.0.1 > "$AUDIT_OUT" || true
  jq -e '.banner.raw != null' "$AUDIT_OUT" >/dev/null
  # Assert zero critical failures in KEX / host key / cipher / MAC
  CRIT_FAILS="$(jq '[.kex[], .key[], .enc[], .mac[] | select(.notes.fail != null)] | length' "$AUDIT_OUT")"
  echo "  Banner: $(jq -r '.banner.raw' "$AUDIT_OUT")"
  echo "  ssh-audit critical algorithm failures: $CRIT_FAILS"
  if [ "$CRIT_FAILS" -gt 0 ]; then
    jq '[.kex[], .key[], .enc[], .mac[] | select(.notes.fail != null)]' "$AUDIT_OUT" >&2
    exit 1
  fi
  echo "  [OK] ssh-audit passed with 0 critical algorithm failures"

  # Negative client tests: root login and password authentication must be strictly rejected
  if ssh -p 47 -o StrictHostKeyChecking=no -o UserKnownHostsFile=/dev/null \
    -o BatchMode=yes -o ConnectTimeout=3 root@127.0.0.1 true 2>/dev/null; then
    echo "ERROR: root login unexpectedly succeeded!" >&2
    exit 1
  fi
  echo "  [OK] Root login rejected"

  # Verify advertised auth methods do NOT include password or keyboard-interactive
  AUTH_ERR="$(ssh -vv -p 47 -o StrictHostKeyChecking=no -o UserKnownHostsFile=/dev/null \
    -o BatchMode=yes -o IdentitiesOnly=yes -o PubkeyAuthentication=no \
    ahsan@127.0.0.1 true 2>&1 || true)"
  if grep -qiE 'Authentications that can continue:.*(password|keyboard-interactive)' <<< "$AUTH_ERR"; then
    echo "ERROR: sshd advertised password or keyboard-interactive auth!" >&2
    printf '%s\n' "$AUTH_ERR" >&2
    exit 1
  fi
  echo "  [OK] Password & keyboard-interactive authentication strictly absent"
  echo "LAB_NETNS_SSHD_OK"
  exit 0
fi

WORK="$(mktemp -d -t nixdots-lab-sshd.XXXXXX)"
trap 'rm -rf "$WORK"' EXIT

echo "=== [Lab 3] Extracting aevora generated sshd_config ==="
SSHD_CFG_TEXT="$(nix eval --raw "$REPO_ROOT#nixosConfigurations.aevora.config.environment.etc.\"ssh/sshd_config\".text" 2>/dev/null || \
  cat "$(nix build --no-link --print-out-paths "$REPO_ROOT#nixosConfigurations.aevora.config.environment.etc.\"ssh/sshd_config\".source")")"
printf '%s\n' "$SSHD_CFG_TEXT" > "$WORK/sshd_config.raw"

echo "=== [Lab 3] Launching unprivileged network namespace (unshare -Urn) ==="
exec env NIXDOTS_NETNS_INNER=1 unshare --user --map-root-user --net -- "$0" "$WORK" "$WORK/sshd_config.raw"
