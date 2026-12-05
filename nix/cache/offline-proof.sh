#!/usr/bin/env bash
# Pillar 6: Zero-Network Air-Gapped Proof Lab (`nix run .#lab-offline-proof -- <cache-dir>`).
# Re-execs inside `unshare --user --map-root-user --net` (ZERO network interfaces!) to prove
# that editing `nix-dots` and running `nix flake check --offline --no-build` succeeds solely
# from the signed local `file://` seed with zero hidden internet fetches.
set -euo pipefail

if [ "$#" -lt 1 ]; then
  echo "Usage: lab-offline-proof <offline-cache-dir>" >&2
  exit 2
fi

CACHE_DIR="$(realpath "$1")"
REPO_ROOT="$(realpath "$(git rev-parse --show-toplevel 2>/dev/null || pwd)")"

if [ "${NIXDOTS_OFFLINE_INNER:-0}" = "1" ]; then
  WORK="$(mktemp -d -t nixdots-offline-proof.XXXXXX)"
  trap 'rm -rf "$WORK"' EXIT

  PUBKEY="$(cat "$CACHE_DIR/keys/nix-dots-local.pub")"

  # Verify network namespace truly has NO non-loopback network routes
  NON_LO="$(ip -o link show | awk -F': ' '{print $2}' | grep -v '^lo$' || true)"
  if [ -n "$NON_LO" ]; then
    echo "ERROR: Expected zero external interfaces in offline proof netns, found: $NON_LO" >&2
    exit 1
  fi
  echo "  [OK] Confirmed 0 external network interfaces inside unshare -Urn namespace"

  # Copy repo (excluding local result* symlinks) to isolated scratch tree and make a harmless local edit
  mkdir -p "$WORK/repo"
  tar --exclude='./result' --exclude='./result-*' -cf - -C "$REPO_ROOT" . | tar -xf - -C "$WORK/repo"
  chmod -R u+w "$WORK/repo" 2>/dev/null || true
  printf '\n# offline-proof-edit\n' >> "$WORK/repo/hosts/default.nix"

  export NIX_CONFIG="
substituters = file://${CACHE_DIR}/store file://${CACHE_DIR}/flake-archive
trusted-public-keys = ${PUBKEY}
fallback = false
"

  echo "=== [lab-offline-proof] Running offline flake eval & build with ZERO network ==="
  nix eval --offline --no-write-lock-file "$WORK/repo#checks.x86_64-linux.contract-preservation.drvPath"
  nix eval --offline --no-write-lock-file "$WORK/repo#checks.x86_64-linux.hyprland-lua-runtime.drvPath"
  nix build --offline --no-link --no-write-lock-file \
    "$WORK/repo#checks.x86_64-linux.contract-preservation" \
    "$WORK/repo#checks.x86_64-linux.hyprland-lua-runtime"
  echo "LAB_OFFLINE_PROOF_OK (verified air-gapped eval + build inside zero-network namespace)"
  exit 0
fi

test -d "$CACHE_DIR/store" || { echo "ERROR: Missing $CACHE_DIR/store" >&2; exit 1; }
test -f "$CACHE_DIR/keys/nix-dots-local.pub" || { echo "ERROR: Missing $CACHE_DIR/keys/nix-dots-local.pub" >&2; exit 1; }

echo "=== [lab-offline-proof] Entering zero-network namespace (unshare -Urn) ==="
exec env NIXDOTS_OFFLINE_INNER=1 unshare --user --map-root-user --net -- "$0" "$CACHE_DIR"
