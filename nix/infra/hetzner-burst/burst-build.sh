#!/usr/bin/env bash
# Pillar 5 (Topology B): Ephemeral On-Demand Hetzner Cloud x86_64 Burst Builder (ADR-105 pattern).
# Provisions a single-use Hetzner Cloud server (e.g., cpx42 8vCPU/16G or cx43 / ccx33),
# dispatches Nix builds via ssh-ng:// with builders-use-substitutes=true, optionally pushes
# built outputs to private niks3/R2, and destroys the server + SSH key in an EXIT trap.
set -euo pipefail

SERVER_TYPE="cpx42"
LOCATION="fsn1"
IMAGE="ubuntu-24.04"
TARGET=".#nixosConfigurations.aevora.config.system.build.toplevel"
PUSH_NIKS3=0
SWEEP_ONLY=0
TAG_LABEL="nix-dots-ephemeral=true"

EXTRA_SUBSTITUTERS="https://cache.nixos.org https://install.determinate.systems https://nix-community.cachix.org https://nixpkgs-unfree.cachix.org https://yazi.cachix.org https://cache.numtide.com https://cache.lantian.pub/lantian"
EXTRA_TRUSTED_KEYS="cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY= nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs= nixpkgs-unfree.cachix.org-1:hqvoInulhbV4nJ9yJOEr+4wxhDV4xq2d1DK7S6Nj6rs= cache.flakehub.com-3:hJuILl5sVK4iKm86JzgdXW12Y2Hwd5G07qKtHTOcDCM= yazi.cachix.org-1:Dcdz63NZKfvUCbDGngQDAZq6kOroIrFoyO064uvLh8k= niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g= lantian:WVGO7vsRMSEN+h7Lp7kv6SAmrkEXgUGbbXm7jMDjBuQ="

usage() {
  cat <<'EOF'
Usage: hetzner-burst [OPTIONS]
  --server-type <type>   Hetzner Cloud server type (default: cpx42; e.g. cx43, cpx52, ccx33)
  --location <loc>       Datacenter location (default: fsn1; e.g. nbg1, hel1, ash)
  --image <img|id>       OS image or custom NixOS snapshot ID (default: ubuntu-24.04)
  --host <host>          Shorthand host name (aevora|zephyrus) to build toplevel for
  --target <installable> Flake target to build (default: .#nixosConfigurations.aevora.config.system.build.toplevel)
  --push-niks3           Upload built paths to private niks3 server (requires NIKS3_SERVER_URL & NIKS3_AUTH_TOKEN)
  --sweep-orphans        Delete any leftover `nix-dots-ephemeral=true` servers and exit
  -h, --help             Show this help

Required env:
  HCLOUD_TOKEN           Hetzner Cloud API token (never committed to Git)
EOF
}

while [ "$#" -gt 0 ]; do
  case "$1" in
    --server-type) SERVER_TYPE="$2"; shift 2 ;;
    --location) LOCATION="$2"; shift 2 ;;
    --image) IMAGE="$2"; shift 2 ;;
    --host) TARGET=".#nixosConfigurations.$2.config.system.build.toplevel"; shift 2 ;;
    --target) TARGET="$2"; shift 2 ;;
    --push-niks3) PUSH_NIKS3=1; shift ;;
    --sweep-orphans) SWEEP_ONLY=1; shift ;;
    -h|--help) usage; exit 0 ;;
    *) echo "Unknown option: $1" >&2; usage >&2; exit 2 ;;
  esac
done

if [ -z "${HCLOUD_TOKEN:-}" ]; then
  echo "ERROR: HCLOUD_TOKEN environment variable is required." >&2
  exit 2
fi

if [ "$SWEEP_ONLY" -eq 1 ]; then
  echo "=== [hetzner-burst] Sweeping orphan servers labeled $TAG_LABEL ==="
  ids="$(hcloud server list -l "$TAG_LABEL" -o noheader -o columns=id || true)"
  if [ -z "$ids" ]; then
    echo "  No orphan ephemeral builders found."
    exit 0
  fi
  for id in $ids; do
    echo "  Deleting orphan builder server ID: $id"
    hcloud server delete "$id"
  done
  exit 0
fi

WORK="$(mktemp -d -t nixdots-hetzner-burst.XXXXXX)"
RUN_ID="$(date -u +%Y%m%d%H%M%S)-$$"
SRV_NAME="nixdots-builder-${RUN_ID}"
KEY_NAME="nixdots-key-${RUN_ID}"
CREATED_SRV=0
CREATED_KEY=0

cleanup() {
  set +e
  echo "=== [hetzner-burst] Tearing down ephemeral builder & key ==="
  if [ "$CREATED_SRV" -eq 1 ]; then
    hcloud server delete "$SRV_NAME" 2>/dev/null || true
  fi
  if [ "$CREATED_KEY" -eq 1 ]; then
    hcloud ssh-key delete "$KEY_NAME" 2>/dev/null || true
  fi
  rm -rf "$WORK"
}
trap cleanup EXIT

ssh-keygen -q -t ed25519 -N "" -f "$WORK/id_ed25519" -C "$KEY_NAME"
hcloud ssh-key create --name "$KEY_NAME" --public-key-from-file "$WORK/id_ed25519.pub" >/dev/null
CREATED_KEY=1

echo "=== [hetzner-burst] Provisioning $SRV_NAME ($SERVER_TYPE @ $LOCATION, image=$IMAGE) ==="
hcloud server create \
  --name "$SRV_NAME" \
  --type "$SERVER_TYPE" \
  --location "$LOCATION" \
  --image "$IMAGE" \
  --ssh-key "$KEY_NAME" \
  --label "$TAG_LABEL" >/dev/null
CREATED_SRV=1

IP="$(hcloud server ip "$SRV_NAME")"
echo "  Builder IP: $IP"

SSH_OPTS=(
  -i "$WORK/id_ed25519"
  -o StrictHostKeyChecking=accept-new
  -o UserKnownHostsFile="$WORK/known_hosts"
  -o ConnectTimeout=5
  -o BatchMode=yes
)

for _ in $(seq 1 40); do
  if ssh "${SSH_OPTS[@]}" "root@${IP}" true 2>/dev/null; then
    break
  fi
  sleep 3
done
ssh "${SSH_OPTS[@]}" "root@${IP}" true

# Bootstrap Determinate Nix if the chosen image does not already include Nix
if ! ssh "${SSH_OPTS[@]}" "root@${IP}" "command -v nix >/dev/null 2>&1"; then
  echo "=== [hetzner-burst] Bootstrapping Determinate Nix on $SRV_NAME ==="
  ssh "${SSH_OPTS[@]}" "root@${IP}" \
    "curl --proto '=https' --tlsv1.2 -sSf -L https://install.determinate.systems/nix | sh -s -- install linux --no-confirm"
fi

# Configure the remote builder's Nix daemon with all 7 active upstream substituters so
# `builders-use-substitutes = true` downloads CachyOS kernel + nixpkgs caches directly on the builder.
echo "=== [hetzner-burst] Configuring upstream binary caches on $SRV_NAME ==="
printf 'extra-substituters = %s\nextra-trusted-public-keys = %s\n' \
  "$EXTRA_SUBSTITUTERS" "$EXTRA_TRUSTED_KEYS" \
  | ssh "${SSH_OPTS[@]}" "root@${IP}" "cat >> /etc/nix/nix.custom.conf"
ssh "${SSH_OPTS[@]}" "root@${IP}" "systemctl restart nix-daemon || true"

echo "=== [hetzner-burst] Dispatching build of $TARGET to ssh-ng://root@${IP} ==="
export NIX_SSHOPTS="-i ${WORK}/id_ed25519 -o StrictHostKeyChecking=accept-new -o UserKnownHostsFile=${WORK}/known_hosts -o BatchMode=yes"
BUILDER_SPEC="ssh-ng://root@${IP} x86_64-linux ${WORK}/id_ed25519 16 1 big-parallel,benchmark,kvm,nixos-test"

OUT_PATHS="$(nix build --no-link --print-out-paths \
  --max-jobs 0 \
  --builders "$BUILDER_SPEC" \
  --option builders-use-substitutes true \
  --option extra-substituters "$EXTRA_SUBSTITUTERS" \
  --option extra-trusted-public-keys "$EXTRA_TRUSTED_KEYS" \
  "$TARGET")"

echo "Built outputs:"
printf '%s\n' "$OUT_PATHS"

if [ "$PUSH_NIKS3" -eq 1 ]; then
  if [ -z "${NIKS3_SERVER_URL:-}" ] || [ -z "${NIKS3_AUTH_TOKEN:-}" ]; then
    echo "ERROR: --push-niks3 requires NIKS3_SERVER_URL and NIKS3_AUTH_TOKEN." >&2
    exit 2
  fi
  echo "=== [hetzner-burst] Pushing outputs to private niks3/R2 ($NIKS3_SERVER_URL) ==="
  NIKS3_TOKEN_FILE="$(mktemp)"
  chmod 600 "$NIKS3_TOKEN_FILE"
  printf '%s' "$NIKS3_AUTH_TOKEN" > "$NIKS3_TOKEN_FILE"
  # shellcheck disable=SC2086
  nix run github:Mic92/niks3 -- push \
    --server-url "$NIKS3_SERVER_URL" \
    --auth-token-path "$NIKS3_TOKEN_FILE" \
    $OUT_PATHS
  rm -f "$NIKS3_TOKEN_FILE"
fi

echo "HETZNER_BURST_OK"
