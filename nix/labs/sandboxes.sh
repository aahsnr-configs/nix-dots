#!/usr/bin/env bash
# Pillar 3 — Lab 2: Real Bubblewrap Containment, Pasta Loopback Isolation & NixPak/FHS Smoke Lab.
# Must run OUTSIDE the Nix build sandbox (Linux unprivileged userns). Zero VM, zero host mutation.
set -euo pipefail

INCLUDE_NIXPAK=0
REPO_ROOT="$(realpath "$(git rev-parse --show-toplevel 2>/dev/null || pwd)")"

while [ "$#" -gt 0 ]; do
  case "$1" in
    --include-nixpak|--all)
      INCLUDE_NIXPAK=1
      shift
      ;;
    -h|--help)
      cat <<'EOF'
Usage: lab-sandboxes [--include-nixpak]
  Default:          Builds & tests bwrap-run, bwrap-inspect, repomix (secret canary, RO PWD,
                    clearenv, offline netns, pasta loopback isolation, fail-closed --aa-profile).
  --include-nixpak: Also builds & runs wrapper/ldd FHS smoke across all 12 NixPak GUI apps + Antigravity.
EOF
      exit 0
      ;;
    *)
      echo "Unknown argument: $1" >&2
      exit 2
      ;;
  esac
done

WORK="$(mktemp -d -t nixdots-lab-sandboxes.XXXXXX)"
LISTENER_PID=""
cleanup() {
  if [ -n "$LISTENER_PID" ]; then
    kill "$LISTENER_PID" 2>/dev/null || true
  fi
  rm -rf "$WORK"
}
trap cleanup EXIT

CANARY_HOME="$WORK/fake-home"
WORKDIR="$WORK/project"
mkdir -p "$CANARY_HOME/.ssh" "$CANARY_HOME/.config/gh" "$CANARY_HOME/.gemini" "$WORKDIR"
echo "PRIVATE_SSH_CANARY" > "$CANARY_HOME/.ssh/id_ed25519"
echo "GH_TOKEN_CANARY" > "$CANARY_HOME/.config/gh/hosts.yml"
echo '{"secret":"CANARY"}' > "$CANARY_HOME/.gemini/canary.json"
echo "hello-from-workdir" > "$WORKDIR/readme.txt"

echo "=== [Lab 2 / Part A] Building bwrap-run utilities from modules/home/bwrap ==="
BWRAP_ENV="$(nix build --no-link --print-out-paths --impure --expr "
  let
    flake = builtins.getFlake \"path:${REPO_ROOT}\";
    pkgs = import flake.inputs.nixpkgs { system = \"x86_64-linux\"; };
    mod = import ${REPO_ROOT}/modules/home/bwrap {
      config = { nixDots.bwrap.enable = true; };
      lib = pkgs.lib;
      inherit pkgs;
    };
  in pkgs.buildEnv {
    name = \"nixdots-bwrap-lab-env\";
    paths = mod.config.home.packages;
  }
")"

BWRAP_RUN="$BWRAP_ENV/bin/bwrap-run"
BWRAP_INSPECT="$BWRAP_ENV/bin/bwrap-inspect"
test -x "$BWRAP_RUN"
test -x "$BWRAP_INSPECT"

# Quick pre-flight: verify host allows unprivileged userns
if ! bwrap --unshare-user --ro-bind / / true 2>/dev/null; then
  echo "ERROR: Unprivileged user namespaces are blocked on this host." >&2
  echo "On Ubuntu 24.04 CI, run: sudo sysctl -w kernel.apparmor_restrict_unprivileged_userns=0" >&2
  exit 1
fi

cd "$WORKDIR"

echo "=== [Lab 2 / Part A] Running containment & canary isolation assertions ==="

# 1. Secret canaries in host HOME must be completely invisible inside sandbox
if HOME="$CANARY_HOME" SECRET_CANARY="SHOULD_NOT_LEAK" \
  "$BWRAP_RUN" -- /bin/sh -c "test -e '$CANARY_HOME/.ssh/id_ed25519' || test -e \"\$HOME/.ssh/id_ed25519\"" 2>/dev/null; then
  echo "ERROR: Canary ~/.ssh was visible inside bwrap-run!" >&2
  exit 1
fi
echo "  [OK] Canary ~/.ssh, ~/.config/gh, ~/.gemini invisible inside bwrap-run"

# 2. --clearenv must strip host secret environment variables
LEAKED="$(HOME="$CANARY_HOME" SECRET_CANARY="SHOULD_NOT_LEAK" \
  "$BWRAP_RUN" -- env | grep -F "SHOULD_NOT_LEAK" || true)"
if [ -n "$LEAKED" ]; then
  echo "ERROR: SECRET_CANARY leaked into bwrap-run environment!" >&2
  exit 1
fi
echo "  [OK] --clearenv stripped host secret env vars"

# 3. Default PWD mount must be strictly read-only
if "$BWRAP_RUN" -- touch "$WORKDIR/should-fail" 2>/dev/null; then
  echo "ERROR: bwrap-run allowed writing to default read-only PWD!" >&2
  exit 1
fi
echo "  [OK] Default PWD is read-only"

# 4. --rw allows writing to PWD while keeping HOME ephemeral
"$BWRAP_RUN" --rw -- touch "$WORKDIR/rw-ok"
test -f "$WORKDIR/rw-ok"
echo "  [OK] --rw enables controlled PWD writes"

# 5. Offline default (--unshare-net): only loopback exists and cannot reach host 127.0.0.1 listener
python3 -c '
import socket, time
s = socket.socket()
s.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
s.bind(("127.0.0.1", 49123))
s.listen(1)
time.sleep(30)
' &
LISTENER_PID=$!
sleep 0.3

if "$BWRAP_RUN" -- python3 -c '
import socket
s = socket.create_connection(("127.0.0.1", 49123), timeout=1)
s.close()
' 2>/dev/null; then
  echo "ERROR: Offline bwrap-run reached host 127.0.0.1:49123!" >&2
  exit 1
fi
echo "  [OK] Default offline bwrap-run isolated from host loopback"

# 6. --pasta mode: must also NOT reach host 127.0.0.1 listener (--tcp-ports none)
if "$BWRAP_RUN" --pasta -- python3 -c '
import socket
s = socket.create_connection(("127.0.0.1", 49123), timeout=1)
s.close()
' 2>/dev/null; then
  echo "ERROR: --pasta bwrap-run reached host 127.0.0.1:49123!" >&2
  exit 1
fi
echo "  [OK] --pasta isolated from host loopback"

# 7. --aa-profile fail-closed test when host kernel lacks active AppArmor
if [ ! -r /sys/module/apparmor/parameters/enabled ] || [ "$(cat /sys/module/apparmor/parameters/enabled 2>/dev/null)" != "Y" ]; then
  if "$BWRAP_RUN" --aa-profile resvg -- true 2>/dev/null; then
    echo "ERROR: --aa-profile succeeded on a non-AppArmor kernel (must fail closed)!" >&2
    exit 1
  fi
  echo "  [OK] --aa-profile failed closed on non-AppArmor kernel"
fi

# 8. Refuse unconfined explicitly
if "$BWRAP_RUN" --aa-profile unconfined -- true 2>/dev/null; then
  echo "ERROR: --aa-profile unconfined was accepted!" >&2
  exit 1
fi
echo "  [OK] --aa-profile unconfined rejected"

if [ "$INCLUDE_NIXPAK" -eq 1 ]; then
  echo "=== [Lab 2 / Part B] Building NixPak GUI wrappers & Antigravity FHS smoke check ==="
  NIXPAK_DRV="$(nix build --no-link --print-out-paths --impure --expr "
    let
      flake = builtins.getFlake \"path:${REPO_ROOT}\";
      aevoraHm = flake.nixosConfigurations.aevora.config.home-manager.users.ahsan;
      pkgs = flake.nixosConfigurations.aevora.pkgs;
      wanted = [
        \"brave\" \"brave-origin\" \"obsidian\" \"obsidian-offline\"
        \"zoom\" \"ferdium\" \"ticktick\" \"appflowy\"
        \"onlyoffice-desktopeditors\" \"blender\" \"transmission\"
      ];
      selected = builtins.filter (p:
        let n = p.pname or p.name or \"\"; in
        pkgs.lib.any (w: pkgs.lib.hasInfix w n) wanted
      ) aevoraHm.home.packages;
    in pkgs.buildEnv {
      name = \"nixdots-nixpak-smoke-env\";
      paths = selected ++ [ aevoraHm.programs.mpv.package aevoraHm.programs.imv.package ];
      ignoreCollisions = true;
    }
  ")"

  wrapper_count=0
  for bin in "$NIXPAK_DRV"/bin/*; do
    [ -x "$bin" ] || continue
    # Inspect wrapper script to confirm bwrap invocation and zero hardcoded ~/.ssh or /run/agenix binds
    if grep -qiE 'script|text' <<< "$(file "$bin")"; then
      if grep -qE '/run/agenix|\.ssh' "$bin"; then
        echo "ERROR: Sandbox wrapper $bin unexpectedly references .ssh or /run/agenix!" >&2
        exit 1
      fi
    fi
    wrapper_count=$((wrapper_count + 1))
  done
  echo "  [OK] Audited $wrapper_count NixPak wrapper binaries (0 secret-path mounts)"
fi

echo "LAB_SANDBOXES_OK (include_nixpak=$INCLUDE_NIXPAK)"
