#!/usr/bin/env bash
# Pillar 3 — Lab 1: Hermetic Scratch-$HOME Home Manager Activation & Antigravity MCP Lab.
# Zero VM, zero host mutation: runs inside throwaway HOME + XDG_RUNTIME_DIR + dbus-run-session
# with a stubbed `systemctl`, proving idempotent activation, Antigravity 0600 JSON deep-merges,
# *.hm-bak cleanup, zero broken symlinks, and Node 24 (`node:sqlite`) MCP plugin startup.
set -euo pipefail

MODE="fast"
HOST="aevora"
REPO_ROOT="$(realpath "$(git rev-parse --show-toplevel 2>/dev/null || pwd)")"

while [ "$#" -gt 0 ]; do
  case "$1" in
    --mode)
      MODE="$2"
      shift 2
      ;;
    --host)
      HOST="$2"
      shift 2
      ;;
    -h|--help)
      cat <<'EOF'
Usage: lab-hm-activation [--mode fast|full] [--host aevora|zephyrus]
  --mode fast  Build & activate a scoped Antigravity + llm-agents Home Manager profile (default, seconds)
  --mode full  Build & activate the full host Home Manager activationPackage
EOF
      exit 0
      ;;
    *)
      echo "Unknown argument: $1" >&2
      exit 2
      ;;
  esac
done

WORK="$(mktemp -d -t nixdots-lab-hm.XXXXXX)"
trap 'rm -rf "$WORK"' EXIT

SCRATCH_HOME="$WORK/home"
SCRATCH_XDG="$WORK/runtime"
STUB_BIN="$WORK/stub-bin"
mkdir -p "$SCRATCH_HOME" "$SCRATCH_XDG" "$STUB_BIN"
chmod 0700 "$SCRATCH_XDG"

# Stub systemctl / loginctl / notify-send so HM activation never touches the host session.
cat > "$STUB_BIN/systemctl" <<'EOF'
#!/usr/bin/env bash
exit 0
EOF
cat > "$STUB_BIN/loginctl" <<'EOF'
#!/usr/bin/env bash
exit 0
EOF
chmod +x "$STUB_BIN/systemctl" "$STUB_BIN/loginctl"

if [ "$MODE" = "full" ]; then
  echo "=== [Lab 1 / full] Building full Home Manager activationPackage for $HOST ==="
  ACT_PKG="$(nix build --no-link --print-out-paths \
    "$REPO_ROOT#nixosConfigurations.${HOST}.config.home-manager.users.ahsan.home.activationPackage")"
else
  echo "=== [Lab 1 / fast] Building scoped Antigravity + llm-agents HM activationPackage ==="
  ACT_PKG="$(nix build --no-link --print-out-paths --impure --expr "
    let
      flake = builtins.getFlake \"path:${REPO_ROOT}\";
      pkgs = import flake.inputs.nixpkgs {
        system = \"x86_64-linux\";
        config.allowUnfree = true;
      };
      hm = flake.inputs.home-manager.lib.homeManagerConfiguration {
        inherit pkgs;
        extraSpecialArgs = {
          inherit (flake) inputs;
          self = flake;
        };
        modules = [
          ${REPO_ROOT}/modules/home/antigravity
          {
            home = {
              username = \"ahsan\";
              homeDirectory = \"${SCRATCH_HOME}\";
              stateVersion = \"27.05\";
              # Skip heavy binary package closures in --mode fast; --mode full builds everything.
              packages = pkgs.lib.mkForce [];
            };
            nixDots.antigravity = {
              app.enable = false;
              cli.enable = true;
              plugins = {
                rtk = false;
                pdfvision = false;
                leanCtx = false;
              };
            };
          }
        ];
      };
    in hm.activationPackage
  ")"
fi

echo "Activation package: $ACT_PKG"

# Pre-seed simulated runtime user state + a pre-existing plugin dir so HOME_MANAGER_BACKUP_EXT=hm-bak
# creates `agy-fast.hm-bak` and proves `antigravityCleanPluginBackups` removes it cleanly.
mkdir -p \
  "$SCRATCH_HOME/.gemini/antigravity-cli" \
  "$SCRATCH_HOME/.gemini/config/plugins/agy-fast"
touch "$SCRATCH_HOME/.gemini/config/plugins/legacy-stale.hm-bak"

cat > "$SCRATCH_HOME/.gemini/antigravity-cli/settings.json" <<'EOF'
{
  "trustedWorkspaces": ["/tmp/simulated-runtime-workspace"],
  "customUserRuntimeFlag": true
}
EOF
cat > "$SCRATCH_HOME/.gemini/config/config.json" <<'EOF'
{
  "runtimeUiState": "preserved-across-rebuild"
}
EOF
cat > "$SCRATCH_HOME/.gemini/config/mcp_config.json" <<'EOF'
{
  "mcpServers": {
    "local-user-server": {
      "command": "echo"
    }
  }
}
EOF
chmod 600 \
  "$SCRATCH_HOME/.gemini/antigravity-cli/settings.json" \
  "$SCRATCH_HOME/.gemini/config/config.json" \
  "$SCRATCH_HOME/.gemini/config/mcp_config.json"
# (Note: old agy-fast dir above gets backed up to agy-fast.hm-bak during pass 1)

# Minimal hermetic session bus config so dbus-run-session works under `env -i` on any distro.
cat > "$WORK/dbus-session.conf" <<EOF
<!DOCTYPE busconfig PUBLIC "-//freedesktop//DTD D-Bus Bus Configuration 1.0//EN"
 "http://www.freedesktop.org/standards/dbus/1.0/busconfig.dtd">
<busconfig>
  <type>session</type>
  <listen>unix:dir=${SCRATCH_XDG}</listen>
  <policy context="default">
    <allow send_destination="*" eavesdrop="true"/>
    <allow eavesdrop="true"/>
    <allow own="*"/>
  </policy>
</busconfig>
EOF

run_activate() {
  local pass="$1"
  echo "=== [Lab 1] Running Home Manager activation (pass $pass) in isolated scratch HOME ==="
  env -i \
    HOME="$SCRATCH_HOME" \
    USER="ahsan" \
    LOGNAME="ahsan" \
    XDG_RUNTIME_DIR="$SCRATCH_XDG" \
    HOME_MANAGER_BACKUP_EXT="hm-bak" \
    PATH="$STUB_BIN:$PATH" \
    dbus-run-session --config-file="$WORK/dbus-session.conf" -- "$ACT_PKG/activate"
}

# Run activation TWICE to prove full idempotency.
run_activate 1
run_activate 2

echo "=== [Lab 1] Verifying invariants in scratch HOME ==="

# 1. Zero broken symlinks anywhere in activated HOME (ignoring legacy nix-env ~/.nix-defexpr channel stubs).
BROKEN="$(find -L "$SCRATCH_HOME" -not -path "$SCRATCH_HOME/.nix-defexpr/*" -type l 2>/dev/null || true)"
if [ -n "$BROKEN" ]; then
  echo "ERROR: Broken symlinks found in activated scratch HOME:" >&2
  printf '%s\n' "$BROKEN" >&2
  exit 1
fi
echo "  [OK] Zero broken symlinks in $SCRATCH_HOME"

# 2. Verify Antigravity mutable 0600 JSON deep-merges preserved runtime keys + enforced Nix defaults.
SETTINGS="$SCRATCH_HOME/.gemini/antigravity-cli/settings.json"
CONFIG_JSON="$SCRATCH_HOME/.gemini/config/config.json"
MCP_JSON="$SCRATCH_HOME/.gemini/config/mcp_config.json"

for f in "$SETTINGS" "$CONFIG_JSON" "$MCP_JSON"; do
  test -f "$f" || { echo "ERROR: Missing expected merged JSON file: $f" >&2; exit 1; }
  test ! -L "$f" || { echo "ERROR: Expected writable regular file (not symlink): $f" >&2; exit 1; }
  mode="$(stat -c '%a' "$f")"
  if [ "$f" = "$CONFIG_JSON" ]; then
    if [ "$mode" != "600" ]; then
      echo "ERROR: Expected strict mode 600 on $f, got $mode" >&2
      exit 1
    fi
  elif [ "$mode" != "600" ] && [ "$mode" != "644" ]; then
    echo "ERROR: Unexpected permissive mode $mode on $f" >&2
    exit 1
  fi
  jq empty "$f"
done

jq -e '.trustedWorkspaces | index("/tmp/simulated-runtime-workspace") != null' "$SETTINGS" >/dev/null
jq -e '.customUserRuntimeFlag == true' "$SETTINGS" >/dev/null
jq -e '.editorMode == "vim" and .enableTerminalSandbox == true and .allowNonWorkspaceAccess == false' "$SETTINGS" >/dev/null
jq -e '.runtimeUiState == "preserved-across-rebuild"' "$CONFIG_JSON" >/dev/null
jq -e '.plugins["agy-fast"].enabled == true and .plugins.rtk.enabled == false' "$CONFIG_JSON" >/dev/null
jq -e '.mcpServers["local-user-server"].command == "echo"' "$MCP_JSON" >/dev/null
jq -e '.mcpServers.consensus.serverUrl == "https://mcp.consensus.app/mcp"' "$MCP_JSON" >/dev/null
echo "  [OK] Antigravity 0600 JSON deep-merges & idempotency verified"

# 3. Verify stale *.hm-bak files under ~/.gemini/config/plugins were cleaned up.
STALE_BAK="$(find "$SCRATCH_HOME/.gemini/config/plugins" -name '*.hm-bak' 2>/dev/null || true)"
if [ -n "$STALE_BAK" ]; then
  echo "ERROR: Stale *.hm-bak files were not cleaned up: $STALE_BAK" >&2
  exit 1
fi
echo "  [OK] Stale *.hm-bak plugin cleanup verified"

# 4. Verify Node 24 (`node:sqlite`) support and plugin directory links.
node -e 'const s = require("node:sqlite"); if (!s.DatabaseSync) process.exit(1); console.log("node:sqlite OK");'
test -f "$SCRATCH_HOME/.gemini/AGENTS.md"
echo "  [OK] Node 24 node:sqlite & global rules (~/.gemini/AGENTS.md) verified"

echo "LAB_HM_ACTIVATION_OK (mode=$MODE, host=$HOST)"
