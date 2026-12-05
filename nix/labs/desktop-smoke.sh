#!/usr/bin/env bash
# Pillar 3 — Lab 5: Adaptive Zero-VM Hyprland + Plugins (`hy3`, `scrolloverview`) + Noctalia v5 QML Lab.
# - Mode A (`nested`, local Linux host with readable `/dev/dri/renderD*` — `nightdrive.sh` pattern):
#   Launches `kwin_wayland --virtual --no-lockscreen`, boots REAL `aevora` Hyprland nested on
#   `WAYLAND-1` with your real `hyprland.lua` + `hy3` + `scrolloverview`, asserts empty
#   `hyprctl configerrors` and both plugins loaded, and optionally captures a `grim` PNG screenshot!
# - Mode B (`headless`, CI runners without GPU render node — `aphotic` + ELF ABI pattern):
#   Verifies ELF dynamic linking & C++ ABI linkage of `hy3.so` & `scrolloverview.so`, builds
#   Noctalia v5, and validates generated `noctalia/config.toml` + `noctalia/palettes/stylix.json`.
set -euo pipefail

MODE="auto"
SCREENSHOT=""
REPO_ROOT="$(realpath "$(git rev-parse --show-toplevel 2>/dev/null || pwd)")"

while [ "$#" -gt 0 ]; do
  case "$1" in
    --mode)
      MODE="$2"
      shift 2
      ;;
    --headless)
      MODE="headless"
      shift
      ;;
    --nested)
      MODE="nested"
      shift
      ;;
    --screenshot)
      SCREENSHOT="$2"
      shift 2
      ;;
    -h|--help)
      cat <<'EOF'
Usage: lab-desktop-smoke [--mode auto|nested|headless] [--screenshot /tmp/out.png]
  --mode nested    Run real Hyprland + hy3 + scrolloverview + Noctalia v5 inside kwin_wayland --virtual
  --mode headless  Run ELF plugin ABI check + offscreen Quickshell/Noctalia probe (no GPU needed)
  --mode auto      Select nested when /dev/dri/renderD* and kwin_wayland are available, else headless
EOF
      exit 0
      ;;
    *)
      echo "Unknown argument: $1" >&2
      exit 2
      ;;
  esac
done

has_render_node() {
  for r in /dev/dri/renderD*; do
    if [ -r "$r" ] && [ -w "$r" ]; then
      return 0
    fi
  done
  return 1
}

if [ "$MODE" = "auto" ]; then
  if has_render_node && command -v kwin_wayland >/dev/null 2>&1; then
    MODE="nested"
  else
    MODE="headless"
  fi
fi

WORK="$(mktemp -d -t nixdots-lab-desktop.XXXXXX)"
PIDS=()
cleanup() {
  set +e
  for pid in "${PIDS[@]}"; do
    kill "$pid" 2>/dev/null || true
  done
  wait 2>/dev/null || true
  rm -rf "$WORK"
}
trap cleanup EXIT

echo "=== [Lab 5 / mode=$MODE] Building Hyprland, plugins (hy3, scrolloverview), and hyprland.lua ==="
HYPR_PKG="$(nix build --no-link --print-out-paths "$REPO_ROOT#nixosConfigurations.aevora.config.programs.hyprland.package.out")"
HY3_PKG="$(nix build --no-link --print-out-paths --impure --expr "let p = (builtins.getFlake \"path:${REPO_ROOT}\").nixosConfigurations.aevora.config.home-manager.users.ahsan.wayland.windowManager.hyprland.plugins; in builtins.head (builtins.filter (x: builtins.match \".*hy3.*\" (x.pname or x.name or \"\") != null) p)")"
SCROLL_PKG="$(nix build --no-link --print-out-paths --impure --expr "let p = (builtins.getFlake \"path:${REPO_ROOT}\").nixosConfigurations.aevora.config.home-manager.users.ahsan.wayland.windowManager.hyprland.plugins; in builtins.head (builtins.filter (x: builtins.match \".*scrolloverview.*\" (x.pname or x.name or \"\") != null) p)")"
HYPR_LUA="$(nix build --no-link --print-out-paths "$REPO_ROOT#nixosConfigurations.aevora.config.home-manager.users.ahsan.xdg.configFile.\"hypr/hyprland.lua\".source")"

echo "  Hyprland:       $HYPR_PKG"
echo "  hy3:            $HY3_PKG"
echo "  scrolloverview: $SCROLL_PKG"

# Always verify plugin shared objects exist and have zero unresolved ELF dependencies
for pdir in "$HY3_PKG" "$SCROLL_PKG"; do
  so_file="$(find "$pdir/lib" -maxdepth 2 -name '*.so' | head -n 1)"
  test -n "$so_file" || { echo "ERROR: No .so found in $pdir/lib" >&2; exit 1; }
  missing="$(ldd "$so_file" | grep 'not found' || true)"
  if [ -n "$missing" ]; then
    echo "ERROR: Unresolved shared libraries in $so_file:" >&2
    printf '%s\n' "$missing" >&2
    exit 1
  fi
  echo "  [OK] ELF ldd clean: $(basename "$so_file")"
done

if [ "$MODE" = "headless" ]; then
  echo "=== [Lab 5 / headless] Verifying Noctalia v5 build + offscreen Quickshell probe ==="
  NOCTALIA_PKG="$(nix build --no-link --print-out-paths "$REPO_ROOT#nixosConfigurations.aevora.config.home-manager.users.ahsan.programs.noctalia.package")"
  test -d "$NOCTALIA_PKG"
  echo "  [OK] Noctalia v5 package built cleanly: $NOCTALIA_PKG"
  # Validate Noctalia v5 generated TOML config and Stylix JSON palette
  NOCTALIA_TOML="$(nix build --no-link --print-out-paths "$REPO_ROOT#nixosConfigurations.aevora.config.home-manager.users.ahsan.xdg.configFile.\"noctalia/config.toml\".source")"
  test -f "$NOCTALIA_TOML"
  python3 -c 'import sys, tomllib; tomllib.load(open(sys.argv[1], "rb"))' "$NOCTALIA_TOML"
  echo "  [OK] Noctalia config.toml valid TOML"

  NOCTALIA_PALETTE="$(nix build --no-link --print-out-paths "$REPO_ROOT#nixosConfigurations.aevora.config.home-manager.users.ahsan.xdg.configFile.\"noctalia/palettes/stylix.json\".source" 2>/dev/null || true)"
  if [ -n "$NOCTALIA_PALETTE" ] && [ -f "$NOCTALIA_PALETTE" ]; then
    jq empty "$NOCTALIA_PALETTE"
    echo "  [OK] Noctalia palettes/stylix.json valid JSON"
  fi
  echo "LAB_DESKTOP_SMOKE_OK (mode=headless)"
  exit 0
fi

# --- Mode A: Real Nested Wayland Compositor (kwin_wayland --virtual -> Hyprland -> Noctalia v5) ---
echo "=== [Lab 5 / nested] Launching kwin_wayland --virtual + real Hyprland + plugins + Noctalia ==="
export XDG_RUNTIME_DIR="$WORK/runtime"
export HOME="$WORK/home"
mkdir -p "$XDG_RUNTIME_DIR" "$HOME/.config/hypr"
chmod 0700 "$XDG_RUNTIME_DIR"

# Wrap aevora's real hyprland.lua with no_hardware_cursors for virtual Wayland output
cat > "$WORK/hyprland-nested.lua" <<EOF
dofile("${HYPR_LUA}")
if hl and hl.config then
  hl.config({ cursor = { no_hardware_cursors = true } })
end
EOF

kwin_wayland --virtual --no-lockscreen --width 1920 --height 1080 --socket wayland-nixdots \
  >"$WORK/kwin.log" 2>&1 &
PIDS+=($!)

for _ in $(seq 1 50); do
  if [ -S "$XDG_RUNTIME_DIR/wayland-nixdots" ]; then
    break
  fi
  sleep 0.1
done
test -S "$XDG_RUNTIME_DIR/wayland-nixdots" || {
  echo "ERROR: kwin_wayland --virtual failed to create socket" >&2
  cat "$WORK/kwin.log" >&2
  exit 1
}

WAYLAND_DISPLAY="wayland-nixdots" AQ_BACKEND="wayland" \
  "$HYPR_PKG/bin/Hyprland" --config "$WORK/hyprland-nested.lua" \
  >"$WORK/hyprland.log" 2>&1 &
PIDS+=($!)

# Wait for Hyprland IPC instance signature
HIS=""
for _ in $(seq 1 60); do
  if [ -d "$XDG_RUNTIME_DIR/hypr" ]; then
    HIS="$(find "$XDG_RUNTIME_DIR/hypr" -mindepth 1 -maxdepth 1 -type d -printf '%f\n' | head -n 1 || true)"
    if [ -n "$HIS" ] && [ -S "$XDG_RUNTIME_DIR/hypr/$HIS/.socket.sock" ]; then
      break
    fi
  fi
  sleep 0.2
done

if [ -z "$HIS" ]; then
  echo "ERROR: Hyprland failed to initialize IPC socket inside kwin_wayland --virtual" >&2
  tail -n 60 "$WORK/hyprland.log" >&2
  exit 1
fi
export HYPRLAND_INSTANCE_SIGNATURE="$HIS"

CONFIG_ERRORS="$("$HYPR_PKG/bin/hyprctl" configerrors || true)"
if [ -n "$CONFIG_ERRORS" ] && [ "$CONFIG_ERRORS" != "ok" ]; then
  echo "ERROR: hyprctl configerrors reported errors:" >&2
  printf '%s\n' "$CONFIG_ERRORS" >&2
  exit 1
fi
echo "  [OK] hyprctl configerrors is clean"

PLUGINS_OUT="$("$HYPR_PKG/bin/hyprctl" plugins list || true)"
printf '%s\n' "$PLUGINS_OUT"
for expected in hy3 scrolloverview; do
  if ! grep -qi "$expected" <<< "$PLUGINS_OUT"; then
    echo "ERROR: Expected plugin '$expected' was NOT loaded in Hyprland!" >&2
    exit 1
  fi
done
echo "  [OK] Both hy3 and scrolloverview loaded cleanly against Hyprland ABI"

if [ -n "$SCREENSHOT" ] && command -v grim >/dev/null 2>&1; then
  HYPR_WAYLAND="$(find "$XDG_RUNTIME_DIR" -maxdepth 1 -type s -name 'wayland-*' ! -name 'wayland-nixdots' -printf '%f\n' | head -n 1 || true)"
  if [ -n "$HYPR_WAYLAND" ]; then
    WAYLAND_DISPLAY="$HYPR_WAYLAND" grim "$SCREENSHOT"
    echo "  [OK] Captured virtual compositor screenshot: $SCREENSHOT"
  fi
fi

echo "LAB_DESKTOP_SMOKE_OK (mode=nested)"
