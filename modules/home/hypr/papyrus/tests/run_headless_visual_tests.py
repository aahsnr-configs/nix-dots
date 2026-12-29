#!/usr/bin/env python3
"""
Isolated Headless Hyprland 0.57 Runtime & Pixel-Accurate Visual Test Suite for Papyrus.

Launches an isolated headless Hyprland compositor (private XDG_RUNTIME_DIR, software EGL,
AQ_DRM_DEVICES=/dev/null so the host display/DRM is never touched), loads libpapyrus.so,
spawns opaque & semi-transparent Wayland test windows across horizontal + vertical strips
and multiple workspaces, captures live frames via grim, and asserts pixel-level correctness
plus zero compositor errors.
"""

from __future__ import annotations

import glob
import json
import os
import shutil
import signal
import subprocess
import sys
import tempfile
import time
from pathlib import Path


def find_store_path(pattern: str, desc: str) -> str:
    matches = sorted(glob.glob(pattern))
    if not matches:
        raise RuntimeError(f"Could not locate {desc} matching {pattern}")
    return matches[-1]


def resolve_binary(env_var: str, exe_name: str, store_pattern: str, desc: str) -> Path:
    if env_val := os.environ.get(env_var):
        p = Path(env_val)
        if p.is_file():
            return p
    if found := shutil.which(exe_name):
        return Path(found)
    return Path(find_store_path(store_pattern, desc))


def compile_test_client(src_dir: Path, build_dir: Path) -> Path:
    scanner = find_store_path("/nix/store/*-wayland-scanner-*/bin/wayland-scanner", "wayland-scanner")
    xdg_xml = find_store_path(
        "/nix/store/*-wayland-protocols-*/share/wayland-protocols/stable/xdg-shell/xdg-shell.xml",
        "xdg-shell.xml",
    )
    wl_inc = os.path.dirname(find_store_path("/nix/store/*-wayland-*-dev/include/wayland-client.h", "wayland-client.h"))
    wl_lib = os.path.dirname(find_store_path("/nix/store/*-wayland-1.*/lib/libwayland-client.so", "libwayland-client.so"))
    cc = shutil.which("gcc") or shutil.which("cc") or find_store_path("/nix/store/*-gcc-wrapper-*/bin/gcc", "gcc")

    proto_h = build_dir / "xdg-shell-client-protocol.h"
    proto_c = build_dir / "xdg-shell-client-protocol.c"
    out_bin = build_dir / "wayland_test_client"

    subprocess.check_call([scanner, "client-header", xdg_xml, str(proto_h)])
    subprocess.check_call([scanner, "private-code", xdg_xml, str(proto_c)])
    subprocess.check_call([
        cc,
        "-O2",
        "-Wall",
        "-Wextra",
        f"-I{build_dir}",
        f"-I{wl_inc}",
        str(src_dir / "wayland_test_client.c"),
        str(proto_c),
        f"-L{wl_lib}",
        f"-Wl,-rpath,{wl_lib}",
        "-lwayland-client",
        "-o",
        str(out_bin),
    ])
    return out_bin


def compile_headless_parent(src_dir: Path, build_dir: Path) -> Path:
    scanner = find_store_path("/nix/store/*-wayland-scanner-*/bin/wayland-scanner", "wayland-scanner")
    xdg_xml = find_store_path(
        "/nix/store/*-wayland-protocols-*/share/wayland-protocols/stable/xdg-shell/xdg-shell.xml",
        "xdg-shell.xml",
    )
    dmabuf_xml = find_store_path(
        "/nix/store/*-wayland-protocols-*/share/wayland-protocols/stable/linux-dmabuf/linux-dmabuf-v1.xml",
        "linux-dmabuf-v1.xml",
    )
    wl_inc = os.path.dirname(find_store_path("/nix/store/*-wayland-*-dev/include/wayland-server.h", "wayland-server.h"))
    wl_lib = os.path.dirname(find_store_path("/nix/store/*-wayland-1.*/lib/libwayland-server.so", "libwayland-server.so"))
    cc = shutil.which("gcc") or shutil.which("cc") or find_store_path("/nix/store/*-gcc-wrapper-*/bin/gcc", "gcc")

    xdg_h = build_dir / "xdg-shell-server-protocol.h"
    xdg_c = build_dir / "xdg-shell-server-protocol.c"
    dma_h = build_dir / "linux-dmabuf-v1-server-protocol.h"
    dma_c = build_dir / "linux-dmabuf-v1-server-protocol.c"
    out_bin = build_dir / "headless_wl_parent"

    subprocess.check_call([scanner, "server-header", xdg_xml, str(xdg_h)])
    subprocess.check_call([scanner, "private-code", xdg_xml, str(xdg_c)])
    subprocess.check_call([scanner, "server-header", dmabuf_xml, str(dma_h)])
    subprocess.check_call([scanner, "private-code", dmabuf_xml, str(dma_c)])
    subprocess.check_call([
        cc,
        "-O2",
        "-Wall",
        "-Wextra",
        f"-I{build_dir}",
        f"-I{wl_inc}",
        str(src_dir / "headless_wl_parent.c"),
        str(xdg_c),
        str(dma_c),
        f"-L{wl_lib}",
        f"-Wl,-rpath,{wl_lib}",
        "-lwayland-server",
        "-o",
        str(out_bin),
    ])
    return out_bin


class HeadlessHyprland:
    def __init__(self, plugin_so: Path, hypr_bin: Path, hyprctl_bin: Path, grim_bin: Path, parent_bin: Path, out_dir: Path, scale: float = 1.0, enable_animations: bool = False):
        self.plugin_so = plugin_so
        self.hypr_bin = hypr_bin
        self.hyprctl_bin = hyprctl_bin
        self.grim_bin = grim_bin
        self.parent_bin = parent_bin
        self.out_dir = out_dir
        self.scale = scale
        self.enable_animations = enable_animations
        # Keep XDG_RUNTIME_DIR short so AF_UNIX path <dir>/hypr/<62-char-sig>/.socket.sock stays < 108 bytes.
        self.tmpdir = Path(tempfile.mkdtemp(prefix="p-", dir="/tmp"))
        self.log_path = self.tmpdir / "hyprland.log"
        self.parent_log_path = self.tmpdir / "parent.log"
        self.parent_proc: subprocess.Popen | None = None
        self.proc: subprocess.Popen | None = None
        self.clients: list[subprocess.Popen] = []
        self.env: dict[str, str] = {}

    def start(self) -> None:
        cfg_path = self.tmpdir / "hyprland.lua"
        cfg_path.write_text(f"""
hl.plugin.load("{self.plugin_so}")

if hl.plugin.papyrus ~= nil then
  hl.config({{
    plugin = {{
      papyrus = {{
        default_width = 0.43,
        default_height = 1.0,
        widths = "0.333,0.43,0.5,0.667,0.8,1.0",
        heights = "0.333,0.5,0.667,0.8,1.0",
        center_horizontal_if_fits = true,
        center_vertical_if_fits = true,
        padding = 0.04,
        exit_on_click = false,
        anim_speed = 40.0,
        notifications = false,
        show_indicators = true,
        jump_labels_keys = "asdfghjkl",
        jump_font = "Sans",
        jump_bg_color = "rgba(181926ee)",
        jump_fg_color = "rgb(cad3f5)",
        jump_border_color = "rgb(8aadf4)",
        indicator_color = "rgba(00ff88ff)",
        selection_color = "rgb(ff00ff)",
        trailmark_color = "rgb(00ffff)",
        node_collapse_policy = 2,
        group_inset = 10,
        tab_first_window = false,
        tabs = {{
          height = 22,
          padding = 6,
          padding_horizontal = -1,
          padding_outer = true,
          radius = 6,
          border_width = 2,
          render_text = false,
          text_center = true,
          text_font = "Sans",
          text_height = 8,
          text_padding = 3,
          opacity = 1.0,
          colors = {{
            active = "rgba(00ddff66)",
            active_border = "rgba(00ddffff)",
            active_text = "rgb(ffffff)",
            focused = "rgba(6688aa66)",
            focused_border = "rgba(88aaccff)",
            focused_text = "rgb(dddddd)",
            inactive = "rgba(30344688)",
            inactive_border = "rgba(666688cc)",
            inactive_text = "rgb(aaaaaa)",
            urgent = "rgba(ff224488)",
            urgent_border = "rgba(ff2244ff)",
            urgent_text = "rgb(ffffff)",
            locked = "rgba(ffcc0077)",
            locked_border = "rgba(ffcc00ff)",
            locked_text = "rgb(ffffff)",
          }},
        }},
        autotile = {{
          enable = true,
          ephemeral_groups = true,
          trigger_width = 600,
          trigger_height = 200,
          workspaces = "all",
          scrolling_root = false,
        }},
      }}
    }}
  }})
end

hl.config({{
  general = {{
    gaps_in = 4,
    gaps_out = 7,
    border_size = 3,
    layout = "papyrus",
    ["col.active_border"] = "rgb(ffffff)",
    ["col.inactive_border"] = "rgb(555555)",
  }},
  decoration = {{
    rounding = 8,
    rounding_power = 3,
    blur = {{
      enabled = true,
      size = 7,
      passes = 3,
      new_optimizations = true,
      ignore_opacity = true,
    }},
    shadow = {{
      enabled = true,
      range = 4,
      render_power = 3,
    }},
  }},
  animations = {{
    enabled = {"true" if self.enable_animations else "false"},
  }},
  render = {{
    direct_scanout = 2,
  }},
  misc = {{
    disable_hyprland_logo = true,
    disable_splash_rendering = true,
    disable_watchdog_warning = true,
    force_default_wallpaper = 0,
    background_color = "rgb(101218)",
  }},
  ecosystem = {{
    no_update_news = true,
    no_donation_nag = true,
  }},
  debug = {{
    disable_logs = false,
    enable_stdout_logs = true,
  }},
}})

hl.workspace_rule({{ workspace = "1", layout = "papyrus" }})
hl.workspace_rule({{ workspace = "2", layout = "papyrus" }})
hl.workspace_rule({{ workspace = "3", layout = "papyrus" }})
hl.workspace_rule({{ workspace = "4", layout = "papyrus-tree" }})
hl.window_rule({{
  name = "papyrus-test-float",
  match = {{ title = "^W11_FLOAT$" }},
  float = true,
  size = "900 220",
  move = "100 0",
}})
{"""
hl.curve("snappy", { type = "bezier", points = {{0.12, 0.96}, {0.22, 1.0}} })
hl.animation({ leaf = "windows", enabled = true, speed = 1.8, bezier = "snappy", style = "popin 85%" })
hl.animation({ leaf = "windowsMove", enabled = true, speed = 1.7, bezier = "snappy", style = "slide" })
hl.animation({ leaf = "workspaces", enabled = true, speed = 2.1, bezier = "snappy", style = "slidevert" })
hl.animation({ leaf = "fade", enabled = true, speed = 1.5, bezier = "snappy" })
""" if self.enable_animations else ""}
""")

        env = os.environ.copy()
        for k in ("WAYLAND_DISPLAY", "DISPLAY", "HYPRLAND_INSTANCE_SIGNATURE", "XDG_VTNR", "AQ_DRM_DEVICES"):
            env.pop(k, None)
        env["XDG_RUNTIME_DIR"] = str(self.tmpdir)
        env["XDG_CONFIG_HOME"] = str(self.tmpdir / "cfg")
        env["XDG_CACHE_HOME"] = str(self.tmpdir / "cache")
        env["XDG_SESSION_TYPE"] = "wayland"
        env["HYPRLAND_NO_SD_NOTIFY"] = "1"
        env["AQ_DRM_DEVICES"] = "/nonexistent-drm-device"

        # 1. Start minimal invisible Wayland v6 + linux-dmabuf v4 headless parent.
        # Prefer a Mesa render node (i915/amdgpu/xe) over proprietary nvidia for reliable GBM LINEAR allocation.
        render_node = "/dev/dri/renderD128"
        for cand in sorted(glob.glob("/dev/dri/renderD*")):
            drv = os.path.realpath(f"/sys/class/drm/{os.path.basename(cand)}/device/driver")
            if any(k in drv for k in ("i915", "amdgpu", "xe", "nouveau", "virtio")):
                render_node = cand
                break
        parent_sock = "parent-wl"
        with open(self.parent_log_path, "wb") as plog_f:
            self.parent_proc = subprocess.Popen(
                [str(self.parent_bin), parent_sock, render_node],
                env=env,
                stdout=plog_f,
                stderr=subprocess.STDOUT,
            )
        p_deadline = time.time() + 5.0
        while time.time() < p_deadline:
            if self.parent_proc.poll() is not None:
                raise RuntimeError(f"headless_wl_parent exited ({self.parent_proc.returncode}):\n{self.parent_log_path.read_text(errors='replace')[-2000:]}")
            if (self.tmpdir / parent_sock).exists():
                break
            time.sleep(0.03)
        if not (self.tmpdir / parent_sock).exists():
            raise RuntimeError(f"Timed out waiting for headless_wl_parent socket.\nLog:\n{self.parent_log_path.read_text(errors='replace')[-2000:]}")

        # 2. Start isolated Hyprland 0.57 nested inside invisible headless parent.
        hypr_env = env.copy()
        hypr_env["WAYLAND_DISPLAY"] = parent_sock
        self.env = env

        with open(self.log_path, "wb") as log_f:
            self.proc = subprocess.Popen(
                [str(self.hypr_bin), "--config", str(cfg_path)],
                env=hypr_env,
                stdout=log_f,
                stderr=subprocess.STDOUT,
            )

        # Wait for Hyprland IPC signature & its own child Wayland socket.
        deadline = time.time() + 15.0
        sig = None
        wl_sock = None
        while time.time() < deadline:
            if self.proc.poll() is not None:
                raise RuntimeError(f"Hyprland exited prematurely ({self.proc.returncode}):\n{self.log_path.read_text(errors='replace')[-2000:]}")
            hypr_dir = self.tmpdir / "hypr"
            if hypr_dir.is_dir():
                for entry in hypr_dir.iterdir():
                    if entry.is_dir() and any(entry.glob(".socket*.sock")):
                        sig = entry.name
                        break
            for entry in self.tmpdir.iterdir():
                if entry.name != parent_sock and entry.name.startswith("wayland-") and not entry.name.endswith(".lock"):
                    wl_sock = entry.name
                    break
            if sig and wl_sock:
                break
            time.sleep(0.1)

        if not sig or not wl_sock:
            listing = [str(p.relative_to(self.tmpdir)) for p in self.tmpdir.rglob("*")]
            raise RuntimeError(
                f"Timed out waiting for headless Hyprland sockets (sig={sig}, wl_sock={wl_sock}, files={listing}).\n"
                f"Log:\n{self.log_path.read_text(errors='replace')[-2000:]}"
            )

        self.env["HYPRLAND_INSTANCE_SIGNATURE"] = sig
        self.env["WAYLAND_DISPLAY"] = wl_sock

        # Wait until IPC socket is actually listening & accepting commands.
        ready_deadline = time.time() + 10.0
        ready_ok = False
        while time.time() < ready_deadline:
            res = subprocess.run([str(self.hyprctl_bin), "version"], env=self.env, text=True, capture_output=True)
            if res.returncode == 0:
                ready_ok = True
                break
            time.sleep(0.1)
        if not ready_ok:
            raise RuntimeError(f"Timed out waiting for Hyprland IPC readiness.\nLog:\n{self.log_path.read_text(errors='replace')[-2000:]}")

        # Create virtual headless output at target resolution/scale and disable WAYLAND-1 so HEADLESS-1 is sole monitor.
        self.hyprctl("output", "create", "headless", "HEADLESS-1")
        time.sleep(0.2)
        mode = "3840x2160@60" if self.scale >= 1.5 else "1920x1080@60"
        self.eval(f'hl.monitor({{ output = "HEADLESS-1", mode = "{mode}", position = "0x0", scale = {self.scale} }})')
        self.eval('hl.monitor({ output = "WAYLAND-1", disabled = true })')
        time.sleep(0.2)
        # Ensure HEADLESS-1 starts cleanly on Workspace 1 (WAYLAND-1 originally claimed WS 1 before disable).
        self.eval('hl.dispatch(hl.dsp.focus({ workspace = "1" }))')
        time.sleep(0.35)

    def eval(self, lua_code: str, check: bool = True) -> str:
        return self.hyprctl("eval", lua_code, check=check)

    def hyprctl(self, *args: str, check: bool = True) -> str:
        res = subprocess.run(
            [str(self.hyprctl_bin), *args],
            env=self.env,
            text=True,
            capture_output=True,
        )
        if check and res.returncode != 0:
            raise RuntimeError(f"hyprctl {args} failed ({res.returncode}): {res.stdout} {res.stderr}")
        return res.stdout

    def hyprctl_json(self, *args: str):
        return json.loads(self.hyprctl("-j", *args))

    def spawn_client(self, client_bin: Path, title: str, argb_hex: str, size_file: Path | None = None) -> subprocess.Popen:
        cmd = [str(client_bin), title, argb_hex]
        if size_file is not None:
            cmd.extend(["640", "480", str(size_file)])
        p = subprocess.Popen(cmd, env=self.env, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        self.clients.append(p)
        deadline = time.time() + 5.0
        while time.time() < deadline:
            clients = self.hyprctl_json("clients")
            if any(c.get("title") == title and c.get("mapped") for c in clients):
                time.sleep(0.12)
                return p
            time.sleep(0.05)
        raise RuntimeError(f"Client '{title}' did not map within 5s")

    def capture_rgba(self, name: str) -> tuple[int, int, bytes, Path]:
        # Force a couple compositor frames so animations converge and swapchain settles.
        time.sleep(0.35)
        png_path = self.out_dir / f"{name}.png"
        subprocess.check_call([str(self.grim_bin), "-o", "HEADLESS-1", str(png_path)], env=self.env)
        ident = subprocess.check_output(["magick", "identify", "-format", "%w %h", str(png_path)], text=True).strip()
        w, h = map(int, ident.split())
        raw = subprocess.check_output(["magick", str(png_path), "-depth", "8", "rgba:-"])
        assert len(raw) == w * h * 4, f"Expected {w*h*4} RGBA bytes, got {len(raw)}"
        return w, h, raw, png_path

    def stop(self) -> str:
        for p in self.clients:
            if p.poll() is None:
                p.terminate()
        for p in self.clients:
            try:
                p.wait(timeout=2)
            except subprocess.TimeoutExpired:
                p.kill()
        if self.proc and self.proc.poll() is None:
            try:
                self.eval("hl.dispatch(hl.dsp.exit())", check=False)
                self.proc.wait(timeout=3)
            except Exception:
                self.proc.send_signal(signal.SIGKILL)
                self.proc.wait(timeout=2)
        if self.parent_proc and self.parent_proc.poll() is None:
            self.parent_proc.terminate()
            try:
                self.parent_proc.wait(timeout=2)
            except subprocess.TimeoutExpired:
                self.parent_proc.kill()
                self.parent_proc.wait(timeout=2)
        log_text = self.log_path.read_text(errors="replace") if self.log_path.exists() else ""
        shutil.rmtree(self.tmpdir, ignore_errors=True)
        return log_text


def count_matching_pixels(
    raw: bytes,
    img_w: int,
    img_h: int,
    rgb: tuple[int, int, int],
    tol: int = 38,
    region: tuple[int, int, int, int] | None = None,
    step: int = 2,
) -> int:
    x0, y0, x1, y1 = region if region else (0, 0, img_w, img_h)
    x0 = max(0, min(img_w, x0))
    y0 = max(0, min(img_h, y0))
    x1 = max(x0, min(img_w, x1))
    y1 = max(y0, min(img_h, y1))
    tr, tg, tb = rgb
    hits = 0
    mv = memoryview(raw)
    for y in range(y0, y1, step):
        row_off = y * img_w * 4
        for x in range(x0, x1, step):
            idx = row_off + x * 4
            if abs(mv[idx] - tr) <= tol and abs(mv[idx + 1] - tg) <= tol and abs(mv[idx + 2] - tb) <= tol:
                hits += 1
    return hits


def color_bbox(
    raw: bytes,
    img_w: int,
    img_h: int,
    rgb: tuple[int, int, int],
    tol: int = 38,
    step: int = 2,
) -> tuple[int, int, int, int, int]:
    tr, tg, tb = rgb
    min_x, min_y = img_w, img_h
    max_x, max_y = -1, -1
    hits = 0
    mv = memoryview(raw)
    for y in range(0, img_h, step):
        row_off = y * img_w * 4
        for x in range(0, img_w, step):
            idx = row_off + x * 4
            if abs(mv[idx] - tr) <= tol and abs(mv[idx + 1] - tg) <= tol and abs(mv[idx + 2] - tb) <= tol:
                hits += 1
                if x < min_x:
                    min_x = x
                if y < min_y:
                    min_y = y
                if x > max_x:
                    max_x = x
                if y > max_y:
                    max_y = y
    return min_x, min_y, max_x, max_y, hits


def run_suite(plugin_so: Path, out_dir: Path, scale: float, tag: str, enable_animations: bool = False) -> list[str]:
    hypr_bin = resolve_binary("PAPYRUS_HYPRLAND_BIN", "Hyprland", "/nix/store/*-hyprland-0.57*/bin/Hyprland", "Hyprland")
    hyprctl_bin = resolve_binary("PAPYRUS_HYPRCTL_BIN", "hyprctl", "/nix/store/*-hyprland-0.57*/bin/hyprctl", "hyprctl")
    grim_bin = resolve_binary("PAPYRUS_GRIM_BIN", "grim", "/nix/store/*-grim-*/bin/grim", "grim")

    src_dir = Path(__file__).resolve().parent
    build_dir = Path(tempfile.mkdtemp(prefix="papyrus-client-build-"))
    failures: list[str] = []

    def check(cond: bool, msg: str) -> None:
        status = "PASS" if cond else "FAIL"
        print(f"  [{status}] ({tag}) {msg}")
        if not cond:
            failures.append(f"({tag}) {msg}")

    try:
        client_bin = compile_test_client(src_dir, build_dir)
        parent_bin = compile_headless_parent(src_dir, build_dir)
        hl = HeadlessHyprland(plugin_so, hypr_bin, hyprctl_bin, grim_bin, parent_bin, out_dir, scale=scale, enable_animations=enable_animations)
        try:
            hl.start()
            # Verify plugin loaded and active workspace is 1 with papyrus layout.
            plist = hl.hyprctl("plugin", "list")
            check("papyrus" in plist, f"plugin loaded: papyrus present")
            active_ws = hl.hyprctl_json("activeworkspace")
            check(active_ws.get("id") == 1, f"HEADLESS-1 starts on WS 1 (got ws={active_ws.get('id')})")

            # --- Scenario 1: Build simultaneous 2D strip on WS 1 (3 horiz cols + 1 off-screen vert row + 1 translucent blurred col) ---
            # Colors (background is #101218 = (16, 18, 24)):
            #   W1_RED:     #FFDD2222 -> (221, 34, 34)
            #   W2_GREEN:   #FF22DD22 -> (34, 221, 34)
            #   W3_YELLOW:  #FFEECC22 -> (238, 204, 34)  [stacked vertically below W2 -> off-screen Y]
            #   W4_BLUE:    #FF2244EE -> (34, 68, 238)   [Col 3 -> off-screen X right]
            #   W5_MAGENTA: #B0EE22EE -> alpha=176/255 (~0.69) over (16,18,24) -> ~(169, 29, 172) [Col 4 -> off-screen X & blurred!]
            w1_size_file = build_dir / f"{tag}_w1_size.txt"
            hl.spawn_client(client_bin, "W1_RED", "0xFFDD2222", size_file=w1_size_file)
            hl.spawn_client(client_bin, "W2_GREEN", "0xFF22DD22")
            hl.eval('hl.dispatch(hl.dsp.layout("set_mode v after"))')
            hl.spawn_client(client_bin, "W3_YELLOW", "0xFFEECC22")
            hl.eval('hl.dispatch(hl.dsp.layout("set_mode h after"))')
            hl.spawn_client(client_bin, "W4_BLUE", "0xFF2244EE")
            hl.spawn_client(client_bin, "W5_MAGENTA", "0xB0EE22EE")

            # Focus back to W1_RED so W4_BLUE & W5_MAGENTA are definitely off-screen right, and W2_GREEN/W3_YELLOW test vertical off-screen!
            hl.eval('hl.dispatch(hl.dsp.layout("focus first"))')
            time.sleep(0.2)

            clients = {c["title"]: c for c in hl.hyprctl_json("clients")}
            check(len(clients) == 5, f"5 clients mapped on WS 1 (got {len(clients)})")
            # Confirm W4_BLUE & W5_MAGENTA are genuinely off-screen right (>= 1920 logical), and W2/W3 are vertically stacked!
            check(clients["W4_BLUE"]["at"][0] >= 1600, f"W4_BLUE placed off-screen right (at={clients['W4_BLUE']['at']})")
            check(clients["W5_MAGENTA"]["at"][0] > clients["W4_BLUE"]["at"][0], f"W5_MAGENTA placed past W4_BLUE (at={clients['W5_MAGENTA']['at']})")
            check(
                abs(clients["W2_GREEN"]["at"][0] - clients["W3_YELLOW"]["at"][0]) <= 2
                and abs(clients["W2_GREEN"]["at"][1] - clients["W3_YELLOW"]["at"][1]) >= 900,
                f"W2_GREEN & W3_YELLOW stacked vertically off-screen (W2={clients['W2_GREEN']['at']}, W3={clients['W3_YELLOW']['at']})",
            )

            # Capture 1.0x baseline (default_width=0.43 fits Col1+Col2+14% of Col3 W4_BLUE; Col4 W5_MAGENTA is fully off-screen)
            w, h, base_raw, _ = hl.capture_rgba(f"{tag}_01_normal")
            red_base = count_matching_pixels(base_raw, w, h, (221, 34, 34))
            blue_base = count_matching_pixels(base_raw, w, h, (34, 68, 238))
            magenta_base = count_matching_pixels(base_raw, w, h, (169, 29, 172), tol=42)
            check(red_base > 20000, f"1.0x baseline shows W1_RED ({red_base} px)")
            check(magenta_base == 0, f"1.0x baseline has W5_MAGENTA fully off-screen ({magenta_base} px)")

            # --- Scenario 2: Single-Workspace 2D GPU Overview (ALL 5 windows incl. off-screen X, off-screen Y, & translucent!) ---
            hl.eval('hl.plugin.papyrus.overview("on")')
            w, h, ov_raw, _ = hl.capture_rgba(f"{tag}_02_overview")

            expected_colors = {
                "W1_RED": (221, 34, 34),
                "W2_GREEN": (34, 221, 34),
                "W3_YELLOW": (238, 204, 34),
                "W4_BLUE": (34, 68, 238),
                "W5_MAGENTA": (169, 29, 172),  # 0xB0 premultiplied over bg #101218
            }
            bboxes = {}
            for cname, rgb in expected_colors.items():
                bx0, by0, bx1, by1, hits = color_bbox(ov_raw, w, h, rgb, tol=42)
                bboxes[cname] = (bx0, by0, bx1, by1, hits)
                bw = (bx1 - bx0 + 1) if hits > 0 else 0
                bh = (by1 - by0 + 1) if hits > 0 else 0
                check(hits > 3000 and bw >= int(w * 0.08) and bh >= int(h * 0.15),
                      f"Overview renders full unclipped {cname} (hits={hits}, bbox=({bx0},{by0})-({bx1},{by1}), {bw}x{bh})")

            # Verify horizontal ordering W1 < W2 < W4 < W5 and vertical stacking W2 above W3 in overview!
            check(
                bboxes["W1_RED"][0] < bboxes["W2_GREEN"][0] < bboxes["W4_BLUE"][0] < bboxes["W5_MAGENTA"][0],
                f"Overview preserves horizontal strip order W1<W2<W4<W5",
            )
            check(
                abs(bboxes["W2_GREEN"][0] - bboxes["W3_YELLOW"][0]) < int(w * 0.03)
                and (bboxes["W2_GREEN"][3] < bboxes["W3_YELLOW"][1] or bboxes["W3_YELLOW"][3] < bboxes["W2_GREEN"][1]),
                f"Overview renders vertical stack W2 & W3 cleanly stacked without overlap",
            )
            # Verify all 4 column widths in overview are nearly equal (not half-clipped at monitor edge!)
            widths = [bboxes[k][2] - bboxes[k][0] for k in ("W1_RED", "W2_GREEN", "W4_BLUE", "W5_MAGENTA")]
            check(max(widths) - min(widths) <= max(20, int(w * 0.025)), f"Overview column widths uniform (no edge clipping): {widths}")

            # Exit overview -> verify swapchain clears cleanly back to 1.0x!
            hl.eval('hl.plugin.papyrus.overview("off")')
            w, h, exit_raw, _ = hl.capture_rgba(f"{tag}_03_after_overview_exit")
            blue_after = count_matching_pixels(exit_raw, w, h, (34, 68, 238))
            magenta_after = count_matching_pixels(exit_raw, w, h, (169, 29, 172), tol=42)
            check(magenta_after == 0 and abs(blue_after - blue_base) <= max(200, int(blue_base * 0.05)),
                  f"Overview exit restores 1.0x cleanly with zero ghost pixels (magenta={magenta_after}, blue={blue_after} vs base={blue_base})")

            # --- Scenario 3: Incremental scale_workspace ---
            hl.eval('hl.plugin.papyrus.scale("exact", 0.6)')
            w, h, sc_raw, _ = hl.capture_rgba(f"{tag}_04_scale_060")
            green_sc = count_matching_pixels(sc_raw, w, h, (34, 221, 34))
            blue_sc = count_matching_pixels(sc_raw, w, h, (34, 68, 238))
            check(green_sc > 2000 and blue_sc > 2000, f"scale_workspace 0.6 reveals off-screen W2_GREEN ({green_sc} px) & W4_BLUE ({blue_sc} px)")
            hl.eval('hl.plugin.papyrus.scale("reset")')
            time.sleep(0.25)

            # --- Scenario 4: Multi-Workspace Overview Grid (WS 1 + WS 2 with off-screen Orange!) ---
            hl.eval('hl.dispatch(hl.dsp.focus({ workspace = "2" }))')
            time.sleep(0.2)
            hl.spawn_client(client_bin, "W6_CYAN", "0xFF22DDDD")
            hl.spawn_client(client_bin, "W7_ORANGE", "0xFFEE7722")
            hl.spawn_client(client_bin, "W8_LIME", "0xFF88EE22")
            hl.eval('hl.dispatch(hl.dsp.layout("focus first"))')
            time.sleep(0.2)

            hl.eval('hl.plugin.papyrus.overview_workspaces("on")')
            w, h, grid_raw, _ = hl.capture_rgba(f"{tag}_05_workspace_grid")
            grid_colors = {
                "WS1_RED": (221, 34, 34),
                "WS1_BLUE": (34, 68, 238),
                "WS1_YELLOW": (238, 204, 34),
                "WS1_MAGENTA": (169, 29, 172),
                "WS2_CYAN": (34, 221, 221),
                "WS2_ORANGE": (238, 119, 34),
                "WS2_LIME": (136, 238, 34),
            }
            gboxes = {}
            for cname, rgb in grid_colors.items():
                bx0, by0, bx1, by1, hits = color_bbox(grid_raw, w, h, rgb, tol=42)
                gboxes[cname] = (bx0, by0, bx1, by1, hits)
                check(hits > 1000, f"Workspace grid renders {cname} inside its card (hits={hits}, bbox=({bx0},{by0})-({bx1},{by1}))")

            # Assert WS 1 windows stay strictly on left half and WS 2 windows strictly on right half (zero cross-card bleed!).
            mid_x = w // 2
            check(
                gboxes["WS1_RED"][2] < mid_x and gboxes["WS1_MAGENTA"][2] < mid_x,
                f"WS 1 card clipped strictly to left half (max_x={max(gboxes['WS1_RED'][2], gboxes['WS1_MAGENTA'][2])} < {mid_x})",
            )
            check(
                gboxes["WS2_CYAN"][0] > mid_x and gboxes["WS2_LIME"][0] > mid_x,
                f"WS 2 card clipped strictly to right half (min_x={min(gboxes['WS2_CYAN'][0], gboxes['WS2_LIME'][0])} > {mid_x})",
            )

            hl.eval('hl.plugin.papyrus.overview_workspaces("off")')
            w, h, grid_exit_raw, _ = hl.capture_rgba(f"{tag}_06_after_grid_exit")
            red_on_ws2 = count_matching_pixels(grid_exit_raw, w, h, (221, 34, 34))
            check(red_on_ws2 < 50, f"Grid exit clears WS 1 card cleanly on WS 2 (red={red_on_ws2} px)")

            # --- Scenario 5: Fullscreen + Indicator suppression + Grid over fullscreen ---
            hl.eval('hl.dispatch(hl.dsp.window.fullscreen({ mode = "fullscreen", action = "toggle" }))')
            time.sleep(0.2)
            w, h, fs_raw, _ = hl.capture_rgba(f"{tag}_07_fullscreen_1x")
            ind_on_fs = count_matching_pixels(fs_raw, w, h, (0, 255, 136), tol=25)
            check(ind_on_fs == 0, f"Exclusive fullscreen suppresses visual indicators (indicator px={ind_on_fs})")

            hl.eval('hl.plugin.papyrus.overview_workspaces("on")')
            w, h, fs_grid_raw, _ = hl.capture_rgba(f"{tag}_08_grid_from_fullscreen")
            ws1_in_fs_grid = count_matching_pixels(fs_grid_raw, w, h, (221, 34, 34))
            cx0, cy0, cx1, cy1, cyan_fs_hits = color_bbox(fs_grid_raw, w, h, (34, 221, 221), tol=42)
            # Fullscreen W6_CYAN must fill its right-half workspace card symmetrically (not shrunk to left 78%).
            cyan_card_w = (cx1 - cx0 + 1) if cyan_fs_hits > 0 else 0
            check(ws1_in_fs_grid > 1000, f"Multi-workspace grid works from a fullscreen workspace (WS1_RED={ws1_in_fs_grid} px)")
            check(cyan_fs_hits > 30000 and cyan_card_w >= int(w * 0.42),
                  f"Fullscreen WS 2 fills its grid card cleanly centered (W6_CYAN hits={cyan_fs_hits}, bbox=({cx0},{cy0})-({cx1},{cy1}), w={cyan_card_w})")

            # Also verify jump("workspaces") and jump("all") inside Multi-Workspace Grid!
            hl.eval('hl.plugin.papyrus.jump("workspaces")')
            w, h, jws_raw, _ = hl.capture_rgba(f"{tag}_08b_jump_workspaces")
            jws_border = count_matching_pixels(jws_raw, w, h, (138, 173, 244), tol=30)
            check(jws_border > 200, f"jump('workspaces') renders badges on workspace cards (border px={jws_border})")
            hl.eval('hl.plugin.papyrus.jump("cancel")')

            hl.eval('hl.plugin.papyrus.overview_workspaces("off")')
            hl.eval('hl.dispatch(hl.dsp.window.fullscreen({ mode = "fullscreen", action = "toggle" }))')
            time.sleep(0.25)

            # --- Scenario 6: Jump badges + scale_content in overview + selection move + set_mode nofocus ---
            hl.eval('hl.dispatch(hl.dsp.focus({ workspace = "1" }))')
            time.sleep(0.2)
            hl.eval('hl.plugin.papyrus.jump("windows")')
            w, h, jump_raw, _ = hl.capture_rgba(f"{tag}_09_jump_windows")
            badge_border = count_matching_pixels(jump_raw, w, h, (138, 173, 244), tol=30)
            check(badge_border > 200, f"Jump mode auto-opens overview & renders jump badges (badge border px={badge_border})")
            hl.eval('hl.plugin.papyrus.jump("cancel")')
            time.sleep(0.25)

            # scale_content + overview (also verify Wayland client actually received scaled 1/0.75 configure size!)
            base_cfg_w, base_cfg_h = map(int, w1_size_file.read_text().strip().split())
            hl.eval('hl.plugin.papyrus.scale_content("exact", 0.75)')
            time.sleep(0.2)
            scaled_cfg_w, scaled_cfg_h = map(int, w1_size_file.read_text().strip().split())
            check(scaled_cfg_w >= int(base_cfg_w * 1.25) and scaled_cfg_h >= int(base_cfg_h * 1.25),
                  f"scale_content 0.75 sent scaled Wayland configure size ({base_cfg_w}x{base_cfg_h} -> {scaled_cfg_w}x{scaled_cfg_h})")
            hl.eval('hl.plugin.papyrus.overview("on")')
            w, h, sc_ov_raw, _ = hl.capture_rgba(f"{tag}_10_scale_content_overview")
            red_sc_ov = count_matching_pixels(sc_ov_raw, w, h, (221, 34, 34))
            check(red_sc_ov > 3000, f"scale_content + overview renders W1_RED cleanly ({red_sc_ov} px)")
            hl.eval('hl.plugin.papyrus.overview("off")')
            hl.eval('hl.plugin.papyrus.scale_content("reset")')
            time.sleep(0.2)
            reset_cfg_w, reset_cfg_h = map(int, w1_size_file.read_text().strip().split())
            check(abs(reset_cfg_w - base_cfg_w) <= 2 and abs(reset_cfg_h - base_cfg_h) <= 2,
                  f"scale_content reset restored Wayland configure size ({reset_cfg_w}x{reset_cfg_h} vs {base_cfg_w}x{base_cfg_h})")

            # selection move across workspaces (verifies Desktop::globalWindowController()->moveWindowToWorkspace)
            hl.eval('hl.plugin.papyrus.selection("toggle")')
            hl.eval('hl.dispatch(hl.dsp.focus({ workspace = "3" }))')
            time.sleep(0.2)
            hl.eval('hl.plugin.papyrus.selection("move")')
            time.sleep(0.25)
            clients_after_move = {c["title"]: c for c in hl.hyprctl_json("clients")}
            check(clients_after_move["W1_RED"]["workspace"]["id"] == 3,
                  f"selection move cleanly transferred W1_RED to WS 3 (ws={clients_after_move['W1_RED']['workspace']})")

            # set_mode nofocus keeps focus on existing window
            hl.eval('hl.dispatch(hl.dsp.layout("set_mode nofocus"))')
            hl.spawn_client(client_bin, "W9_NOFOCUS", "0xFF9944AA")
            time.sleep(0.2)
            active = hl.hyprctl_json("activewindow")
            check(active.get("title") == "W1_RED", f"set_mode nofocus kept focus on W1_RED (got {active.get('title')})")

            # --- Scenario 7A: Hybrid Tree-in-Strip Tabbed Column (WS 3) + Tab Bar + Cached Text + Floating Z-Order + Lock + Overview ---
            hl.eval('hl.dispatch(hl.dsp.layout("set_mode focus"))')
            hl.eval('hl.plugin.papyrus.make_group("tab")')
            time.sleep(0.15)
            hl.spawn_client(client_bin, "W10_PINK", "0xFFEE4499")
            # Enable cached tab titles (`render_text = true`) to exercise cached Pango/Cairo/GL rendering (C4).
            hl.eval('hl.config({ plugin = { papyrus = { tabs = { render_text = true } } } })')
            w, h, tab_raw, _ = hl.capture_rgba(f"{tag}_11_tabbed_col_1x")
            pink_vis = count_matching_pixels(tab_raw, w, h, (238, 68, 153))
            red_hidden = count_matching_pixels(tab_raw, w, h, (221, 34, 34))
            tab_bar_cyan = count_matching_pixels(tab_raw, w, h, (0, 221, 255), tol=45, region=(0, 0, w, int(h * 0.08)))
            check(pink_vis > 20000 and red_hidden == 0,
                  f"Hybrid tabbed column shows active tab W10_PINK ({pink_vis} px) and hides inactive W1_RED ({red_hidden} px)")
            check(tab_bar_cyan > 80, f"Hybrid tabbed column renders active Stylix tab bar + cached title at top ({tab_bar_cyan} px)")

            # Verify floating window renders cleanly ON TOP OF tab bar (C7 z-ordering fix)!
            hl.spawn_client(client_bin, "W11_FLOAT", "0xFF11EE55")
            w, h, flt_raw, _ = hl.capture_rgba(f"{tag}_11c_float_over_tabbar")
            # Inside the floating window's top strip overlapping the tab bar, floating green must dominate (no cyan tab-bar bleed!).
            f_x0 = int(150 * scale)
            f_x1 = int(950 * scale)
            f_y1 = int(40 * scale)
            flt_green = count_matching_pixels(flt_raw, w, h, (17, 238, 85), tol=38, region=(f_x0, 0, f_x1, f_y1))
            flt_cyan_bleed = count_matching_pixels(flt_raw, w, h, (0, 221, 255), tol=35, region=(f_x0, 0, f_x1, f_y1))
            check(flt_green > 500 and flt_cyan_bleed == 0,
                  f"Floating window renders cleanly above tiled tab bar with zero bleed (green={flt_green}, cyan_bleed={flt_cyan_bleed})")
            hl.eval('hl.plugin.papyrus.kill_active()')
            time.sleep(0.25)

            # focus_tab left switches back to W1_RED and hides W10_PINK
            hl.eval('hl.plugin.papyrus.focus_tab({ direction = "l", wrap = true })')
            time.sleep(0.2)
            w, h, tab_sw_raw, _ = hl.capture_rgba(f"{tag}_11b_tab_switched")
            red_vis2 = count_matching_pixels(tab_sw_raw, w, h, (221, 34, 34))
            pink_hid2 = count_matching_pixels(tab_sw_raw, w, h, (238, 68, 153))
            check(red_vis2 > 20000 and pink_hid2 == 0,
                  f"focus_tab switched cleanly to W1_RED ({red_vis2} px) and hid W10_PINK ({pink_hid2} px)")

            # lock_tab changes tab bar to locked amber color (#FFCC00) and scales cleanly inside 2D Overview!
            hl.eval('hl.plugin.papyrus.lock_tab("lock")')
            hl.eval('hl.plugin.papyrus.overview("on")')
            w, h, tab_ov_raw, _ = hl.capture_rgba(f"{tag}_12_tabbed_overview")
            locked_amber = count_matching_pixels(tab_ov_raw, w, h, (255, 204, 0), tol=55)
            red_tab_ov = count_matching_pixels(tab_ov_raw, w, h, (221, 34, 34))
            check(locked_amber > 50 and red_tab_ov > 5000,
                  f"Locked tab bar scales cleanly inside 2D Overview (locked amber={locked_amber} px, W1_RED={red_tab_ov} px)")
            hl.eval('hl.plugin.papyrus.overview("off")')
            hl.eval('hl.plugin.papyrus.lock_tab("unlock")')
            time.sleep(0.2)

            # Resilience check (C2 + C8): NaN scales/layoutmsg & huge workspace selector must never crash or poison state!
            hl.eval('hl.plugin.papyrus.scale("exact", 0/0)')
            hl.eval('hl.plugin.papyrus.scale_content("exact", 0/0)')
            hl.eval('hl.dispatch(hl.dsp.layout("resize_dir l nan"))', check=False)
            hl.eval('hl.plugin.papyrus.move_to_workspace("99999999999999999999")')
            hl.eval('hl.plugin.papyrus.move_to_workspace("0")')
            check("papyrus" in hl.hyprctl("plugin", "list"), "Hyprland + papyrus survive NaN and invalid/overflow workspace selectors cleanly")

            # --- Scenario 7B: papyrus-tree Fixed-Viewport Workspace (WS 4) — Exact Autotile, Tabbed Group, Raise, Expand, Grid, Kill Group ---
            hl.eval('hl.dispatch(hl.dsp.focus({ workspace = "4" }))')
            time.sleep(0.25)
            hl.spawn_client(client_bin, "T1_CORAL", "0xFFEE5544")
            hl.spawn_client(client_bin, "T2_MINT", "0xFF44EEAA")
            hl.spawn_client(client_bin, "T3_GOLD", "0xFFDDAA11")
            hl.spawn_client(client_bin, "T4_VIOLET", "0xFF9944FF")
            time.sleep(0.25)

            w, h, tree_raw, _ = hl.capture_rgba(f"{tag}_13_papyrus_tree_autotile")
            t_clients = {c["title"]: c for c in hl.hyprctl_json("clients") if c["title"].startswith("T")}
            check(len(t_clients) == 4, f"papyrus-tree mapped 4 clients on WS 4 (got {len(t_clients)})")
            check(
                abs(t_clients["T3_GOLD"]["at"][0] - t_clients["T4_VIOLET"]["at"][0]) <= 4
                and t_clients["T4_VIOLET"]["at"][1] > t_clients["T3_GOLD"]["at"][1] + 200
                and t_clients["T1_CORAL"]["size"][1] > t_clients["T3_GOLD"]["size"][1] + 200
                and t_clients["T2_MINT"]["size"][1] > t_clients["T3_GOLD"]["size"][1] + 200,
                f"papyrus-tree exact autotile kept 3 cols (640>=600) and split 4th vertically (T1={t_clients['T1_CORAL']['size']}, T3={t_clients['T3_GOLD']['at']}, T4={t_clients['T4_VIOLET']['at']})",
            )

            # Convert right-third vertical split (T3 + T4) into a Tabbed group on WS 4!
            hl.eval('hl.plugin.papyrus.change_group("tab")')
            w, h, tree_tab_raw, _ = hl.capture_rgba(f"{tag}_14_papyrus_tree_tabbed")
            violet_vis = count_matching_pixels(tree_tab_raw, w, h, (153, 68, 255))
            gold_hid = count_matching_pixels(tree_tab_raw, w, h, (221, 170, 17))
            coral_vis = count_matching_pixels(tree_tab_raw, w, h, (238, 85, 68))
            tree_tab_cyan = count_matching_pixels(tree_tab_raw, w, h, (0, 221, 255), tol=45, region=(int(w * 0.6), 0, w, int(h * 0.08)))
            check(coral_vis > 15000 and violet_vis > 15000 and gold_hid == 0 and tree_tab_cyan > 80,
                  f"papyrus-tree tabbed subgroup clean (coral={coral_vis}, violet={violet_vis}, gold_hid={gold_hid}, tabbar={tree_tab_cyan})")

            # Multi-Workspace Grid renders WS 1, WS 2, WS 3 (tabbed scrolling), AND WS 4 (papyrus-tree tabbed)!
            hl.eval('hl.plugin.papyrus.overview_workspaces("on")')
            w, h, grid4_raw, _ = hl.capture_rgba(f"{tag}_15_grid_with_tree_and_tabs")
            grid_coral = count_matching_pixels(grid4_raw, w, h, (238, 85, 68))
            grid_violet = count_matching_pixels(grid4_raw, w, h, (153, 68, 255))
            grid_red = count_matching_pixels(grid4_raw, w, h, (221, 34, 34))
            check(grid_coral > 1500 and grid_violet > 1500 and grid_red > 1500,
                  f"4-workspace Grid renders scrolling + papyrus-tree tabbed cards cleanly (coral={grid_coral}, violet={grid_violet}, red={grid_red})")
            hl.eval('hl.plugin.papyrus.overview_workspaces("off")')
            time.sleep(0.2)

            # change_focus("raise") selects entire tabbed group (T3 + T4) -> kill_active closes BOTH windows at once!
            hl.eval('hl.plugin.papyrus.change_focus("raise")')
            time.sleep(0.15)
            hl.eval('hl.plugin.papyrus.kill_active()')
            time.sleep(0.3)
            rem_t = sorted(c["title"] for c in hl.hyprctl_json("clients") if c["title"].startswith("T"))
            check(rem_t == ["T1_CORAL", "T2_MINT"], f"change_focus('raise') + kill_active() closed whole tabbed subgroup (remaining={rem_t})")

            # --- Scenario 8: Plugin unload unhides hidden tabs & reload cycle succeeds ---
            hl.hyprctl("plugin", "unload", str(plugin_so))
            time.sleep(0.25)
            hidden_after_unload = [c["title"] for c in hl.hyprctl_json("clients") if c.get("hidden")]
            check(len(hidden_after_unload) == 0, f"Plugin unload unhid all hidden tab windows (still hidden={hidden_after_unload})")
            hl.hyprctl("plugin", "load", str(plugin_so))
            time.sleep(0.25)
            check("papyrus" in hl.hyprctl("plugin", "list"), "Plugin unload + reload cycle succeeded cleanly")

        finally:
            log_text = hl.stop()

        # Check compositor log for renderer / GL / plugin errors
        bad_patterns = ("bad_any_cast", "RASSERT", "Attempted to draw", "GL_INVALID", "[papyrus] Failed", "Segmentation fault")
        found_bad = [line for line in log_text.splitlines() if any(pat in line for pat in bad_patterns)]
        check(len(found_bad) == 0, f"Zero critical/GL/plugin errors in Hyprland log (found {len(found_bad)})")
        if found_bad:
            for line in found_bad[:10]:
                print("    LOG_ERR:", line)
    finally:
        shutil.rmtree(build_dir, ignore_errors=True)

    return failures


def main() -> int:
    if len(sys.argv) < 2:
        print(f"Usage: {sys.argv[0]} <path/to/libpapyrus.so> [screenshot_out_dir]", file=sys.stderr)
        return 2

    plugin_so = Path(sys.argv[1]).resolve()
    out_dir = Path(sys.argv[2]).resolve() if len(sys.argv) > 2 else Path(tempfile.mkdtemp(prefix="papyrus-shots-"))
    out_dir.mkdir(parents=True, exist_ok=True)

    all_failures: list[str] = []
    print(f"=== Running Papyrus Headless Visual & Runtime Suite (1x + 2x HiDPI) ===")
    print(f"Plugin: {plugin_so}")
    print(f"Screenshots: {out_dir}")

    print("\n--- Pass 1: 1920x1080 @ scale=1 (animations=off) ---")
    all_failures.extend(run_suite(plugin_so, out_dir, scale=1.0, tag="1x", enable_animations=False))

    print("\n--- Pass 2: 3840x2160 @ scale=2 (HiDPI 4K + real slidevert/popin animations=on) ---")
    all_failures.extend(run_suite(plugin_so, out_dir, scale=2.0, tag="2x", enable_animations=True))

    print("\n=== SUMMARY ===")
    if all_failures:
        print(f"FAILED ({len(all_failures)} failure(s)):")
        for f in all_failures:
            print("  -", f)
        return 1
    print("ALL HEADLESS VISUAL & RUNTIME CHECKS PASSED (1x + 2x HiDPI)")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
