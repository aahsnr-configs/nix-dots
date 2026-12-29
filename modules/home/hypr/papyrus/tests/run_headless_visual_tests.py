#!/usr/bin/env python3
"""
Isolated Headless Hyprland 0.57 Runtime & Pixel-Accurate Visual Test Suite for Papyrus.

Launches an isolated headless Hyprland compositor (private XDG_RUNTIME_DIR, nested
headless Wayland parent + virtual HEADLESS-* outputs), loads libpapyrus.so, spawns
opaque, translucent, and quadrant-patterned Wayland test windows across papyrus,
papyrus-tree, leftscroll, and native monocle workspaces, captures live frames via grim,
and asserts pixel-level correctness plus zero compositor errors.
"""

from __future__ import annotations

import glob
import json
import os
import shlex
import shutil
import signal
import subprocess
import sys
import tempfile
import time
from pathlib import Path
from typing import Callable, TypeVar

T = TypeVar("T")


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


def resolve_wayland_protocol_xml(rel_path: str, desc: str) -> str:
    if proto_dir := os.environ.get("PAPYRUS_WAYLAND_PROTOCOLS_DIR"):
        base = Path(proto_dir)
        for cand in (base / rel_path, base / "share/wayland-protocols" / rel_path):
            if cand.is_file():
                return str(cand)
    return find_store_path(f"/nix/store/*-wayland-protocols-*/share/wayland-protocols/{rel_path}", desc)


def pkg_config_flags(pkg_config_bin: Path | None, package: str, fallback_inc_pat: str, fallback_lib_pat: str, lib_flag: str) -> list[str]:
    if pkg_config_bin is not None:
        r = subprocess.run([str(pkg_config_bin), "--cflags", "--libs", package], text=True, capture_output=True)
        if r.returncode == 0 and r.stdout.strip():
            flags = shlex.split(r.stdout)
            rpaths = [f"-Wl,-rpath,{tok[2:]}" for tok in flags if tok.startswith("-L") and len(tok) > 2]
            return flags + rpaths
    wl_inc = os.path.dirname(find_store_path(fallback_inc_pat, f"{package} header"))
    wl_lib = os.path.dirname(find_store_path(fallback_lib_pat, f"{package} library"))
    return [f"-I{wl_inc}", f"-L{wl_lib}", f"-Wl,-rpath,{wl_lib}", lib_flag]


def resolve_pkg_config() -> Path | None:
    if env_val := os.environ.get("PAPYRUS_PKG_CONFIG_BIN"):
        p = Path(env_val)
        if p.is_file():
            return p
    if found := shutil.which("pkg-config"):
        return Path(found)
    matches = sorted(glob.glob("/nix/store/*-pkg-config-wrapper-*/bin/pkg-config") or glob.glob("/nix/store/*-pkg-config-*/bin/pkg-config"))
    return Path(matches[-1]) if matches else None


def compile_test_client(src_dir: Path, build_dir: Path) -> Path:
    scanner = resolve_binary("PAPYRUS_WAYLAND_SCANNER_BIN", "wayland-scanner", "/nix/store/*-wayland-scanner-*/bin/wayland-scanner", "wayland-scanner")
    cc = resolve_binary("PAPYRUS_GCC_BIN", "gcc", "/nix/store/*-gcc-wrapper-*/bin/gcc", "gcc")
    pkg_cfg = resolve_pkg_config()
    xdg_xml = resolve_wayland_protocol_xml("stable/xdg-shell/xdg-shell.xml", "xdg-shell.xml")
    wl_flags = pkg_config_flags(
        pkg_cfg,
        "wayland-client",
        "/nix/store/*-wayland-*-dev/include/wayland-client.h",
        "/nix/store/*-wayland-1.*/lib/libwayland-client.so",
        "-lwayland-client",
    )

    proto_h = build_dir / "xdg-shell-client-protocol.h"
    proto_c = build_dir / "xdg-shell-client-protocol.c"
    out_bin = build_dir / "wayland_test_client"

    subprocess.check_call([str(scanner), "client-header", xdg_xml, str(proto_h)])
    subprocess.check_call([str(scanner), "private-code", xdg_xml, str(proto_c)])
    subprocess.check_call([
        str(cc),
        "-O2",
        "-Wall",
        "-Wextra",
        f"-I{build_dir}",
        str(src_dir / "wayland_test_client.c"),
        str(proto_c),
        *wl_flags,
        "-o",
        str(out_bin),
    ])
    return out_bin


def compile_headless_parent(src_dir: Path, build_dir: Path) -> Path:
    scanner = resolve_binary("PAPYRUS_WAYLAND_SCANNER_BIN", "wayland-scanner", "/nix/store/*-wayland-scanner-*/bin/wayland-scanner", "wayland-scanner")
    cc = resolve_binary("PAPYRUS_GCC_BIN", "gcc", "/nix/store/*-gcc-wrapper-*/bin/gcc", "gcc")
    pkg_cfg = resolve_pkg_config()
    xdg_xml = resolve_wayland_protocol_xml("stable/xdg-shell/xdg-shell.xml", "xdg-shell.xml")
    dmabuf_xml = resolve_wayland_protocol_xml("stable/linux-dmabuf/linux-dmabuf-v1.xml", "linux-dmabuf-v1.xml")
    wl_flags = pkg_config_flags(
        pkg_cfg,
        "wayland-server",
        "/nix/store/*-wayland-*-dev/include/wayland-server.h",
        "/nix/store/*-wayland-1.*/lib/libwayland-server.so",
        "-lwayland-server",
    )

    xdg_h = build_dir / "xdg-shell-server-protocol.h"
    xdg_c = build_dir / "xdg-shell-server-protocol.c"
    dma_h = build_dir / "linux-dmabuf-v1-server-protocol.h"
    dma_c = build_dir / "linux-dmabuf-v1-server-protocol.c"
    out_bin = build_dir / "headless_wl_parent"

    subprocess.check_call([str(scanner), "server-header", xdg_xml, str(xdg_h)])
    subprocess.check_call([str(scanner), "private-code", xdg_xml, str(xdg_c)])
    subprocess.check_call([str(scanner), "server-header", dmabuf_xml, str(dma_h)])
    subprocess.check_call([str(scanner), "private-code", dmabuf_xml, str(dma_c)])
    subprocess.check_call([
        str(cc),
        "-O2",
        "-Wall",
        "-Wextra",
        f"-I{build_dir}",
        str(src_dir / "headless_wl_parent.c"),
        str(xdg_c),
        str(dma_c),
        *wl_flags,
        "-o",
        str(out_bin),
    ])
    return out_bin


def wait_until(predicate: Callable[[], T | None], timeout: float = 3.0, interval: float = 0.03) -> T | None:
    deadline = time.monotonic() + timeout
    last: T | None = None
    while time.monotonic() < deadline:
        last = predicate()
        if last:
            return last
        time.sleep(interval)
    return last


class HeadlessHyprland:
    def __init__(
        self,
        plugin_so: Path,
        hypr_bin: Path,
        hyprctl_bin: Path,
        grim_bin: Path,
        magick_bin: Path,
        parent_bin: Path,
        out_dir: Path,
        scale: float = 1.0,
        enable_animations: bool = False,
    ):
        self.plugin_so = plugin_so
        self.hypr_bin = hypr_bin
        self.hyprctl_bin = hyprctl_bin
        self.grim_bin = grim_bin
        self.magick_bin = magick_bin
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
        center_horizontal_if_fits = false,
        center_vertical_if_fits = false,
        vertical_scroll_step = 0.25,
        vertical_scroll_speed = 0.85,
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
            active = "rgba(00335566)",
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
        leftscroll = {{
          default_width = 0.4,
          min_width = 0.15,
          max_width = 1.0,
          width_step = 0.05,
          widths = "0.333,0.5,0.667,1.0",
          wrap_focus = false,
          fallback_gaps = 4,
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
    enable_swallow = true,
    swallow_regex = "^papyrus-swallow-parent$",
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

hl.monitor({{ output = "HEADLESS-1", mode = "{"3840x2160@60" if self.scale >= 1.5 else "1920x1080@60"}", position = "0x0", scale = {self.scale} }})
hl.monitor({{ output = "WAYLAND-1", disabled = true }})

hl.workspace_rule({{ workspace = "1", layout = "papyrus" }})
hl.workspace_rule({{ workspace = "2", layout = "papyrus" }})
hl.workspace_rule({{ workspace = "3", layout = "papyrus" }})
hl.workspace_rule({{ workspace = "4", layout = "papyrus-tree" }})
hl.workspace_rule({{ workspace = "5", layout = "papyrus-tree" }})
hl.workspace_rule({{ workspace = "6", layout = "papyrus" }})
hl.workspace_rule({{ workspace = "9", layout = "monocle" }})
hl.workspace_rule({{ workspace = "10", layout = "leftscroll" }})
hl.workspace_rule({{ workspace = "11", layout = "papyrus" }})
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

        def parent_ready() -> bool:
            if self.parent_proc and self.parent_proc.poll() is not None:
                raise RuntimeError(
                    f"headless_wl_parent exited ({self.parent_proc.returncode}):\n"
                    f"{self.parent_log_path.read_text(errors='replace')[-2000:]}"
                )
            return (self.tmpdir / parent_sock).exists()

        if not wait_until(parent_ready, timeout=5.0, interval=0.02):
            raise RuntimeError(
                f"Timed out waiting for headless_wl_parent socket.\nLog:\n"
                f"{self.parent_log_path.read_text(errors='replace')[-2000:]}"
            )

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

        def sockets_ready() -> tuple[str, str] | None:
            if self.proc and self.proc.poll() is not None:
                raise RuntimeError(
                    f"Hyprland exited prematurely ({self.proc.returncode}):\n"
                    f"{self.log_path.read_text(errors='replace')[-2000:]}"
                )
            sig = None
            wl_sock = None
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
            return (sig, wl_sock) if (sig and wl_sock) else None

        found = wait_until(sockets_ready, timeout=15.0, interval=0.05)
        if not found:
            listing = [str(p.relative_to(self.tmpdir)) for p in self.tmpdir.rglob("*")]
            raise RuntimeError(
                f"Timed out waiting for headless Hyprland sockets (files={listing}).\n"
                f"Log:\n{self.log_path.read_text(errors='replace')[-2000:]}"
            )

        self.env["HYPRLAND_INSTANCE_SIGNATURE"], self.env["WAYLAND_DISPLAY"] = found

        if not wait_until(
            lambda: subprocess.run([str(self.hyprctl_bin), "version"], env=self.env, text=True, capture_output=True).returncode == 0,
            timeout=10.0,
            interval=0.05,
        ):
            raise RuntimeError(f"Timed out waiting for Hyprland IPC readiness.\nLog:\n{self.log_path.read_text(errors='replace')[-2000:]}")

        # Create virtual headless output at target resolution/scale and disable WAYLAND-1 so HEADLESS-1 is sole monitor.
        self.hyprctl("output", "create", "headless", "HEADLESS-1")
        self.wait_for_monitor("HEADLESS-1", exists=True)
        mode = "3840x2160@60" if self.scale >= 1.5 else "1920x1080@60"
        self.eval(f'hl.monitor({{ output = "HEADLESS-1", mode = "{mode}", position = "0x0", scale = {self.scale} }})')
        self.eval('hl.monitor({ output = "WAYLAND-1", disabled = true })')
        self.wait_for_monitor("HEADLESS-1", exists=True, expected_scale=self.scale)
        self.focus_workspace(1)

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

    def overview_state(self) -> dict | None:
        raw = self.eval("return hl.plugin.papyrus.overview_state()", check=False).strip()
        if not raw:
            return None
        for line in raw.splitlines():
            s = line.strip()
            if s.startswith("{") and s.endswith("}"):
                try:
                    return json.loads(s)
                except json.JSONDecodeError:
                    pass
        return None

    def wait_overview_settled(self, expected_overview: bool | None = None, expected_grid: bool | None = None, timeout: float = 2.5) -> dict | None:
        def ready():
            st = self.overview_state()
            if st is None:
                return None
            if expected_overview is not None and bool(st.get("overview")) != expected_overview:
                return None
            if expected_grid is not None and bool(st.get("gridActive")) != expected_grid:
                return None
            if st.get("animating") or st.get("gridAnimating"):
                return None
            return st

        st = wait_until(ready, timeout=timeout, interval=0.03)
        if st is None:
            # Fallback if hyprctl eval suppresses return values in a future build.
            time.sleep(0.28 if self.enable_animations else 0.12)
        return st

    def wait_for_monitor(self, name: str, exists: bool = True, expected_scale: float | None = None, timeout: float = 4.0) -> dict | None:
        def check():
            mons = {m["name"]: m for m in self.hyprctl_json("monitors")}
            if exists:
                m = mons.get(name)
                if not m:
                    return None
                if expected_scale is not None and abs(float(m.get("scale", 1.0)) - expected_scale) > 0.05:
                    return None
                return m
            return {"removed": True} if name not in mons else None

        res = wait_until(check, timeout=timeout, interval=0.03)
        if not res:
            raise RuntimeError(f"Monitor '{name}' did not reach state exists={exists}, scale={expected_scale}")
        return res

    def focus_workspace(self, ws_id: int) -> None:
        self.eval(f'hl.dispatch(hl.dsp.focus({{ workspace = "{ws_id}" }}))')
        wait_until(lambda: self.hyprctl_json("activeworkspace").get("id") == ws_id, timeout=3.0, interval=0.03)

    def wait_for_client(self, title: str, predicate: Callable[[dict], bool] | None = None, timeout: float = 4.0) -> dict | None:
        def check():
            for c in self.hyprctl_json("clients"):
                if c.get("title") == title and c.get("mapped"):
                    if predicate is None or predicate(c):
                        return c
            return None

        return wait_until(check, timeout=timeout, interval=0.03)

    def wait_for_active_window(self, title: str, timeout: float = 3.0) -> bool:
        return bool(wait_until(lambda: self.hyprctl_json("activewindow").get("title") == title, timeout=timeout, interval=0.03))

    def wait_for_size_file(self, path: Path, predicate: Callable[[int, int], bool], timeout: float = 3.0) -> tuple[int, int]:
        def read_sz():
            if not path.is_file():
                return None
            parts = path.read_text().strip().split()
            if len(parts) != 2:
                return None
            w, h = int(parts[0]), int(parts[1])
            return (w, h) if predicate(w, h) else None

        res = wait_until(read_sz, timeout=timeout, interval=0.025)
        if res is None:
            raw = path.read_text().strip() if path.is_file() else "<missing>"
            raise RuntimeError(f"Size file {path} did not satisfy predicate within {timeout}s (last={raw})")
        return res

    def spawn_client(
        self,
        client_bin: Path,
        title: str,
        argb_hex: str,
        size_file: Path | None = None,
        pattern: str = "solid",
        app_id: str | None = None,
        spawn_child_title: str | None = None,
        shrink_px: int = 0,
    ) -> subprocess.Popen:
        cmd = [str(client_bin), title, argb_hex, "640", "480"]
        if size_file is not None:
            cmd.append(str(size_file))
        if pattern != "solid":
            cmd.extend(["--pattern", pattern])
        if app_id is not None:
            cmd.extend(["--app-id", app_id])
        if spawn_child_title is not None:
            cmd.extend(["--spawn-child-title", spawn_child_title])
        if shrink_px > 0:
            cmd.extend(["--shrink-px", str(shrink_px)])
        p = subprocess.Popen(cmd, env=self.env, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        self.clients.append(p)
        mapped = self.wait_for_client(title, timeout=5.0)
        if not mapped:
            raise RuntimeError(f"Client '{title}' did not map within 5s")
        if spawn_child_title is not None:
            child_mapped = self.wait_for_client(spawn_child_title, timeout=5.0)
            if not child_mapped:
                raise RuntimeError(f"Swallow child '{spawn_child_title}' did not map within 5s")
        if size_file is not None:
            self.wait_for_size_file(size_file, lambda cw, ch: cw > 0 and ch > 0, timeout=3.0)
        return p

    def capture_rgba(self, name: str, output: str = "HEADLESS-1") -> tuple[int, int, bytes, Path]:
        # Wait for overview/grid animations to settle deterministically plus brief frame flush for window animations.
        self.wait_overview_settled()
        time.sleep(0.18 if self.enable_animations else 0.08)
        png_path = self.out_dir / f"{name}.png"
        subprocess.check_call([str(self.grim_bin), "-o", output, str(png_path)], env=self.env)
        ident = subprocess.check_output([str(self.magick_bin), "identify", "-format", "%w %h", str(png_path)], text=True).strip()
        w, h = map(int, ident.split())
        raw = subprocess.check_output([str(self.magick_bin), str(png_path), "-depth", "8", "rgba:-"])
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
    region: tuple[int, int, int, int] | None = None,
) -> tuple[int, int, int, int, int]:
    x0, y0, x1, y1 = region if region else (0, 0, img_w, img_h)
    x0 = max(0, min(img_w, x0))
    y0 = max(0, min(img_h, y0))
    x1 = max(x0, min(img_w, x1))
    y1 = max(y0, min(img_h, y1))
    tr, tg, tb = rgb
    min_x, min_y = img_w, img_h
    max_x, max_y = -1, -1
    hits = 0
    mv = memoryview(raw)
    for y in range(y0, y1, step):
        row_off = y * img_w * 4
        for x in range(x0, x1, step):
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


def measure_top_border_thickness_px(
    raw: bytes,
    img_w: int,
    img_h: int,
    rgb: tuple[int, int, int],
    x_probe: int,
    y_max: int,
    tol: int = 35,
) -> int:
    """Measure the first contiguous vertical run of matching border pixels along x=x_probe in [0, y_max)."""
    mv = memoryview(raw)
    tr, tg, tb = rgb
    x = max(0, min(img_w - 1, x_probe))
    run = 0
    started = False
    for y in range(0, min(img_h, y_max)):
        idx = (y * img_w + x) * 4
        matched = abs(mv[idx] - tr) <= tol and abs(mv[idx + 1] - tg) <= tol and abs(mv[idx + 2] - tb) <= tol
        if matched:
            started = True
            run += 1
        elif started:
            break
    return run


def run_suite(plugin_so: Path, out_dir: Path, scale: float, tag: str, enable_animations: bool = False) -> list[str]:
    hypr_bin = resolve_binary("PAPYRUS_HYPRLAND_BIN", "Hyprland", "/nix/store/*-hyprland-0.57*/bin/Hyprland", "Hyprland")
    hyprctl_bin = resolve_binary("PAPYRUS_HYPRCTL_BIN", "hyprctl", "/nix/store/*-hyprland-0.57*/bin/hyprctl", "hyprctl")
    grim_bin = resolve_binary("PAPYRUS_GRIM_BIN", "grim", "/nix/store/*-grim-*/bin/grim", "grim")
    magick_bin = resolve_binary("PAPYRUS_MAGICK_BIN", "magick", "/nix/store/*-imagemagick-*/bin/magick", "magick")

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
        hl = HeadlessHyprland(
            plugin_so,
            hypr_bin,
            hyprctl_bin,
            grim_bin,
            magick_bin,
            parent_bin,
            out_dir,
            scale=scale,
            enable_animations=enable_animations,
        )
        try:
            hl.start()
            plist = hl.hyprctl("plugin", "list")
            check("papyrus" in plist, "plugin loaded: papyrus present")
            active_ws = hl.hyprctl_json("activeworkspace")
            check(active_ws.get("id") == 1, f"HEADLESS-1 starts on WS 1 (got ws={active_ws.get('id')})")

            # --- Scenario 1: Simultaneous 2D strip on WS 1 (left-aligned solo start + 3 horiz cols + 1 off-screen vert row + 1 translucent blurred col) ---
            w1_size_file = build_dir / f"{tag}_w1_size.txt"
            hl.spawn_client(client_bin, "W1_RED", "0xFFDD2222", size_file=w1_size_file)
            solo_clients = {c["title"]: c for c in hl.hyprctl_json("clients")}
            check(
                solo_clients["W1_RED"]["at"][0] <= 12,
                f"1st window opens flush on left-most side (at={solo_clients['W1_RED']['at']})",
            )
            hl.spawn_client(client_bin, "W2_GREEN", "0xFF22DD22")
            hl.eval('hl.dispatch(hl.dsp.layout("set_mode v after"))')
            hl.spawn_client(client_bin, "W3_YELLOW", "0xFFEECC22")
            hl.eval('hl.dispatch(hl.dsp.layout("set_mode h after"))')
            hl.spawn_client(client_bin, "W4_BLUE", "0xFF2244EE")
            hl.spawn_client(client_bin, "W5_MAGENTA", "0xB0EE22EE")

            hl.eval('hl.dispatch(hl.dsp.layout("focus first"))')
            hl.wait_for_active_window("W1_RED")

            clients = {c["title"]: c for c in hl.hyprctl_json("clients")}
            check(len(clients) == 5, f"5 clients mapped on WS 1 (got {len(clients)})")
            check(clients["W4_BLUE"]["at"][0] >= 1600, f"W4_BLUE placed off-screen right (at={clients['W4_BLUE']['at']})")
            check(clients["W5_MAGENTA"]["at"][0] > clients["W4_BLUE"]["at"][0], f"W5_MAGENTA placed past W4_BLUE (at={clients['W5_MAGENTA']['at']})")
            check(
                abs(clients["W2_GREEN"]["at"][0] - clients["W3_YELLOW"]["at"][0]) <= 2
                and abs(clients["W2_GREEN"]["at"][1] - clients["W3_YELLOW"]["at"][1]) >= 900,
                f"W2_GREEN & W3_YELLOW stacked vertically off-screen (W2={clients['W2_GREEN']['at']}, W3={clients['W3_YELLOW']['at']})",
            )

            w, h, base_raw, _ = hl.capture_rgba(f"{tag}_01_normal")
            red_base = count_matching_pixels(base_raw, w, h, (221, 34, 34))
            blue_base = count_matching_pixels(base_raw, w, h, (34, 68, 238))
            magenta_base = count_matching_pixels(base_raw, w, h, (169, 29, 172), tol=42)
            check(red_base > 20000, f"1.0x baseline shows W1_RED ({red_base} px)")
            check(magenta_base == 0, f"1.0x baseline has W5_MAGENTA fully off-screen ({magenta_base} px)")

            # --- Scenario 2: Single-Workspace 2D GPU Overview ---
            hl.eval('hl.plugin.papyrus.overview("on")')
            hl.wait_overview_settled(expected_overview=True)
            w, h, ov_raw, _ = hl.capture_rgba(f"{tag}_02_overview")

            expected_colors = {
                "W1_RED": (221, 34, 34),
                "W2_GREEN": (34, 221, 34),
                "W3_YELLOW": (238, 204, 34),
                "W4_BLUE": (34, 68, 238),
                "W5_MAGENTA": (169, 29, 172),
            }
            bboxes = {}
            for cname, rgb in expected_colors.items():
                bx0, by0, bx1, by1, hits = color_bbox(ov_raw, w, h, rgb, tol=42)
                bboxes[cname] = (bx0, by0, bx1, by1, hits)
                bw = (bx1 - bx0 + 1) if hits > 0 else 0
                bh = (by1 - by0 + 1) if hits > 0 else 0
                check(
                    hits > 3000 and bw >= int(w * 0.08) and bh >= int(h * 0.15),
                    f"Overview renders full unclipped {cname} (hits={hits}, bbox=({bx0},{by0})-({bx1},{by1}), {bw}x{bh})",
                )

            check(
                bboxes["W1_RED"][0] < bboxes["W2_GREEN"][0] < bboxes["W4_BLUE"][0] < bboxes["W5_MAGENTA"][0],
                "Overview preserves horizontal strip order W1<W2<W4<W5",
            )
            check(
                abs(bboxes["W2_GREEN"][0] - bboxes["W3_YELLOW"][0]) < int(w * 0.03)
                and (bboxes["W2_GREEN"][3] < bboxes["W3_YELLOW"][1] or bboxes["W3_YELLOW"][3] < bboxes["W2_GREEN"][1]),
                "Overview renders vertical stack W2 & W3 cleanly stacked without overlap",
            )
            widths = [bboxes[k][2] - bboxes[k][0] for k in ("W1_RED", "W2_GREEN", "W4_BLUE", "W5_MAGENTA")]
            check(max(widths) - min(widths) <= max(20, int(w * 0.025)), f"Overview column widths uniform (no edge clipping): {widths}")

            hl.eval('hl.plugin.papyrus.overview("off")')
            hl.wait_overview_settled(expected_overview=False)
            w, h, exit_raw, _ = hl.capture_rgba(f"{tag}_03_after_overview_exit")
            blue_after = count_matching_pixels(exit_raw, w, h, (34, 68, 238))
            magenta_after = count_matching_pixels(exit_raw, w, h, (169, 29, 172), tol=42)
            check(
                magenta_after == 0 and abs(blue_after - blue_base) <= max(200, int(blue_base * 0.05)),
                f"Overview exit restores 1.0x cleanly with zero ghost pixels (magenta={magenta_after}, blue={blue_after} vs base={blue_base})",
            )

            # --- Scenario 2b: Kitty-like small() translucent surface Overview blur (renderRectWithBlurInternal) + vertical PDF partial scroll & cursor isolation ---
            hl.eval('hl.dispatch(hl.dsp.layout("focus r"))')
            hl.wait_for_active_window("W3_YELLOW")
            time.sleep(0.25 if enable_animations else 0.08)
            mon_info = hl.hyprctl_json("monitors")[0]
            mon_h_log = int(round(mon_info["height"] / mon_info["scale"]))

            # Cursor in top 7px gaps_out above W3_YELLOW (where off-screen W2_GREEN sits) must NOT steal focus or scroll vertically.
            v_bot = {c["title"]: c for c in hl.hyprctl_json("clients")}
            col_x = int(v_bot["W3_YELLOW"]["at"][0] + v_bot["W3_YELLOW"]["size"][0] // 2)
            w2_y_bot = v_bot["W2_GREEN"]["at"][1]
            w3_y_bot = v_bot["W3_YELLOW"]["at"][1]
            hl.eval(f'hl.dispatch(hl.dsp.cursor.move({{ x = {col_x}, y = 2 }}))')
            time.sleep(0.18 if enable_animations else 0.06)
            v_bot_after = {c["title"]: c for c in hl.hyprctl_json("clients")}
            active_after_top_gap = hl.hyprctl_json("activewindow").get("title")
            check(
                active_after_top_gap == "W3_YELLOW"
                and abs(v_bot_after["W2_GREEN"]["at"][1] - w2_y_bot) <= 1
                and abs(v_bot_after["W3_YELLOW"]["at"][1] - w3_y_bot) <= 1,
                f"Top gaps_out cursor does not focus off-screen W2_GREEN or scroll (active={active_after_top_gap}, W2.y={v_bot_after['W2_GREEN']['at'][1]} vs {w2_y_bot}, W3.y={v_bot_after['W3_YELLOW']['at'][1]} vs {w3_y_bot})",
            )

            # Wrap from bottom of W3_YELLOW to top of W2_GREEN, then verify bottom 7px gaps_out cursor does NOT steal focus or scroll.
            hl.eval('hl.dispatch(hl.dsp.layout("focus d"))')
            hl.wait_for_active_window("W2_GREEN")
            time.sleep(0.25 if enable_animations else 0.08)
            v_top = {c["title"]: c for c in hl.hyprctl_json("clients")}
            w2_y_top = v_top["W2_GREEN"]["at"][1]
            w3_y_top = v_top["W3_YELLOW"]["at"][1]
            hl.eval(f'hl.dispatch(hl.dsp.cursor.move({{ x = {col_x}, y = {mon_h_log - 2} }}))')
            time.sleep(0.18 if enable_animations else 0.06)
            v_top_after = {c["title"]: c for c in hl.hyprctl_json("clients")}
            active_after_bot_gap = hl.hyprctl_json("activewindow").get("title")
            check(
                active_after_bot_gap == "W2_GREEN"
                and abs(v_top_after["W2_GREEN"]["at"][1] - w2_y_top) <= 1
                and abs(v_top_after["W3_YELLOW"]["at"][1] - w3_y_top) <= 1,
                f"Bottom gaps_out cursor does not focus off-screen W3_YELLOW or scroll (active={active_after_bot_gap}, W2.y={v_top_after['W2_GREEN']['at'][1]} vs {w2_y_top}, W3.y={v_top_after['W3_YELLOW']['at'][1]} vs {w3_y_top})",
            )

            # Partial vertical PDF step does NOT snap whole W3_YELLOW into view.
            hl.eval('hl.dispatch(hl.dsp.layout("focus d"))')
            time.sleep(0.25 if enable_animations else 0.08)
            vclients = {c["title"]: c for c in hl.hyprctl_json("clients")}
            w2_y_part = vclients["W2_GREEN"]["at"][1]
            w3_y_part = vclients["W3_YELLOW"]["at"][1]
            check(
                w2_y_part < -100 and w3_y_part > 200,
                f"Vertical PDF scroll moves partially without whole-window snap (W2.y={w2_y_part}, W3.y={w3_y_part})",
            )

            # Hovering cursor onto visible bottom W3_YELLOW and back onto visible top W2_GREEN updates FFM focus with ZERO vertical scroll!
            w3_probe_y = min(mon_h_log - 24, w3_y_part + 60)
            hl.eval(f'hl.dispatch(hl.dsp.cursor.move({{ x = {col_x}, y = {w3_probe_y} }}))')
            hl.wait_for_active_window("W3_YELLOW")
            time.sleep(0.18 if enable_animations else 0.06)
            v_hover_bot = {c["title"]: c for c in hl.hyprctl_json("clients")}
            check(
                abs(v_hover_bot["W2_GREEN"]["at"][1] - w2_y_part) <= 1
                and abs(v_hover_bot["W3_YELLOW"]["at"][1] - w3_y_part) <= 1,
                f"Hovering visible bottom W3_YELLOW keeps exact partial vertical scroll (W2.y={v_hover_bot['W2_GREEN']['at'][1]} vs {w2_y_part}, W3.y={v_hover_bot['W3_YELLOW']['at'][1]} vs {w3_y_part})",
            )
            hl.eval(f'hl.dispatch(hl.dsp.cursor.move({{ x = {col_x}, y = 80 }}))')
            hl.wait_for_active_window("W2_GREEN")
            time.sleep(0.18 if enable_animations else 0.06)
            v_hover_top = {c["title"]: c for c in hl.hyprctl_json("clients")}
            check(
                abs(v_hover_top["W2_GREEN"]["at"][1] - w2_y_part) <= 1
                and abs(v_hover_top["W3_YELLOW"]["at"][1] - w3_y_part) <= 1,
                f"Hovering visible top W2_GREEN keeps exact partial vertical scroll (W2.y={v_hover_top['W2_GREEN']['at'][1]} vs {w2_y_part}, W3.y={v_hover_top['W3_YELLOW']['at'][1]} vs {w3_y_part})",
            )
            hl.eval('hl.dispatch(hl.dsp.layout("focus first"))')
            hl.wait_for_active_window("W1_RED")

            # Spawn a temporary small()-surface translucent client (simulating Kitty's cell-snapped buffer) on WS 3
            # and verify Overview renders BOTH its body and blurred small() backdrop strictly inside the Overview card border.
            hl.focus_workspace(3)
            kitty_sim = hl.spawn_client(client_bin, "W_KITTY_SMALL_BLUR", "0xA03399EE", shrink_px=12)
            hl.eval('hl.plugin.papyrus.overview("on")')
            hl.wait_overview_settled(expected_overview=True)
            w, h, kb_raw, _ = hl.capture_rgba(f"{tag}_02b_kitty_small_overview_blur")
            bd_x0, bd_y0, bd_x1, bd_y1, bd_hits = color_bbox(kb_raw, w, h, (255, 255, 255), tol=12)
            kb_x0, kb_y0, kb_x1, kb_y1, kb_hits = color_bbox(kb_raw, w, h, (39, 104, 160), tol=20)
            bm_x0, bm_y0, bm_x1, bm_y1, bm_hits = color_bbox(kb_raw, w, h, (20, 22, 29), tol=3)
            blur_aligned = (
                bd_hits > 200
                and bm_hits > 500
                and bm_x0 >= bd_x0 - 4
                and bm_y0 >= bd_y0 - 4
                and bm_x1 <= bd_x1 + 4
                and bm_y1 <= bd_y1 + 4
            )
            check(
                kb_hits > 20000 and blur_aligned,
                f"Overview renders Kitty-like small() translucent blurred window aligned inside card (body={kb_hits}, blur_margin={bm_hits}, blur_bbox=({bm_x0},{bm_y0})-({bm_x1},{bm_y1}), border_bbox=({bd_x0},{bd_y0})-({bd_x1},{bd_y1}))",
            )
            hl.eval('hl.plugin.papyrus.overview("off")')
            hl.wait_overview_settled(expected_overview=False)
            kitty_sim.terminate()
            try:
                kitty_sim.wait(timeout=2)
            except subprocess.TimeoutExpired:
                kitty_sim.kill()
            wait_until(lambda: not any(c.get("title") == "W_KITTY_SMALL_BLUR" for c in hl.hyprctl_json("clients")), timeout=3.0)
            hl.focus_workspace(1)
            hl.wait_for_active_window("W1_RED")

            # --- Scenario 3: Incremental scale_workspace ---
            hl.eval('hl.plugin.papyrus.scale("exact", 0.6)')
            w, h, sc_raw, _ = hl.capture_rgba(f"{tag}_04_scale_060")
            green_sc = count_matching_pixels(sc_raw, w, h, (34, 221, 34))
            blue_sc = count_matching_pixels(sc_raw, w, h, (34, 68, 238))
            check(green_sc > 2000 and blue_sc > 2000, f"scale_workspace 0.6 reveals off-screen W2_GREEN ({green_sc} px) & W4_BLUE ({blue_sc} px)")
            hl.eval('hl.plugin.papyrus.scale("reset")')
            hl.wait_overview_settled(expected_overview=False)

            # --- Scenario 4: Multi-Workspace Overview Grid (WS 1 + WS 2) ---
            hl.focus_workspace(2)
            hl.spawn_client(client_bin, "W6_CYAN", "0xFF22DDDD")
            hl.spawn_client(client_bin, "W7_ORANGE", "0xFFEE7722")
            hl.spawn_client(client_bin, "W8_LIME", "0xFF88EE22")
            hl.eval('hl.dispatch(hl.dsp.layout("focus first"))')
            hl.wait_for_active_window("W6_CYAN")

            hl.eval('hl.plugin.papyrus.overview_workspaces("on")')
            hl.wait_overview_settled(expected_grid=True)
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
            hl.wait_overview_settled(expected_grid=False)
            w, h, grid_exit_raw, _ = hl.capture_rgba(f"{tag}_06_after_grid_exit")
            red_on_ws2 = count_matching_pixels(grid_exit_raw, w, h, (221, 34, 34))
            check(red_on_ws2 < 50, f"Grid exit clears WS 1 card cleanly on WS 2 (red={red_on_ws2} px)")

            # --- Scenario 5: Fullscreen + Indicator suppression + Grid over fullscreen + jump("workspaces") ---
            hl.eval('hl.dispatch(hl.dsp.window.fullscreen({ mode = "fullscreen", action = "toggle" }))')
            hl.wait_for_client("W6_CYAN", lambda c: bool(c.get("fullscreen")))
            w, h, fs_raw, _ = hl.capture_rgba(f"{tag}_07_fullscreen_1x")
            ind_on_fs = count_matching_pixels(fs_raw, w, h, (0, 255, 136), tol=25)
            check(ind_on_fs == 0, f"Exclusive fullscreen suppresses visual indicators (indicator px={ind_on_fs})")

            hl.eval('hl.plugin.papyrus.overview_workspaces("on")')
            hl.wait_overview_settled(expected_grid=True)
            w, h, fs_grid_raw, _ = hl.capture_rgba(f"{tag}_08_grid_from_fullscreen")
            ws1_in_fs_grid = count_matching_pixels(fs_grid_raw, w, h, (221, 34, 34))
            cx0, cy0, cx1, cy1, cyan_fs_hits = color_bbox(fs_grid_raw, w, h, (34, 221, 221), tol=42)
            cyan_card_w = (cx1 - cx0 + 1) if cyan_fs_hits > 0 else 0
            check(ws1_in_fs_grid > 1000, f"Multi-workspace grid works from a fullscreen workspace (WS1_RED={ws1_in_fs_grid} px)")
            check(
                cyan_fs_hits > 30000 and cyan_card_w >= int(w * 0.42),
                f"Fullscreen WS 2 fills its grid card cleanly centered (W6_CYAN hits={cyan_fs_hits}, w={cyan_card_w})",
            )

            hl.eval('hl.plugin.papyrus.jump("workspaces")')
            w, h, jws_raw, _ = hl.capture_rgba(f"{tag}_08b_jump_workspaces")
            jws_border = count_matching_pixels(jws_raw, w, h, (138, 173, 244), tol=30)
            check(jws_border > 200, f"jump('workspaces') renders badges on workspace cards (border px={jws_border})")
            hl.eval('hl.plugin.papyrus.jump("cancel")')

            hl.eval('hl.plugin.papyrus.overview_workspaces("off")')
            hl.wait_overview_settled(expected_grid=False)
            hl.eval('hl.dispatch(hl.dsp.window.fullscreen({ mode = "fullscreen", action = "toggle" }))')
            hl.wait_for_client("W6_CYAN", lambda c: not bool(c.get("fullscreen")))

            # --- Scenario 6: True scale_content (0.75 & 1.35) with --pattern quadrants (ZERO UV crop/smear!) ---
            hl.focus_workspace(5)
            quad_size_file = build_dir / f"{tag}_quad_size.txt"
            hl.spawn_client(client_bin, "Q1_QUADRANTS", "0xFFFFFFFF", size_file=quad_size_file, pattern="quadrants")
            hl.wait_for_active_window("Q1_QUADRANTS")
            q_base_w, q_base_h = hl.wait_for_size_file(quad_size_file, lambda cw, ch: cw > 200 and ch > 200)

            quad_palette = {
                "TL_RED": (238, 34, 34),
                "TR_GREEN": (34, 238, 34),
                "BL_BLUE": (34, 68, 238),
                "BR_YELLOW": (238, 238, 34),
            }

            def assert_all_four_quadrants(raw_img: bytes, img_w: int, img_h: int, label: str) -> None:
                qboxes = {}
                for qname, qrgb in quad_palette.items():
                    qboxes[qname] = color_bbox(raw_img, img_w, img_h, qrgb, tol=40, step=2)
                counts = {k: v[4] for k, v in qboxes.items()}
                min_c = min(counts.values())
                max_c = max(counts.values())
                spatial_ok = (
                    qboxes["TL_RED"][2] <= qboxes["TR_GREEN"][0] + 4
                    and qboxes["BL_BLUE"][2] <= qboxes["BR_YELLOW"][0] + 4
                    and qboxes["TL_RED"][3] <= qboxes["BL_BLUE"][1] + 4
                    and qboxes["TR_GREEN"][3] <= qboxes["BR_YELLOW"][1] + 4
                )
                check(
                    min_c > 10000 and max_c > 0 and (min_c / max_c) >= 0.55 and spatial_ok,
                    f"{label}: all 4 quadrants intact & balanced (zero UV crop/smear; counts={counts}, spatial_ok={spatial_ok})",
                )

            # Scale down content (0.75 -> client buffer larger than window box, formerly cropped by MISALIGNEDFSV1/RATIO!)
            hl.eval('hl.plugin.papyrus.scale_content("exact", 0.75)')
            q_075_w, q_075_h = hl.wait_for_size_file(quad_size_file, lambda cw, ch: cw >= int(q_base_w * 1.25) and ch >= int(q_base_h * 1.25))
            check(q_075_w >= int(q_base_w * 1.25), f"scale_content 0.75 configured larger client buffer ({q_base_w}x{q_base_h} -> {q_075_w}x{q_075_h})")
            w, h, q075_raw, _ = hl.capture_rgba(f"{tag}_09_quadrants_scale_075")
            assert_all_four_quadrants(q075_raw, w, h, "scale_content 0.75")

            # Scale up content (1.35 -> client buffer smaller than window box, GL upscales cleanly!)
            hl.eval('hl.plugin.papyrus.scale_content("exact", 1.35)')
            q_135_w, q_135_h = hl.wait_for_size_file(quad_size_file, lambda cw, ch: cw <= int(q_base_w * 0.80) and ch <= int(q_base_h * 0.80))
            check(q_135_w <= int(q_base_w * 0.80), f"scale_content 1.35 configured smaller client buffer ({q_base_w}x{q_base_h} -> {q_135_w}x{q_135_h})")
            w, h, q135_raw, _ = hl.capture_rgba(f"{tag}_09b_quadrants_scale_135")
            assert_all_four_quadrants(q135_raw, w, h, "scale_content 1.35")

            # Also verify overview on top of scale_content + reset!
            hl.eval('hl.plugin.papyrus.overview("on")')
            hl.wait_overview_settled(expected_overview=True)
            w, h, q_ov_raw, _ = hl.capture_rgba(f"{tag}_09c_quadrants_overview")
            assert_all_four_quadrants(q_ov_raw, w, h, "scale_content 1.35 + overview")
            hl.eval('hl.plugin.papyrus.overview("off")')
            hl.wait_overview_settled(expected_overview=False)
            hl.eval('hl.plugin.papyrus.scale_content("reset")')
            q_rst_w, q_rst_h = hl.wait_for_size_file(quad_size_file, lambda cw, ch: abs(cw - q_base_w) <= 2 and abs(ch - q_base_h) <= 2)
            check(abs(q_rst_w - q_base_w) <= 2 and abs(q_rst_h - q_base_h) <= 2, f"scale_content reset restored client size ({q_rst_w}x{q_rst_h})")

            # --- Scenario 7: Jump badges + selection move + set_mode nofocus ---
            hl.focus_workspace(1)
            hl.eval('hl.plugin.papyrus.jump("windows")')
            w, h, jump_raw, _ = hl.capture_rgba(f"{tag}_10_jump_windows")
            badge_border = count_matching_pixels(jump_raw, w, h, (138, 173, 244), tol=30)
            check(badge_border > 200, f"Jump mode auto-opens overview & renders jump badges (badge border px={badge_border})")
            hl.eval('hl.plugin.papyrus.jump("cancel")')
            hl.wait_overview_settled(expected_overview=False)

            hl.eval('hl.plugin.papyrus.selection("toggle")')
            hl.focus_workspace(3)
            hl.eval('hl.plugin.papyrus.selection("move")')
            moved_w1 = hl.wait_for_client("W1_RED", lambda c: c["workspace"]["id"] == 3)
            check(moved_w1 is not None, f"selection move cleanly transferred W1_RED to WS 3")

            hl.eval('hl.dispatch(hl.dsp.layout("set_mode nofocus"))')
            hl.spawn_client(client_bin, "W9_NOFOCUS", "0xFF9944AA")
            active = hl.hyprctl_json("activewindow")
            check(active.get("title") == "W1_RED", f"set_mode nofocus kept focus on W1_RED (got {active.get('title')})")

            # --- Scenario 8: Hybrid Tree-in-Strip Tabbed Column (WS 3) + HiDPI Border Thickness + Floating Z-Order + Lock + Overview ---
            hl.eval('hl.dispatch(hl.dsp.layout("set_mode focus"))')
            hl.eval('hl.plugin.papyrus.make_group("tab")')
            hl.spawn_client(client_bin, "W10_PINK", "0xFFEE4499")
            hl.eval('hl.config({ plugin = { papyrus = { tabs = { render_text = true } } } })')
            w, h, tab_raw, _ = hl.capture_rgba(f"{tag}_11_tabbed_col_1x")
            pink_vis = count_matching_pixels(tab_raw, w, h, (238, 68, 153))
            red_hidden = count_matching_pixels(tab_raw, w, h, (221, 34, 34))
            tab_bar_cyan = count_matching_pixels(tab_raw, w, h, (0, 221, 255), tol=45, region=(0, 0, w, int(h * 0.08)))
            check(pink_vis > 20000 and red_hidden == 0, f"Hybrid tabbed column shows W10_PINK ({pink_vis} px) and hides W1_RED ({red_hidden} px)")
            check(tab_bar_cyan > 80, f"Hybrid tabbed column renders active Stylix tab bar + cached title ({tab_bar_cyan} px)")

            # Assert exact HiDPI tab bar border thickness: tabs.border_width=2 -> ~2px @ 1x, ~4px @ 2x (NEVER 8px double-scaled!).
            pink_client = hl.wait_for_client("W10_PINK")
            assert pink_client is not None
            probe_x = int((pink_client["at"][0] + pink_client["size"][0] * 0.72) * scale)
            measured_bd = measure_top_border_thickness_px(tab_raw, w, h, (0, 221, 255), probe_x, int(48 * scale), tol=45)
            expected_bd = int(round(2 * scale))
            check(
                abs(measured_bd - expected_bd) <= 1 and measured_bd < expected_bd * 2 - 1,
                f"Tab bar border pixel thickness matches border_width*scale ({measured_bd}px vs expected {expected_bd}px; double-scale would be {expected_bd * 2}px)",
            )

            # Floating window renders cleanly ON TOP OF tab bar!
            hl.spawn_client(client_bin, "W11_FLOAT", "0xFF11EE55")
            w, h, flt_raw, _ = hl.capture_rgba(f"{tag}_11c_float_over_tabbar")
            f_x0 = int(150 * scale)
            f_x1 = int(950 * scale)
            f_y1 = int(40 * scale)
            flt_green = count_matching_pixels(flt_raw, w, h, (17, 238, 85), tol=38, region=(f_x0, 0, f_x1, f_y1))
            flt_cyan_bleed = count_matching_pixels(flt_raw, w, h, (0, 221, 255), tol=35, region=(f_x0, 0, f_x1, f_y1))
            check(flt_green > 500 and flt_cyan_bleed == 0, f"Floating window renders cleanly above tiled tab bar (green={flt_green}, cyan_bleed={flt_cyan_bleed})")
            hl.eval('hl.plugin.papyrus.kill_active()')
            wait_until(lambda: not any(c.get("title") == "W11_FLOAT" for c in hl.hyprctl_json("clients")), timeout=3.0)

            hl.eval('hl.plugin.papyrus.focus_tab({ direction = "l", wrap = true })')
            hl.wait_for_active_window("W1_RED")
            w, h, tab_sw_raw, _ = hl.capture_rgba(f"{tag}_11b_tab_switched")
            red_vis2 = count_matching_pixels(tab_sw_raw, w, h, (221, 34, 34))
            pink_hid2 = count_matching_pixels(tab_sw_raw, w, h, (238, 68, 153))
            check(red_vis2 > 20000 and pink_hid2 == 0, f"focus_tab switched to W1_RED ({red_vis2} px) and hid W10_PINK ({pink_hid2} px)")

            hl.eval('hl.plugin.papyrus.lock_tab("lock")')
            hl.eval('hl.plugin.papyrus.overview("on")')
            hl.wait_overview_settled(expected_overview=True)
            w, h, tab_ov_raw, _ = hl.capture_rgba(f"{tag}_12_tabbed_overview")
            locked_amber = count_matching_pixels(tab_ov_raw, w, h, (255, 204, 0), tol=55)
            red_tab_ov = count_matching_pixels(tab_ov_raw, w, h, (221, 34, 34))
            check(locked_amber > 50 and red_tab_ov > 5000, f"Locked tab bar scales cleanly inside 2D Overview (amber={locked_amber} px, W1_RED={red_tab_ov} px)")
            hl.eval('hl.plugin.papyrus.overview("off")')
            hl.wait_overview_settled(expected_overview=False)
            hl.eval('hl.plugin.papyrus.lock_tab("unlock")')

            # Resilience: NaN & invalid workspace selectors
            hl.eval('hl.plugin.papyrus.scale("exact", 0/0)')
            hl.eval('hl.plugin.papyrus.scale_content("exact", 0/0)')
            hl.eval('hl.dispatch(hl.dsp.layout("resize_dir l nan"))', check=False)
            hl.eval('hl.plugin.papyrus.move_to_workspace("99999999999999999999")')
            hl.eval('hl.plugin.papyrus.move_to_workspace("0")')
            check("papyrus" in hl.hyprctl("plugin", "list"), "Hyprland + papyrus survive NaN and invalid workspace selectors")

            # --- Scenario 9: papyrus-tree Fixed-Viewport Workspace (WS 4) ---
            hl.focus_workspace(4)
            hl.spawn_client(client_bin, "T1_CORAL", "0xFFEE5544")
            hl.spawn_client(client_bin, "T2_MINT", "0xFF44EEAA")
            hl.spawn_client(client_bin, "T3_GOLD", "0xFFDDAA11")
            hl.spawn_client(client_bin, "T4_VIOLET", "0xFF9944FF")

            w, h, _, _ = hl.capture_rgba(f"{tag}_13_papyrus_tree_autotile")
            t_clients = {c["title"]: c for c in hl.hyprctl_json("clients") if c["title"].startswith("T")}
            check(len(t_clients) == 4, f"papyrus-tree mapped 4 clients on WS 4 (got {len(t_clients)})")
            check(
                abs(t_clients["T3_GOLD"]["at"][0] - t_clients["T4_VIOLET"]["at"][0]) <= 4
                and t_clients["T4_VIOLET"]["at"][1] > t_clients["T3_GOLD"]["at"][1] + 200
                and t_clients["T1_CORAL"]["size"][1] > t_clients["T3_GOLD"]["size"][1] + 200
                and t_clients["T2_MINT"]["size"][1] > t_clients["T3_GOLD"]["size"][1] + 200,
                "papyrus-tree exact autotile kept 3 cols (640>=600) and split 4th vertically",
            )

            hl.eval('hl.plugin.papyrus.change_group("tab")')
            w, h, tree_tab_raw, _ = hl.capture_rgba(f"{tag}_14_papyrus_tree_tabbed")
            violet_vis = count_matching_pixels(tree_tab_raw, w, h, (153, 68, 255))
            gold_hid = count_matching_pixels(tree_tab_raw, w, h, (221, 170, 17))
            coral_vis = count_matching_pixels(tree_tab_raw, w, h, (238, 85, 68))
            tree_tab_cyan = count_matching_pixels(tree_tab_raw, w, h, (0, 221, 255), tol=45, region=(int(w * 0.6), 0, w, int(h * 0.08)))
            check(
                coral_vis > 15000 and violet_vis > 15000 and gold_hid == 0 and tree_tab_cyan > 80,
                f"papyrus-tree tabbed subgroup clean (coral={coral_vis}, violet={violet_vis}, gold_hid={gold_hid}, tabbar={tree_tab_cyan})",
            )

            hl.eval('hl.plugin.papyrus.change_focus("raise")')
            hl.eval('hl.plugin.papyrus.kill_active()')
            wait_until(lambda: sorted(c["title"] for c in hl.hyprctl_json("clients") if c["title"].startswith("T")) == ["T1_CORAL", "T2_MINT"], timeout=3.0)
            rem_t = sorted(c["title"] for c in hl.hyprctl_json("clients") if c["title"].startswith("T"))
            check(rem_t == ["T1_CORAL", "T2_MINT"], f"change_focus('raise') + kill_active() closed whole tabbed subgroup (remaining={rem_t})")

            # --- Scenario 10: leftscroll Layout (WS 10) — resize + consume/expel + overview + grid ---
            hl.focus_workspace(10)
            hl.spawn_client(client_bin, "LS1_TEAL", "0xFF11AA99")
            hl.spawn_client(client_bin, "LS2_SALMON", "0xFFEE6655")
            hl.spawn_client(client_bin, "LS3_INDIGO", "0xFF5544DD")
            hl.eval('hl.dispatch(hl.dsp.layout("focus first"))')
            hl.wait_for_active_window("LS1_TEAL")

            ls_before = {c["title"]: c for c in hl.hyprctl_json("clients") if c["title"].startswith("LS")}
            check(
                len(ls_before) == 3 and ls_before["LS1_TEAL"]["at"][0] < ls_before["LS2_SALMON"]["at"][0] < ls_before["LS3_INDIGO"]["at"][0],
                f"leftscroll placed 3 horizontal columns left-to-right",
            )
            orig_w = ls_before["LS1_TEAL"]["size"][0]
            hl.eval('hl.dispatch(hl.dsp.layout("resize +conf"))')
            resized = hl.wait_for_client("LS1_TEAL", lambda c: c["size"][0] > orig_w + 40)
            check(resized is not None, f"leftscroll resize +conf widened LS1_TEAL ({orig_w} -> {resized['size'][0] if resized else 'unchanged'})")

            # Consume LS2_SALMON into LS1_TEAL's column, then expel it back out!
            hl.eval('hl.dispatch(hl.dsp.layout("consume"))')
            stacked = wait_until(
                lambda: (
                    (cs := {c["title"]: c for c in hl.hyprctl_json("clients") if c["title"].startswith("LS")})
                    and abs(cs["LS1_TEAL"]["at"][0] - cs["LS2_SALMON"]["at"][0]) <= 6
                    and abs(cs["LS1_TEAL"]["at"][1] - cs["LS2_SALMON"]["at"][1]) >= 200
                ),
                timeout=3.0,
            )
            check(bool(stacked), "leftscroll consume stacked LS1_TEAL and LS2_SALMON vertically into one column")

            hl.eval('hl.dispatch(hl.dsp.layout("expel"))')
            unstacked = wait_until(
                lambda: (
                    (cs := {c["title"]: c for c in hl.hyprctl_json("clients") if c["title"].startswith("LS")})
                    and abs(cs["LS1_TEAL"]["at"][0] - cs["LS2_SALMON"]["at"][0]) >= 200
                ),
                timeout=3.0,
            )
            check(bool(unstacked), "leftscroll expel split LS2_SALMON back into its own horizontal column")

            hl.eval('hl.plugin.papyrus.overview("on")')
            hl.wait_overview_settled(expected_overview=True)
            w, h, ls_ov_raw, _ = hl.capture_rgba(f"{tag}_15_leftscroll_overview")
            ls_teal = count_matching_pixels(ls_ov_raw, w, h, (17, 170, 153), tol=40)
            ls_salmon = count_matching_pixels(ls_ov_raw, w, h, (238, 102, 85), tol=40)
            ls_indigo = count_matching_pixels(ls_ov_raw, w, h, (85, 68, 221), tol=40)
            check(
                ls_teal > 2000 and ls_salmon > 2000 and ls_indigo > 2000,
                f"leftscroll overview renders all 3 columns (teal={ls_teal}, salmon={ls_salmon}, indigo={ls_indigo})",
            )
            hl.eval('hl.plugin.papyrus.overview("off")')
            hl.wait_overview_settled(expected_overview=False)

            hl.eval('hl.plugin.papyrus.overview_workspaces("on")')
            hl.wait_overview_settled(expected_grid=True)
            w, h, ls_grid_raw, _ = hl.capture_rgba(f"{tag}_16_leftscroll_in_grid")
            grid_indigo = count_matching_pixels(ls_grid_raw, w, h, (85, 68, 221), tol=42)
            check(grid_indigo > 500, f"Multi-workspace grid includes leftscroll WS 10 cleanly (indigo={grid_indigo} px)")
            hl.eval('hl.plugin.papyrus.overview_workspaces("off")')
            hl.wait_overview_settled(expected_grid=False)

            # --- Scenario 11: Multi-monitor (HEADLESS-1 + HEADLESS-2 @ 2x) + hotplug removal during active overview/grid ---
            hl.hyprctl("output", "create", "headless", "HEADLESS-2")
            hl.wait_for_monitor("HEADLESS-2", exists=True)
            hl.eval('hl.monitor({ output = "HEADLESS-2", mode = "3840x2160@60", position = "1920x0", scale = 2.0 })')
            hl.wait_for_monitor("HEADLESS-2", exists=True, expected_scale=2.0)

            hl.eval('hl.dispatch(hl.dsp.focus({ monitor = "HEADLESS-2" }))')
            hl.focus_workspace(6)
            hl.spawn_client(client_bin, "M2_TURQUOISE", "0xFF11CCCC")

            # Open Grid on HEADLESS-1 and confirm cross-monitor 2x tile renders cleanly on HEADLESS-1!
            hl.eval('hl.dispatch(hl.dsp.focus({ monitor = "HEADLESS-1" }))')
            hl.eval('hl.plugin.papyrus.overview_workspaces("on")')
            hl.wait_overview_settled(expected_grid=True)
            w, h, mm_grid_raw, _ = hl.capture_rgba(f"{tag}_17_multimon_grid", output="HEADLESS-1")
            m2_turq_in_grid = count_matching_pixels(mm_grid_raw, w, h, (17, 204, 204), tol=42)
            check(m2_turq_in_grid > 500, f"Cross-monitor Grid renders HEADLESS-2@2x workspace on HEADLESS-1 (turquoise={m2_turq_in_grid} px)")
            hl.eval('hl.plugin.papyrus.overview_workspaces("off")')
            hl.wait_overview_settled(expected_grid=False)

            # Activate overview/grid on HEADLESS-2 and hotplug-remove HEADLESS-2 mid-view!
            hl.eval('hl.dispatch(hl.dsp.focus({ monitor = "HEADLESS-2" }))')
            hl.eval('hl.plugin.papyrus.overview_workspaces("on")')
            hl.wait_overview_settled(expected_grid=True)
            hl.hyprctl("output", "remove", "HEADLESS-2")
            hl.wait_for_monitor("HEADLESS-2", exists=False)
            hl.eval('hl.dispatch(hl.dsp.focus({ monitor = "HEADLESS-1" }))')
            check("papyrus" in hl.hyprctl("plugin", "list"), "Hotplug removing monitor during active Grid succeeds without crash")

            # --- Scenario 12: Destroy an animating/overviewed workspace (verifying zero PHLWORKSPACEREF UAF!) ---
            hl.focus_workspace(11)
            tmp_proc = hl.spawn_client(client_bin, "TMP_WS11", "0xFFAA55EE")
            hl.eval('hl.plugin.papyrus.overview("on")')
            hl.focus_workspace(1)
            tmp_proc.terminate()
            try:
                tmp_proc.wait(timeout=2)
            except subprocess.TimeoutExpired:
                tmp_proc.kill()
            ws11_gone = wait_until(lambda: not any(ws.get("id") == 11 for ws in hl.hyprctl_json("workspaces")), timeout=4.0)
            check(bool(ws11_gone), "Animating/overviewed WS 11 destroyed cleanly with zero UAF")
            hl.eval('hl.plugin.papyrus.overview("on")')
            hl.wait_overview_settled(expected_overview=True)
            hl.eval('hl.plugin.papyrus.overview("off")')
            hl.wait_overview_settled(expected_overview=False)

            # --- Scenario 13: Unload during active overview/jump/scale_content + native hidden preservation + post-reload verification ---
            # Spawn a swallow parent on WS 9 (monocle) that forks a child client so Hyprland natively hides NAT_SWALLOWED via WindowSwallowController.
            hl.focus_workspace(9)
            hl.spawn_client(
                client_bin,
                "NAT_SWALLOWED",
                "0xFF447799",
                app_id="papyrus-swallow-parent",
                spawn_child_title="NAT_CHILD",
            )
            native_hidden_before = wait_until(
                lambda: [c["title"] for c in hl.hyprctl_json("clients") if c["title"] == "NAT_SWALLOWED" and c.get("hidden")],
                timeout=3.0,
            ) or []
            check(native_hidden_before == ["NAT_SWALLOWED"], f"Native Hyprland window swallow hid NAT_SWALLOWED before unload (hidden={native_hidden_before})")

            # Activate scale_content + overview + jump simultaneously right before unload!
            hl.focus_workspace(5)
            hl.wait_for_active_window("Q1_QUADRANTS")
            hl.eval('hl.plugin.papyrus.scale_content("exact", 0.75)')
            hl.wait_for_size_file(quad_size_file, lambda cw, ch: cw >= int(q_base_w * 1.25))
            hl.eval('hl.plugin.papyrus.overview("on")')
            hl.eval('hl.plugin.papyrus.jump("windows")')

            hl.hyprctl("plugin", "unload", str(plugin_so))
            wait_until(lambda: "papyrus" not in hl.hyprctl("plugin", "list"), timeout=3.0)

            clients_post_unload = {c["title"]: c for c in hl.hyprctl_json("clients")}
            papyrus_still_hidden = [t for t in ("W1_RED", "W10_PINK") if t in clients_post_unload and clients_post_unload[t].get("hidden")]
            native_still_hidden = [t for t in native_hidden_before if t in clients_post_unload and clients_post_unload[t].get("hidden")]
            check(len(papyrus_still_hidden) == 0, f"Unload unhid all Papyrus-managed tab windows (still hidden={papyrus_still_hidden})")
            check(
                native_still_hidden == native_hidden_before,
                f"Unload preserved native Hyprland group hidden windows (before={native_hidden_before}, after={native_still_hidden})",
            )
            q_info = clients_post_unload.get("Q1_QUADRANTS", {})
            q_exp_w, q_exp_h = q_info.get("size", [q_base_w, q_base_h])
            try:
                q_post_unload_w, q_post_unload_h = hl.wait_for_size_file(
                    quad_size_file,
                    lambda cw, ch: abs(cw - q_exp_w) <= 4 and abs(ch - q_exp_h) <= 4,
                    timeout=3.0,
                )
            except RuntimeError as exc:
                mons = hl.hyprctl_json("monitors")
                ws5_clients = [
                    (c.get("title"), c.get("at"), c.get("size"), c.get("floating"))
                    for c in clients_post_unload.values()
                    if c.get("workspace", {}).get("id") == 5
                ]
                raise RuntimeError(f"{exc} | q_info={q_info} | ws5_clients={ws5_clients} | mons={mons}") from exc
            check(
                abs(q_post_unload_w - q_base_w) <= 4 and abs(q_post_unload_h - q_base_h) <= 4,
                f"Unload restored scale_content client configure size ({q_post_unload_w}x{q_post_unload_h} vs expected {q_base_w}x{q_base_h}, compositor={q_exp_w}x{q_exp_h}, q_info={q_info.get('size')})",
            )

            # Reload and exercise live commands post-reload!
            hl.hyprctl("plugin", "load", str(plugin_so))
            reloaded = wait_until(lambda: "papyrus" in hl.hyprctl("plugin", "list"), timeout=3.0)
            check(bool(reloaded), "Plugin unload + reload cycle succeeded cleanly")

            hl.focus_workspace(1)
            hl.eval('hl.plugin.papyrus.overview("on")')
            hl.wait_overview_settled(expected_overview=True)
            hl.eval('hl.plugin.papyrus.overview("off")')
            hl.wait_overview_settled(expected_overview=False)
            hl.eval('hl.plugin.papyrus.overview_workspaces("on")')
            hl.wait_overview_settled(expected_grid=True)
            hl.eval('hl.plugin.papyrus.overview_workspaces("off")')
            hl.wait_overview_settled(expected_grid=False)
            check("papyrus" in hl.hyprctl("plugin", "list"), "Post-reload overview & grid commands executed cleanly")

        finally:
            log_text = hl.stop()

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
    plugin_arg: str | None = None
    out_arg: str | None = None

    if len(sys.argv) >= 2 and sys.argv[1].endswith(".so"):
        plugin_arg = sys.argv[1]
        out_arg = sys.argv[2] if len(sys.argv) >= 3 else None
    else:
        plugin_arg = os.environ.get("PAPYRUS_SO")
        out_arg = sys.argv[1] if len(sys.argv) >= 2 else None

    if not plugin_arg:
        print(f"Usage: {sys.argv[0]} <path/to/libpapyrus.so> [screenshot_out_dir] (or set PAPYRUS_SO)", file=sys.stderr)
        return 2

    plugin_so = Path(plugin_arg).resolve()
    if not plugin_so.is_file():
        print(f"Plugin shared object not found: {plugin_so}", file=sys.stderr)
        return 2

    out_dir = Path(out_arg).resolve() if out_arg else Path(tempfile.mkdtemp(prefix="papyrus-shots-"))
    out_dir.mkdir(parents=True, exist_ok=True)

    all_failures: list[str] = []
    print("=== Running Papyrus Headless Visual & Runtime Suite (1x + 2x HiDPI) ===")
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
