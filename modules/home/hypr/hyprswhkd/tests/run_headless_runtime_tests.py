#!/usr/bin/env python3
"""
Isolated Headless Hyprland 0.57 End-to-End Runtime Test Suite for `hyprswhkd`.

Launches an isolated headless Hyprland compositor inside a private Wayland parent
(`headless_input_parent`) that injects real `wl_keyboard` and `wl_pointer` events,
loads both `libpapyrus.so` and `libhyprswhkd.so`, maps a Wayland input-probe client
window to verify swallow vs `~` replay delivery, attaches the companion `hyprswhkd` binary,
and verifies every 1-1 baskerville/sxhkd feature end-to-end.
"""

from __future__ import annotations

import json
import os
import select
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

# Linux evdev keycodes (KEY_*)
KEY_ESC = 1
KEY_1 = 2
KEY_2 = 3
KEY_3 = 4
KEY_Q = 16
KEY_W = 17
KEY_E = 18
KEY_R = 19
KEY_O = 24
KEY_P = 25
KEY_A = 30
KEY_G = 34
KEY_H = 35
KEY_L = 38
KEY_M = 50
KEY_N = 49
KEY_V = 47
KEY_C = 46
KEY_B = 48
KEY_Z = 44
KEY_X = 45
KEY_LEFTSHIFT = 42
KEY_LEFTALT = 56
KEY_LEFTCTRL = 29
KEY_LEFTMETA = 125
KEY_DOT = 52
KEY_COMMA = 51
BTN_LEFT = 272
BTN_RIGHT = 273


def resolve_bin(env_var: str, exe_name: str) -> Path:
    if val := os.environ.get(env_var):
        p = Path(val)
        if p.is_file():
            return p
    if found := shutil.which(exe_name):
        return Path(found)
    raise RuntimeError(f"Missing required binary {exe_name} (env {env_var})")


def pkg_flags(pkg_cfg: Path, pkg: str) -> list[str]:
    out = subprocess.check_output([str(pkg_cfg), "--cflags", "--libs", pkg], text=True)
    flags = shlex.split(out)
    rpaths = [f"-Wl,-rpath,{tok[2:]}" for tok in flags if tok.startswith("-L") and len(tok) > 2]
    return flags + rpaths


def compile_helpers(src_dir: Path, build_dir: Path) -> tuple[Path, Path]:
    scanner = resolve_bin("HYPRSWHKD_WAYLAND_SCANNER_BIN", "wayland-scanner")
    cc = resolve_bin("HYPRSWHKD_GCC_BIN", "gcc")
    pkg_cfg = resolve_bin("HYPRSWHKD_PKG_CONFIG_BIN", "pkg-config")
    proto_root = Path(os.environ["HYPRSWHKD_WAYLAND_PROTOCOLS_DIR"])

    xdg_xml = proto_root / "stable/xdg-shell/xdg-shell.xml"
    dmabuf_xml = proto_root / "stable/linux-dmabuf/linux-dmabuf-v1.xml"

    xdg_sh = build_dir / "xdg-shell-server-protocol.h"
    xdg_sc = build_dir / "xdg-shell-server-protocol.c"
    dma_sh = build_dir / "linux-dmabuf-v1-server-protocol.h"
    dma_sc = build_dir / "linux-dmabuf-v1-server-protocol.c"
    xdg_ch = build_dir / "xdg-shell-client-protocol.h"
    xdg_cc = build_dir / "xdg-shell-client-protocol.c"

    subprocess.check_call([str(scanner), "server-header", str(xdg_xml), str(xdg_sh)])
    subprocess.check_call([str(scanner), "private-code", str(xdg_xml), str(xdg_sc)])
    subprocess.check_call([str(scanner), "server-header", str(dmabuf_xml), str(dma_sh)])
    subprocess.check_call([str(scanner), "private-code", str(dmabuf_xml), str(dma_sc)])
    subprocess.check_call([str(scanner), "client-header", str(xdg_xml), str(xdg_ch)])
    subprocess.check_call([str(scanner), "private-code", str(xdg_xml), str(xdg_cc)])

    parent_bin = build_dir / "headless_input_parent"
    subprocess.check_call([
        str(cc), "-O2", "-Wall", "-Wextra", f"-I{build_dir}",
        str(src_dir / "headless_input_parent.c"), str(xdg_sc), str(dma_sc),
        *pkg_flags(pkg_cfg, "wayland-server"),
        *pkg_flags(pkg_cfg, "xkbcommon"),
        "-o", str(parent_bin),
    ])

    probe_bin = build_dir / "input_probe_client"
    subprocess.check_call([
        str(cc), "-O2", "-Wall", "-Wextra", f"-I{build_dir}",
        str(src_dir / "input_probe_client.c"), str(xdg_cc),
        *pkg_flags(pkg_cfg, "wayland-client"),
        "-o", str(probe_bin),
    ])
    return parent_bin, probe_bin


def wait_until(pred: Callable[[], T | None], timeout: float = 4.0, interval: float = 0.03) -> T | None:
    deadline = time.monotonic() + timeout
    last = None
    while time.monotonic() < deadline:
        try:
            last = pred()
        except Exception:
            last = None
        if last:
            return last
        time.sleep(interval)
    return last


class Harness:
    def __init__(self, parent_bin: Path, probe_bin: Path):
        self.parent_bin = parent_bin
        self.probe_bin = probe_bin
        self.hypr_bin = resolve_bin("HYPRSWHKD_HYPRLAND_BIN", "Hyprland")
        self.hyprctl_bin = resolve_bin("HYPRSWHKD_HYPRCTL_BIN", "hyprctl")
        self.hyprswhkd_bin = resolve_bin("HYPRSWHKD_BIN", "hyprswhkd")
        self.hyprswhkd_so = Path(os.environ["HYPRSWHKD_SO"])
        self.papyrus_so = Path(os.environ["PAPYRUS_SO"])

        self.tmpdir = Path(tempfile.mkdtemp(prefix="sx-", dir="/tmp"))
        self.parent_proc: subprocess.Popen | None = None
        self.hypr_proc: subprocess.Popen | None = None
        self.probe_proc: subprocess.Popen | None = None
        self.hyprswhkd_proc: subprocess.Popen | None = None
        self.log_files: list = []
        self.env: dict[str, str] = {}

        self.events_log = self.tmpdir / "events.log"
        self.redir_log = self.tmpdir / "redir.log"
        self.probe_log = self.tmpdir / "probe.log"
        self.fifo_path = self.tmpdir / "status.fifo"
        self.main_rc = self.tmpdir / "hyprswhkdrc"
        self.extra_rc = self.tmpdir / "extra.rc"
        self.fifo_fd = -1
        self.fifo_buf = ""

    def start(self) -> None:
        os.mkfifo(self.fifo_path)
        self.fifo_fd = os.open(self.fifo_path, os.O_RDWR | os.O_NONBLOCK)

        self.main_rc.write_text(f"""# Main runtime parity test hyprswhkdrc
super + a
    echo "PRESS_A:$HYPRSWHKD_PID" >> "{self.events_log}" && echo "REDIR_A"

~super + b
    echo "REPLAY_B" >> "{self.events_log}"

super + @c
    echo "RELEASE_C" >> "{self.events_log}"

super + {{1-3}}
    echo "RANGE_{{1-3}}" >> "{self.events_log}"

super + alt + p
    echo "CYCLE_{{one,two}}" >> "{self.events_log}"

super + o ; e
    echo "CHAIN_OE" >> "{self.events_log}"

super + r : {{h,l}}
    echo "LOCK_{{h,l}}" >> "{self.events_log}"

super + q
    ;sleep 0.12 && {self.hyprctl_bin} hyprswhkd status >/dev/null && echo "SYNC_DONE" >> "{self.events_log}"

super + button1
    echo "BTN1" >> "{self.events_log}"

super + {{button4,button5}}
    echo "WHEEL_{{up,down}}" >> "{self.events_log}"

super + w
    echo "REPEAT_W" >> "{self.events_log}"

any + ctrl + z
    echo "ANY_CTRL_Z" >> "{self.events_log}"

super + x
    hyprctl hyprswhkd reload
""")

        self.extra_rc.write_text(f"""# Extra positional config
super + alt + a
    echo "EXTRA_CFG_OK" >> "{self.events_log}"
""")

        hypr_cfg = self.tmpdir / "hyprland.lua"
        hypr_cfg.write_text(f"""
hl.plugin.load("{self.papyrus_so}")
hl.plugin.load("{self.hyprswhkd_so}")

if hl.plugin.hyprswhkd ~= nil then
  hl.config({{
    plugin = {{
      hyprswhkd = {{
        enabled = true,
        config_path = "{self.main_rc}",
        timeout = 1,
        abort_keysym = "Escape",
        mapping_count = -1,
        hyprctl_fast_path = true,
        scroll_event_delay_ms = 0,
        notifications = false,
      }},
    }},
  }})
end

hl.config({{
  input = {{
    kb_layout = "us",
    repeat_delay = 160,
    repeat_rate = 25,
  }},
  animations = {{ enabled = false }},
  misc = {{ disable_hyprland_logo = true, disable_splash_rendering = true }},
}})

-- Native `binds.nix`-style single-chord bind + native `define_submap` Papyrus submap
-- coexisting side-by-side with `hyprswhkdrc.nix` bindings (zero overlap).
hl.bind("SUPER + V", hl.dsp.exec_cmd("sh -c 'echo NATIVE_SINGLE_V >> {self.events_log}'"))
hl.bind("SUPER + N", hl.dsp.submap("native_papyrus"))
hl.define_submap("native_papyrus", "reset", function()
  hl.bind("escape", hl.dsp.submap("reset"))
  hl.bind("E", hl.dsp.exec_cmd("sh -c 'echo NATIVE_SUBMAP_E >> {self.events_log}'"))
  hl.bind("SHIFT + V", hl.dsp.exec_cmd("sh -c 'echo NATIVE_SUBMAP_SHIFT_V >> {self.events_log}'"))
  hl.bind("catchall", hl.dsp.submap("reset"))
end)
""")

        parent_sock = "parent-wl"
        parent_env = os.environ.copy()
        parent_env["XDG_RUNTIME_DIR"] = str(self.tmpdir)
        parent_log = open(self.tmpdir / "parent.log", "wb")
        self.log_files.append(parent_log)
        self.parent_proc = subprocess.Popen(
            [str(self.parent_bin), parent_sock],
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            stderr=parent_log,
            text=True,
            env=parent_env,
        )
        assert self.parent_proc.stdout is not None
        ready = self.parent_proc.stdout.readline().strip()
        if not ready.startswith("READY "):
            raise RuntimeError(f"headless_input_parent failed: {ready!r}")

        hypr_env = os.environ.copy()
        hypr_env["XDG_RUNTIME_DIR"] = str(self.tmpdir)
        hypr_env["WAYLAND_DISPLAY"] = parent_sock
        hypr_env["AQ_BACKEND"] = "wayland"
        hypr_env["WLR_BACKENDS"] = "wayland"
        hypr_env["HYPRLAND_NO_SD_NOTIFY"] = "1"
        hypr_env["HYPRLAND_NO_WATCHDOG_WARNING"] = "1"
        hypr_env["SHELL"] = "/bin/sh"
        hypr_env.pop("HYPRLAND_INSTANCE_SIGNATURE", None)

        hypr_log = open(self.tmpdir / "hyprland.log", "wb")
        self.log_files.append(hypr_log)
        self.hypr_proc = subprocess.Popen(
            [str(self.hypr_bin), "--config", str(hypr_cfg)],
            stdout=hypr_log,
            stderr=subprocess.STDOUT,
            env=hypr_env,
        )

        hypr_dir = self.tmpdir / "hypr"

        def discover_sig() -> str | None:
            if self.hypr_proc and self.hypr_proc.poll() is not None:
                raise RuntimeError(f"Hyprland exited early ({self.hypr_proc.returncode}):\n{(self.tmpdir / 'hyprland.log').read_text(errors='replace')}")
            if not hypr_dir.is_dir():
                return None
            return next((p.name for p in hypr_dir.iterdir() if (p / ".socket.sock").exists()), None)

        sig = wait_until(discover_sig, timeout=10.0)
        if not sig:
            raise RuntimeError(f"Hyprland failed to start:\n{(self.tmpdir / 'hyprland.log').read_text(errors='replace')}")

        self.env = os.environ.copy()
        self.env["XDG_RUNTIME_DIR"] = str(self.tmpdir)
        self.env["HYPRLAND_INSTANCE_SIGNATURE"] = sig
        self.env["SHELL"] = "/bin/sh"

        # Discover inner Wayland socket created by Hyprland.
        wl_sock = wait_until(
            lambda: next((p.name for p in self.tmpdir.iterdir() if p.name.startswith("wayland-") and not p.name.endswith(".lock")), None),
            timeout=5.0,
        )
        if not wl_sock:
            raise RuntimeError("Hyprland inner wayland socket not found")
        self.env["WAYLAND_DISPLAY"] = wl_sock

        # Wait until parent sees keyboard + pointer bound.
        def seat_ready() -> bool:
            resp = self.send_parent("PING")
            return "kb=1" in resp and "ptr=1" in resp

        if not wait_until(seat_ready, timeout=5.0):
            raise RuntimeError("Hyprland never bound parent wl_keyboard/wl_pointer")

        # Launch probe client window inside Hyprland so we can assert swallow vs ~ replay!
        self.probe_proc = subprocess.Popen([str(self.probe_bin), str(self.probe_log)], env=self.env)
        if not wait_until(lambda: len(json.loads(self.hyprctl("-j", "clients"))) >= 1, timeout=5.0):
            raise RuntimeError("input_probe_client never mapped")

        # Launch companion hyprswhkd CLI/signal proxy.
        proxy_log = open(self.tmpdir / "hyprswhkd.log", "wb")
        self.log_files.append(proxy_log)
        self.hyprswhkd_proc = subprocess.Popen(
            [
                str(self.hyprswhkd_bin),
                "-t", "1",
                "-a", "Escape",
                "-m", "-1",
                "-s", str(self.fifo_path),
                "-r", str(self.redir_log),
                "-c", str(self.main_rc),
                str(self.extra_rc),
            ],
            env=self.env,
            stdout=proxy_log,
            stderr=subprocess.STDOUT,
        )

        if not wait_until(lambda: self.hyprswhkd_status().get("attached") is True, timeout=5.0):
            raise RuntimeError(f"hyprswhkd failed to attach:\n{(self.tmpdir / 'hyprswhkd.log').read_text(errors='replace')}")

    def hyprctl(self, *args: str) -> str:
        return subprocess.check_output([str(self.hyprctl_bin), *args], env=self.env, text=True).strip()

    def hyprswhkd_status(self) -> dict:
        return json.loads(self.hyprctl("hyprswhkd", "status"))

    def send_parent(self, cmd: str) -> str:
        assert self.parent_proc and self.parent_proc.stdin and self.parent_proc.stdout
        self.parent_proc.stdin.write(cmd + "\n")
        self.parent_proc.stdin.flush()
        if cmd == "PING":
            return self.parent_proc.stdout.readline().strip()
        return ""

    def tap_key(self, code: int, mods: list[int] | None = None, hold_s: float = 0.02) -> None:
        mods = mods or []
        for m in mods:
            self.send_parent(f"KEY {m} 1")
            time.sleep(0.01)
        self.send_parent(f"KEY {code} 1")
        time.sleep(hold_s)
        self.send_parent(f"KEY {code} 0")
        for m in reversed(mods):
            time.sleep(0.01)
            self.send_parent(f"KEY {m} 0")
        self.send_parent("PING")

    def read_events(self) -> list[str]:
        if not self.events_log.exists():
            return []
        return [ln for ln in self.events_log.read_text().splitlines() if ln.strip()]

    def read_probe(self) -> list[str]:
        if not self.probe_log.exists():
            return []
        return [ln for ln in self.probe_log.read_text().splitlines() if ln.strip()]

    def drain_fifo(self) -> list[str]:
        while True:
            r, _, _ = select.select([self.fifo_fd], [], [], 0.02)
            if not r:
                break
            try:
                chunk = os.read(self.fifo_fd, 4096)
                if not chunk:
                    break
                self.fifo_buf += chunk.decode("utf-8", errors="replace")
            except BlockingIOError:
                break
        lines = []
        while "\n" in self.fifo_buf:
            ln, self.fifo_buf = self.fifo_buf.split("\n", 1)
            lines.append(ln)
        return lines

    def stop(self) -> None:
        if self.fifo_fd >= 0:
            os.close(self.fifo_fd)
            self.fifo_fd = -1
        for p in (self.hyprswhkd_proc, self.probe_proc, self.hypr_proc, self.parent_proc):
            if p and p.poll() is None:
                p.terminate()
                try:
                    p.wait(timeout=3.0)
                except subprocess.TimeoutExpired:
                    p.kill()
        for f in self.log_files:
            try:
                f.close()
            except Exception:
                pass
        self.log_files.clear()
        shutil.rmtree(self.tmpdir, ignore_errors=True)


def run_suite() -> None:
    src_dir = Path(__file__).resolve().parent
    build_dir = Path(tempfile.mkdtemp(prefix="sx-build-", dir="/tmp"))
    try:
        parent_bin, probe_bin = compile_helpers(src_dir, build_dir)
        h = Harness(parent_bin, probe_bin)
        try:
            h.start()

            # 1. Status & plugin list + PID ownership
            st = h.hyprswhkd_status()
            assert st["attached"] is True and st["grabbed"] is True
            assert h.hyprswhkd_proc is not None and st["pid"] == h.hyprswhkd_proc.pid
            plugins = h.hyprctl("plugins", "list")
            assert "papyrus" in plugins and "hyprswhkd" in plugins
            print("[PASS] 1. Plugin coexistence + companion hyprswhkd attach & HYPRSWHKD_PID")

            # 2. Normal press bind + swallow + HYPRSWHKD_PID + -r redir
            h.tap_key(KEY_A, [KEY_LEFTMETA])
            assert wait_until(lambda: f"PRESS_A:{h.hyprswhkd_proc.pid}" in h.read_events()), h.read_events()
            assert wait_until(lambda: h.redir_log.exists() and "REDIR_A" in h.redir_log.read_text())
            time.sleep(0.05)
            assert f"KEY {KEY_A} 1" not in h.read_probe(), f"Normal bind leaked KEY_A to client: {h.read_probe()}"
            print("[PASS] 2. Press hotkey, swallow verification, HYPRSWHKD_PID, and -r redir")

            # 3. Replay (~) hotkey fires command AND delivers key to client!
            h.tap_key(KEY_B, [KEY_LEFTMETA])
            assert wait_until(lambda: "REPLAY_B" in h.read_events())
            assert wait_until(lambda: f"KEY {KEY_B} 1" in h.read_probe()), f"~ replay bind did not reach client: {h.read_probe()}"
            print("[PASS] 3. Replay (~) delivers event to client while executing command")

            # 4. Release (@) hotkey: Press swallows without firing; Release fires!
            h.send_parent(f"KEY {KEY_LEFTMETA} 1")
            time.sleep(0.01)
            h.send_parent(f"KEY {KEY_C} 1")
            h.send_parent("PING")
            time.sleep(0.08)
            assert "RELEASE_C" not in h.read_events(), "Release bind fired prematurely on press!"
            assert f"KEY {KEY_C} 1" not in h.read_probe(), "Release bind leaked press to client!"
            h.send_parent(f"KEY {KEY_C} 0")
            time.sleep(0.01)
            h.send_parent(f"KEY {KEY_LEFTMETA} 0")
            h.send_parent("PING")
            assert wait_until(lambda: "RELEASE_C" in h.read_events()), h.read_events()
            print("[PASS] 4. Release (@) hotkey swallows press and fires strictly on release")

            # 5. Range expansion + sequence cycling + extra config
            h.tap_key(KEY_2, [KEY_LEFTMETA])
            assert wait_until(lambda: "RANGE_2" in h.read_events())
            h.tap_key(KEY_P, [KEY_LEFTMETA, KEY_LEFTALT])
            assert wait_until(lambda: "CYCLE_one" in h.read_events())
            h.tap_key(KEY_P, [KEY_LEFTMETA, KEY_LEFTALT])
            assert wait_until(lambda: "CYCLE_two" in h.read_events())
            h.tap_key(KEY_A, [KEY_LEFTMETA, KEY_LEFTALT])
            assert wait_until(lambda: "EXTRA_CFG_OK" in h.read_events())
            print("[PASS] 5. Range {1-3}, sequence cycling {one,two}, and [EXTRA_CONFIG]")

            # 6. Chord chain (`super + o ; e`) + exact status FIFO H/B/E/C lines
            h.drain_fifo()
            h.tap_key(KEY_O, [KEY_LEFTMETA])
            h.tap_key(KEY_E)
            assert wait_until(lambda: "CHAIN_OE" in h.read_events())
            fifo_lines = wait_until(lambda: lines if (lines := h.drain_fifo()) and any(x.startswith("C") for x in lines) else None)
            # Drain any remaining buffered lines.
            fifo_lines = (fifo_lines or []) + h.drain_fifo()
            assert "Hsuper + o" in fifo_lines and "BBegin chain" in fifo_lines, fifo_lines
            assert "Hsuper + o;e" in fifo_lines and "EEnd chain" in fifo_lines, fifo_lines
            print("[PASS] 6. Chord chain (;) + exact status FIFO H/B/E/C protocol")

            # 7. Chain timeout (-t 1) emits TTimeout reached + EEnd chain
            h.drain_fifo()
            h.tap_key(KEY_O, [KEY_LEFTMETA])
            assert wait_until(lambda: h.hyprswhkd_status()["chained"] is True)
            assert wait_until(lambda: h.hyprswhkd_status()["chained"] is False, timeout=2.5)
            t_lines = h.drain_fifo()
            assert "TTimeout reached" in t_lines and "EEnd chain" in t_lines, t_lines
            print("[PASS] 7. Chain timeout (-t 1) emits TTimeout reached + EEnd chain")

            # 8. Locked chain (`super + r : {h,l}`) + SIGALRM breaks locked chain
            h.drain_fifo()
            h.tap_key(KEY_R, [KEY_LEFTMETA])
            assert wait_until(lambda: h.hyprswhkd_status()["locked"] is True)
            h.tap_key(KEY_H)
            h.tap_key(KEY_L)
            assert wait_until(lambda: "LOCK_h" in h.read_events() and "LOCK_l" in h.read_events())
            assert h.hyprswhkd_status()["locked"] is True
            os.kill(h.hyprswhkd_proc.pid, signal.SIGALRM)
            assert wait_until(lambda: h.hyprswhkd_status()["locked"] is False and h.hyprswhkd_status()["chained"] is False)
            alrm_lines = h.drain_fifo()
            assert "TTimeout reached" in alrm_lines and "EEnd chain" in alrm_lines, alrm_lines
            print("[PASS] 8. Locked chain (:) stays locked across invocations and breaks on SIGALRM")

            # 9. Synchronous `;COMMAND` calling hyprctl without deadlocking Hyprland
            t0 = time.monotonic()
            h.tap_key(KEY_Q, [KEY_LEFTMETA])
            h.tap_key(KEY_Q, [KEY_LEFTMETA])
            assert wait_until(lambda: h.read_events().count("SYNC_DONE") >= 2, timeout=3.0)
            elapsed = time.monotonic() - t0
            assert elapsed >= 0.20, f"Two 0.12s sync commands overlapped (elapsed={elapsed:.3f}s)"
            print(f"[PASS] 9. Synchronous ;COMMAND serialized cleanly without compositor deadlock ({elapsed:.2f}s)")

            # 10. Pointer button1 + scroll wheel button4/button5
            h.send_parent(f"KEY {KEY_LEFTMETA} 1")
            time.sleep(0.01)
            h.send_parent(f"BTN {BTN_LEFT} 1")
            time.sleep(0.02)
            h.send_parent(f"BTN {BTN_LEFT} 0")
            h.send_parent("AXIS 0 -120")
            h.send_parent("AXIS 0 120")
            time.sleep(0.01)
            h.send_parent(f"KEY {KEY_LEFTMETA} 0")
            h.send_parent("PING")
            assert wait_until(lambda: all(x in h.read_events() for x in ("BTN1", "WHEEL_up", "WHEEL_down"))), h.read_events()
            print("[PASS] 10. Pointer button1 and wheel button4/button5 hotkeys")

            # 11. SIGUSR2 toggle grab pauses and resumes matching
            os.kill(h.hyprswhkd_proc.pid, signal.SIGUSR2)
            assert wait_until(lambda: h.hyprswhkd_status()["grabbed"] is False)
            before_a = h.read_events().count(f"PRESS_A:{h.hyprswhkd_proc.pid}")
            h.tap_key(KEY_A, [KEY_LEFTMETA])
            assert wait_until(lambda: f"KEY {KEY_A} 1" in h.read_probe()), "Ungrabbed KEY_A did not pass to client!"
            assert h.read_events().count(f"PRESS_A:{h.hyprswhkd_proc.pid}") == before_a
            os.kill(h.hyprswhkd_proc.pid, signal.SIGUSR2)
            assert wait_until(lambda: h.hyprswhkd_status()["grabbed"] is True)
            print("[PASS] 11. SIGUSR2 toggles grab state cleanly")

            # 12. SIGUSR1 live reload picks up newly added binding (polled deterministically via reloads counter)
            reloads_before = h.hyprswhkd_status()["reloads"]
            h.main_rc.write_text(h.main_rc.read_text() + f'\nsuper + alt + w\n    echo "RELOADED_OK" >> "{h.events_log}"\n')
            os.kill(h.hyprswhkd_proc.pid, signal.SIGUSR1)
            assert wait_until(lambda: h.hyprswhkd_status()["reloads"] > reloads_before), h.hyprswhkd_status()
            h.tap_key(KEY_W, [KEY_LEFTMETA, KEY_LEFTALT])
            assert wait_until(lambda: "RELOADED_OK" in h.read_events()), h.read_events()
            print("[PASS] 12. SIGUSR1 live config reload")

            # 13. Compositor-native press key auto-repeat
            before_w = h.read_events().count("REPEAT_W")
            h.send_parent(f"KEY {KEY_LEFTMETA} 1")
            time.sleep(0.01)
            h.send_parent(f"KEY {KEY_W} 1")
            time.sleep(0.32)
            h.send_parent(f"KEY {KEY_W} 0")
            h.send_parent(f"KEY {KEY_LEFTMETA} 0")
            h.send_parent("PING")
            assert wait_until(lambda: h.read_events().count("REPEAT_W") >= before_w + 3), h.read_events()
            print("[PASS] 13. Press-hotkey auto-repeat respects repeat_delay / repeat_rate")

            # 14. Escape aborts active chain, `any + ctrl + z` matches extra mods, and hyprctl hyprswhkd IPC works
            h.tap_key(KEY_R, [KEY_LEFTMETA])
            assert wait_until(lambda: h.hyprswhkd_status()["locked"] is True)
            h.tap_key(KEY_ESC)
            assert wait_until(lambda: h.hyprswhkd_status()["locked"] is False and h.hyprswhkd_status()["chained"] is False)
            h.tap_key(KEY_Z, [KEY_LEFTCTRL, KEY_LEFTALT])
            assert wait_until(lambda: "ANY_CTRL_Z" in h.read_events()), h.read_events()
            hotkeys = json.loads(h.hyprctl("hyprswhkd", "hotkeys"))
            assert len(hotkeys) >= 15
            print("[PASS] 14. Escape abort, any + ctrl modifier matching, and hyprctl hyprswhkd hotkeys IPC")

            # 15. Native `binds.nix` single-chord + `define_submap` coexistence with `hyprswhkdrc.nix` chords:
            #     - Native single-chord (`SUPER + V`) passes cleanly through `hyprswhkd` to Hyprland.
            #     - Native `define_submap` (`SUPER + N` -> `SHIFT + V`) executes and resets cleanly.
            #     - Abandoning an active `hyprswhkd` chain (`super + o` waiting for `e`) directly into a native
            #       Hyprland submap (`SUPER + N` -> `E`) automatically aborts the stale `hyprswhkd` chain so `E`
            #       dispatches the native submap instead of firing `CHAIN_OE`, then `super + o ; e` still works!
            h.tap_key(KEY_V, [KEY_LEFTMETA])
            assert wait_until(lambda: "NATIVE_SINGLE_V" in h.read_events()), h.read_events()

            h.tap_key(KEY_N, [KEY_LEFTMETA])
            h.tap_key(KEY_V, [KEY_LEFTSHIFT])
            assert wait_until(lambda: "NATIVE_SUBMAP_SHIFT_V" in h.read_events()), h.read_events()

            oe_before = h.read_events().count("CHAIN_OE")
            h.tap_key(KEY_O, [KEY_LEFTMETA])
            assert wait_until(lambda: h.hyprswhkd_status()["chained"] is True)
            h.tap_key(KEY_N, [KEY_LEFTMETA])
            assert wait_until(lambda: h.hyprswhkd_status()["chained"] is False), h.hyprswhkd_status()
            h.tap_key(KEY_E)
            assert wait_until(lambda: "NATIVE_SUBMAP_E" in h.read_events()), h.read_events()
            assert h.read_events().count("CHAIN_OE") == oe_before, "Stale hyprswhkd chain hijacked native submap key E!"

            h.tap_key(KEY_O, [KEY_LEFTMETA])
            h.tap_key(KEY_E)
            assert wait_until(lambda: h.read_events().count("CHAIN_OE") == oe_before + 1), h.read_events()
            print("[PASS] 15. Native binds.nix single-chord + define_submap coexist cleanly with hyprswhkd chords (auto-abort on submap entry)")

            # 16. Standalone detached fallback: killing proxy reverts cleanly, omits HYPRSWHKD_PID (never compositor PID),
            #     and exercises in-process hyprctl_fast_path (`super + x` -> `hyprctl hyprswhkd reload`)!
            h.hyprswhkd_proc.terminate()
            assert wait_until(lambda: h.hyprswhkd_proc.poll() is not None, timeout=3.0)
            assert h.hyprswhkd_proc.returncode == 0
            assert wait_until(lambda: h.hyprswhkd_status()["attached"] is False and h.hyprswhkd_status()["pid"] == 0)
            h.tap_key(KEY_A, [KEY_LEFTMETA])
            assert wait_until(lambda: "PRESS_A:" in h.read_events()), h.read_events()
            reloads_before = h.hyprswhkd_status()["reloads"]
            h.tap_key(KEY_X, [KEY_LEFTMETA])
            assert wait_until(lambda: h.hyprswhkd_status()["reloads"] > reloads_before), h.hyprswhkd_status()
            print("[PASS] 16. Detached fallback omits HYPRSWHKD_PID (never compositor PID) and runs hyprctl_fast_path")

            # 17. Re-attach companion proxy (standalone mode), then clean PLUGIN_EXIT unload -> exit 0 with zero crash
            reattach_log = open(h.tmpdir / "hyprswhkd-reattach.log", "wb")
            h.log_files.append(reattach_log)
            h.hyprswhkd_proc = subprocess.Popen(
                [str(h.hyprswhkd_bin), "-t", "1", "-a", "Escape", "-m", "-1", "-c", str(h.main_rc)],
                env=h.env,
                stdout=reattach_log,
                stderr=subprocess.STDOUT,
            )
            assert wait_until(lambda: h.hyprswhkd_status().get("attached") is True and h.hyprswhkd_status().get("pid") == h.hyprswhkd_proc.pid, timeout=5.0)
            h.hyprctl("plugin", "unload", str(h.hyprswhkd_so))
            assert wait_until(lambda: h.hyprswhkd_proc.poll() is not None, timeout=3.0)
            assert h.hyprswhkd_proc.returncode == 0, f"Expected clean exit 0 on shutdown, got {h.hyprswhkd_proc.returncode}"
            assert h.hypr_proc.poll() is None, "Hyprland crashed on hyprswhkd unload!"
            print("[PASS] 17. Re-attach + clean PLUGIN_EXIT unload + companion exit 0 with zero compositor crash")

            # 18. Live `nrs` plugin hot-swap (unload v1 -> load v2 .so path) with HYPRSWHKD_RECONNECT=1
            #     + `hyprctl reload` reloading hyprswhkdrc while proxy stays attached (same PID, zero crash!)
            hyprswhkd_so_v2 = h.tmpdir / "libhyprswhkd-v2.so"
            shutil.copy2(h.hyprswhkd_so, hyprswhkd_so_v2)
            h.hyprctl("plugin", "load", str(h.hyprswhkd_so))
            assert wait_until(lambda: h.hyprswhkd_status().get("attached") is False, timeout=5.0)

            reconnect_env = h.env.copy()
            reconnect_env["HYPRSWHKD_RECONNECT"] = "1"
            reconnect_log = open(h.tmpdir / "hyprswhkd-reconnect.log", "wb")
            h.log_files.append(reconnect_log)
            h.hyprswhkd_proc = subprocess.Popen(
                [str(h.hyprswhkd_bin), "-t", "1", "-a", "Escape", "-m", "-1", "-c", str(h.main_rc)],
                env=reconnect_env,
                stdout=reconnect_log,
                stderr=subprocess.STDOUT,
            )
            swap_pid = h.hyprswhkd_proc.pid
            assert wait_until(lambda: h.hyprswhkd_status().get("attached") is True and h.hyprswhkd_status().get("pid") == swap_pid, timeout=5.0)

            # Hot-swap plugin binary path live (simulating CPluginSystem::updateConfigPlugins during nrs).
            h.hyprctl("plugin", "unload", str(h.hyprswhkd_so))
            h.hyprctl("plugin", "load", str(hyprswhkd_so_v2))
            assert h.hypr_proc.poll() is None, "Hyprland crashed during live plugin hot-swap!"
            assert wait_until(lambda: h.hyprswhkd_status().get("attached") is True and h.hyprswhkd_status().get("pid") == swap_pid, timeout=5.0), h.hyprswhkd_status()

            # Verify hotkeys work immediately on swapped plugin AND `hyprctl reload` reloads hyprswhkdrc while attached.
            h.main_rc.write_text(h.main_rc.read_text() + f'\nsuper + alt + e\n    echo "HOTSWAP_RELOAD:$HYPRSWHKD_PID" >> "{h.events_log}"\n')
            reloads_before = h.hyprswhkd_status()["reloads"]
            h.hyprctl("reload")
            assert wait_until(lambda: h.hyprswhkd_status()["reloads"] > reloads_before, timeout=5.0), h.hyprswhkd_status()
            h.tap_key(KEY_E, [KEY_LEFTMETA, KEY_LEFTALT])
            assert wait_until(lambda: f"HOTSWAP_RELOAD:{swap_pid}" in h.read_events(), timeout=5.0), h.read_events()

            # Clean shutdown of swapped plugin + SIGTERM exit 0.
            h.hyprctl("plugin", "unload", str(hyprswhkd_so_v2))
            h.hyprswhkd_proc.terminate()
            assert wait_until(lambda: h.hyprswhkd_proc.poll() is not None, timeout=3.0)
            assert h.hyprswhkd_proc.returncode == 0
            assert h.hypr_proc.poll() is None, "Hyprland crashed on v2 hyprswhkd unload!"
            print("[PASS] 18. Live nrs plugin hot-swap (v1 -> v2 .so) auto-reattaches same PID + hyprctl reload refreshes hyprswhkdrc with zero crash")

            print("\nHYPRSWHKD_HEADLESS_RUNTIME_SUITE: ALL 18 TESTS PASSED")
        finally:
            h.stop()
    finally:
        shutil.rmtree(build_dir, ignore_errors=True)


if __name__ == "__main__":
    run_suite()
