#!/usr/bin/env python3
"""Sync `inputs.hyprland.url` in flake.nix to the latest upstream stable Hyprland release tag."""

from __future__ import annotations

import argparse
import json
import os
import re
import subprocess
import sys
import tempfile
import urllib.error
import urllib.request
from pathlib import Path

API_URL = "https://api.github.com/repos/hyprwm/Hyprland/releases/latest"
TAG_RE = re.compile(r"^v(\d+)\.(\d+)\.(\d+)$")
URL_RE = re.compile(
    r'^([ \t]*hyprland\.url\s*=\s*"github:hyprwm/Hyprland)(?:/([^"]+))?(";)',
    re.MULTILINE,
)


def parse_version(tag: str) -> tuple[int, int, int] | None:
    match = TAG_RE.fullmatch(tag)
    if not match:
        return None
    return (int(match.group(1)), int(match.group(2)), int(match.group(3)))


def fetch_latest_tag(timeout: float = 15.0) -> str:
    headers = {
        "Accept": "application/vnd.github+json",
        "User-Agent": "nix-dots-hyprland-updater",
    }
    token = os.environ.get("GITHUB_TOKEN") or os.environ.get("GH_TOKEN")
    if token:
        headers["Authorization"] = f"Bearer {token}"

    req = urllib.request.Request(API_URL, headers=headers)
    with urllib.request.urlopen(req, timeout=timeout) as resp:
        data = json.loads(resp.read().decode("utf-8"))

    if data.get("draft") or data.get("prerelease"):
        raise RuntimeError(f"Latest release is draft/prerelease: {data.get('tag_name')!r}")

    tag = str(data.get("tag_name") or "").strip()
    if parse_version(tag) is None:
        raise RuntimeError(f"Unexpected Hyprland release tag format: {tag!r}")
    return tag


def atomic_write(target: Path, content: str) -> None:
    mode = target.stat().st_mode
    fd, tmp_name = tempfile.mkstemp(dir=target.parent, prefix=f".{target.name}.", suffix=".tmp")
    tmp_path = Path(tmp_name)
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as fh:
            fh.write(content)
        os.chmod(tmp_path, mode)
        os.replace(tmp_path, target)
    except BaseException:
        try:
            tmp_path.unlink(missing_ok=True)
        except OSError:
            pass
        raise


def main() -> int:
    parser = argparse.ArgumentParser(
        description="Update inputs.hyprland.url in flake.nix to the latest stable Hyprland release."
    )
    parser.add_argument(
        "--repo",
        type=Path,
        default=Path.cwd(),
        help="Path to the nix-dots repository containing flake.nix (default: current directory).",
    )
    parser.add_argument(
        "--check",
        action="store_true",
        help="Check for a newer release without modifying flake.nix or flake.lock.",
    )
    parser.add_argument(
        "--no-lock-update",
        action="store_true",
        help="Update flake.nix only; skip running `nix flake update hyprland`.",
    )
    parser.add_argument(
        "--allow-downgrade",
        action="store_true",
        help="Allow replacing a newer pinned tag with an older upstream latest release tag.",
    )
    args = parser.parse_args()

    repo = args.repo.resolve()
    flake_nix = repo / "flake.nix"
    if not flake_nix.is_file():
        print(f"ERROR: flake.nix not found at {flake_nix}", file=sys.stderr)
        return 1

    text = flake_nix.read_text(encoding="utf-8")
    match = URL_RE.search(text)
    if not match:
        print(
            f'ERROR: could not locate hyprland.url = "github:hyprwm/Hyprland..." in {flake_nix}',
            file=sys.stderr,
        )
        return 1

    current_tag = match.group(2) or "main"
    try:
        latest_tag = fetch_latest_tag()
    except (urllib.error.URLError, OSError, RuntimeError, ValueError) as exc:
        print(f"ERROR: failed to query latest Hyprland release: {exc}", file=sys.stderr)
        return 1

    if current_tag == latest_tag:
        print(f"Hyprland is already pinned to the latest stable release ({latest_tag}).")
        return 0

    current_ver = parse_version(current_tag)
    latest_ver = parse_version(latest_tag)
    if (
        current_ver is not None
        and latest_ver is not None
        and latest_ver < current_ver
        and not args.allow_downgrade
    ):
        print(
            f"Hyprland pin ({current_tag}) is newer than upstream latest ({latest_tag}); "
            "skipping downgrade (pass --allow-downgrade to override)."
        )
        return 0

    print(f"Hyprland release update available: {current_tag} -> {latest_tag}")
    if args.check:
        return 0

    updated = URL_RE.sub(rf"\g<1>/{latest_tag}\g<3>", text, count=1)
    atomic_write(flake_nix, updated)
    print(f"Updated {flake_nix} to github:hyprwm/Hyprland/{latest_tag}.")

    if not args.no_lock_update:
        cmd = ["nix", "flake", "update", "hyprland", "--flake", str(repo)]
        print(f"Running: {' '.join(cmd)}")
        proc = subprocess.run(cmd, cwd=repo)
        if proc.returncode != 0:
            return proc.returncode

    return 0


if __name__ == "__main__":
    raise SystemExit(main())
