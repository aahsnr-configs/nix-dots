#!/usr/bin/env python3
"""Update pkgs/brave/default.nix or pkgs/brave-origin/default.nix from versions.brave.com."""

from __future__ import annotations

import base64
import re
import sys
import urllib.request
from pathlib import Path

FLAVORS = {
    "brave": {
        "version_url": "https://versions.brave.com/latest/release-linux-x64.version",
        "deb_prefix": "brave-browser",
        "target_file": Path("pkgs/brave/default.nix"),
    },
    "brave-origin": {
        "version_url": "https://versions.brave.com/latest/origin-release-linux-x64.version",
        "deb_prefix": "brave-origin",
        "target_file": Path("pkgs/brave-origin/default.nix"),
    },
}


def fetch_text(url: str) -> str:
    with urllib.request.urlopen(url, timeout=30) as resp:
        if resp.status != 200:
            raise RuntimeError(f"HTTP {resp.status} for {url}")
        return resp.read().decode("utf-8").strip()


def hex_to_sri(hex_digest: str) -> str:
    raw = bytes.fromhex(hex_digest)
    return "sha256-" + base64.b64encode(raw).decode("ascii")


def main() -> int:
    if len(sys.argv) != 2 or sys.argv[1] not in FLAVORS:
        print(f"Usage: {sys.argv[0]} <{'|'.join(FLAVORS)}>", file=sys.stderr)
        return 1

    flavor = FLAVORS[sys.argv[1]]
    version = fetch_text(flavor["version_url"])
    deb_url = (
        f"https://github.com/brave/brave-browser/releases/download/"
        f"v{version}/{flavor['deb_prefix']}_{version}_amd64.deb"
    )
    sha256_hex = fetch_text(f"{deb_url}.sha256").split()[0]
    sri_hash = hex_to_sri(sha256_hex)

    target: Path = flavor["target_file"]
    content = target.read_text(encoding="utf-8")
    updated = re.sub(r'version = "[^"]+";', f'version = "{version}";', content, count=1)
    updated = re.sub(r'hash = "sha256-[^"]+";', f'hash = "{sri_hash}";', updated, count=1)

    if updated != content:
        target.write_text(updated, encoding="utf-8")
        print(f"Updated {target} to {version} ({sri_hash})")
    else:
        print(f"{target} is already at {version}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
