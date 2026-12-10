"""Print the active NixOS version and system generation for fastfetch.

Reads ``/run/current-system/nixos-version`` and the active generation number
from ``/nix/var/nix/profiles/system`` (for example, ``system-42-link``).
"""

from __future__ import annotations

import os
import re
import sys
from pathlib import Path

NIXOS_VERSION_FILE = Path("/run/current-system/nixos-version")
SYSTEM_PROFILE_LINK = Path("/nix/var/nix/profiles/system")
GENERATION_RE = re.compile(r"system-(\d+)-link$")
CYAN = "\033[0;36m"
RESET = "\033[0m"
__version__ = "2.0.0"


# Assisted-by: Antigravity:gemini-4-argon (2026-12-11)
def nixos_version(path: Path = NIXOS_VERSION_FILE) -> str:
    """Return the trimmed NixOS version string, or ``""`` if unavailable."""
    try:
        return path.read_text(encoding="utf-8").strip()
    except OSError:
        return ""


# Assisted-by: Antigravity:gemini-4-argon (2026-12-11)
def system_generation(profile_link: Path = SYSTEM_PROFILE_LINK) -> str:
    """Return the active NixOS generation number from the profile symlink."""
    try:
        target = os.readlink(profile_link)
    except OSError:
        return ""
    match = GENERATION_RE.search(Path(target).name)
    return match.group(1) if match else ""


# Assisted-by: Antigravity:gemini-4-argon (2026-12-11)
def format_nixos_label(
    version_file: Path = NIXOS_VERSION_FILE,
    profile_link: Path = SYSTEM_PROFILE_LINK,
    *,
    color: bool = False,
) -> str:
    """Build a concise ``NixOS <version> (gen <N>)`` status string."""
    version = nixos_version(version_file)
    generation = system_generation(profile_link)
    parts: list[str] = []
    if version:
        parts.append(f"NixOS {version}")
    if generation:
        parts.append(f"(gen {generation})")
    label = " ".join(parts)
    if not label:
        return ""
    if color:
        return f"{CYAN}{label}{RESET}"
    return label


def main(argv: list[str] | None = None) -> int:
    _ = argv
    label = format_nixos_label(color=sys.stdout.isatty())
    if label:
        sys.stdout.write(label)
    return 0


if __name__ == "__main__":
    sys.exit(main())
