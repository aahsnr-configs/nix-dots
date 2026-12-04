#!/usr/bin/env python3
"""Update upstream-tracked packages under pkgs/ using nix-update."""

from __future__ import annotations

import argparse
import os
import subprocess
import sys
from pathlib import Path

SYSTEM = "x86_64-linux"


def run(cmd: list[str], cwd: Path, check: bool = True) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        cwd=str(cwd),
        text=True,
        capture_output=True,
        check=check,
    )


def discover_packages(repo_root: Path) -> list[str]:
    pkgs_dir = repo_root / "pkgs"
    if not pkgs_dir.is_dir():
        return []
    return sorted(
        entry.name
        for entry in pkgs_dir.iterdir()
        if entry.is_dir() and (entry / "default.nix").is_file()
    )


def eval_version(repo_root: Path, pkg: str) -> str:
    res = run(
        [
            "nix",
            "eval",
            "--raw",
            f".#packages.{SYSTEM}.{pkg}.version",
        ],
        cwd=repo_root,
        check=False,
    )
    return res.stdout.strip() if res.returncode == 0 else "unknown"


def has_custom_update_script(repo_root: Path, pkg: str) -> bool:
    res = run(
        [
            "nix",
            "eval",
            "--json",
            f".#packages.{SYSTEM}.{pkg}",
            "--apply",
            "p: (p ? passthru) && (p.passthru ? updateScript) && (p.passthru.updateScript != null)",
        ],
        cwd=repo_root,
        check=False,
    )
    return res.returncode == 0 and res.stdout.strip() == "true"


def main() -> int:
    parser = argparse.ArgumentParser(description="Update upstream packages in pkgs/")
    parser.add_argument(
        "packages",
        nargs="*",
        help="Specific package names to update (defaults to all packages under pkgs/)",
    )
    parser.add_argument(
        "--summary-file",
        type=Path,
        default=None,
        help="Optional Markdown file path to write the update summary to",
    )
    parser.add_argument(
        "--no-build",
        action="store_true",
        help="Skip building each package after updating (not recommended for CI)",
    )
    args = parser.parse_args()

    repo_root = Path(
        run(["git", "rev-parse", "--show-toplevel"], cwd=Path.cwd()).stdout.strip()
    )
    available = discover_packages(repo_root)
    targets = args.packages if args.packages else available

    unknown = [p for p in targets if p not in available]
    if unknown:
        print(f"Error: unknown package(s) not found under pkgs/: {', '.join(unknown)}", file=sys.stderr)
        return 1

    if not targets:
        print("No packages found under pkgs/. Nothing to update.")
        return 0

    updated: list[tuple[str, str, str]] = []
    unchanged: list[tuple[str, str]] = []
    failed: list[tuple[str, str]] = []

    for pkg in targets:
        old_version = eval_version(repo_root, pkg)
        rel_file = f"pkgs/{pkg}/default.nix"
        pkg_file = repo_root / rel_file
        original_content = pkg_file.read_text(encoding="utf-8")
        cmd = [
            "nix-update",
            "--flake",
            pkg,
            "--override-filename",
            rel_file,
        ]
        if not args.no_build:
            cmd.append("--build")
        if has_custom_update_script(repo_root, pkg):
            cmd.append("--use-update-script")

        print(f"==> Updating {pkg} (current: {old_version})...")
        env = os.environ.copy()
        env["NIXPKGS_ALLOW_UNFREE"] = "1"
        res = subprocess.run(
            cmd,
            cwd=str(repo_root),
            env=env,
            text=True,
            capture_output=True,
            check=False,
        )

        if res.returncode != 0:
            # Isolate failure: restore original package definition so other updates succeed.
            pkg_file.write_text(original_content, encoding="utf-8")
            err_lines = (res.stderr or res.stdout).strip().splitlines()
            short_err = err_lines[-1] if err_lines else f"exit code {res.returncode}"
            print(f"    FAILED: {pkg}: {short_err}", file=sys.stderr)
            failed.append((pkg, short_err))
            continue

        new_version = eval_version(repo_root, pkg)
        if pkg_file.read_text(encoding="utf-8") != original_content:
            print(f"    UPDATED: {pkg}: {old_version} -> {new_version}")
            updated.append((pkg, old_version, new_version))
        else:
            print(f"    UP-TO-DATE: {pkg} ({old_version})")
            unchanged.append((pkg, old_version))

    lines: list[str] = []
    if updated:
        lines.append("### Updated Packages")
        for pkg, old_v, new_v in updated:
            lines.append(f"- `{pkg}`: `{old_v}` -> `{new_v}`")
        lines.append("")
    if unchanged:
        lines.append("### Already Up-to-Date")
        for pkg, v in unchanged:
            lines.append(f"- `{pkg}`: `{v}`")
        lines.append("")
    if failed:
        lines.append("### Failed Updates (Reverted)")
        for pkg, err in failed:
            lines.append(f"- `{pkg}`: `{err}`")
        lines.append("")

    summary = "\n".join(lines).strip() + "\n"
    if args.summary_file:
        args.summary_file.write_text(summary, encoding="utf-8")

    # Fail only if every single targeted package failed.
    if failed and not updated and not unchanged:
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
