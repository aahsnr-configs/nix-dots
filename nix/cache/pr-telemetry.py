#!/usr/bin/env python3
"""Pillar 4: Generates a compact Markdown PR Telemetry report (`nvd diff` / derivation delta,
CachyOS cache-hit status, unfree package count, and preservation/AppArmor summary)."""

from __future__ import annotations

import argparse
import json
import subprocess
import sys
from pathlib import Path


def run_capture(cmd: list[str]) -> tuple[int, str]:
    proc = subprocess.run(cmd, capture_output=True, text=True)
    return proc.returncode, (proc.stdout or "") + (proc.stderr or "")


def main() -> int:
    parser = argparse.ArgumentParser(description="Generate nix-dots PR telemetry Markdown report")
    parser.add_argument("--audit-aevora", type=Path, help="Path to closure-audit JSON for aevora")
    parser.add_argument("--audit-zephyrus", type=Path, help="Path to closure-audit JSON for zephyrus")
    parser.add_argument("--base-path", help="Realized store path of base toplevel for nvd diff")
    parser.add_argument("--head-path", help="Realized store path of head toplevel for nvd diff")
    parser.add_argument("--out", type=Path, help="Output Markdown path (defaults to stdout)")
    args = parser.parse_args()

    lines = [
        "<!-- nix-dots-pr-telemetry -->",
        "## `nix-dots` Zero-VM Verification Telemetry",
        "",
        "| Host | Upstream Substituted | Custom Built (FOSS) | Custom Built (Unfree / Private) | CachyOS Kernel Cache |",
        "| :--- | :---: | :---: | :---: | :---: |",
    ]

    for host, path in [("aevora", args.audit_aevora), ("zephyrus", args.audit_zephyrus)]:
        if path and path.is_file():
            data = json.loads(path.read_text())
            k_status = "HIT" if data.get("kernel_cache_hit", True) else "**MISS**"
            lines.append(
                f"| `{host}` | {data['upstream_fetched_count']} | {data['custom_foss_count']} | "
                f"{data['custom_unfree_count']} | {k_status} |"
            )
        else:
            lines.append(f"| `{host}` | _not run_ | _not run_ | _not run_ | _n/a_ |")

    if args.base_path and args.head_path:
        rc, diff_out = run_capture(["nvd", "diff", args.base_path, args.head_path])
        lines.extend(["", "### Closure Package Diff (`nvd diff`)", "", "```text"])
        lines.append(diff_out.strip() if rc == 0 else f"nvd diff exited {rc}: {diff_out.strip()}")
        lines.append("```")

    body = "\n".join(lines) + "\n"
    if args.out:
        args.out.parent.mkdir(parents=True, exist_ok=True)
        args.out.write_text(body)
    else:
        sys.stdout.write(body)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
