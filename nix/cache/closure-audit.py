#!/usr/bin/env python3
"""Pillar 4: Closure Intelligence, Empty-Store Upstream-Delta Planner,
Unfree License Firewall & CachyOS Kernel Cache-Hit Guard for nix-dots."""

from __future__ import annotations

import argparse
import json
import os
import re
import subprocess
import sys
import tempfile
from pathlib import Path

DEFAULT_SUBSTITUTERS = [
    "https://cache.nixos.org?priority=35",
    "https://install.determinate.systems",
    "https://nix-community.cachix.org",
    "https://nixpkgs-unfree.cachix.org",
    "https://cache.numtide.com?priority=50",
    "https://cache.lantian.pub/lantian?priority=60",
    "https://hyprland.cachix.org",
    "https://noctalia.cachix.org",
]

DEFAULT_PUBLIC_KEYS = [
    "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY=",
    "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs=",
    "nixpkgs-unfree.cachix.org-1:hqvoInulhbV4nJ9yJOEr+4wxhDV4xq2d1DK7S6Nj6rs=",
    "cache.flakehub.com-3:hJuILl5sVK4iKm86JzgdXW12Y2Hwd5G07qKtHTOcDCM=",
    "niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g=",
    "lantian:WVGO7vsRMSEN+h7Lp7kv6SAmrkEXgUGbbXm7jMDjBuQ=",
    "hyprland.cachix.org-1:a7pgxzMz7+chwVL3/pzj6jIBMioiJM7ypFP8PwtkuGc=",
    "noctalia.cachix.org-1:pCOR47nnMEo5thcxNDtzWpOxNFQsBRglJzxWPp3dkU4=",
]

# Patterns for derivations whose outputs are unfree / non-distributable and must NEVER
# be pushed to any public binary cache (strictly private R2/niks3, FlakeHub, Harmonia, or USB).
UNFREE_DRV_PATTERNS = [
    re.compile(r"nvidia-(?:x11|open|settings|persistenced)", re.I),
    re.compile(r"\bsteam\b|steam-unwrapped|steam-fhsenv", re.I),
    re.compile(r"\bzoom(?:-us)?\b", re.I),
    re.compile(r"\bobsidian\b", re.I),
    re.compile(r"\bbrave(?:-origin)?\b", re.I),
    re.compile(r"antigravity", re.I),
    re.compile(r"\bvscode\b|visual-studio-code", re.I),
    re.compile(
        r"vscode-extension-.*(?:pylance|datawrangler|git-graph|ms-vscode-remote|remote-ssh|remote-containers|copilot|intellicode)",
        re.I,
    ),
    re.compile(r"\bhplip\b|hplip.*plugin", re.I),
    re.compile(r"onlyoffice", re.I),
    re.compile(r"ticktick", re.I),
    re.compile(r"unfree", re.I),
]

# Matches the CachyOS Linux kernel compilation itself (not NixOS's tiny
# aggregated module trees `-modules.drv` / `-modules-shrunk.drv` or `-config.drv`).
CACHYOS_KERNEL_RE = re.compile(
    r"/nix/store/[a-z0-9]{32}-linux-cachyos[^/\s]*(?<!-modules)(?<!-modules-shrunk)(?<!-config)\.drv$"
)


def resolve_host_kernel_drv(host: str) -> str:
    proc = subprocess.run(
        [
            "nix",
            "eval",
            "--no-write-lock-file",
            "--raw",
            f".#nixosConfigurations.{host}.config.boot.kernelPackages.kernel.drvPath",
        ],
        capture_output=True,
        text=True,
    )
    if proc.returncode != 0:
        sys.stderr.write(
            f"ERROR: failed to resolve kernel drvPath for host '{host}':\n{proc.stderr}\n"
        )
        raise SystemExit(proc.returncode or 1)
    drv = proc.stdout.strip()
    if not (drv.startswith("/nix/store/") and drv.endswith(".drv")):
        sys.stderr.write(
            f"ERROR: unexpected kernel drvPath for host '{host}': {drv!r}\n"
        )
        raise SystemExit(1)
    return drv


def run_dry_plan(installable: str, empty_store: bool) -> tuple[list[str], list[str], str]:
    cmd = [
        "nix",
        "build",
        "--dry-run",
        "--no-link",
        "--no-write-lock-file",
        "--option",
        "substituters",
        " ".join(DEFAULT_SUBSTITUTERS),
        "--option",
        "trusted-public-keys",
        " ".join(DEFAULT_PUBLIC_KEYS),
    ]
    tmp_ctx = tempfile.TemporaryDirectory(prefix="nixdots-empty-plan-") if empty_store else None
    try:
        if tmp_ctx is not None:
            cmd.extend(["--store", tmp_ctx.name])
        cmd.append(installable)
        proc = subprocess.run(cmd, capture_output=True, text=True)
    finally:
        if tmp_ctx is not None:
            tmp_ctx.cleanup()

    combined = (proc.stdout or "") + "\n" + (proc.stderr or "")
    if proc.returncode != 0:
        sys.stderr.write(combined)
        raise SystemExit(proc.returncode)

    will_build: list[str] = []
    will_fetch: list[str] = []
    section = None
    for raw_line in combined.splitlines():
        line = raw_line.strip()
        if line.startswith("these ") and "will be built:" in line:
            section = "build"
            continue
        if line.startswith("this derivation will be built:"):
            section = "build"
            continue
        if line.startswith("these ") and "will be fetched" in line:
            section = "fetch"
            continue
        if line.startswith("this path will be fetched"):
            section = "fetch"
            continue
        if not line.startswith("/nix/store/"):
            if line and not line.startswith("("):
                section = None
            continue
        if section == "build":
            will_build.append(line.split()[0])
        elif section == "fetch":
            will_fetch.append(line.split()[0])

    return sorted(set(will_build)), sorted(set(will_fetch)), combined


def is_unfree_drv(drv_path: str) -> bool:
    name = os.path.basename(drv_path)
    return any(pat.search(name) for pat in UNFREE_DRV_PATTERNS)


def main() -> int:
    parser = argparse.ArgumentParser(
        description="nix-dots Closure Intelligence, Unfree License Firewall & CachyOS Guard"
    )
    parser.add_argument(
        "target",
        nargs="?",
        default="aevora",
        help="Host name (aevora|zephyrus) or full flake installable (default: aevora)",
    )
    parser.add_argument(
        "--empty-store",
        action="store_true",
        help="Run dry-run against an empty throwaway store to compute exact upstream-delta.",
    )
    parser.add_argument(
        "--fail-on-kernel-miss",
        action="store_true",
        help="Fail fast if linux-cachyos kernel itself would compile instead of substituting.",
    )
    parser.add_argument(
        "--partition-out",
        type=Path,
        help="Write JSON partition manifest (custom_foss, custom_unfree, upstream_fetched, kernel_misses).",
    )
    args = parser.parse_args()

    if "#" in args.target:
        installable = args.target
    else:
        installable = f".#nixosConfigurations.{args.target}.config.system.build.toplevel"

    print(f"=== [closure-audit] Planning {installable} (empty_store={args.empty_store}) ===")
    will_build, will_fetch, _ = run_dry_plan(installable, args.empty_store)

    custom_unfree = [d for d in will_build if is_unfree_drv(d)]
    custom_foss = [d for d in will_build if d not in custom_unfree]
    expected_kernel_drv = None if "#" in args.target else resolve_host_kernel_drv(args.target)
    kernel_misses = sorted(
        {
            d
            for d in will_build
            if (expected_kernel_drv is not None and d == expected_kernel_drv)
            or CACHYOS_KERNEL_RE.search(d)
        }
    )

    report = {
        "installable": installable,
        "empty_store": args.empty_store,
        "expected_kernel_drv": expected_kernel_drv,
        "upstream_fetched_count": len(will_fetch),
        "will_build_count": len(will_build),
        "custom_foss_count": len(custom_foss),
        "custom_unfree_count": len(custom_unfree),
        "kernel_cache_hit": len(kernel_misses) == 0,
        "kernel_misses": kernel_misses,
        "custom_foss": custom_foss,
        "custom_unfree": custom_unfree,
    }

    print(f"  Upstream paths substituted : {report['upstream_fetched_count']}")
    print(f"  Local/CI derivations built : {report['will_build_count']}")
    print(f"    - CUSTOM_FOSS            : {report['custom_foss_count']}")
    print(f"    - CUSTOM_UNFREE (private): {report['custom_unfree_count']}")
    print(f"  CachyOS kernel cache hit   : {'YES' if report['kernel_cache_hit'] else 'NO (MISS!)'}")

    if args.partition_out:
        args.partition_out.parent.mkdir(parents=True, exist_ok=True)
        args.partition_out.write_text(json.dumps(report, indent=2) + "\n")
        print(f"  Wrote partition manifest   : {args.partition_out}")

    if args.fail_on_kernel_miss and kernel_misses:
        print("\nERROR: CachyOS kernel cache MISS on cache.lantian.pub/lantian!", file=sys.stderr)
        for km in kernel_misses:
            print(f"  would compile: {km}", file=sys.stderr)
        print(
            "Aborting fast instead of burning hours compiling the kernel. "
            "Wait for lantian cache propagation or re-run with fail_on_kernel_miss=false.",
            file=sys.stderr,
        )
        return 3

    print("CLOSURE_AUDIT_OK")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
