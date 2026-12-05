#!/usr/bin/env python3
"""Pillar 6: Dual-Layer Air-Gapped Offline Seed Builder for nix-dots.
- Layer 1 (`--mode install`): Flake archive (all 40+ inputs) + signed zstd `file://` binary cache
  of target runtime closures + generated `install-offline.sh` helper.
- Layer 2 (`--mode dev-offline`): Adds every Fixed-Output Derivation (FOD) extracted from
  `nix derivation show -r` (NixFodExporter pattern) so you can edit `.nix` configs, run
  `nix flake check --offline`, and rebuild 100% air-gapped.
"""

from __future__ import annotations

import argparse
import json
import os
import subprocess
import sys
from pathlib import Path


def run(cmd: list[str], capture: bool = False) -> str:
    print(f"+ {' '.join(cmd)}", flush=True)
    if capture:
        proc = subprocess.run(cmd, stdout=subprocess.PIPE, text=True)
        if proc.returncode != 0:
            raise subprocess.CalledProcessError(proc.returncode, cmd, proc.stdout)
        return proc.stdout
    subprocess.run(cmd, check=True)
    return ""


def ensure_signing_key(dest: Path, key_file: Path | None) -> tuple[Path, str]:
    keys_dir = dest / "keys"
    keys_dir.mkdir(parents=True, exist_ok=True)
    priv = key_file if key_file else keys_dir / "nix-dots-local.sec"
    pub = keys_dir / "nix-dots-local.pub"

    if not priv.exists():
        secret = run(["nix", "key", "generate-secret", "--key-name", "nix-dots-local-1"], capture=True).strip()
        priv.write_text(secret + "\n")
        os.chmod(priv, 0o600)

    pub_text = subprocess.run(
        ["nix", "key", "convert-secret-to-public"],
        input=priv.read_text(),
        text=True,
        capture_output=True,
        check=True,
    ).stdout.strip()
    pub.write_text(pub_text + "\n")
    return priv, pub_text


def target_installables(repo: Path, target: str) -> list[str]:
    base = str(repo)
    mapping = {
        "aevora": [
            f"{base}#nixosConfigurations.aevora.config.system.build.toplevel",
            f"{base}#nixosConfigurations.aevora.config.system.build.diskoScript",
        ],
        "zephyrus": [
            f"{base}#nixosConfigurations.zephyrus.config.system.build.toplevel",
        ],
        "checks": [
            f"{base}#checks.x86_64-linux.contract-preservation",
            f"{base}#checks.x86_64-linux.contract-phase2-agenix",
            f"{base}#checks.x86_64-linux.contract-system-invariants",
            f"{base}#checks.x86_64-linux.eval-agent-home",
            f"{base}#checks.x86_64-linux.eval-apparmor",
            f"{base}#checks.x86_64-linux.eval-security-hardening",
            f"{base}#checks.x86_64-linux.eval-gaming",
            f"{base}#checks.x86_64-linux.apparmor-fast-parser",
            f"{base}#checks.x86_64-linux.hyprland-lua-runtime",
            f"{base}#checks.x86_64-linux.systemd-hardening-scores",
            f"{base}#checks.x86_64-linux.openssh-config",
            f"{base}#checks.x86_64-linux.chrony-config",
            f"{base}#checks.x86_64-linux.nftables-aevora",
            f"{base}#checks.x86_64-linux.nftables-zephyrus",
            f"{base}#checks.x86_64-linux.udev-verify",
            f"{base}#checks.x86_64-linux.disko-script-audit",
            f"{base}#checks.x86_64-linux.desktop-and-json-integrity",
            f"{base}#checks.x86_64-linux.shell-scripts",
            f"{base}#checks.x86_64-linux.nix-lint",
        ],
    }
    if target == "all":
        return mapping["aevora"] + mapping["zephyrus"] + mapping["checks"]
    if target not in mapping:
        raise SystemExit(f"Unknown target: {target}")
    return mapping[target]


def extract_fod_drvs(installables: list[str], offline_flags: list[str]) -> list[str]:
    """Extract every Fixed-Output Derivation `.drv` path via `nix derivation show -r`.
    Handles both Nix <=2.29 (`/nix/store/...drv` keys) and Nix 2.30+ v4 (bare basename keys).
    """
    raw = run(["nix", "derivation", "show", *offline_flags, "-r", *installables], capture=True)
    data = json.loads(raw)
    drvs = data.get("derivations", data)
    fod_drvs: set[str] = set()
    for drv_key, drv in drvs.items():
        if not isinstance(drv, dict):
            continue
        outputs = drv.get("outputs", {})
        is_fod = any(
            isinstance(meta, dict) and (meta.get("hash") or meta.get("hashAlgo"))
            for meta in outputs.values()
        )
        if is_fod:
            drv_path = drv_key if drv_key.startswith("/") else f"/nix/store/{drv_key}"
            fod_drvs.add(drv_path)
    return sorted(fod_drvs)


def main() -> int:
    parser = argparse.ArgumentParser(description="Build a signed air-gapped offline cache for nix-dots")
    parser.add_argument("--dest", required=True, type=Path, help="Destination directory (e.g. /mnt/nix-dots-cache)")
    parser.add_argument("--mode", choices=["install", "dev-offline"], default="install")
    parser.add_argument("--target", choices=["all", "aevora", "zephyrus", "checks"], default="all")
    parser.add_argument("--key-file", type=Path, help="Optional existing Nix signing private key")
    parser.add_argument(
        "--skip-cross-arch-archive",
        action="store_true",
        help="Archive only x86_64-linux evaluated inputs instead of downloading unused macOS/aarch64 flake inputs",
    )
    parser.add_argument("--offline", action="store_true", help="Run strictly offline using already-fetched local store paths")
    args = parser.parse_args()

    repo = Path(
        subprocess.run(["git", "rev-parse", "--show-toplevel"], capture_output=True, text=True).stdout.strip()
        or os.getcwd()
    ).resolve()
    dest = args.dest.resolve()
    store_dir = dest / "store"
    archive_dir = dest / "flake-archive"
    store_dir.mkdir(parents=True, exist_ok=True)
    archive_dir.mkdir(parents=True, exist_ok=True)

    priv_key, pub_key = ensure_signing_key(dest, args.key_file)
    installables = target_installables(repo, args.target)
    offline_flags = ["--offline"] if args.offline else []
    cache_uri = f"file://{store_dir}?secret-key={priv_key}&compression=zstd"
    archive_uri = f"file://{archive_dir}?secret-key={priv_key}&compression=zstd"

    if args.skip_cross_arch_archive or args.offline:
        print("=== [offline-seed / Layer 1] Copying evaluated x86_64-linux flake input trees ===")
        inputs_expr = (
            f'let f = builtins.getFlake "path:{repo}"; '
            'in builtins.filter (p: builtins.pathExists p) '
            '(map (i: i.outPath) (builtins.attrValues f.inputs))'
        )
        input_paths = json.loads(
            run(["nix", "eval", *offline_flags, "--impure", "--json", "--expr", inputs_expr], capture=True)
        )
        if input_paths:
            run(["nix", "copy", *offline_flags, "--no-check-sigs", "--to", archive_uri, *input_paths])
        (dest / "flake-archive.json").write_text(json.dumps({"inputs": input_paths}, indent=2) + "\n")
    else:
        print("=== [offline-seed / Layer 1] Archiving all 40+ flake inputs ===")
        archive_json = run(["nix", "flake", "archive", "--json", "--to", archive_uri, str(repo)], capture=True)
        (dest / "flake-archive.json").write_text(archive_json)

    print(f"=== [offline-seed / Layer 1] Building & signing {len(installables)} target(s) ===")
    out_paths = run(
        ["nix", "build", *offline_flags, "--no-link", "--print-out-paths", *installables],
        capture=True,
    ).splitlines()
    out_paths = [p.strip() for p in out_paths if p.strip()]

    run(["nix", "copy", *offline_flags, "--to", cache_uri, *out_paths])

    fod_count = 0
    if args.mode == "dev-offline":
        print("=== [offline-seed / Layer 2] Extracting & caching all Fixed-Output Derivations (FODs) ===")
        fod_drvs = extract_fod_drvs(installables, offline_flags)
        fod_count = len(fod_drvs)
        if fod_drvs:
            # Realise FOD `.drv` paths in batches (stays under argv limits) and copy their outputs
            realise_flags = ["--option", "substituters", ""] if args.offline else []
            batch_size = 100
            for i in range(0, len(fod_drvs), batch_size):
                batch = fod_drvs[i : i + batch_size]
                realised = run(["nix-store", *realise_flags, "--realise", *batch], capture=True).splitlines()
                realised = [p.strip() for p in realised if p.strip()]
                if realised:
                    run(["nix", "copy", *offline_flags, "--no-recursive", "--to", cache_uri, *realised])

    helper = dest / "use-offline-cache.sh"
    helper.write_text(
        f"""#!/usr/bin/env bash
# Source or run this helper on an air-gapped machine / NixOS Live ISO.
set -euo pipefail
CACHE_DIR="$(cd "$(dirname "${{BASH_SOURCE[0]}}")" && pwd)"
export NIX_CONFIG="
substituters = file://${{CACHE_DIR}}/store file://${{CACHE_DIR}}/flake-archive
trusted-public-keys = {pub_key}
"
exec "$@"
"""
    )
    os.chmod(helper, 0o755)

    manifest = {
        "mode": args.mode,
        "target": args.target,
        "public_key": pub_key,
        "copied_outputs": len(out_paths),
        "copied_fods": fod_count,
        "store_dir": str(store_dir),
        "flake_archive_dir": str(archive_dir),
    }
    (dest / "manifest.json").write_text(json.dumps(manifest, indent=2) + "\n")

    print("\n=== OFFLINE_SEED_OK ===")
    print(json.dumps(manifest, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
