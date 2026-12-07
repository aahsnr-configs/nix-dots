#!/usr/bin/env python3
"""Audit, update, and safely retire upstream-tracked packages under pkgs/by-name/.

Reads per-package `passthru.upstream` metadata via a single pure `nix eval`
against `.#lib.upstreamMeta.<system>`, supports declarative HTTP version feeds
(`url-text`, `http-redirect`), delegates source/dependency hash prefetching to
`nix-update`, batch-builds updated packages with per-package rollback on
failure, and optionally prunes retired `bridge` overrides once `nixpkgs >= local`.
"""

from __future__ import annotations

import argparse
import json
import os
import re
import shutil
import subprocess
import sys
import urllib.error
import urllib.request
from pathlib import Path
from typing import Any

DEFAULT_SYSTEM = "x86_64-linux"
USER_AGENT = "nix-dots-upstream-updater/2.0"


class _NoRedirectHandler(urllib.request.HTTPRedirectHandler):
    """Capture HTTP 3xx responses without following Location automatically."""

    def redirect_request(self, req, fp, code, msg, headers, newurl):  # noqa: ANN001, D401
        return None


def run(
    cmd: list[str],
    cwd: Path,
    *,
    env: dict[str, str] | None = None,
    check: bool = True,
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        cwd=str(cwd),
        env=env,
        text=True,
        capture_output=True,
        check=check,
    )


def find_repo_root() -> Path:
    res = run(["git", "rev-parse", "--show-toplevel"], cwd=Path.cwd())
    return Path(res.stdout.strip())


def eval_upstream_meta(repo_root: Path, system: str) -> dict[str, dict[str, Any]]:
    """Evaluate all package metadata under pkgs/by-name/ in one pure Nix call."""
    res = run(
        [
            "nix",
            "eval",
            "--no-write-lock-file",
            "--json",
            f".#lib.upstreamMeta.{system}",
        ],
        cwd=repo_root,
        check=True,
    )
    data = json.loads(res.stdout)
    if not isinstance(data, dict):
        raise RuntimeError(f"Expected JSON object from upstreamMeta, got {type(data).__name__}")
    return dict(sorted(data.items()))


def extract_version_from_text(
    text: str,
    *,
    regex: str | None = None,
    strip_prefix: str | None = None,
) -> str:
    """Extract a clean version string from raw HTTP text or a redirect Location."""
    if regex:
        match = re.search(regex, text)
        if not match:
            raise ValueError(f"Regex {regex!r} did not match response")
        version = match.group(1) if match.lastindex else match.group(0)
    else:
        lines = [line.strip() for line in text.splitlines() if line.strip()]
        if not lines:
            raise ValueError("Empty response body when resolving upstream version")
        version = lines[0]

    version = version.strip()
    if strip_prefix and version.startswith(strip_prefix):
        version = version[len(strip_prefix) :]
    if not version or any(ch.isspace() for ch in version):
        raise ValueError(f"Invalid resolved version string: {version!r}")
    return version


def fetch_url_text(url: str, timeout: int = 30) -> str:
    req = urllib.request.Request(url, headers={"User-Agent": USER_AGENT})
    with urllib.request.urlopen(req, timeout=timeout) as resp:
        if resp.status != 200:
            raise RuntimeError(f"HTTP {resp.status} for {url}")
        return resp.read().decode("utf-8", errors="replace")


def fetch_redirect_location(url: str, timeout: int = 30) -> str:
    opener = urllib.request.build_opener(_NoRedirectHandler())
    for method in ("HEAD", "GET"):
        req = urllib.request.Request(url, headers={"User-Agent": USER_AGENT}, method=method)
        try:
            with opener.open(req, timeout=timeout) as resp:
                location = resp.headers.get("Location")
                if location:
                    return location
                raise RuntimeError(f"Expected redirect from {url}, got HTTP {resp.status}")
        except urllib.error.HTTPError as err:
            if err.code in (301, 302, 303, 307, 308):
                location = err.headers.get("Location")
                if location:
                    return location
            if method == "HEAD" and err.code == 405:
                continue
            raise RuntimeError(f"HTTP {err.code} fetching redirect for {url}") from err
    raise RuntimeError(f"Could not resolve redirect Location for {url}")


def resolve_declared_version(updater: dict[str, Any]) -> str | None:
    """Resolve explicit version for declarative HTTP feeds, or None for nix-update/script."""
    kind = updater.get("type", "nix-update")
    if kind == "url-text":
        url = updater.get("url")
        if not url:
            raise ValueError("updater.type = 'url-text' requires updater.url")
        body = fetch_url_text(url)
        return extract_version_from_text(
            body,
            regex=updater.get("regex"),
            strip_prefix=updater.get("stripPrefix"),
        )
    if kind == "http-redirect":
        url = updater.get("url")
        regex = updater.get("regex")
        if not url or not regex:
            raise ValueError("updater.type = 'http-redirect' requires updater.url and updater.regex")
        location = fetch_redirect_location(url)
        return extract_version_from_text(
            location,
            regex=regex,
            strip_prefix=updater.get("stripPrefix"),
        )
    return None


def status_note(meta: dict[str, Any]) -> str:
    policy = meta.get("policy", "bridge")
    effective = meta.get("effectiveSource", "local")
    in_nixpkgs = bool(meta.get("inNixpkgs", False))
    retirable = bool(meta.get("retirable", False))
    updater_type = (meta.get("updater") or {}).get("type", "nix-update")

    notes: list[str] = []
    if retirable:
        notes.append("retirable (nixpkgs >= local)")
    elif policy == "track" and effective == "nixpkgs":
        notes.append("cached via nixpkgs (nixpkgs >= local)")
    elif policy == "standalone" and in_nixpkgs:
        notes.append("now in nixpkgs")
    elif meta.get("forceOverride"):
        notes.append("forceOverride")
    if updater_type == "manual":
        notes.append("manual")
    return "; ".join(notes) if notes else "active"


def render_status_table(meta_map: dict[str, dict[str, Any]]) -> str:
    if not meta_map:
        return "_No packages found under `pkgs/by-name/`._"
    rows = [
        "| Package | Policy | Local | Nixpkgs | Effective | Notes |",
        "| :--- | :--- | :--- | :--- | :--- | :--- |",
    ]
    for name, meta in sorted(meta_map.items()):
        local_v = meta.get("localVersion") or "-"
        nix_v = meta.get("nixpkgsVersion") or "-"
        policy = meta.get("policy") or "-"
        effective = meta.get("effectiveSource") or "-"
        rows.append(
            f"| `{name}` | `{policy}` | `{local_v}` | `{nix_v}` | `{effective}` | {status_note(meta)} |"
        )
    return "\n".join(rows)


def snapshot_package_dir(pkg_dir: Path) -> dict[Path, bytes]:
    """Snapshot every regular file under pkg_dir for deterministic multi-file rollback."""
    snapshot: dict[Path, bytes] = {}
    if not pkg_dir.is_dir():
        return snapshot
    for path in sorted(pkg_dir.rglob("*")):
        if path.is_file() and not path.is_symlink():
            snapshot[path] = path.read_bytes()
    return snapshot


def restore_package_dir(pkg_dir: Path, snapshot: dict[Path, bytes]) -> None:
    """Restore pkg_dir to its exact pre-update file state (removing newly created files)."""
    if pkg_dir.is_dir():
        for path in sorted(pkg_dir.rglob("*"), reverse=True):
            if path.is_file() or path.is_symlink():
                if path not in snapshot:
                    path.unlink()
            elif path.is_dir():
                try:
                    path.rmdir()
                except OSError:
                    pass
    for path, content in snapshot.items():
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(content)


def dir_changed(pkg_dir: Path, snapshot: dict[Path, bytes]) -> bool:
    return snapshot_package_dir(pkg_dir) != snapshot


def remove_package_dir(repo_root: Path, pkg_dir: Path) -> None:
    rel = pkg_dir.relative_to(repo_root)
    res = run(["git", "rm", "-rf", "--", str(rel)], cwd=repo_root, check=False)
    if res.returncode != 0 and pkg_dir.exists():
        shutil.rmtree(pkg_dir)


def build_packages(repo_root: Path, system: str, pkgs: list[str], env: dict[str, str]) -> subprocess.CompletedProcess[str]:
    targets = [f".#packages.{system}.{pkg}" for pkg in pkgs]
    return run(
        ["nix", "build", "--no-link", "--no-write-lock-file", *targets],
        cwd=repo_root,
        env=env,
        check=False,
    )


def short_error(proc: subprocess.CompletedProcess[str]) -> str:
    lines = (proc.stderr or proc.stdout).strip().splitlines()
    return lines[-1] if lines else f"exit code {proc.returncode}"


def render_summary(
    *,
    updated: list[tuple[str, str, str]],
    retired: list[tuple[str, str, str]],
    retirable: list[tuple[str, str, str]],
    unchanged: list[tuple[str, str]],
    manual: list[tuple[str, str]],
    failed: list[tuple[str, str]],
    final_meta: dict[str, dict[str, Any]],
) -> str:
    lines: list[str] = []
    if updated:
        lines.append("### Updated Packages")
        for pkg, old_v, new_v in updated:
            lines.append(f"- `{pkg}`: `{old_v}` -> `{new_v}`")
        lines.append("")
    if retired:
        lines.append("### Retired Bridge Overrides (Removed)")
        for pkg, local_v, nix_v in retired:
            lines.append(f"- `{pkg}`: local `{local_v}` superseded by nixpkgs `{nix_v}`")
        lines.append("")
    if retirable:
        lines.append("### Retirable Bridge Overrides (Run with `--prune-retired` to Remove)")
        for pkg, local_v, nix_v in retirable:
            lines.append(f"- `{pkg}`: local `{local_v}` superseded by nixpkgs `{nix_v}`")
        lines.append("")
    if unchanged:
        lines.append("### Already Up-to-Date")
        for pkg, v in unchanged:
            lines.append(f"- `{pkg}`: `{v}`")
        lines.append("")
    if manual:
        lines.append("### Skipped (Manual Policy)")
        for pkg, v in manual:
            lines.append(f"- `{pkg}`: `{v}`")
        lines.append("")
    if failed:
        lines.append("### Failed Updates (Reverted)")
        for pkg, err in failed:
            lines.append(f"- `{pkg}`: `{err}`")
        lines.append("")

    lines.append("### Current Override Status")
    lines.append(render_status_table(final_meta))
    lines.append("")
    return "\n".join(lines).strip() + "\n"


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Audit, update, and retire upstream-tracked packages under pkgs/by-name/."
    )
    parser.add_argument(
        "packages",
        nargs="*",
        help="Specific package names to target (defaults to all packages under pkgs/by-name/)",
    )
    parser.add_argument(
        "--status",
        action="store_true",
        help="Print current local vs nixpkgs override status table (offline, no writes)",
    )
    parser.add_argument(
        "--check",
        action="store_true",
        help="Dry-run: inspect retirable bridges and declarative HTTP feeds without modifying files",
    )
    parser.add_argument(
        "--prune-retired",
        action="store_true",
        help="Remove pkgs/by-name/<name>/ for policy='bridge' packages where nixpkgs >= local",
    )
    parser.add_argument(
        "--no-build",
        action="store_true",
        help="Skip batched nix build verification after updating",
    )
    parser.add_argument(
        "--strict",
        action="store_true",
        help="Exit non-zero if any targeted package fails to update or build",
    )
    parser.add_argument(
        "--system",
        default=DEFAULT_SYSTEM,
        help=f"Nix system attribute to evaluate/build (default: {DEFAULT_SYSTEM})",
    )
    parser.add_argument(
        "--summary-file",
        type=Path,
        default=None,
        help="Optional Markdown file path to write the update summary to",
    )
    args = parser.parse_args(argv)

    repo_root = find_repo_root()
    meta_map = eval_upstream_meta(repo_root, args.system)
    available = sorted(meta_map.keys())
    targets = args.packages if args.packages else available

    unknown = [p for p in targets if p not in meta_map]
    if unknown:
        print(
            f"Error: unknown package(s) not found under pkgs/by-name/: {', '.join(unknown)}",
            file=sys.stderr,
        )
        return 1

    if args.status:
        filtered = {k: meta_map[k] for k in targets}
        print(render_status_table(filtered))
        return 0

    if not targets:
        print("No packages found under pkgs/by-name/. Nothing to update.")
        if args.summary_file:
            args.summary_file.write_text("_No packages found under `pkgs/by-name/`._\n", encoding="utf-8")
        return 0

    if args.check:
        for pkg in targets:
            meta = meta_map[pkg]
            local_v = meta.get("localVersion") or "unknown"
            nix_v = meta.get("nixpkgsVersion") or "-"
            updater = meta.get("updater") or {"type": "nix-update"}
            kind = updater.get("type", "nix-update")
            if meta.get("retirable"):
                print(f"[RETIRABLE] {pkg}: local {local_v} <= nixpkgs {nix_v} (policy=bridge)")
                continue
            if kind == "manual":
                print(f"[MANUAL]    {pkg}: {local_v}")
                continue
            if kind in ("url-text", "http-redirect"):
                try:
                    latest = resolve_declared_version(updater)
                except Exception as exc:  # noqa: BLE001
                    print(f"[ERROR]     {pkg}: {exc}", file=sys.stderr)
                    continue
                if latest and latest != local_v:
                    print(f"[UPDATE]    {pkg}: {local_v} -> {latest} (nixpkgs: {nix_v})")
                else:
                    print(f"[UP-TO-DATE] {pkg}: {local_v} (nixpkgs: {nix_v})")
            else:
                print(f"[DEFERRED]  {pkg}: {local_v} (updater={kind}; run without --check to query upstream)")
        return 0

    env = os.environ.copy()
    env["NIXPKGS_ALLOW_UNFREE"] = "1"

    candidates: dict[str, tuple[str, Path, dict[Path, bytes]]] = {}
    retired: list[tuple[str, str, str]] = []
    retirable: list[tuple[str, str, str]] = []
    unchanged: list[tuple[str, str]] = []
    manual: list[tuple[str, str]] = []
    failed: list[tuple[str, str]] = []

    for pkg in targets:
        meta = meta_map[pkg]
        old_version = meta.get("localVersion") or "unknown"
        nix_version = meta.get("nixpkgsVersion") or "unknown"
        updater = meta.get("updater") or {"type": "nix-update"}
        kind = updater.get("type", "nix-update")
        rel_file = meta.get("file") or f"pkgs/by-name/{pkg}/package.nix"
        pkg_dir = (repo_root / rel_file).parent

        if meta.get("retirable"):
            if args.prune_retired:
                print(f"==> Retiring bridge override {pkg} (local {old_version} <= nixpkgs {nix_version})...")
                remove_package_dir(repo_root, pkg_dir)
                retired.append((pkg, old_version, nix_version))
            else:
                print(
                    f"==> Skipping retirable bridge {pkg} (local {old_version} <= nixpkgs {nix_version}; pass --prune-retired to remove)"
                )
                retirable.append((pkg, old_version, nix_version))
            continue

        if kind == "manual":
            print(f"==> Skipping {pkg} ({old_version}; updater=manual)")
            manual.append((pkg, old_version))
            continue

        print(f"==> Updating {pkg} (current: {old_version}, nixpkgs: {nix_version}, updater: {kind})...")

        resolved_version: str | None = None
        if kind in ("url-text", "http-redirect"):
            try:
                resolved_version = resolve_declared_version(updater)
            except Exception as exc:  # noqa: BLE001
                err_msg = str(exc)
                print(f"    FAILED: {pkg}: {err_msg}", file=sys.stderr)
                failed.append((pkg, err_msg))
                continue
            if resolved_version == old_version:
                print(f"    UP-TO-DATE: {pkg} ({old_version})")
                unchanged.append((pkg, old_version))
                continue

        extra_args = [str(a) for a in (updater.get("extraArgs") or [])]
        cmd = [
            "nix-update",
            "--flake",
            pkg,
            "--override-filename",
            rel_file,
        ]
        if resolved_version is not None:
            cmd.extend(["--version", resolved_version])
        elif kind == "update-script":
            cmd.append("--use-update-script")
        cmd.extend(extra_args)

        snapshot = snapshot_package_dir(pkg_dir)
        res = run(cmd, cwd=repo_root, env=env, check=False)
        if res.returncode != 0:
            restore_package_dir(pkg_dir, snapshot)
            err_msg = short_error(res)
            print(f"    FAILED: {pkg}: {err_msg}", file=sys.stderr)
            failed.append((pkg, err_msg))
            continue

        if dir_changed(pkg_dir, snapshot):
            candidates[pkg] = (old_version, pkg_dir, snapshot)
        else:
            print(f"    UP-TO-DATE: {pkg} ({old_version})")
            unchanged.append((pkg, old_version))

    # Verify all updated packages in a single parallel nix build, bisecting only on failure.
    verified_pkgs: list[str] = list(candidates.keys())
    if verified_pkgs and not args.no_build:
        print(f"==> Building {len(verified_pkgs)} updated package(s): {', '.join(verified_pkgs)}...")
        batch = build_packages(repo_root, args.system, verified_pkgs, env)
        if batch.returncode != 0:
            if len(verified_pkgs) == 1:
                pkg = verified_pkgs[0]
                _, pkg_dir, snapshot = candidates[pkg]
                restore_package_dir(pkg_dir, snapshot)
                err_msg = short_error(batch)
                print(f"    BUILD FAILED (reverted): {pkg}: {err_msg}", file=sys.stderr)
                failed.append((pkg, f"build failed: {err_msg}"))
                verified_pkgs = []
            else:
                print("    Batch build failed; bisecting updated packages individually...", file=sys.stderr)
                surviving: list[str] = []
                for pkg in verified_pkgs:
                    single = build_packages(repo_root, args.system, [pkg], env)
                    if single.returncode == 0:
                        surviving.append(pkg)
                    else:
                        _, pkg_dir, snapshot = candidates[pkg]
                        restore_package_dir(pkg_dir, snapshot)
                        err_msg = short_error(single)
                        print(f"    BUILD FAILED (reverted): {pkg}: {err_msg}", file=sys.stderr)
                        failed.append((pkg, f"build failed: {err_msg}"))
                verified_pkgs = surviving

    final_meta = eval_upstream_meta(repo_root, args.system)
    updated: list[tuple[str, str, str]] = []
    for pkg in verified_pkgs:
        old_v = candidates[pkg][0]
        new_v = (final_meta.get(pkg) or {}).get("localVersion") or "unknown"
        print(f"    UPDATED: {pkg}: {old_v} -> {new_v}")
        updated.append((pkg, old_v, new_v))

    summary = render_summary(
        updated=updated,
        retired=retired,
        retirable=retirable,
        unchanged=unchanged,
        manual=manual,
        failed=failed,
        final_meta=final_meta,
    )
    if args.summary_file:
        args.summary_file.write_text(summary, encoding="utf-8")

    if failed and (args.strict or (not updated and not retired and not unchanged and not manual and not retirable)):
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
