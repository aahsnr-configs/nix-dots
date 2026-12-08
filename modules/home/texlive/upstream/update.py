#!/usr/bin/env python3
"""Update modules/home/texlive/upstream/lock.json from upstream CTAN tlnet.

Downloads upstream texlive.tlpdb.xz, resolves the packages and collections
declared in manifest.nix (plus transitive pure-TeX dependencies), extracts
exact upstream revisions and SHA-512 container checksums directly from tlpdb,
and writes a deterministic lock.json for pure Nix builds via builder.nix.
"""

from __future__ import annotations

import argparse
from collections import deque
from datetime import datetime, timedelta, timezone
import json
import lzma
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
import urllib.error
import urllib.request

CTAN_TLNET = "https://mirror.ctan.org/systems/texlive/tlnet"
ARCHIVE_BASE = "https://texlive.info/tlnet-archive"
NIX_CMD = ["nix", "--extra-experimental-features", "nix-command flakes"]
USER_AGENT = "nix-dots-texlive-updater/1.0"

MAP_DIRECTIVES = {
    "addMap": "Map",
    "addMixedMap": "MixedMap",
    "addKanjiMap": "KanjiMap",
}


def find_upstream_dir() -> Path:
    """Resolve the writable modules/home/texlive/upstream directory in the repo.

    Works both when invoked directly (`python3 .../update.py`) and when run
    from the read-only Nix store via `nix run .#update-texlive-packages`.
    """
    try:
        top = subprocess.check_output(
            ["git", "rev-parse", "--show-toplevel"],
            text=True,
            stderr=subprocess.DEVNULL,
        ).strip()
        candidate = Path(top) / "modules/home/texlive/upstream"
        if candidate.is_dir():
            return candidate
    except (subprocess.CalledProcessError, FileNotFoundError):
        pass

    cwd_candidate = Path.cwd() / "modules/home/texlive/upstream"
    if cwd_candidate.is_dir():
        return cwd_candidate

    return Path(__file__).resolve().parent


def eval_manifest(manifest_path: Path) -> dict:
    cmd = [*NIX_CMD, "eval", "--json", "--file", str(manifest_path)]
    out = subprocess.check_output(cmd, text=True)
    return json.loads(out)


def probe_archive_url(start_date: datetime) -> tuple[str, str, bool]:
    """Find the most recent published texlive.info/tlnet-archive snapshot (today or prior days)."""
    xz_magic = b"\xfd7zXZ\x00"
    for delta in range(0, 5):
        day = start_date - timedelta(days=delta)
        url = f"{ARCHIVE_BASE}/{day:%Y}/{day:%m}/{day:%d}/tlnet"
        probe = f"{url}/tlpkg/texlive.tlpdb.xz"
        try:
            req = urllib.request.Request(
                probe,
                headers={"User-Agent": USER_AGENT, "Range": "bytes=0-5"},
            )
            with urllib.request.urlopen(req, timeout=15) as resp:
                if resp.read(6) == xz_magic:
                    return url, day.strftime("%Y-%m-%d"), True
        except Exception:  # noqa: BLE001
            continue
    fallback_day = start_date - timedelta(days=1)
    return (
        f"{ARCHIVE_BASE}/{fallback_day:%Y}/{fallback_day:%m}/{fallback_day:%d}/tlnet",
        fallback_day.strftime("%Y-%m-%d"),
        False,
    )


def download_tlpdb(archive_date: str | None) -> tuple[str, str, str]:
    """Download and decompress texlive.tlpdb.xz. Returns (text, archive_url, date_str).

    Prefers the verified immutable tlnet-archive snapshot (matching Nixpkgs) so
    every revision written to lock.json is guaranteed to exist on `mirrors.archive`
    even after live CTAN moves on to newer revisions.
    """
    if archive_date:
        y, m, d = archive_date.split("-")
        archive_url = f"{ARCHIVE_BASE}/{y}/{m}/{d}/tlnet"
        urls = [f"{archive_url}/tlpkg/texlive.tlpdb.xz"]
        date_str = archive_date
    else:
        now = datetime.now(timezone.utc)
        archive_url, date_str, verified = probe_archive_url(now)
        if verified:
            urls = [
                f"{archive_url}/tlpkg/texlive.tlpdb.xz",
                f"{CTAN_TLNET}/tlpkg/texlive.tlpdb.xz",
                "https://ctan.math.illinois.edu/systems/texlive/tlnet/tlpkg/texlive.tlpdb.xz",
            ]
        else:
            print(
                "  warning: could not verify a recent texlive.info/tlnet-archive snapshot; falling back to live CTAN",
                file=sys.stderr,
            )
            urls = [
                f"{CTAN_TLNET}/tlpkg/texlive.tlpdb.xz",
                "https://ctan.math.illinois.edu/systems/texlive/tlnet/tlpkg/texlive.tlpdb.xz",
                f"{archive_url}/tlpkg/texlive.tlpdb.xz",
            ]

    last_err: Exception | None = None
    for idx, url in enumerate(urls):
        print(f"Fetching {url} ...", file=sys.stderr)
        try:
            req = urllib.request.Request(url, headers={"User-Agent": USER_AGENT})
            with urllib.request.urlopen(req, timeout=120) as resp:
                raw = resp.read()
            text = lzma.decompress(raw).decode("utf-8", errors="replace")
            if not archive_date and idx > 0 and url != f"{archive_url}/tlpkg/texlive.tlpdb.xz":
                print(
                    "  warning: tlpdb came from live CTAN; revisions updated today may not yet be mirrored in lock.mirrors.archive",
                    file=sys.stderr,
                )
            return text, archive_url, date_str
        except Exception as exc:  # noqa: BLE001
            last_err = exc
            print(f"  warning: failed ({exc})", file=sys.stderr)
    raise RuntimeError(f"Could not download texlive.tlpdb.xz: {last_err}")


def clean_version(raw: str | None, revision: int) -> str:
    if not raw:
        return str(revision)
    cleaned = re.sub(r"[ /~]", "-", raw.strip())
    cleaned = re.sub(r"[^A-Za-z0-9._+-]", "", cleaned)
    cleaned = cleaned.strip("-.")
    return cleaned or str(revision)


def parse_tlpdb(text: str) -> dict[str, dict]:
    """Parse texlive.tlpdb into a dict keyed by package name."""
    records: dict[str, dict] = {}
    for block in text.split("\n\n"):
        block = block.strip()
        if not block:
            continue
        rec: dict = {
            "deps": [],
            "fontMaps": [],
            "hasRunfiles": False,
            "hasBinfiles": False,
            "sha512": None,
            "revision": None,
            "shortdesc": "",
            "catalogue_version": None,
            "category": "",
        }
        name: str | None = None
        for line in block.splitlines():
            if line.startswith("name "):
                name = line[5:].strip()
            elif line.startswith("category "):
                rec["category"] = line[9:].strip()
            elif line.startswith("revision "):
                try:
                    rec["revision"] = int(line[9:].strip())
                except ValueError:
                    pass
            elif line.startswith("shortdesc "):
                rec["shortdesc"] = line[10:].strip()
            elif line.startswith("containerchecksum "):
                rec["sha512"] = line[18:].strip()
            elif line.startswith("catalogue-version "):
                rec["catalogue_version"] = line[18:].strip()
            elif line.startswith("runfiles"):
                rec["hasRunfiles"] = True
            elif line.startswith("binfiles"):
                rec["hasBinfiles"] = True
            elif line.startswith("depend "):
                dep = line[7:].strip()
                if dep.endswith(".ARCH"):
                    rec["hasBinfiles"] = True
                    continue
                if dep.startswith("!") or "." in dep or "/" in dep or dep.startswith("setting_"):
                    continue
                rec["deps"].append(dep)
            elif line.startswith("execute "):
                parts = line[8:].strip().split()
                if len(parts) >= 2 and parts[0] in MAP_DIRECTIVES:
                    rec["fontMaps"].append(f"{MAP_DIRECTIVES[parts[0]]} {parts[1]}")
        if name and "." not in name and not name.startswith("00texlive"):
            records[name] = rec
    return records


def resolve_packages(
    records: dict[str, dict],
    requested: list[str],
    skip_upstream: set[str],
    script_packages: set[str],
) -> dict[str, dict]:
    """Resolve requested packages/collections + transitive pure-TeX dependencies."""
    locked: dict[str, dict] = {}
    visited: set[str] = set()
    requested_set = set(requested)
    queue: deque[str] = deque(requested)

    while queue:
        pkg = queue.popleft()
        if pkg in visited:
            continue
        if pkg in skip_upstream:
            if pkg in requested_set:
                print(
                    f"  warning: '{pkg}' is listed in both packages and skipUpstream; keeping on Nixpkgs",
                    file=sys.stderr,
                )
            continue
        visited.add(pkg)

        rec = records.get(pkg)
        if rec is None:
            print(f"  warning: package '{pkg}' not found in texlive.tlpdb; skipping", file=sys.stderr)
            continue

        # Queue transitive dependencies regardless of whether this entry is skipped or a collection.
        for dep in rec["deps"]:
            if dep not in visited and dep not in skip_upstream:
                queue.append(dep)

        if rec["category"] in {"Collection", "Scheme"}:
            continue
        if not rec["hasRunfiles"] or not rec["sha512"] or rec["revision"] is None:
            continue
        if rec["hasBinfiles"] and pkg not in script_packages:
            print(
                f"  info: keeping '{pkg}' on Nixpkgs (ships CLI binaries; add to scriptPackages + overrides.nix to wrap upstream)",
                file=sys.stderr,
            )
            continue

        locked[pkg] = {
            "revision": rec["revision"],
            "version": clean_version(rec["catalogue_version"], rec["revision"]),
            "sha512": rec["sha512"],
            "shortdesc": rec["shortdesc"],
            "deps": sorted(set(rec["deps"])),
            "fontMaps": sorted(set(rec["fontMaps"])),
        }

    return dict(sorted(locked.items()))


def _resolve_git_rev(url: str, ref: str) -> str:
    rev_out = subprocess.check_output(["git", "ls-remote", url, ref], text=True).strip()
    if not rev_out:
        raise RuntimeError(f"git ls-remote returned no commit for {url} ({ref})")
    return rev_out.splitlines()[0].split()[0]


def prefetch_custom_sources(
    custom_sources: dict[str, dict],
    existing_custom: dict[str, dict] | None = None,
) -> dict[str, dict]:
    """Lock optional GitHub/Git customSources with Nix-verified SRI hashes."""
    existing_custom = existing_custom or {}
    locked: dict[str, dict] = {}
    today = datetime.now(timezone.utc).strftime("%Y%m%d")

    for name, spec in sorted(custom_sources.items()):
        fetcher = spec.get("fetcher", "github")
        prev = existing_custom.get(name, {})

        if fetcher == "github":
            owner = spec["owner"]
            repo = spec["repo"]
            url = f"https://github.com/{owner}/{repo}.git"
            rev = spec.get("rev") or _resolve_git_rev(url, spec.get("ref", "HEAD"))
            if (
                prev.get("fetcher") == "github"
                and prev.get("owner") == owner
                and prev.get("repo") == repo
                and prev.get("rev") == rev
                and prev.get("hash")
            ):
                sri_hash = prev["hash"]
                date_val = prev.get("date", today)
            else:
                tar_url = f"https://github.com/{owner}/{repo}/archive/{rev}.tar.gz"
                prefetch = json.loads(
                    subprocess.check_output(
                        [*NIX_CMD, "store", "prefetch-file", "--unpack", "--json", tar_url],
                        text=True,
                    )
                )
                sri_hash = prefetch["hash"]
                date_val = today
            locked[name] = {
                "fetcher": "github",
                "owner": owner,
                "repo": repo,
                "rev": rev,
                "hash": sri_hash,
                "date": date_val,
                "subdir": spec.get("subdir", "."),
                "deps": spec.get("deps", []),
            }
        elif fetcher == "git":
            url = spec["url"]
            rev = spec.get("rev") or _resolve_git_rev(url, spec.get("ref", "HEAD"))
            if (
                prev.get("fetcher") == "git"
                and prev.get("url") == url
                and prev.get("rev") == rev
                and prev.get("hash")
            ):
                sri_hash = prev["hash"]
                date_val = prev.get("date", today)
            else:
                with tempfile.TemporaryDirectory(prefix="tl-git-") as tmp:
                    checkout = Path(tmp) / "src"
                    subprocess.check_call(
                        ["git", "clone", "--no-checkout", "--filter=blob:none", url, str(checkout)],
                        stdout=subprocess.DEVNULL,
                        stderr=subprocess.DEVNULL,
                    )
                    subprocess.check_call(
                        ["git", "-C", str(checkout), "checkout", "--quiet", rev],
                        stdout=subprocess.DEVNULL,
                        stderr=subprocess.DEVNULL,
                    )
                    shutil.rmtree(checkout / ".git")
                    sri_hash = subprocess.check_output(
                        [*NIX_CMD, "hash", "path", str(checkout)],
                        text=True,
                    ).strip()
                date_val = today
            locked[name] = {
                "fetcher": "git",
                "url": url,
                "rev": rev,
                "hash": sri_hash,
                "date": date_val,
                "subdir": spec.get("subdir", "."),
                "deps": spec.get("deps", []),
            }
        else:
            raise ValueError(f"Unsupported customSources fetcher '{fetcher}' for '{name}'")
    return locked


def summarize_diff(old_pkgs: dict[str, dict], new_pkgs: dict[str, dict]) -> tuple[list[str], list[str], list[str]]:
    added = sorted(set(new_pkgs) - set(old_pkgs))
    removed = sorted(set(old_pkgs) - set(new_pkgs))
    updated = sorted(
        k
        for k in set(old_pkgs) & set(new_pkgs)
        if old_pkgs[k].get("revision") != new_pkgs[k].get("revision")
        or old_pkgs[k].get("sha512") != new_pkgs[k].get("sha512")
    )
    return added, updated, removed


def main() -> int:
    parser = argparse.ArgumentParser(description="Update upstream TeX Live lock.json from CTAN tlnet.")
    parser.add_argument(
        "--archive-date",
        default=None,
        help="Pin a specific YYYY-MM-DD snapshot from texlive.info/tlnet-archive instead of auto-probing.",
    )
    parser.add_argument(
        "--check",
        action="store_true",
        help="Dry-run: show pending package additions/updates/removals without modifying lock.json.",
    )
    parser.add_argument(
        "--force",
        action="store_true",
        help="Rewrite lock.json metadata (generatedAt / archive mirror) even if package pins are unchanged.",
    )
    args = parser.parse_args()

    upstream_dir = find_upstream_dir()
    manifest_path = upstream_dir / "manifest.nix"
    lock_path = upstream_dir / "lock.json"

    existing_lock: dict = {}
    if lock_path.is_file():
        existing_lock = json.loads(lock_path.read_text(encoding="utf-8"))

    manifest = eval_manifest(manifest_path)
    tlpdb_text, archive_url, date_str = download_tlpdb(args.archive_date)
    records = parse_tlpdb(tlpdb_text)
    print(f"Parsed {len(records)} TeX Live packages from tlpdb.", file=sys.stderr)

    skip = set(manifest.get("skipUpstream", []))
    script_pkgs = set(manifest.get("scriptPackages", []))
    packages = resolve_packages(records, manifest.get("packages", []), skip, script_pkgs)
    custom = prefetch_custom_sources(
        manifest.get("customSources", {}),
        existing_lock.get("customSources", {}),
    )

    old_pkgs = existing_lock.get("packages", {})
    old_custom = existing_lock.get("customSources", {})
    added, updated, removed = summarize_diff(old_pkgs, packages)
    custom_changed = old_custom != custom
    pkgs_changed = old_pkgs != packages

    if args.check:
        print(
            f"Summary: +{len(added)} added, ~{len(updated)} updated, -{len(removed)} removed, "
            f"customSources={'changed' if custom_changed else 'unchanged'}",
        )
        for name in added:
            print(f"  + {name} (r{packages[name]['revision']}, v{packages[name]['version']})")
        for name in updated:
            print(
                f"  ~ {name} (r{old_pkgs[name]['revision']} -> r{packages[name]['revision']}, "
                f"v{old_pkgs[name]['version']} -> v{packages[name]['version']})"
            )
        for name in removed:
            print(f"  - {name} (r{old_pkgs[name]['revision']})")
        return 0

    if not pkgs_changed and not custom_changed and not args.force and not args.archive_date:
        print(f"All {len(packages)} tlnet packages + {len(custom)} custom sources are already up to date.", file=sys.stderr)
        return 0

    lock_data = {
        "schemaVersion": 1,
        "generatedAt": date_str,
        "mirrors": {
            "ctan": CTAN_TLNET,
            "archive": archive_url,
        },
        "packages": packages,
        "customSources": custom,
    }

    lock_path.write_text(json.dumps(lock_data, indent=2, sort_keys=False) + "\n", encoding="utf-8")
    print(
        f"Wrote {len(packages)} tlnet packages (+{len(added)}/~{len(updated)}/-{len(removed)}) "
        f"+ {len(custom)} custom sources to {lock_path}",
        file=sys.stderr,
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
