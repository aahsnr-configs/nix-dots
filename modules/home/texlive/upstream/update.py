#!/usr/bin/env python3
"""Update modules/home/texlive/upstream/lock.json from upstream CTAN tlnet.

Downloads a verified texlive.tlpdb.xz snapshot (verifying SHA-512 and optionally
the TUG GPG signature), resolves the packages and collections declared in
manifest.nix (plus transitive pure-TeX dependencies), converts SHA-512 container
checksums to SRI format, and atomically writes lock.json (schemaVersion 2) for
pure Nix builds via builder.nix.
"""

from __future__ import annotations

import argparse
import base64
from collections import deque
from datetime import datetime, timedelta, timezone
import hashlib
import json
import lzma
import os
from pathlib import Path
import re
import shutil
import stat
import subprocess
import sys
import tempfile
import urllib.error
import urllib.parse
import urllib.request

SCHEMA_VERSION = 2
CTAN_TLNET = "https://mirror.ctan.org/systems/texlive/tlnet"
CTAN_FALLBACK = "https://ctan.math.illinois.edu/systems/texlive/tlnet"
ARCHIVE_BASE = "https://texlive.info/tlnet-archive"
NIX_CMD = ["nix", "--extra-experimental-features", "nix-command"]
# Use the `texlive/` User-Agent prefix documented by the texlive.info maintainer
# for TeX Live tooling (https://tug.org/pipermail/tex-live/2026-February/052188.html).
USER_AGENT = "texlive/nix-dots-updater-2.0"

# Official TeX Live distribution signing key (https://tug.org/texlive/verify.html)
TEXLIVE_GPG_PRIMARY_FPR = "C78B82D8C79512F79CC0D7C80D5E5D9106BAB6BC"
TEXLIVE_GPG_EMAIL = "tex-live@tug.org"
TEXLIVE_GPG_KEY_URL = "https://tug.org/texlive/files/texlive.asc"
TEXLIVE_GPG_KEYSERVERS = (
    "hkps://keys.openpgp.org",
    "hkps://keyserver.ubuntu.com",
)

HEX_SHA512_RE = re.compile(r"^[0-9a-f]{128}$")
ISO_DATE_RE = re.compile(r"^\d{4}-\d{2}-\d{2}$")
KNOWN_PLAIN_ARCHES = frozenset({"ARCH", "windows", "win32", "cygwin", "mswin"})

MAP_DIRECTIVES = {
    "addMap": "Map",
    "addMixedMap": "MixedMap",
    "addKanjiMap": "KanjiMap",
}

# License name mapping aligned with Nixpkgs pkgs/tools/typesetting/tex/texlive/tl2nix.sed.
LICENSE_MAP = {
    "0bsd": "bsd0",
    "agpl3": "agpl3Only",
    "agpl3+": "agpl3Plus",
    "apache2": "asl20",
    "artistic": "artistic1-cl8",
    "bsd": "bsd3",
    "bsd4": "bsdOriginal",
    "collection": "free",
    "eupl": "eupl12",
    "fdl": "fdl13Only",
    "gpl": "gpl1Only",
    "gpl1": "gpl1Only",
    "gpl2": "gpl2Only",
    "gpl3": "gpl3Only",
    "gpl2+": "gpl2Plus",
    "gpl3+": "gpl3Plus",
    "lgpl": "lgpl2",
    "lgpl2.1": "lgpl21",
    "lppl": "lppl13c",
    "lppl1.2": "lppl12",
    "lppl1.3": "lppl13c",
    "lppl1.3a": "lppl13a",
    "lppl1.3c": "lppl13c",
    "other-free": "free",
    "other-nonfree": "unfree",
    "opl": "opubl",
    "pd": "publicDomain",
}
CC_BY_RE = re.compile(r"^(cc-by(?:-sa)?-[1-4])$")
KV_TOKEN_RE = re.compile(r'([A-Za-z0-9_]+)=(?:"([^"]*)"|([^\s]+))')

GIT_ENV = {**os.environ, "GIT_TERMINAL_PROMPT": "0"}
NET_ERRORS = (urllib.error.URLError, TimeoutError, OSError)


def hex_sha512_to_sri(digest: str, field: str, pkg: str) -> str:
    lowered = digest.strip().lower()
    if not HEX_SHA512_RE.fullmatch(lowered):
        raise ValueError(f"Invalid SHA-512 hex digest for {pkg} ({field}): {digest!r}")
    return "sha512-" + base64.b64encode(bytes.fromhex(lowered)).decode("ascii")


def map_license(raw: str) -> str:
    m = CC_BY_RE.fullmatch(raw)
    if m:
        return f"{m.group(1)}0"
    return LICENSE_MAP.get(raw, raw)


def is_arch_suffix(suffix: str) -> bool:
    return suffix in KNOWN_PLAIN_ARCHES or "-" in suffix


def validate_archive_date(value: str) -> str:
    if not ISO_DATE_RE.fullmatch(value):
        raise argparse.ArgumentTypeError(f"invalid --archive-date {value!r}; expected YYYY-MM-DD")
    try:
        datetime.strptime(value, "%Y-%m-%d")
    except ValueError as exc:
        raise argparse.ArgumentTypeError(f"invalid --archive-date {value!r}: {exc}") from exc
    return value


def find_upstream_dir(override: str | None = None) -> Path:
    """Resolve the modules/home/texlive/upstream directory."""
    if override:
        p = Path(override).expanduser().resolve()
        if not p.is_dir():
            raise RuntimeError(f"--dir path is not a directory: {p}")
        return p

    try:
        top = subprocess.check_output(
            ["git", "rev-parse", "--show-toplevel"],
            text=True,
            stderr=subprocess.DEVNULL,
            env=GIT_ENV,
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


def ensure_writable_upstream_dir(upstream_dir: Path) -> None:
    resolved = upstream_dir.resolve()
    if str(resolved).startswith("/nix/store/") or not os.access(resolved, os.W_OK):
        raise RuntimeError(
            f"Target upstream directory '{resolved}' is read-only. "
            "Run from inside the nix-dots git checkout or pass --dir <path>."
        )


def eval_manifest(manifest_path: Path) -> dict:
    cmd = [*NIX_CMD, "eval", "--json", "--file", str(manifest_path)]
    out = subprocess.check_output(cmd, text=True)
    return json.loads(out)


# Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
def eval_host_extra_packages(upstream_dir: Path) -> list[str]:
    """Collect nixDots.texlive.extraPackages across all flake nixosConfigurations."""
    resolved = upstream_dir.resolve()
    repo_root = resolved.parents[3] if len(resolved.parents) >= 4 else None
    if repo_root is None or not (repo_root / "flake.nix").is_file():
        return []
    if resolved != (repo_root / "modules/home/texlive/upstream").resolve():
        return []
    cmd = [
        "nix",
        "--extra-experimental-features",
        "nix-command flakes",
        "eval",
        "--no-write-lock-file",
        "--json",
        f"{repo_root}#nixosConfigurations",
        "--apply",
        (
            "hosts: builtins.concatLists ("
            "map (h: h.config.home-manager.users.ahsan.nixDots.texlive.extraPackages or []) "
            "(builtins.attrValues hosts))"
        ),
    ]
    out = subprocess.check_output(cmd, text=True)
    return json.loads(out)


def fetch_bytes(url: str, timeout: int = 120, headers: dict[str, str] | None = None) -> bytes:
    req_headers = {"User-Agent": USER_AGENT}
    if headers:
        req_headers.update(headers)
    req = urllib.request.Request(url, headers=req_headers)
    with urllib.request.urlopen(req, timeout=timeout) as resp:
        return resp.read()


def probe_archive_url(start_date: datetime) -> tuple[str, str] | None:
    """Find the most recent published texlive.info/tlnet-archive snapshot (today or prior 4 days)."""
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
                head = resp.read(6)
                if head == xz_magic:
                    return url, day.strftime("%Y-%m-%d")
                ctype = resp.headers.get("Content-Type", "unknown")
                if delta == 0:
                    print(
                        f"  warning: archive probe {probe} returned non-xz payload "
                        f"(Content-Type: {ctype}); check for anti-bot challenge or mirror issue.",
                        file=sys.stderr,
                    )
        except NET_ERRORS:
            continue
    return None


def _import_texlive_gpg_key(gnupghome: Path, keyring: Path | None) -> None:
    base_cmd = ["gpg", "--homedir", str(gnupghome), "--batch", "--quiet"]
    if keyring is not None:
        subprocess.check_call([*base_cmd, "--import", str(keyring)])
        return

    # Prefer WKD (per https://tug.org/texlive/verify.html), then public hkps
    # keyservers, then TUG's published texlive.asc. In all cases VALIDSIG is
    # strictly pinned against TEXLIVE_GPG_PRIMARY_FPR below.
    try:
        if (
            subprocess.run(
                [*base_cmd, "--auto-key-locate", "clear,wkd", "--locate-keys", TEXLIVE_GPG_EMAIL],
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
                timeout=30,
                check=False,
            ).returncode
            == 0
        ):
            return
    except subprocess.TimeoutExpired:
        pass

    for keyserver in TEXLIVE_GPG_KEYSERVERS:
        try:
            if (
                subprocess.run(
                    [*base_cmd, "--keyserver", keyserver, "--recv-keys", TEXLIVE_GPG_PRIMARY_FPR],
                    stdout=subprocess.DEVNULL,
                    stderr=subprocess.DEVNULL,
                    timeout=30,
                    check=False,
                ).returncode
                == 0
            ):
                return
        except subprocess.TimeoutExpired:
            continue

    try:
        key_bytes = fetch_bytes(TEXLIVE_GPG_KEY_URL, timeout=30)
        key_file = gnupghome.parent / "texlive.asc"
        key_file.write_bytes(key_bytes)
        if (
            subprocess.run(
                [*base_cmd, "--import", str(key_file)],
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
                timeout=30,
                check=False,
            ).returncode
            == 0
        ):
            return
    except (*NET_ERRORS, subprocess.TimeoutExpired):
        pass

    raise RuntimeError(
        f"Could not fetch TeX Live GPG key {TEXLIVE_GPG_PRIMARY_FPR} via WKD, keyservers, or {TEXLIVE_GPG_KEY_URL}. "
        "Supply --gpg-keyring <texlive.asc> or pass --skip-gpg to bypass signature verification."
    )


def verify_tlpdb_integrity(
    base_url: str,
    decompressed: bytes,
    *,
    skip_gpg: bool,
    gpg_keyring: Path | None,
) -> None:
    """Verify decompressed texlive.tlpdb against .sha512 and (unless skipped) .sha512.asc."""
    sha_url = f"{base_url}/tlpkg/texlive.tlpdb.sha512"
    sha_raw = fetch_bytes(sha_url, timeout=30)
    sha_lines = [ln for ln in sha_raw.decode("ascii", errors="strict").splitlines() if ln.strip()]
    if not sha_lines:
        raise RuntimeError(f"Empty SHA-512 manifest at {sha_url}")
    sha_line = sha_lines[0].strip()
    expected_hex = sha_line.split()[0].lower()
    if not HEX_SHA512_RE.fullmatch(expected_hex):
        raise RuntimeError(f"Malformed SHA-512 manifest at {sha_url}: {sha_line!r}")

    actual_hex = hashlib.sha512(decompressed).hexdigest()
    if actual_hex != expected_hex:
        raise RuntimeError(
            f"texlive.tlpdb SHA-512 mismatch against {sha_url}: "
            f"expected {expected_hex}, got {actual_hex}"
        )

    if skip_gpg:
        print("  info: verified texlive.tlpdb SHA-512 (GPG verification skipped).", file=sys.stderr)
        return

    if shutil.which("gpg") is None:
        raise RuntimeError(
            "gpg is required to verify texlive.tlpdb.sha512.asc "
            "(install gnupg, run via `nix run .#update-texlive-packages`, or pass --skip-gpg)."
        )

    asc_url = f"{base_url}/tlpkg/texlive.tlpdb.sha512.asc"
    asc_raw = fetch_bytes(asc_url, timeout=30)

    with tempfile.TemporaryDirectory(prefix="tl-gpg-") as tmp:
        tmp_path = Path(tmp)
        gnupghome = tmp_path / "gnupg"
        gnupghome.mkdir(mode=0o700)
        sha_file = tmp_path / "texlive.tlpdb.sha512"
        asc_file = tmp_path / "texlive.tlpdb.sha512.asc"
        sha_file.write_bytes(sha_raw)
        asc_file.write_bytes(asc_raw)

        try:
            _import_texlive_gpg_key(gnupghome, gpg_keyring)

            proc = subprocess.run(
                [
                    "gpg",
                    "--homedir",
                    str(gnupghome),
                    "--batch",
                    "--status-fd",
                    "1",
                    "--verify",
                    str(asc_file),
                    str(sha_file),
                ],
                capture_output=True,
                text=True,
                timeout=30,
                check=False,
            )
        finally:
            if shutil.which("gpgconf") is not None:
                subprocess.run(
                    ["gpgconf", "--homedir", str(gnupghome), "--kill", "all"],
                    stdout=subprocess.DEVNULL,
                    stderr=subprocess.DEVNULL,
                    timeout=10,
                    check=False,
                )
        valid_fpr = False
        for line in proc.stdout.splitlines():
            if line.startswith("[GNUPG:] VALIDSIG "):
                parts = line.split()
                if (len(parts) >= 12 and parts[11].upper() == TEXLIVE_GPG_PRIMARY_FPR) or (
                    len(parts) == 11 and parts[2].upper() == TEXLIVE_GPG_PRIMARY_FPR
                ):
                    valid_fpr = True
                    break
        if proc.returncode != 0 or not valid_fpr:
            raise RuntimeError(
                f"GPG verification failed for {asc_url} "
                f"(expected primary key {TEXLIVE_GPG_PRIMARY_FPR}):\n{proc.stderr.strip()}"
            )
    print(
        f"  info: verified texlive.tlpdb SHA-512 + GPG signature ({TEXLIVE_GPG_PRIMARY_FPR[-16:]}).",
        file=sys.stderr,
    )


def download_tlpdb(
    archive_date: str | None,
    *,
    allow_live_ctan: bool,
    skip_gpg: bool,
    gpg_keyring: Path | None,
) -> tuple[str, str | None, str]:
    """Download, verify, and decompress texlive.tlpdb.xz.

    Returns (text, archive_url_or_None, date_str). Refuses to silently pair live
    CTAN revisions with an older/unverified archive URL; when --allow-live-ctan
    is used and falls back to live CTAN, archive_url is returned as None.
    """
    now = datetime.now(timezone.utc)
    candidates: list[tuple[str, str | None, str]] = []

    if archive_date:
        y, m, d = archive_date.split("-")
        archive_url = f"{ARCHIVE_BASE}/{y}/{m}/{d}/tlnet"
        candidates.append((archive_url, archive_url, archive_date))
    else:
        probed = probe_archive_url(now)
        if probed is not None:
            archive_url, date_str = probed
            candidates.append((archive_url, archive_url, date_str))
        elif not allow_live_ctan:
            raise RuntimeError(
                "Could not verify a recent texlive.info/tlnet-archive snapshot. "
                "Retry later, pass --archive-date YYYY-MM-DD, or pass --allow-live-ctan "
                "(which omits mirrors.archive instead of writing a mismatched URL)."
            )

        if allow_live_ctan:
            today_str = now.strftime("%Y-%m-%d")
            candidates.append((CTAN_TLNET, None, today_str))
            candidates.append((CTAN_FALLBACK, None, today_str))

    last_err: Exception | None = None
    for base_url, lock_archive_url, date_str in candidates:
        tlpdb_url = f"{base_url}/tlpkg/texlive.tlpdb.xz"
        print(f"Fetching {tlpdb_url} ...", file=sys.stderr)
        try:
            raw = fetch_bytes(tlpdb_url, timeout=120)
            decompressed = lzma.decompress(raw)
            verify_tlpdb_integrity(
                base_url,
                decompressed,
                skip_gpg=skip_gpg,
                gpg_keyring=gpg_keyring,
            )
            if lock_archive_url is None:
                print(
                    "  warning: tlpdb fetched from live CTAN (--allow-live-ctan); "
                    "mirrors.archive omitted to avoid mismatched snapshot URLs.",
                    file=sys.stderr,
                )
            return decompressed.decode("utf-8", errors="replace"), lock_archive_url, date_str
        except (*NET_ERRORS, lzma.LZMAError, RuntimeError) as exc:
            last_err = exc
            print(f"  warning: failed ({exc})", file=sys.stderr)
    raise RuntimeError(f"Could not download/verify texlive.tlpdb.xz: {last_err}")


def clean_version(raw: str | None, revision: int) -> str:
    if not raw:
        return str(revision)
    cleaned = re.sub(r"[ /~]", "-", raw.strip())
    cleaned = re.sub(r"[^A-Za-z0-9._+-]", "", cleaned)
    cleaned = cleaned.strip("-.")
    return cleaned or str(revision)


def _parse_kv_directive(rest: str) -> dict[str, str]:
    parsed: dict[str, str] = {}
    for match in KV_TOKEN_RE.finditer(rest):
        key = match.group(1)
        val = match.group(2) if match.group(2) is not None else match.group(3)
        parsed[key] = val
    return parsed


def _parse_add_hyphen(rest: str) -> dict | None:
    kv = _parse_kv_directive(rest)
    if "name" not in kv or "file" not in kv:
        return None
    entry: dict = {"name": kv["name"], "file": kv["file"]}
    for key in (
        "lefthyphenmin",
        "righthyphenmin",
        "file_patterns",
        "file_exceptions",
        "luaspecial",
        "comment",
    ):
        if key in kv:
            entry[key] = kv[key]
    for list_key in ("databases", "synonyms"):
        if list_key in kv and kv[list_key]:
            entry[list_key] = [item for item in kv[list_key].split(",") if item]
    return entry


def _parse_add_format(rest: str) -> dict | None:
    kv = _parse_kv_directive(rest)
    if "name" not in kv or "engine" not in kv:
        return None
    entry: dict = {"name": kv["name"], "engine": kv["engine"]}
    if "options" in kv:
        entry["options"] = kv["options"]
    if kv.get("mode") == "disabled":
        entry["enabled"] = False
    for list_key in ("patterns", "fmttriggers"):
        if list_key in kv and kv[list_key]:
            entry[list_key] = [item for item in kv[list_key].split(",") if item]
    return entry


def parse_tlpdb(text: str) -> dict[str, dict]:
    """Parse texlive.tlpdb into a dict keyed by package name (aligned with Nixpkgs tl2nix.sed)."""
    records: dict[str, dict] = {}
    arch_bin_pkgs: set[str] = set()

    for block in re.split(r"\r?\n[ \t]*\r?\n", text):
        block = block.strip()
        if not block:
            continue
        rec: dict = {
            "deps": [],
            "fontMaps": [],
            "hyphenPatterns": [],
            "formats": [],
            "postactionScript": None,
            "hasRunfiles": False,
            "hasTlpkg": False,
            "hasBinfiles": False,
            "hasManpages": False,
            "hasInfo": False,
            "hasCatalogue": False,
            "catalogue": None,
            "licenses": [],
            "stripPrefix": 1,
            "sha512": None,
            "docSha512": None,
            "sourceSha512": None,
            "revision": None,
            "shortdesc": "",
            "catalogue_version": None,
            "category": "",
        }
        name: str | None = None
        section: str | None = None

        for line in block.splitlines():
            if line.startswith(" "):
                rel = line.strip()
                if section == "runfiles":
                    if rel.startswith(("texmf-dist/", "RELOC/")):
                        rec["hasRunfiles"] = True
                    elif rel.startswith("tlpkg/") and not rel.startswith("tlpkg/tlpobj/"):
                        rec["hasTlpkg"] = True
                elif section == "docfiles":
                    if rel.startswith(("texmf-dist/doc/man/", "RELOC/doc/man/", "doc/man/")):
                        rec["hasManpages"] = True
                    elif rel.startswith(("texmf-dist/doc/info/", "RELOC/doc/info/", "doc/info/")):
                        rec["hasInfo"] = True
                continue

            section = None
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
            elif line.strip() == "relocated 1":
                rec["stripPrefix"] = 0
            elif line.startswith("containerchecksum "):
                rec["sha512"] = line[18:].strip()
            elif line.startswith("doccontainerchecksum "):
                rec["docSha512"] = line[21:].strip()
            elif line.startswith("srccontainerchecksum "):
                rec["sourceSha512"] = line[21:].strip()
            elif line.startswith("catalogue "):
                rec["hasCatalogue"] = True
                rec["catalogue"] = line[10:].strip()
            elif line.startswith("catalogue-version "):
                rec["hasCatalogue"] = True
                rec["catalogue_version"] = line[18:].strip()
            elif line.startswith("catalogue-license "):
                rec["hasCatalogue"] = True
                raw_licenses = line[18:].strip().split()
                rec["licenses"].extend(map_license(lic) for lic in raw_licenses)
            elif line.startswith("catalogue-"):
                rec["hasCatalogue"] = True
            elif line.startswith("runfiles"):
                section = "runfiles"
            elif line.startswith("docfiles"):
                section = "docfiles"
            elif line.startswith("srcfiles"):
                section = "srcfiles"
            elif line.startswith("binfiles"):
                section = "binfiles"
                rec["hasBinfiles"] = True
            elif line.startswith("depend "):
                dep = line[7:].strip()
                if dep.startswith("!") or "/" in dep or dep.startswith("setting_"):
                    continue
                if "." in dep:
                    base, suffix = dep.rsplit(".", 1)
                    if is_arch_suffix(suffix):
                        if base == name:
                            rec["hasBinfiles"] = True
                        else:
                            # Explicit arch-qualified dependency on another package:
                            # record that package as shipping binaries and preserve the
                            # logical dependency edge on the base package.
                            arch_bin_pkgs.add(base)
                            rec["deps"].append(base)
                        continue
                    if suffix in {"doc", "source"}:
                        continue
                rec["deps"].append(dep)
            elif line.startswith("postaction script file="):
                rec["postactionScript"] = line[len("postaction script file=") :].strip()
            elif line.startswith("execute "):
                rest = line[8:].strip()
                parts = rest.split(None, 1)
                if not parts:
                    continue
                directive = parts[0]
                tail = parts[1] if len(parts) > 1 else ""
                if directive in MAP_DIRECTIVES and tail:
                    map_file = tail.split()[0]
                    rec["fontMaps"].append(f"{MAP_DIRECTIVES[directive]} {map_file}")
                elif directive == "AddHyphen" and tail:
                    parsed_h = _parse_add_hyphen(tail)
                    if parsed_h is not None:
                        rec["hyphenPatterns"].append(parsed_h)
                elif directive == "AddFormat" and tail:
                    parsed_f = _parse_add_format(tail)
                    if parsed_f is not None:
                        rec["formats"].append(parsed_f)

        if not name or name.startswith("00texlive"):
            continue
        if "." in name:
            base, suffix = name.rsplit(".", 1)
            if is_arch_suffix(suffix):
                if rec["hasBinfiles"]:
                    arch_bin_pkgs.add(base)
                continue
        records[name] = rec

    for base in arch_bin_pkgs:
        if base in records:
            records[base]["hasBinfiles"] = True

    return records


def _expand_collection_members(
    records: dict[str, dict],
    root: str,
    skip_upstream: set[str],
) -> list[str]:
    members: list[str] = []
    seen: set[str] = {root}
    queue: deque[str] = deque(records[root]["deps"])
    while queue:
        dep = queue.popleft()
        if dep in seen or dep in skip_upstream:
            continue
        seen.add(dep)
        rec = records.get(dep)
        if rec is None:
            continue
        if rec["category"] in {"Collection", "Scheme"}:
            for sub in rec["deps"]:
                if sub not in seen and sub not in skip_upstream:
                    queue.append(sub)
        else:
            members.append(dep)
    return sorted(members)


def resolve_packages(
    records: dict[str, dict],
    requested: list[str],
    skip_upstream: set[str],
    script_packages: set[str],
) -> tuple[dict[str, dict], dict[str, list[str]], list[str]]:
    """Resolve requested packages/collections + transitive pure-TeX dependencies."""
    locked: dict[str, dict] = {}
    collections: dict[str, list[str]] = {}
    nixpkgs_fallback: set[str] = set()
    visited: set[str] = set()
    requested_set = set(requested)
    queue: deque[str] = deque(requested)

    while queue:
        pkg = queue.popleft()
        if pkg in visited:
            continue
        if pkg in skip_upstream:
            if pkg in requested_set:
                nixpkgs_fallback.add(pkg)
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

        if rec["category"] in {"Collection", "Scheme"}:
            if pkg in requested_set:
                collections[pkg] = _expand_collection_members(records, pkg, skip_upstream)
            for dep in rec["deps"]:
                if dep not in visited and dep not in skip_upstream:
                    queue.append(dep)
            continue

        # Skip binary-shipping packages before queueing their transitive deps so
        # pure-TeX macros are not drifted ahead of Nixpkgs-pinned executables.
        if rec["hasBinfiles"] and pkg not in script_packages:
            if pkg in requested_set:
                nixpkgs_fallback.add(pkg)
            print(
                f"  info: keeping '{pkg}' on Nixpkgs (ships CLI binaries; add to scriptPackages + overrides.nix to wrap upstream)",
                file=sys.stderr,
            )
            continue

        if pkg in script_packages and not rec["hasRunfiles"]:
            print(
                f"  warning: scriptPackage '{pkg}' has no runfiles in tlpdb; skipping upstream override",
                file=sys.stderr,
            )
            continue

        if (not rec["hasRunfiles"] and not rec["hasTlpkg"]) or not rec["sha512"] or rec["revision"] is None:
            continue

        for dep in rec["deps"]:
            if dep not in visited and dep not in skip_upstream:
                queue.append(dep)

        entry: dict = {
            "revision": rec["revision"],
            "version": clean_version(rec["catalogue_version"], rec["revision"]),
            "hash": hex_sha512_to_sri(rec["sha512"], "containerchecksum", pkg),
            "shortdesc": rec["shortdesc"],
            "stripPrefix": rec["stripPrefix"],
            "deps": sorted(set(rec["deps"])),
            "fontMaps": sorted(set(rec["fontMaps"])),
        }
        if not rec["hasRunfiles"]:
            entry["hasRunfiles"] = False
        if rec["hasTlpkg"]:
            entry["hasTlpkg"] = True
        if rec["docSha512"]:
            entry["docHash"] = hex_sha512_to_sri(rec["docSha512"], "doccontainerchecksum", pkg)
        if rec["sourceSha512"]:
            entry["sourceHash"] = hex_sha512_to_sri(rec["sourceSha512"], "srccontainerchecksum", pkg)
        if rec["hasManpages"] and rec["docSha512"]:
            entry["hasManpages"] = True
        if rec["hasInfo"] and rec["docSha512"]:
            entry["hasInfo"] = True
        if not rec["hasCatalogue"]:
            entry["hasCatalogue"] = False
        elif rec["catalogue"] and rec["catalogue"] != pkg:
            entry["catalogue"] = rec["catalogue"]
        if rec["licenses"]:
            entry["licenses"] = list(dict.fromkeys(rec["licenses"]))
        if rec["hyphenPatterns"]:
            entry["hyphenPatterns"] = rec["hyphenPatterns"]
        if rec["formats"]:
            entry["formats"] = rec["formats"]
        if rec["postactionScript"]:
            entry["postactionScript"] = rec["postactionScript"]

        locked[pkg] = entry

    filtered_collections = {
        cname: [m for m in members if m in locked]
        for cname, members in sorted(collections.items())
    }
    return dict(sorted(locked.items())), filtered_collections, sorted(nixpkgs_fallback)


def _ls_remote_map(url: str, patterns: list[str]) -> dict[str, str]:
    out = subprocess.check_output(
        ["git", "ls-remote", url, *patterns],
        text=True,
        env=GIT_ENV,
    ).strip()
    refs: dict[str, str] = {}
    for line in out.splitlines():
        sha, ref_name = line.split("\t", 1)
        refs[ref_name] = sha
    return refs


def _resolve_git_rev(url: str, ref: str) -> str:
    """Resolve an exact Git commit SHA, dereferencing annotated tags (`^{}`)."""
    if ref == "HEAD":
        refs = _ls_remote_map(url, ["HEAD"])
        if "HEAD" not in refs:
            raise RuntimeError(f"git ls-remote returned no HEAD for {url}")
        return refs["HEAD"]

    if ref.startswith("refs/"):
        refs = _ls_remote_map(url, [ref, f"{ref}^{{}}"])
        if f"{ref}^{{}}" in refs:
            return refs[f"{ref}^{{}}"]
        if ref in refs:
            return refs[ref]
        raise RuntimeError(f"git ls-remote returned no match for {url} ({ref})")

    head_ref = f"refs/heads/{ref}"
    tag_ref = f"refs/tags/{ref}"
    tag_peeled = f"{tag_ref}^{{}}"
    refs = _ls_remote_map(url, [head_ref, tag_ref, tag_peeled])
    has_head = head_ref in refs
    has_tag = tag_ref in refs or tag_peeled in refs
    if has_head and has_tag:
        raise RuntimeError(
            f"Ambiguous Git ref {ref!r} on {url} (matches both branch and tag); "
            f"specify '{head_ref}' or '{tag_ref}' explicitly."
        )
    if has_head:
        return refs[head_ref]
    if tag_peeled in refs:
        return refs[tag_peeled]
    if tag_ref in refs:
        return refs[tag_ref]
    raise RuntimeError(f"git ls-remote returned no branch or tag for {url} ({ref})")


def _make_writable(path: str) -> bool:
    if not path:
        return False
    try:
        st = os.lstat(path)
    except FileNotFoundError:
        return False
    if stat.S_ISLNK(st.st_mode):
        return False
    mode = stat.S_IMODE(st.st_mode)
    target = mode | 0o700 if stat.S_ISDIR(st.st_mode) else mode | 0o200
    if target == mode:
        return False
    os.chmod(path, target)
    return True


def _rmtree_readonly(func, path: str, exc: BaseException) -> None:
    if func is os.rmdir and isinstance(exc, FileNotFoundError):
        return
    parent_changed = _make_writable(os.path.dirname(path))
    path_changed = _make_writable(path)
    if not (parent_changed or path_changed):
        raise exc
    if func in (os.unlink, os.remove):
        func(path)
        return
    if not os.path.islink(path) and os.path.isdir(path):
        shutil.rmtree(path, onexc=_rmtree_readonly)
        return
    raise exc


def _clone_and_hash_git(url: str, rev: str, *, fetch_submodules: bool) -> str:
    with tempfile.TemporaryDirectory(prefix="tl-git-") as tmp:
        checkout = Path(tmp) / "src"
        partial = subprocess.run(
            ["git", "clone", "--no-checkout", "--filter=blob:none", url, str(checkout)],
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
            env=GIT_ENV,
            check=False,
        )
        if partial.returncode != 0:
            if checkout.exists():
                shutil.rmtree(checkout, onexc=_rmtree_readonly)
            subprocess.check_call(
                ["git", "clone", "--no-checkout", url, str(checkout)],
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
                env=GIT_ENV,
            )
        subprocess.check_call(
            ["git", "-C", str(checkout), "checkout", "--quiet", rev],
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
            env=GIT_ENV,
        )
        if fetch_submodules:
            subprocess.check_call(
                ["git", "-C", str(checkout), "submodule", "update", "--init", "--recursive", "--quiet"],
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
                env=GIT_ENV,
            )
        # Strip top-level .git directory and any submodule .git files/directories.
        for git_entry in sorted(checkout.rglob(".git"), reverse=True):
            if git_entry.is_dir() and not git_entry.is_symlink():
                shutil.rmtree(git_entry, onexc=_rmtree_readonly)
            else:
                git_entry.unlink()
        return subprocess.check_output(
            [*NIX_CMD, "hash", "path", str(checkout)],
            text=True,
        ).strip()


def prefetch_custom_sources(
    custom_sources: dict[str, dict],
    existing_custom: dict[str, dict] | None = None,
) -> dict[str, dict]:
    """Lock optional GitHub/Git customSources with Nix-verified SRI hashes."""
    existing_custom = existing_custom or {}
    locked: dict[str, dict] = {}
    today = datetime.now(timezone.utc).strftime("%Y-%m-%d")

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
                quoted_rev = urllib.parse.quote(rev, safe="/")
                tar_url = f"https://github.com/{owner}/{repo}/archive/{quoted_rev}.tar.gz"
                prefetch = json.loads(
                    subprocess.check_output(
                        [*NIX_CMD, "store", "prefetch-file", "--unpack", "--json", tar_url],
                        text=True,
                    )
                )
                sri_hash = prefetch["hash"]
                date_val = today
            entry = {
                "fetcher": "github",
                "owner": owner,
                "repo": repo,
                "rev": rev,
                "hash": sri_hash,
                "date": date_val,
                "subdir": spec.get("subdir", "."),
                "deps": spec.get("deps", []),
            }
            if spec.get("shortdesc"):
                entry["shortdesc"] = spec["shortdesc"]
            locked[name] = entry
        elif fetcher == "git":
            url = spec["url"]
            rev = spec.get("rev") or _resolve_git_rev(url, spec.get("ref", "HEAD"))
            fetch_submodules = bool(spec.get("fetchSubmodules", False))
            if (
                prev.get("fetcher") == "git"
                and prev.get("url") == url
                and prev.get("rev") == rev
                and bool(prev.get("fetchSubmodules", False)) == fetch_submodules
                and prev.get("hash")
            ):
                sri_hash = prev["hash"]
                date_val = prev.get("date", today)
            else:
                sri_hash = _clone_and_hash_git(url, rev, fetch_submodules=fetch_submodules)
                date_val = today
            entry = {
                "fetcher": "git",
                "url": url,
                "rev": rev,
                "hash": sri_hash,
                "fetchSubmodules": fetch_submodules,
                "date": date_val,
                "subdir": spec.get("subdir", "."),
                "deps": spec.get("deps", []),
            }
            if spec.get("shortdesc"):
                entry["shortdesc"] = spec["shortdesc"]
            locked[name] = entry
        else:
            raise ValueError(f"Unsupported customSources fetcher '{fetcher}' for '{name}'")
    return locked


def summarize_diff(
    old_pkgs: dict[str, dict],
    new_pkgs: dict[str, dict],
) -> tuple[list[str], list[str], list[tuple[str, list[str]]], list[str]]:
    added = sorted(set(new_pkgs) - set(old_pkgs))
    removed = sorted(set(old_pkgs) - set(new_pkgs))
    updated: list[str] = []
    metadata_changed: list[tuple[str, list[str]]] = []
    for k in sorted(set(old_pkgs) & set(new_pkgs)):
        old_e, new_e = old_pkgs[k], new_pkgs[k]
        old_hash = old_e.get("hash") or old_e.get("sha512")
        new_hash = new_e.get("hash") or new_e.get("sha512")
        if old_e.get("revision") != new_e.get("revision") or old_hash != new_hash:
            updated.append(k)
        elif old_e != new_e:
            changed_keys = sorted(
                field
                for field in set(old_e) | set(new_e)
                if old_e.get(field) != new_e.get(field)
            )
            metadata_changed.append((k, changed_keys))
    return added, updated, metadata_changed, removed


def write_json_atomic(path: Path, data: dict) -> None:
    payload = json.dumps(data, indent=2, sort_keys=False) + "\n"
    tmp_path: Path | None = None
    try:
        with tempfile.NamedTemporaryFile(
            mode="w",
            encoding="utf-8",
            dir=path.parent,
            prefix=f".{path.name}.",
            suffix=".tmp",
            delete=False,
        ) as fh:
            tmp_path = Path(fh.name)
            fh.write(payload)
            fh.flush()
            os.fsync(fh.fileno())
        os.replace(tmp_path, path)
    except BaseException:
        if tmp_path is not None and tmp_path.exists():
            tmp_path.unlink(missing_ok=True)
        raise


def main() -> int:
    parser = argparse.ArgumentParser(description="Update upstream TeX Live lock.json from CTAN tlnet.")
    parser.add_argument(
        "--dir",
        default=None,
        help="Path to writable modules/home/texlive/upstream directory (auto-detected from git/cwd by default).",
    )
    parser.add_argument(
        "--archive-date",
        type=validate_archive_date,
        default=None,
        help="Pin a specific YYYY-MM-DD snapshot from texlive.info/tlnet-archive instead of auto-probing.",
    )
    parser.add_argument(
        "--allow-live-ctan",
        action="store_true",
        help="Allow falling back to live CTAN if tlnet-archive is unreachable (omits mirrors.archive).",
    )
    parser.add_argument(
        "--gpg-keyring",
        type=Path,
        default=None,
        help="Path to TeX Live GPG public key file (texlive.asc) instead of querying WKD/keyservers.",
    )
    parser.add_argument(
        "--skip-gpg",
        action="store_true",
        help="Skip GPG signature verification of texlive.tlpdb.sha512.asc (SHA-512 check still runs).",
    )
    parser.add_argument(
        "--check",
        action="store_true",
        help="Dry-run: show pending package/metadata/customSources diffs and exit 1 if changes exist.",
    )
    parser.add_argument(
        "--force",
        action="store_true",
        help="Rewrite lock.json metadata (generatedAt / archive mirror) even if package pins are unchanged.",
    )
    args = parser.parse_args()

    upstream_dir = find_upstream_dir(args.dir)
    if not args.check:
        ensure_writable_upstream_dir(upstream_dir)

    manifest_path = upstream_dir / "manifest.nix"
    lock_path = upstream_dir / "lock.json"
    if not manifest_path.is_file():
        raise RuntimeError(f"manifest.nix not found at {manifest_path}")

    existing_lock: dict = {}
    if lock_path.is_file():
        existing_lock = json.loads(lock_path.read_text(encoding="utf-8"))

    manifest = eval_manifest(manifest_path)
    tlpdb_text, archive_url, date_str = download_tlpdb(
        args.archive_date,
        allow_live_ctan=args.allow_live_ctan,
        skip_gpg=args.skip_gpg,
        gpg_keyring=args.gpg_keyring,
    )
    records = parse_tlpdb(tlpdb_text)
    print(f"Parsed {len(records)} TeX Live packages from tlpdb.", file=sys.stderr)

    skip = set(manifest.get("skipUpstream", []))
    script_pkgs = set(manifest.get("scriptPackages", []))
    host_extra = eval_host_extra_packages(upstream_dir)
    requested_packages = list(dict.fromkeys([*manifest.get("packages", []), *host_extra]))
    packages, collections, nixpkgs_fallback = resolve_packages(
        records, requested_packages, skip, script_pkgs
    )
    custom = prefetch_custom_sources(
        manifest.get("customSources", {}),
        existing_lock.get("customSources", {}),
    )

    old_pkgs = existing_lock.get("packages", {})
    old_custom = existing_lock.get("customSources", {})
    old_collections = existing_lock.get("collections", {})
    old_fallback = existing_lock.get("nixpkgsFallback", [])
    schema_changed = existing_lock.get("schemaVersion") != SCHEMA_VERSION
    added, updated, metadata_changed, removed = summarize_diff(old_pkgs, packages)
    custom_changed = old_custom != custom
    pkgs_changed = old_pkgs != packages
    collections_changed = old_collections != collections
    fallback_changed = old_fallback != nixpkgs_fallback
    archive_gained = archive_url is not None and not existing_lock.get("mirrors", {}).get("archive")
    any_changed = (
        schema_changed
        or pkgs_changed
        or custom_changed
        or collections_changed
        or fallback_changed
        or archive_gained
    )

    if args.check:
        print(
            f"Summary: +{len(added)} added, ~{len(updated)} updated, "
            f"~{len(metadata_changed)} metadata, -{len(removed)} removed, "
            f"schema={'changed' if schema_changed else 'unchanged'}, "
            f"customSources={'changed' if custom_changed else 'unchanged'}, "
            f"collections={'changed' if collections_changed else 'unchanged'}, "
            f"nixpkgsFallback={'changed' if fallback_changed else 'unchanged'}, "
            f"archive={'added' if archive_gained else 'unchanged'}",
        )
        for name in added:
            print(f"  + {name} (r{packages[name]['revision']}, v{packages[name]['version']})")
        for name in updated:
            print(
                f"  ~ {name} (r{old_pkgs[name]['revision']} -> r{packages[name]['revision']}, "
                f"v{old_pkgs[name]['version']} -> v{packages[name]['version']})"
            )
        for name, fields in metadata_changed:
            print(f"  ~ {name} (metadata: {', '.join(fields)})")
        for name in removed:
            print(f"  - {name} (r{old_pkgs[name]['revision']})")
        return 1 if any_changed else 0

    if not any_changed and not args.force and not args.archive_date:
        print(
            f"All {len(packages)} tlnet packages + {len(custom)} custom sources are already up to date.",
            file=sys.stderr,
        )
        return 0

    mirrors: dict[str, str] = {"ctan": CTAN_TLNET}
    if archive_url is not None:
        mirrors["archive"] = archive_url

    lock_data: dict = {
        "schemaVersion": SCHEMA_VERSION,
        "generatedAt": date_str,
        "mirrors": mirrors,
        "packages": packages,
        "customSources": custom,
    }
    if collections:
        lock_data["collections"] = collections
    if nixpkgs_fallback:
        lock_data["nixpkgsFallback"] = nixpkgs_fallback

    write_json_atomic(lock_path, lock_data)
    print(
        f"Wrote {len(packages)} tlnet packages "
        f"(+{len(added)}/~{len(updated)}/~{len(metadata_changed)}meta/-{len(removed)}) "
        f"+ {len(custom)} custom sources to {lock_path}",
        file=sys.stderr,
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
