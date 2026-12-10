#!/usr/bin/env python3
"""Update pkgs/lock.json automatically from the single-list pkgs/manifest.nix.

Inspects each listed nixpkgs package via a single pure `nix eval`, discovers
the latest stable upstream release (GitHub, GitLab, Forgejo/Codeberg, PyPI,
crates.io, npm, RubyGems, or optional 1-line `hints`), computes Nix-verified
SHA-256 SRI hashes for `src` and secondary dependency FODs (Cargo, Go, npm,
pnpm, Yarn, Mix, Zig, Maven, Composer), clears entries once `nixpkgs` catches
up, test-builds bumped packages in parallel, and preserves previous working
pins on failure.
"""

from __future__ import annotations

import argparse
import copy
import json
import os
import re
import subprocess
import sys
import tempfile
import urllib.error
import urllib.parse
import urllib.request
import xml.etree.ElementTree as ET
from pathlib import Path
from typing import Any

DEFAULT_SYSTEM = "x86_64-linux"
LOCK_REL_PATH = Path("pkgs/lock.json")
FAKE_HASH = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA="
USER_AGENT = "nix-dots-upstream-updater/3.0"

DEP_PREFETCH_ATTRS: dict[str, str] = {
    "cargoVendor": "cargoDeps.vendorStaging",
    "cargoDeps": "cargoDeps",
    "goModules": "goModules",
    "npmDeps": "npmDeps",
    "pnpmDeps": "pnpmDeps",
    "yarnOfflineCache": "yarnOfflineCache",
    "mixFodDeps": "mixFodDeps",
    "zigDeps": "zigDeps",
    "fetchedMavenDeps": "fetchedMavenDeps",
    "composerVendor": "composerVendor",
}

PRERELEASE_RE = re.compile(
    r"(?:^|[._+-])(alpha|beta|rc|pre|preview|dev|nightly|canary|snapshot|unstable|test)(?:\d*|[._+-].*)?$"
    r"|\d+(?:a|b|rc)\d+(?:[._+-].*)?$",
    re.IGNORECASE,
)
GOT_HASH_RE = re.compile(r"got:\s+((?:sha256|sha512|sha1)-[A-Za-z0-9+/=]+)")
VERSION_COMPONENT_RE = re.compile(r"\d+|[^\d._-]+")
HEX_SHA_RE = re.compile(r"^[0-9a-f]{40}$", re.IGNORECASE)


class DiscoveryError(RuntimeError):
    """Raised when an upstream release or updated source URL cannot be inferred."""


class _NoRedirectHandler(urllib.request.HTTPRedirectHandler):
    """Capture HTTP 3xx responses without automatically following Location."""

    def redirect_request(self, req, fp, code, msg, headers, newurl):  # noqa: ANN001, D401
        return None


# --- Version parsing, filtering, and Nix-compatible comparison ---


def is_prerelease(version: str) -> bool:
    """Return True if version looks like an alpha/beta/rc/dev/nightly prerelease."""
    return bool(PRERELEASE_RE.search(version.strip()))


def _split_version(ver: str) -> list[str]:
    return VERSION_COMPONENT_RE.findall(ver)


def _compare_component(a: str, b: str) -> int:
    a_num, b_num = a.isdigit(), b.isdigit()
    if a_num and b_num:
        ia, ib = int(a), int(b)
        return (ia > ib) - (ia < ib)
    if a == "pre" and b != "pre":
        return -1
    if b == "pre" and a != "pre":
        return 1
    if a_num and not b_num:
        return 1
    if b_num and not a_num:
        return -1
    return (a > b) - (a < b)


def compare_versions(a: str, b: str) -> int:
    """Compare version strings matching Nix's `builtins.compareVersions` semantics."""
    ca, cb = _split_version(a), _split_version(b)
    for i in range(max(len(ca), len(cb))):
        pa = ca[i] if i < len(ca) else ""
        pb = cb[i] if i < len(cb) else ""
        if pa == pb:
            continue
        if pa == "":
            return 1 if pb == "pre" else -1
        if pb == "":
            return -1 if pa == "pre" else 1
        cmp = _compare_component(pa, pb)
        if cmp != 0:
            return cmp
    return 0


def version_older(a: str, b: str) -> bool:
    return compare_versions(a, b) < 0


def max_version_candidate(candidates: list[tuple[str, str | None]]) -> tuple[str, str | None] | None:
    """Return (version, raw_tag) with the highest Nix version order."""
    best: tuple[str, str | None] | None = None
    for ver, tag in candidates:
        if best is None or compare_versions(ver, best[0]) > 0:
            best = (ver, tag)
    return best


# --- HTTP helpers ---


def _http_headers(url: str, *, accept: str | None = None) -> dict[str, str]:
    headers = {"User-Agent": USER_AGENT}
    if accept:
        headers["Accept"] = accept
    token = os.environ.get("GITHUB_TOKEN") or os.environ.get("GH_TOKEN")
    host = urllib.parse.urlparse(url).hostname or ""
    if token and host in ("api.github.com", "github.com"):
        headers["Authorization"] = f"Bearer {token}"
    return headers


def fetch_text(url: str, *, timeout: int = 30, accept: str | None = None) -> str:
    req = urllib.request.Request(url, headers=_http_headers(url, accept=accept))
    with urllib.request.urlopen(req, timeout=timeout) as resp:
        if resp.status != 200:
            raise RuntimeError(f"HTTP {resp.status} for {url}")
        return resp.read().decode("utf-8", errors="replace")


def fetch_json(url: str, *, timeout: int = 30) -> Any:
    return json.loads(fetch_text(url, timeout=timeout, accept="application/json"))


def fetch_redirect_location(url: str, *, timeout: int = 30) -> str:
    opener = urllib.request.build_opener(_NoRedirectHandler())
    for method in ("HEAD", "GET"):
        req = urllib.request.Request(url, headers=_http_headers(url), method=method)
        try:
            with opener.open(req, timeout=timeout) as resp:
                loc = resp.headers.get("Location")
                if loc:
                    return loc
                raise RuntimeError(f"Expected redirect from {url}, got HTTP {resp.status}")
        except urllib.error.HTTPError as err:
            if err.code in (301, 302, 303, 307, 308):
                loc = err.headers.get("Location")
                if loc:
                    return loc
            if method == "HEAD" and err.code == 405:
                continue
            raise RuntimeError(f"HTTP {err.code} fetching redirect for {url}") from err
    raise RuntimeError(f"Could not resolve redirect Location for {url}")


def extract_version_from_text(
    text: str,
    *,
    regex: str | None = None,
    strip_prefix: str | None = None,
) -> str:
    if regex:
        match = re.search(regex, text)
        if not match:
            raise ValueError(f"Regex {regex!r} did not match response")
        ver = match.group(1) if match.lastindex else match.group(0)
    else:
        lines = [line.strip() for line in text.splitlines() if line.strip()]
        if not lines:
            raise ValueError("Empty response body when resolving upstream version")
        ver = lines[0]
    ver = ver.strip()
    if strip_prefix and ver.startswith(strip_prefix):
        ver = ver[len(strip_prefix) :]
    if not ver or any(ch.isspace() for ch in ver):
        raise ValueError(f"Invalid resolved version string: {ver!r}")
    return ver


# --- Tag prefix inference & forge/registry auto-detection ---


def detect_tag_prefix(
    src_info: dict[str, Any],
    nixpkgs_version: str | None,
    hint: dict[str, Any],
) -> str | None:
    if "tagPrefix" in hint and hint["tagPrefix"] is not None:
        return str(hint["tagPrefix"])
    if not nixpkgs_version:
        return None

    for key in ("tag", "rev"):
        raw = src_info.get(key)
        if isinstance(raw, str) and raw and not HEX_SHA_RE.match(raw):
            if raw.endswith(nixpkgs_version):
                return raw[: -len(nixpkgs_version)]

    for url in src_info.get("urls") or []:
        m = re.search(r"/releases/download/([^/]+)/", url) or re.search(
            r"/archive/(?:refs/tags/)?([^/]+?)(?:\.tar\.(?:gz|xz|bz2|zst)|\.zip)$", url
        )
        if m:
            raw_tag = urllib.parse.unquote(m.group(1))
            if raw_tag.endswith(nixpkgs_version):
                return raw_tag[: -len(nixpkgs_version)]
    return None


def parse_tag_version(
    tag: str,
    *,
    prefix: str | None,
    version_regex: str | None,
    strip_prefix: str | None,
) -> str | None:
    raw = tag.strip()
    if not raw:
        return None
    if version_regex:
        m = re.search(version_regex, raw)
        if not m:
            return None
        ver = m.group(1) if m.lastindex else m.group(0)
    elif prefix is not None:
        if not raw.startswith(prefix):
            return None
        ver = raw[len(prefix) :]
    else:
        ver = raw[1:] if (raw.startswith(("v", "V")) and len(raw) > 1 and raw[1].isdigit()) else raw

    if strip_prefix and ver.startswith(strip_prefix):
        ver = ver[len(strip_prefix) :]
    ver = ver.strip()
    if not ver or not ver[0].isdigit() or any(ch.isspace() for ch in ver):
        return None
    if is_prerelease(ver):
        return None
    return ver


def _filter_tags(
    tags: list[str],
    *,
    prefix: str | None,
    version_regex: str | None,
    strip_prefix: str | None,
) -> tuple[str, str | None] | None:
    parsed: list[tuple[str, str | None]] = []
    for tag in tags:
        ver = parse_tag_version(
            tag, prefix=prefix, version_regex=version_regex, strip_prefix=strip_prefix
        )
        if ver:
            parsed.append((ver, tag))
    return max_version_candidate(parsed)


def _fetch_github_atom_tags(owner: str, repo: str, feed: str) -> list[str]:
    xml_text = fetch_text(f"https://github.com/{owner}/{repo}/{feed}.atom")
    root = ET.fromstring(xml_text)
    ns = {"a": "http://www.w3.org/2005/Atom"}
    tags: list[str] = []
    for entry in root.findall("a:entry", ns):
        link = entry.find("a:link", ns)
        href = link.attrib.get("href", "") if link is not None else ""
        if "/releases/tag/" in href:
            tags.append(urllib.parse.unquote(href.rsplit("/releases/tag/", 1)[1]))
        else:
            title = entry.findtext("a:title", default="", namespaces=ns).strip()
            if title:
                tags.append(title)
    return tags


def discover_github(
    owner: str,
    repo: str,
    *,
    prefix: str | None,
    version_regex: str | None,
    strip_prefix: str | None,
) -> tuple[str, str | None]:
    rel_url = f"https://api.github.com/repos/{owner}/{repo}/releases?per_page=30"
    tags_url = f"https://api.github.com/repos/{owner}/{repo}/tags?per_page=50"
    try:
        releases = fetch_json(rel_url)
        stable_tags = [
            r["tag_name"]
            for r in releases
            if isinstance(r, dict)
            and r.get("tag_name")
            and not r.get("draft")
            and not r.get("prerelease")
        ]
        found = _filter_tags(
            stable_tags, prefix=prefix, version_regex=version_regex, strip_prefix=strip_prefix
        )
        if found:
            return found

        tags_data = fetch_json(tags_url)
        tag_names = [t["name"] for t in tags_data if isinstance(t, dict) and t.get("name")]
        found = _filter_tags(
            tag_names, prefix=prefix, version_regex=version_regex, strip_prefix=strip_prefix
        )
        if found:
            return found
    except urllib.error.HTTPError as err:
        if err.code not in (403, 429):
            raise DiscoveryError(f"GitHub API HTTP {err.code} for {owner}/{repo}") from err
        for feed in ("releases", "tags"):
            try:
                atom_tags = _fetch_github_atom_tags(owner, repo, feed)
            except Exception:  # noqa: BLE001
                continue
            found = _filter_tags(
                atom_tags, prefix=prefix, version_regex=version_regex, strip_prefix=strip_prefix
            )
            if found:
                return found
        raise DiscoveryError(f"GitHub rate-limited for {owner}/{repo} and Atom fallback found no stable tags") from err

    raise DiscoveryError(f"No matching stable GitHub release/tag found for {owner}/{repo} (prefix={prefix!r})")


def discover_gitlab(
    host: str,
    project_path: str,
    *,
    prefix: str | None,
    version_regex: str | None,
    strip_prefix: str | None,
) -> tuple[str, str | None]:
    encoded = urllib.parse.quote(project_path.strip("/"), safe="")
    for endpoint, field in (("releases", "tag_name"), ("repository/tags", "name")):
        try:
            items = fetch_json(f"https://{host}/api/v4/projects/{encoded}/{endpoint}?per_page=30")
        except urllib.error.HTTPError:
            continue
        names = [i[field] for i in items if isinstance(i, dict) and i.get(field)]
        found = _filter_tags(
            names, prefix=prefix, version_regex=version_regex, strip_prefix=strip_prefix
        )
        if found:
            return found
    raise DiscoveryError(f"No matching stable GitLab release/tag found for {host}/{project_path}")


def discover_forgejo(
    host: str,
    owner: str,
    repo: str,
    *,
    prefix: str | None,
    version_regex: str | None,
    strip_prefix: str | None,
) -> tuple[str, str | None]:
    try:
        rels = fetch_json(f"https://{host}/api/v1/repos/{owner}/{repo}/releases?limit=30")
        names = [
            r["tag_name"]
            for r in rels
            if isinstance(r, dict)
            and r.get("tag_name")
            and not r.get("draft")
            and not r.get("prerelease")
        ]
        found = _filter_tags(
            names, prefix=prefix, version_regex=version_regex, strip_prefix=strip_prefix
        )
        if found:
            return found
    except urllib.error.HTTPError:
        pass
    tags = fetch_json(f"https://{host}/api/v1/repos/{owner}/{repo}/tags?limit=50")
    names = [t["name"] for t in tags if isinstance(t, dict) and t.get("name")]
    found = _filter_tags(
        names, prefix=prefix, version_regex=version_regex, strip_prefix=strip_prefix
    )
    if found:
        return found
    raise DiscoveryError(f"No matching stable release/tag found for {host}/{owner}/{repo}")


def discover_pypi(pkg_name: str) -> tuple[str, str | None]:
    data = fetch_json(f"https://pypi.org/pypi/{urllib.parse.quote(pkg_name)}/json")
    releases = data.get("releases") or {}
    candidates: list[tuple[str, str | None]] = []
    for ver, files in releases.items():
        if not files or all(f.get("yanked") for f in files if isinstance(f, dict)):
            continue
        if ver and ver[0].isdigit() and not is_prerelease(ver):
            candidates.append((ver, None))
    found = max_version_candidate(candidates)
    if found:
        return found
    info_ver = (data.get("info") or {}).get("version")
    if info_ver and not is_prerelease(info_ver):
        return (info_ver, None)
    raise DiscoveryError(f"No stable PyPI version found for {pkg_name}")


def discover_crates(crate_name: str) -> tuple[str, str | None]:
    data = fetch_json(f"https://crates.io/api/v1/crates/{urllib.parse.quote(crate_name)}")
    ver = (data.get("crate") or {}).get("max_stable_version")
    if ver:
        return (ver, None)
    raise DiscoveryError(f"No stable crates.io version found for {crate_name}")


def discover_npm(pkg_name: str) -> tuple[str, str | None]:
    encoded = urllib.parse.quote(pkg_name, safe="@/")
    data = fetch_json(f"https://registry.npmjs.org/{encoded}/latest")
    ver = data.get("version")
    if ver and not is_prerelease(ver):
        return (ver, None)
    raise DiscoveryError(f"No stable npm version found for {pkg_name}")


def discover_rubygems(gem_name: str) -> tuple[str, str | None]:
    data = fetch_json(f"https://rubygems.org/api/v1/versions/{urllib.parse.quote(gem_name)}/latest.json")
    ver = data.get("version")
    if ver and ver != "unknown" and not is_prerelease(ver):
        return (ver, None)
    raise DiscoveryError(f"No stable RubyGems version found for {gem_name}")


def _extract_github_repo(url: str) -> tuple[str, str] | None:
    m = re.match(r"^https?://github\.com/([^/]+)/([^/#?]+?)(?:\.git)?(?:/|$)", url)
    return (m.group(1), m.group(2)) if m else None


# Assisted-by: Antigravity:gemini-4-argon (2026-12-11)
def _extract_gitlab_meta(src_info: dict[str, Any]) -> tuple[str, str, str | None]:
    """Return (domain, project_path, optional_group) for a GitLab fetcher source."""
    owner = src_info.get("owner") or ""
    repo = src_info.get("repo") or ""
    candidates: list[str] = []
    if src_info.get("gitRepoUrl"):
        candidates.append(str(src_info["gitRepoUrl"]))
    if src_info.get("homepage"):
        candidates.append(str(src_info["homepage"]))
    candidates.extend(str(u) for u in (src_info.get("urls") or []))

    domain = src_info.get("domain")
    project_path: str | None = None
    for url in candidates:
        api_m = re.match(r"^https?://([^/]+)/api/v4/projects/([^/?#]+)/", url)
        if api_m:
            domain = domain or api_m.group(1)
            project_path = urllib.parse.unquote(api_m.group(2)).strip("/")
            break
        repo_m = re.match(r"^https?://([^/]+)/(.+?)(?:/-/|\.git$|/?$)", url)
        if repo_m and repo_m.group(2):
            domain = domain or repo_m.group(1)
            project_path = repo_m.group(2).strip("/")
            if project_path.endswith(".git"):
                project_path = project_path[:-4]
            break

    domain = domain or "gitlab.com"
    if not project_path:
        project_path = f"{owner}/{repo}".strip("/")

    group: str | None = None
    suffix = f"/{owner}/{repo}"
    if owner and repo and project_path.endswith(suffix):
        prefix_part = project_path[: -len(suffix)].strip("/")
        if prefix_part:
            group = prefix_part
    return (domain, project_path, group)


# Assisted-by: Antigravity:gemini-4-argon (2026-12-11)
def _classify_owner_repo_source(src_info: dict[str, Any]) -> tuple[str | None, str | None]:
    """Classify an owner/repo source as ('github'|'gitlab'|'gitea', host) or (None, None)."""
    kind = src_info.get("fetcherKind")
    domain = src_info.get("domain")
    gh_base = src_info.get("githubBase")

    if kind == "gitlab":
        gl_host, _, _ = _extract_gitlab_meta(src_info)
        return ("gitlab", gl_host)
    if kind == "gitea":
        host = domain or gh_base
        return ("gitea", host) if host else (None, None)
    if kind == "github":
        return ("github", gh_base or "github.com")

    urls = [str(u) for u in (src_info.get("urls") or [])]
    extra_urls = [
        str(v)
        for v in (src_info.get("gitRepoUrl"), src_info.get("homepage"))
        if v
    ] + urls
    if any("/api/v4/projects/" in u for u in urls) or any(
        "gitlab" in s.lower() for s in ([domain or ""] + extra_urls)
    ):
        gl_host, _, _ = _extract_gitlab_meta(src_info)
        return ("gitlab", gl_host)
    if domain:
        if domain == "github.com" or "github" in domain.lower():
            return ("github", domain)
        return ("gitea", domain)
    if gh_base:
        if gh_base == "github.com" or "github" in gh_base.lower():
            return ("github", gh_base)
        return ("gitea", gh_base)
    if not extra_urls or any("github.com/" in u for u in extra_urls):
        return ("github", "github.com")
    return (None, None)


def discover_latest_version(info: dict[str, Any]) -> tuple[str, str | None]:
    """Infer and fetch the latest stable upstream (version, optional_tag)."""
    attr_path = info["attrPath"]
    hint = info.get("hint") or {}
    src_info = info.get("srcInfo") or {}
    nix_ver = info.get("nixpkgsVersion")
    pname = info.get("pname")
    strip_prefix = hint.get("stripPrefix")
    version_regex = hint.get("versionRegex") or hint.get("regex")
    prefix = detect_tag_prefix(src_info, nix_ver, hint)

    if hint.get("versionUrl"):
        body = fetch_text(hint["versionUrl"])
        return (
            extract_version_from_text(body, regex=hint.get("regex"), strip_prefix=strip_prefix),
            None,
        )

    if hint.get("redirectUrl"):
        if not hint.get("regex"):
            raise DiscoveryError(f"hints.{attr_path}.redirectUrl requires regex")
        loc = fetch_redirect_location(hint["redirectUrl"])
        return (
            extract_version_from_text(loc, regex=hint["regex"], strip_prefix=strip_prefix),
            None,
        )

    probe_urls: list[str] = []
    if hint.get("url"):
        probe_urls.append(str(hint["url"]))
    else:
        if src_info.get("owner") and src_info.get("repo"):
            src_kind, src_host = _classify_owner_repo_source(src_info)
            if src_kind == "github" and src_host == "github.com":
                return discover_github(
                    src_info["owner"],
                    src_info["repo"],
                    prefix=prefix,
                    version_regex=version_regex,
                    strip_prefix=strip_prefix,
                )
            if src_kind == "gitlab" and src_host:
                gl_host, project_path, _ = _extract_gitlab_meta(src_info)
                return discover_gitlab(
                    gl_host,
                    project_path,
                    prefix=prefix,
                    version_regex=version_regex,
                    strip_prefix=strip_prefix,
                )
            if src_kind == "gitea" and src_host:
                return discover_forgejo(
                    src_host,
                    src_info["owner"],
                    src_info["repo"],
                    prefix=prefix,
                    version_regex=version_regex,
                    strip_prefix=strip_prefix,
                )
        if src_info.get("gitRepoUrl"):
            probe_urls.append(str(src_info["gitRepoUrl"]))
        probe_urls.extend(src_info.get("urls") or [])

    for url in probe_urls:
        gh = _extract_github_repo(url)
        if gh:
            return discover_github(
                gh[0],
                gh[1],
                prefix=prefix,
                version_regex=version_regex,
                strip_prefix=strip_prefix,
            )

        gl = re.match(r"^https?://(gitlab\.[^/]+)/(.+?)(?:/-/|\.git$|$)", url)
        if gl:
            return discover_gitlab(
                gl.group(1),
                gl.group(2),
                prefix=prefix,
                version_regex=version_regex,
                strip_prefix=strip_prefix,
            )

        cb = re.match(r"^https?://(codeberg\.org)/([^/]+)/([^/#?]+?)(?:\.git)?(?:/|$)", url)
        if cb:
            return discover_forgejo(
                cb.group(1),
                cb.group(2),
                cb.group(3),
                prefix=prefix,
                version_regex=version_regex,
                strip_prefix=strip_prefix,
            )

        pypi_m = re.search(r"files\.pythonhosted\.org/packages/source/[^/]/([^/]+)/", url)
        if pypi_m or "pypi.io/" in url or "pypi.org/" in url:
            target = pypi_m.group(1) if pypi_m else pname
            if target:
                return discover_pypi(target)

        crate_m = re.search(r"crates\.io/api/v1/crates/([^/]+)/", url)
        if crate_m:
            return discover_crates(crate_m.group(1))

        npm_m = re.search(r"registry\.npmjs\.org/((?:@[^/]+/)?[^/]+)/-/", url)
        if npm_m:
            return discover_npm(npm_m.group(1))

        gem_m = re.search(r"rubygems\.org/downloads/(.+?)-[0-9][^/]*\.gem$", url)
        if gem_m:
            return discover_rubygems(gem_m.group(1))

    raise DiscoveryError(
        f"Cannot auto-detect upstream for {attr_path}; add a hint under `hints.\"{attr_path}\"` in pkgs/manifest.nix"
    )


def build_candidate_src(
    info: dict[str, Any],
    new_version: str,
    new_tag: str | None,
) -> dict[str, Any]:
    """Construct the candidate `src` lock entry before Nix hash prefetching."""
    attr_path = info["attrPath"]
    hint = info.get("hint") or {}
    src_info = info.get("srcInfo") or {}
    nix_ver = info.get("nixpkgsVersion")

    if hint.get("srcUrl"):
        expanded = str(hint["srcUrl"]).replace("${version}", new_version)
        kind = "fetchzip" if src_info.get("outputHashMode") == "recursive" else "fetchurl"
        entry: dict[str, Any] = {"kind": kind, "urls": [expanded], "hash": FAKE_HASH}
        old_name = src_info.get("name")
        if old_name and nix_ver and nix_ver in old_name:
            entry["name"] = old_name.replace(nix_ver, new_version)
        return entry

    if src_info.get("owner") and src_info.get("repo"):
        src_kind, src_host = _classify_owner_repo_source(src_info)
        prefix = detect_tag_prefix(src_info, nix_ver, hint)
        tag = new_tag if new_tag else f"{prefix or ''}{new_version}"
        if src_kind == "gitlab":
            gl_host, _, group = _extract_gitlab_meta(src_info)
            entry = {
                "kind": "gitlab",
                "owner": src_info["owner"],
                "repo": src_info["repo"],
                "tag": tag,
                "hash": FAKE_HASH,
            }
            if gl_host and gl_host != "gitlab.com":
                entry["domain"] = gl_host
            if group:
                entry["group"] = group
            for flag in ("fetchSubmodules", "leaveDotGit", "deepClone"):
                if src_info.get(flag):
                    entry[flag] = True
            return entry
        if src_kind == "gitea" and src_host:
            entry = {
                "kind": "gitea",
                "domain": src_host,
                "owner": src_info["owner"],
                "repo": src_info["repo"],
                "tag": tag,
                "hash": FAKE_HASH,
            }
            for flag in ("fetchSubmodules", "leaveDotGit", "deepClone"):
                if src_info.get(flag):
                    entry[flag] = True
            return entry
        if src_kind == "github":
            entry = {
                "kind": "github",
                "owner": src_info["owner"],
                "repo": src_info["repo"],
                "tag": tag,
                "hash": FAKE_HASH,
            }
            if src_info.get("githubBase") and src_info["githubBase"] != "github.com":
                entry["githubBase"] = src_info["githubBase"]
            for flag in ("fetchSubmodules", "leaveDotGit", "deepClone"):
                if src_info.get(flag):
                    entry[flag] = True
            return entry

    urls = list(src_info.get("urls") or [])
    if urls and nix_ver and any(nix_ver in u for u in urls):
        new_urls = [u.replace(nix_ver, new_version) for u in urls]
        entry = {"kind": "urls", "urls": new_urls, "hash": FAKE_HASH}
        old_name = src_info.get("name")
        if old_name and nix_ver in old_name:
            entry["name"] = old_name.replace(nix_ver, new_version)
        return entry

    raise DiscoveryError(
        f"Cannot derive updated source URL for {attr_path} (nixpkgs version {nix_ver!r} not in src URLs); "
        f'add `hints."{attr_path}".srcUrl = "...${{version}}..."` in pkgs/manifest.nix'
    )


# --- Subprocess, Nix evaluation, prefetching & lockfile I/O ---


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
    return Path(run(["git", "rev-parse", "--show-toplevel"], cwd=Path.cwd()).stdout.strip())


def eval_introspect(repo_root: Path, system: str) -> dict[str, dict[str, Any]]:
    res = run(
        [
            "nix",
            "eval",
            "--no-write-lock-file",
            "--json",
            f".#lib.upstreamIntrospect.{system}",
        ],
        cwd=repo_root,
        check=True,
    )
    data = json.loads(res.stdout)
    if not isinstance(data, dict):
        raise RuntimeError(f"Expected JSON object from upstreamIntrospect, got {type(data).__name__}")
    return dict(sorted(data.items()))


def read_lock(lock_path: Path) -> dict[str, Any]:
    if not lock_path.is_file():
        return {"schemaVersion": 1, "packages": {}}
    data = json.loads(lock_path.read_text(encoding="utf-8"))
    return {
        "schemaVersion": 1,
        "packages": dict(sorted((data.get("packages") or {}).items())),
    }


def write_lock(lock_path: Path, lock_data: dict[str, Any]) -> None:
    normalized = {
        "schemaVersion": 1,
        "packages": dict(sorted((lock_data.get("packages") or {}).items())),
    }
    text = json.dumps(normalized, indent=2) + "\n"
    if lock_path.is_file() and lock_path.read_text(encoding="utf-8") == text:
        return
    lock_path.write_text(text, encoding="utf-8")


def prefetch_fod_hash(
    repo_root: Path,
    system: str,
    attr_path: str,
    sub_attr: str,
    env: dict[str, str],
) -> str:
    """Compute the exact Nix SRI hash for a fixed-output derivation attribute."""
    expr = (
        f"let f = builtins.getFlake {json.dumps(f'path:{repo_root}')}; "
        f"p = f.packages.{json.dumps(system)}.{json.dumps(attr_path)}; "
        f"d = p.{sub_attr}; "
        f'in (d.overrideAttrs or (fn: d // fn d)) (_: {{ outputHash = ""; outputHashAlgo = "sha256"; }})'
    )
    run_env = env.copy()
    with tempfile.TemporaryDirectory() as tmpdir:
        run_env.setdefault("XDG_RUNTIME_DIR", tmpdir)
        res = run(
            ["nix", "build", "--impure", "--no-link", "--no-write-lock-file", "--expr", expr],
            cwd=repo_root,
            env=run_env,
            check=False,
        )
    match = GOT_HASH_RE.search(res.stderr or "")
    if not match:
        tail = "\n".join((res.stderr or res.stdout).strip().splitlines()[-10:])
        raise RuntimeError(f"failed to prefetch {attr_path}.{sub_attr}: {tail or f'exit {res.returncode}'}")
    return match.group(1)


def flake_pkg_ref(system: str, attr_path: str) -> str:
    quoted = json.dumps(attr_path) if "." in attr_path else attr_path
    return f".#packages.{system}.{quoted}"


def build_packages(
    repo_root: Path,
    system: str,
    attr_paths: list[str],
    env: dict[str, str],
) -> subprocess.CompletedProcess[str]:
    targets = [flake_pkg_ref(system, p) for p in attr_paths]
    return run(
        ["nix", "build", "--no-link", "--no-write-lock-file", *targets],
        cwd=repo_root,
        env=env,
        check=False,
    )


def short_error(proc: subprocess.CompletedProcess[str]) -> str:
    lines = (proc.stderr or proc.stdout).strip().splitlines()
    return lines[-1] if lines else f"exit code {proc.returncode}"


# --- Rendering ---


def render_status_table(
    introspect: dict[str, dict[str, Any]],
    locked: dict[str, dict[str, Any]],
) -> str:
    if not introspect:
        return "_No packages listed in `pkgs/manifest.nix`._"
    rows = [
        "| Package | Nixpkgs | Locked | Effective | Notes |",
        "| :--- | :--- | :--- | :--- | :--- |",
    ]
    for name, info in sorted(introspect.items()):
        if not info.get("exists"):
            rows.append(f"| `{name}` | _missing_ | `-` | `-` | not found in nixpkgs |")
            continue
        nix_v = info.get("nixpkgsVersion") or "-"
        lock_v = (locked.get(name) or {}).get("version")
        if lock_v and info.get("nixpkgsVersion") and version_older(info["nixpkgsVersion"], lock_v):
            effective = "lock"
            note = "ahead of nixpkgs"
        elif lock_v:
            effective = "nixpkgs"
            note = "stale lock (will clear on update)"
        else:
            effective = "nixpkgs"
            note = "cached via nixpkgs"
        if info.get("hint"):
            note += "; hint"
        rows.append(
            f"| `{name}` | `{nix_v}` | `{lock_v or '-'}` | `{effective}` | {note} |"
        )
    return "\n".join(rows)


def render_summary(
    *,
    updated: list[tuple[str, str, str]],
    cleared: list[tuple[str, str, str]],
    pruned: list[str],
    unchanged_pinned: list[tuple[str, str]],
    unchanged_nixpkgs: list[tuple[str, str]],
    failed: list[tuple[str, str, str]],
    introspect: dict[str, dict[str, Any]],
    locked: dict[str, dict[str, Any]],
) -> str:
    lines: list[str] = []
    if updated:
        lines.append("### Updated Packages")
        for pkg, old_v, new_v in updated:
            lines.append(f"- `{pkg}`: `{old_v}` -> `{new_v}`")
        lines.append("")
    if cleared:
        lines.append("### Cleared from `lock.json` (`nixpkgs` Caught Up)")
        for pkg, old_lock, nix_v in cleared:
            lines.append(f"- `{pkg}`: removed pin `{old_lock}` (`nixpkgs` is at `{nix_v}`; kept in `manifest.nix`)")
        lines.append("")
    if pruned:
        lines.append("### Pruned from `lock.json` (Removed from `manifest.nix`)")
        for pkg in pruned:
            lines.append(f"- `{pkg}`")
        lines.append("")
    if unchanged_pinned:
        lines.append("### Already Up-to-Date (Pinned)")
        for pkg, v in unchanged_pinned:
            lines.append(f"- `{pkg}`: `{v}`")
        lines.append("")
    if unchanged_nixpkgs:
        lines.append("### Already Up-to-Date (on `nixpkgs`)")
        for pkg, v in unchanged_nixpkgs:
            lines.append(f"- `{pkg}`: `{v}`")
        lines.append("")
    if failed:
        lines.append("### Failed Updates (Kept Previous Pin / `nixpkgs`)")
        for pkg, kept, err in failed:
            lines.append(f"- `{pkg}` (kept `{kept}`): `{err}`")
        lines.append("")

    lines.append("### Current Manifest Status")
    lines.append(render_status_table(introspect, locked))
    lines.append("")
    return "\n".join(lines).strip() + "\n"


# --- Main CLI ---


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Update pkgs/lock.json automatically from pkgs/manifest.nix."
    )
    parser.add_argument(
        "packages",
        nargs="*",
        help="Optional package attribute path(s) to target (defaults to all in pkgs/manifest.nix)",
    )
    parser.add_argument(
        "--status",
        action="store_true",
        help="Print current nixpkgs vs lock.json status table (offline, no writes)",
    )
    parser.add_argument(
        "--check",
        action="store_true",
        help="Dry-run: query latest stable upstream versions without modifying pkgs/lock.json",
    )
    parser.add_argument(
        "--no-build",
        action="store_true",
        help="Skip batched nix build verification after prefetching hashes",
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
    lock_path = repo_root / LOCK_REL_PATH
    introspect = eval_introspect(repo_root, args.system)
    lock_data = read_lock(lock_path)
    original_packages = copy.deepcopy(lock_data["packages"])

    available = sorted(introspect.keys())
    targets = args.packages if args.packages else available

    unknown = [p for p in targets if p not in introspect]
    if unknown:
        print(
            f"Error: package(s) not listed in pkgs/manifest.nix: {', '.join(unknown)}",
            file=sys.stderr,
        )
        return 1

    if args.status:
        filtered = {k: introspect[k] for k in targets}
        print(render_status_table(filtered, lock_data["packages"]))
        return 0

    if not targets:
        # Still prune lock.json if user emptied manifest.nix.
        if not args.check and lock_data["packages"]:
            lock_data["packages"] = {}
            write_lock(lock_path, lock_data)
        print("No packages listed in pkgs/manifest.nix.")
        if args.summary_file:
            args.summary_file.write_text("_No packages listed in `pkgs/manifest.nix`._\n", encoding="utf-8")
        return 0

    if args.check:
        rc = 0
        for pkg in targets:
            info = introspect[pkg]
            if not info.get("exists"):
                print(f"[MISSING]    {pkg}: not found in nixpkgs", file=sys.stderr)
                rc = 1
                continue
            nix_v = info.get("nixpkgsVersion")
            lock_v = (lock_data["packages"].get(pkg) or {}).get("version")
            try:
                latest_v, _ = discover_latest_version(info)
            except Exception as exc:  # noqa: BLE001
                print(f"[ERROR]      {pkg}: {exc}", file=sys.stderr)
                if args.strict:
                    rc = 1
                continue
            if not nix_v:
                print(
                    f"[UNKNOWN]    {pkg}: missing nixpkgs version (upstream {latest_v}, lock {lock_v or '-'})",
                    file=sys.stderr,
                )
                if args.strict:
                    rc = 1
                continue
            if not version_older(nix_v, latest_v):
                if lock_v:
                    print(f"[CLEAR]      {pkg}: lock {lock_v} superseded by nixpkgs {nix_v} (upstream {latest_v})")
                else:
                    print(f"[NIXPKGS]    {pkg}: {nix_v} (matches upstream {latest_v})")
            elif lock_v == latest_v:
                print(f"[UP-TO-DATE] {pkg}: pinned {lock_v} (nixpkgs {nix_v})")
            else:
                print(f"[UPDATE]     {pkg}: {lock_v or nix_v} -> {latest_v} (nixpkgs {nix_v})")
        return rc

    env = os.environ.copy()
    env["NIXPKGS_ALLOW_UNFREE"] = "1"

    # Prune entries removed from manifest.nix (when running across full manifest).
    pruned: list[str] = []
    if not args.packages:
        for stale in sorted(set(lock_data["packages"].keys()) - set(introspect.keys())):
            del lock_data["packages"][stale]
            pruned.append(stale)

    updated_candidates: dict[str, tuple[str, str]] = {}
    cleared: list[tuple[str, str, str]] = []
    unchanged_pinned: list[tuple[str, str]] = []
    unchanged_nixpkgs: list[tuple[str, str]] = []
    failed: list[tuple[str, str, str]] = []

    def restore_entry(pkg_name: str) -> None:
        if pkg_name in original_packages:
            lock_data["packages"][pkg_name] = copy.deepcopy(original_packages[pkg_name])
        else:
            lock_data["packages"].pop(pkg_name, None)

    for pkg in targets:
        info = introspect[pkg]
        prev_entry = original_packages.get(pkg)
        prev_lock_v = prev_entry.get("version") if prev_entry else None
        nix_v = info.get("nixpkgsVersion")
        kept_label = f"lock {prev_lock_v}" if prev_lock_v else f"nixpkgs {nix_v or 'unknown'}"

        if not info.get("exists") or not nix_v:
            msg = "attribute not found or missing version in nixpkgs"
            print(f"    FAILED: {pkg}: {msg}", file=sys.stderr)
            failed.append((pkg, kept_label, msg))
            continue

        if not info.get("hasSrc"):
            msg = "package has no `src` derivation attribute"
            print(f"    FAILED: {pkg}: {msg}", file=sys.stderr)
            failed.append((pkg, kept_label, msg))
            continue

        print(f"==> Checking {pkg} (nixpkgs: {nix_v}, locked: {prev_lock_v or 'none'})...")
        try:
            latest_v, latest_tag = discover_latest_version(info)
        except Exception as exc:  # noqa: BLE001
            err_msg = str(exc)
            print(f"    FAILED: {pkg}: {err_msg}", file=sys.stderr)
            failed.append((pkg, kept_label, err_msg))
            continue

        if not version_older(nix_v, latest_v):
            if prev_lock_v:
                print(f"    CLEARED: {pkg}: nixpkgs {nix_v} >= upstream {latest_v} (removed lock {prev_lock_v})")
                lock_data["packages"].pop(pkg, None)
                cleared.append((pkg, prev_lock_v, nix_v))
            else:
                print(f"    NIXPKGS: {pkg}: {nix_v} is current (upstream {latest_v})")
                unchanged_nixpkgs.append((pkg, nix_v))
            continue

        if prev_lock_v == latest_v:
            print(f"    UP-TO-DATE: {pkg}: already pinned at {prev_lock_v}")
            unchanged_pinned.append((pkg, prev_lock_v))
            continue

        print(f"    Prefetching {pkg}: {prev_lock_v or nix_v} -> {latest_v}...")
        try:
            candidate_src = build_candidate_src(info, latest_v, latest_tag)
            active_deps = [k for k, present in (info.get("deps") or {}).items() if present and k in DEP_PREFETCH_ATTRS]
            candidate_entry: dict[str, Any] = {
                "version": latest_v,
                "src": candidate_src,
                "deps": {k: FAKE_HASH for k in active_deps},
            }
            lock_data["packages"][pkg] = candidate_entry
            write_lock(lock_path, lock_data)

            candidate_entry["src"]["hash"] = prefetch_fod_hash(repo_root, args.system, pkg, "src", env)
            write_lock(lock_path, lock_data)

            for dep_key in active_deps:
                sub_attr = DEP_PREFETCH_ATTRS[dep_key]
                candidate_entry["deps"][dep_key] = prefetch_fod_hash(
                    repo_root, args.system, pkg, sub_attr, env
                )
                write_lock(lock_path, lock_data)

            updated_candidates[pkg] = (prev_lock_v or nix_v, latest_v)
        except Exception as exc:  # noqa: BLE001
            restore_entry(pkg)
            write_lock(lock_path, lock_data)
            err_msg = str(exc)
            print(f"    FAILED (kept {kept_label}): {pkg}: {err_msg}", file=sys.stderr)
            failed.append((pkg, kept_label, err_msg))

    write_lock(lock_path, lock_data)

    # Test-build all bumped packages in one parallel call; bisect only on failure.
    verified_pkgs = list(updated_candidates.keys())
    if verified_pkgs and not args.no_build:
        print(f"==> Building {len(verified_pkgs)} updated package(s): {', '.join(verified_pkgs)}...")
        batch = build_packages(repo_root, args.system, verified_pkgs, env)
        if batch.returncode != 0:
            if len(verified_pkgs) == 1:
                pkg = verified_pkgs[0]
                old_v = updated_candidates[pkg][0]
                kept_label = f"lock {original_packages[pkg]['version']}" if pkg in original_packages else f"nixpkgs {old_v}"
                restore_entry(pkg)
                err_msg = short_error(batch)
                print(f"    BUILD FAILED (kept {kept_label}): {pkg}: {err_msg}", file=sys.stderr)
                failed.append((pkg, kept_label, f"build failed: {err_msg}"))
                verified_pkgs = []
            else:
                print("    Batch build failed; bisecting individually...", file=sys.stderr)
                surviving: list[str] = []
                for pkg in verified_pkgs:
                    single = build_packages(repo_root, args.system, [pkg], env)
                    if single.returncode == 0:
                        surviving.append(pkg)
                    else:
                        old_v = updated_candidates[pkg][0]
                        kept_label = (
                            f"lock {original_packages[pkg]['version']}"
                            if pkg in original_packages
                            else f"nixpkgs {old_v}"
                        )
                        restore_entry(pkg)
                        err_msg = short_error(single)
                        print(f"    BUILD FAILED (kept {kept_label}): {pkg}: {err_msg}", file=sys.stderr)
                        failed.append((pkg, kept_label, f"build failed: {err_msg}"))
                verified_pkgs = surviving
            write_lock(lock_path, lock_data)

    updated: list[tuple[str, str, str]] = []
    for pkg in verified_pkgs:
        old_v, new_v = updated_candidates[pkg]
        print(f"    UPDATED: {pkg}: {old_v} -> {new_v}")
        updated.append((pkg, old_v, new_v))

    summary = render_summary(
        updated=updated,
        cleared=cleared,
        pruned=pruned,
        unchanged_pinned=unchanged_pinned,
        unchanged_nixpkgs=unchanged_nixpkgs,
        failed=failed,
        introspect=introspect,
        locked=lock_data["packages"],
    )
    if args.summary_file:
        args.summary_file.write_text(summary, encoding="utf-8")

    if failed and (
        args.strict
        or (not updated and not cleared and not pruned and not unchanged_pinned and not unchanged_nixpkgs)
    ):
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
