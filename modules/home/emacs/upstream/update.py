#!/usr/bin/env python3
"""Update modules/home/emacs/upstream/lock.json directly from upstream Git repos.

Fetches upstream MELPA, GNU ELPA, and NonGNU ELPA recipe registries plus custom
recipes from manifest.nix, queries upstream Git HEAD commits in parallel,
prefetches changed sources into the Nix store to compute exact SRI hashes,
extracts Package-Requires via Emacs, and writes a deterministic lock.json.
"""

from __future__ import annotations

import argparse
from concurrent.futures import ThreadPoolExecutor, as_completed
from datetime import datetime, timezone
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import urllib.error
import urllib.request

MELPA_REPO = "https://github.com/melpa/melpa.git"
GNU_ELPA_PACKAGES_URLS = [
    "https://git.savannah.gnu.org/cgit/emacs/elpa.git/plain/elpa-packages",
    "https://raw.githubusercontent.com/emacsmirror/gnu_elpa/main/elpa-packages",
]
NONGNU_ELPA_PACKAGES_URLS = [
    "https://git.savannah.gnu.org/cgit/emacs/nongnu.git/plain/elpa-packages",
    "https://raw.githubusercontent.com/emacsmirror/nongnu_elpa/main/elpa-packages",
]
GNU_ELPA_GIT = "https://git.savannah.gnu.org/git/emacs/elpa.git"
NONGNU_ELPA_GIT = "https://git.savannah.gnu.org/git/emacs/nongnu.git"
NIX_CMD = ["nix", "--extra-experimental-features", "nix-command flakes"]

# GNU ELPA packages whose standalone repo requires autotools/make or whose
# ELPA-ready layout is maintained on Savannah's externals/<pkg> branch.
PREFER_GNU_ELPA_BRANCH = {
    "auctex",
}


class SexpSymbol(str):
    pass


def parse_sexp(text: str):
    """Minimal, accurate Emacs Lisp S-expression parser for recipe files."""
    tokens = []
    i = 0
    n = len(text)
    while i < n:
        c = text[i]
        if c in " \t\r\n":
            i += 1
        elif c == ";":
            while i < n and text[i] != "\n":
                i += 1
        elif c in "()'":
            tokens.append(c)
            i += 1
        elif c == '"':
            i += 1
            buf = []
            while i < n and text[i] != '"':
                if text[i] == "\\" and i + 1 < n:
                    nxt = text[i + 1]
                    if nxt == "n":
                        buf.append("\n")
                    elif nxt == "t":
                        buf.append("\t")
                    else:
                        buf.append(nxt)
                    i += 2
                else:
                    buf.append(text[i])
                    i += 1
            i += 1  # closing quote
            tokens.append(("STR", "".join(buf)))
        else:
            j = i
            while j < n and text[j] not in ' \t\r\n();"':
                j += 1
            tokens.append(("SYM", text[i:j]))
            i = j

    pos = 0

    def read_expr():
        nonlocal pos
        if pos >= len(tokens):
            raise ValueError("Unexpected EOF while parsing S-expression")
        tok = tokens[pos]
        pos += 1
        if tok == "(":
            lst = []
            while pos < len(tokens) and tokens[pos] != ")":
                if tokens[pos] == ("SYM", "."):
                    pos += 1
                    cdr = read_expr()
                    if pos >= len(tokens) or tokens[pos] != ")":
                        raise ValueError("Expected ')' after dotted pair")
                    pos += 1
                    return (lst, cdr)
                lst.append(read_expr())
            if pos >= len(tokens):
                raise ValueError("Unterminated list in S-expression")
            pos += 1
            return lst
        if tok == "'":
            return [SexpSymbol("quote"), read_expr()]
        if isinstance(tok, tuple):
            kind, val = tok
            if kind == "STR":
                return val
            if val == "nil":
                return None
            if val == "t":
                return True
            if re.fullmatch(r"-?\d+", val):
                return int(val)
            return SexpSymbol(val)
        raise ValueError(f"Unexpected token: {tok!r}")

    forms = []
    while pos < len(tokens):
        forms.append(read_expr())
    return forms


def format_sexp(expr) -> str:
    """Serialize a parsed S-expression back into valid Emacs Lisp."""
    if expr is None:
        return "nil"
    if expr is True:
        return "t"
    if isinstance(expr, SexpSymbol):
        return str(expr)
    if isinstance(expr, str):
        escaped = expr.replace("\\", "\\\\").replace('"', '\\"')
        return f'"{escaped}"'
    if isinstance(expr, int):
        return str(expr)
    if isinstance(expr, list):
        return "(" + " ".join(format_sexp(item) for item in expr) + ")"
    if isinstance(expr, tuple) and len(expr) == 2:
        car_list, cdr = expr
        head = " ".join(format_sexp(item) for item in car_list)
        return f"({head} . {format_sexp(cdr)})"
    raise TypeError(f"Cannot format S-expression: {expr!r}")


def plist_to_dict(items: list) -> dict:
    out = {}
    i = 0
    while i + 1 < len(items):
        key = items[i]
        if isinstance(key, SexpSymbol) and key.startswith(":"):
            out[str(key)] = items[i + 1]
            i += 2
        else:
            i += 1
    return out


def parse_github_url(url: str) -> tuple[str, str] | None:
    m = re.match(r"^https?://github\.com/([^/]+)/([^/]+?)(?:\.git)?/?$", url.strip())
    if not m:
        return None
    return m.group(1), m.group(2)


def run_cmd(cmd: list[str], cwd: Path | None = None, check: bool = True) -> subprocess.CompletedProcess:
    res = subprocess.run(cmd, cwd=cwd, capture_output=True, text=True)
    if check and res.returncode != 0:
        raise RuntimeError(
            f"Command {cmd!r} exited {res.returncode}\nstdout: {res.stdout}\nstderr: {res.stderr}"
        )
    return res


def fetch_url_with_fallback(urls: list[str]) -> str:
    last_err = None
    for url in urls:
        try:
            req = urllib.request.Request(url, headers={"User-Agent": "nix-emacs-upstream-updater/1.0"})
            with urllib.request.urlopen(req, timeout=30) as resp:
                return resp.read().decode("utf-8", errors="replace")
        except (urllib.error.URLError, TimeoutError, OSError) as err:
            last_err = err
    raise RuntimeError(f"Failed to fetch any of {urls}: {last_err}")


def sync_melpa_recipes(cache_dir: Path) -> Path:
    melpa_dir = cache_dir / "melpa"
    if (melpa_dir / ".git").is_dir():
        res = run_cmd(["git", "pull", "--ff-only", "--depth", "1", "origin", "master"], cwd=melpa_dir, check=False)
        if res.returncode != 0:
            run_cmd(["git", "fetch", "--depth", "1", "origin", "master"], cwd=melpa_dir)
            run_cmd(["git", "reset", "--hard", "FETCH_HEAD"], cwd=melpa_dir)
    else:
        melpa_dir.parent.mkdir(parents=True, exist_ok=True)
        run_cmd(["git", "clone", "--depth", "1", MELPA_REPO, str(melpa_dir)])
    return melpa_dir / "recipes"


def load_elpa_registry(urls: list[str], archive_name: str, fallback_git: str, branch_prefix: str) -> dict[str, dict]:
    raw = fetch_url_with_fallback(urls)
    forms = parse_sexp(raw)
    if not forms or not isinstance(forms[0], list):
        raise RuntimeError(f"Unexpected {archive_name} elpa-packages format")

    registry: dict[str, dict] = {}
    for entry in forms[0]:
        if not isinstance(entry, list) or not entry:
            continue
        name = str(entry[0])
        props = plist_to_dict(entry[1:])
        url = props.get(":url")
        branch = props.get(":branch")
        lisp_dir = props.get(":lisp-dir")
        ignored = props.get(":ignored-files")

        use_archive_branch = (
            (archive_name == "gnu-elpa" and name in PREFER_GNU_ELPA_BRANCH)
            or not isinstance(url, str)
            or not url.strip()
            or props.get(":core") is not None
        )

        files_spec = None
        if use_archive_branch:
            repo_url = fallback_git
            repo_branch = f"{branch_prefix}/{name}"
        else:
            repo_url = url.strip()
            repo_branch = branch.strip() if isinstance(branch, str) and branch.strip() else None
            # Translate :lisp-dir / :ignored-files into MELPA :files when needed.
            if isinstance(lisp_dir, str) and lisp_dir.strip():
                ld = lisp_dir.strip().strip("/")
                spec = [f"{ld}/*.el"]
                if isinstance(ignored, list) and ignored:
                    spec.append([SexpSymbol(":exclude")] + [str(x) for x in ignored])
                files_spec = format_sexp(spec)
            elif isinstance(ignored, list) and ignored:
                spec = [SexpSymbol(":defaults"), [SexpSymbol(":exclude")] + [str(x) for x in ignored]]
                files_spec = format_sexp(spec)

        gh = parse_github_url(repo_url)
        if gh:
            recipe = {
                "source": archive_name,
                "fetcher": "github",
                "owner": gh[0],
                "repo": gh[1],
                "url": f"https://github.com/{gh[0]}/{gh[1]}.git",
                "branch": repo_branch,
                "files": files_spec,
            }
        else:
            recipe = {
                "source": archive_name,
                "fetcher": "git",
                "url": repo_url,
                "branch": repo_branch,
                "files": files_spec,
            }
        registry[name] = recipe
    return registry


def load_melpa_recipe(recipes_dir: Path, name: str) -> dict | None:
    recipe_file = recipes_dir / name
    if not recipe_file.is_file():
        return None
    forms = parse_sexp(recipe_file.read_text(encoding="utf-8", errors="replace"))
    if not forms or not isinstance(forms[0], list):
        return None
    props = plist_to_dict(forms[0][1:])
    fetcher = str(props.get(":fetcher", ""))
    repo = props.get(":repo")
    url = props.get(":url")
    branch = props.get(":branch")
    files_raw = props.get(":files")
    files_spec = format_sexp(files_raw) if files_raw is not None else None
    repo_branch = branch.strip() if isinstance(branch, str) and branch.strip() else None

    if fetcher == "github" and isinstance(repo, str):
        owner, repo_name = repo.split("/", 1)
        return {
            "source": "melpa",
            "fetcher": "github",
            "owner": owner,
            "repo": repo_name,
            "url": f"https://github.com/{owner}/{repo_name}.git",
            "branch": repo_branch,
            "files": files_spec,
        }
    if fetcher == "gitlab" and isinstance(repo, str):
        return {
            "source": "melpa",
            "fetcher": "git",
            "url": f"https://gitlab.com/{repo}.git",
            "branch": repo_branch,
            "files": files_spec,
        }
    if fetcher == "codeberg" and isinstance(repo, str):
        return {
            "source": "melpa",
            "fetcher": "git",
            "url": f"https://codeberg.org/{repo}.git",
            "branch": repo_branch,
            "files": files_spec,
        }
    if fetcher == "sourcehut" and isinstance(repo, str):
        return {
            "source": "melpa",
            "fetcher": "git",
            "url": f"https://git.sr.ht/~{repo}",
            "branch": repo_branch,
            "files": files_spec,
        }
    if fetcher == "git" and isinstance(url, str):
        gh = parse_github_url(url)
        if gh:
            return {
                "source": "melpa",
                "fetcher": "github",
                "owner": gh[0],
                "repo": gh[1],
                "url": f"https://github.com/{gh[0]}/{gh[1]}.git",
                "branch": repo_branch,
                "files": files_spec,
            }
        return {
            "source": "melpa",
            "fetcher": "git",
            "url": url,
            "branch": repo_branch,
            "files": files_spec,
        }
    return None


def resolve_recipe(
    name: str,
    custom_recipes: dict,
    extra_files: dict,
    melpa_dir: Path,
    gnu_elpa: dict[str, dict],
    nongnu_elpa: dict[str, dict],
) -> dict:
    recipe = None
    if name in custom_recipes:
        c = custom_recipes[name]
        fetcher = c.get("fetcher", "github")
        if fetcher == "github":
            owner = c["owner"]
            repo = c["repo"]
            recipe = {
                "source": "custom",
                "fetcher": "github",
                "owner": owner,
                "repo": repo,
                "url": f"https://github.com/{owner}/{repo}.git",
                "branch": c.get("branch"),
                "files": c.get("files"),
            }
        else:
            recipe = {
                "source": "custom",
                "fetcher": "git",
                "url": c["url"],
                "branch": c.get("branch"),
                "files": c.get("files"),
            }
    else:
        melpa = load_melpa_recipe(melpa_dir, name)
        if melpa is not None:
            recipe = melpa
        elif name in gnu_elpa:
            recipe = dict(gnu_elpa[name])
        elif name in nongnu_elpa:
            recipe = dict(nongnu_elpa[name])

    if recipe is None:
        raise RuntimeError(f"No upstream recipe found for Emacs package '{name}' in customRecipes, MELPA, GNU ELPA, or NonGNU ELPA")

    if name in extra_files:
        recipe = dict(recipe)
        recipe["files"] = extra_files[name]
    return recipe


def ls_remote_head(url: str, branch: str | None) -> str:
    ref = f"refs/heads/{branch}" if branch else "HEAD"
    res = run_cmd(["git", "ls-remote", url, ref], check=False)
    if res.returncode != 0 or not res.stdout.strip():
        if branch:
            # Retry matching exact ref name (some repos use tags or short refs)
            res = run_cmd(["git", "ls-remote", url, branch], check=False)
        if res.returncode != 0 or not res.stdout.strip():
            raise RuntimeError(f"git ls-remote failed for {url} ({ref}): {res.stderr.strip()}")
    first_line = res.stdout.strip().splitlines()[0]
    return first_line.split()[0]


def fetch_github_commit_date(owner: str, repo: str, rev: str, fallback: str) -> str:
    url = f"https://api.github.com/repos/{owner}/{repo}/commits/{rev}"
    headers = {
        "User-Agent": "nix-dots-emacs-updater/1.0",
        "Accept": "application/vnd.github+json",
    }
    token = os.environ.get("GITHUB_TOKEN") or os.environ.get("GH_TOKEN")
    if token:
        headers["Authorization"] = f"Bearer {token}"
    req = urllib.request.Request(url, headers=headers)
    try:
        with urllib.request.urlopen(req, timeout=15) as resp:
            data = json.loads(resp.read().decode("utf-8", errors="replace"))
        iso_date = (
            data.get("commit", {}).get("committer", {}).get("date")
            or data.get("commit", {}).get("author", {}).get("date")
            or ""
        )
        m = re.match(r"^(\d{4})-(\d{2})-(\d{2})", iso_date)
        if m:
            return f"{m.group(1)}{m.group(2)}{m.group(3)}"
    except Exception:
        pass
    return fallback


def prefetch_source(recipe: dict, rev: str, work_dir: Path, fallback_date: str | None = None) -> tuple[str, str, str]:
    """Prefetch upstream source and compute exact Nix SRI NAR hash.

    Returns (sri_hash, unpacked_path, date_yyyymmdd).
    """
    today = datetime.now(timezone.utc).strftime("%Y%m%d")
    if recipe["fetcher"] == "github":
        tarball_url = f"https://github.com/{recipe['owner']}/{recipe['repo']}/archive/{rev}.tar.gz"
        res = run_cmd([*NIX_CMD, "store", "prefetch-file", "--unpack", "--json", tarball_url])
        data = json.loads(res.stdout)
        date_str = fetch_github_commit_date(
            recipe["owner"],
            recipe["repo"],
            rev,
            fallback_date or today,
        )
        return data["hash"], data["storePath"], date_str

    # Non-GitHub Git repo: shallow fetch exact commit (works cleanly for Savannah
    # externals/<pkg> and elpa/<pkg> branches), remove .git, and compute exact
    # NAR SRI hash matching pkgs.fetchgit { inherit url rev hash; }.
    safe_slug = re.sub(r"[^a-zA-Z0-9._-]+", "_", f"{recipe['url']}_{rev[:12]}")
    checkout_dir = work_dir / safe_slug
    if checkout_dir.exists():
        import shutil
        shutil.rmtree(checkout_dir)
    checkout_dir.mkdir(parents=True, exist_ok=True)

    run_cmd(["git", "init", "-q"], cwd=checkout_dir)
    run_cmd(["git", "remote", "add", "origin", recipe["url"]], cwd=checkout_dir)
    branch = recipe.get("branch")
    fetch_res = run_cmd(["git", "fetch", "--depth", "1", "origin", rev], cwd=checkout_dir, check=False)
    if fetch_res.returncode != 0 and branch:
        run_cmd(["git", "fetch", "--depth", "1", "origin", f"refs/heads/{branch}"], cwd=checkout_dir)
    elif fetch_res.returncode != 0:
        run_cmd(["git", "fetch", "--depth", "1", "origin", "HEAD"], cwd=checkout_dir)
    run_cmd(["git", "checkout", "-q", rev], cwd=checkout_dir)

    date_res = run_cmd(["git", "show", "-s", "--format=%cd", "--date=format:%Y%m%d", "HEAD"], cwd=checkout_dir, check=False)
    date_str = date_res.stdout.strip() if date_res.returncode == 0 and re.fullmatch(r"\d{8}", date_res.stdout.strip()) else today

    import shutil
    shutil.rmtree(checkout_dir / ".git")
    hash_res = run_cmd([*NIX_CMD, "hash", "path", str(checkout_dir)])
    return hash_res.stdout.strip(), str(checkout_dir), date_str


EMACS_EXTRACT_REQS_EL = r"""
(require 'cl-lib)
(require 'json)
(require 'package)
(require 'subr-x)

(defun ar-extract-reqs-from-pkg-el (file)
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (let ((form (ignore-errors (read (current-buffer)))))
      (when (and (listp form) (eq (car form) 'define-package))
        (let ((reqs (nth 4 form)))
          (when (and (listp reqs) (eq (car reqs) 'quote))
            (setq reqs (cadr reqs)))
          (when (listp reqs)
            (mapcar (lambda (r) (symbol-name (if (consp r) (car r) r))) reqs)))))))

(defun ar-extract-reqs-from-el (file)
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (or
     (when-let* ((info (ignore-errors (package-buffer-info)))
                 (reqs (package-desc-reqs info)))
       (mapcar (lambda (r) (symbol-name (car r))) reqs))
     (when (re-search-forward "^;+\\s-*Package-Requires:\\s-*\\((.*\\)" nil t)
       (let ((start (match-beginning 1)))
         (goto-char start)
         ;; Strip leading comment semicolons on continuation lines
         (let ((raw (buffer-substring-no-properties start (min (point-max) (+ start 2000)))))
           (setq raw (replace-regexp-in-string "\n;+" "\n" raw))
           (let ((parsed (ignore-errors (car (read-from-string raw)))))
             (when (listp parsed)
               (mapcar (lambda (r) (symbol-name (if (consp r) (car r) r))) parsed)))))))))

(defun ar-find-candidate-files (dir pkg-name)
  (let* ((pkg-el (format "%s-pkg.el" pkg-name))
         (main-el (format "%s.el" pkg-name))
         (found-pkg nil)
         (found-main nil)
         (all-el nil))
    (dolist (f (directory-files-recursively dir "\\.el\\'" nil))
      (let ((base (file-name-nondirectory f)))
        (unless (or (string-match-p "/\\(\\.git\\|test\\|tests\\|examples\\)/" f)
                    (string-match-p "-tests?\\.el\\'" base)
                    (string-equal base ".dir-locals.el"))
          (when (string-equal base pkg-el) (push f found-pkg))
          (when (string-equal base main-el) (push f found-main))
          (push f all-el))))
    (list (car (sort found-pkg (lambda (a b) (< (length a) (length b)))))
          (car (sort found-main (lambda (a b) (< (length a) (length b)))))
          (sort all-el (lambda (a b) (< (length a) (length b)))))))

(let* ((input-file (car command-line-args-left))
       (json-object-type 'alist)
       (json-array-type 'list)
       (items (json-read-file input-file))
       (result (make-hash-table :test 'equal)))
  (dolist (item items)
    (let* ((pkg (alist-get 'name item))
           (dir (alist-get 'path item))
           (cands (ar-find-candidate-files dir pkg))
           (pkg-el (nth 0 cands))
           (main-el (nth 1 cands))
           (all-el (nth 2 cands))
           (reqs (or (and pkg-el (ar-extract-reqs-from-pkg-el pkg-el))
                     (and main-el (ar-extract-reqs-from-el main-el))
                     (let ((acc nil))
                       (dolist (f all-el)
                         (dolist (r (ar-extract-reqs-from-el f))
                           (cl-pushnew r acc :test #'equal)))
                       (nreverse acc)))))
      (puthash pkg (vconcat (delete-dups (delq nil reqs))) result)))
  (princ (json-encode result)))
"""


def extract_dependencies_batch(items: list[dict]) -> dict[str, list[str]]:
    if not items:
        return {}
    with tempfile.TemporaryDirectory() as td:
        in_path = Path(td) / "items.json"
        el_path = Path(td) / "extract.el"
        in_path.write_text(json.dumps(items), encoding="utf-8")
        el_path.write_text(EMACS_EXTRACT_REQS_EL, encoding="utf-8")
        res = run_cmd(["emacs", "--batch", "-Q", "--script", str(el_path), str(in_path)])
        return json.loads(res.stdout)


def load_manifest(manifest_path: Path) -> dict:
    res = run_cmd([*NIX_CMD, "eval", "--impure", "--json", "--file", str(manifest_path)])
    return json.loads(res.stdout)


def default_upstream_dir() -> Path:
    res = run_cmd(["git", "rev-parse", "--show-toplevel"], check=False)
    if res.returncode == 0 and res.stdout.strip():
        candidate = Path(res.stdout.strip()) / "modules/home/emacs/upstream"
        if candidate.is_dir():
            return candidate
    return Path("modules/home/emacs/upstream")


def main() -> int:
    parser = argparse.ArgumentParser(description="Update Emacs upstream Git lock.json")
    parser.add_argument(
        "--dir",
        type=Path,
        default=default_upstream_dir(),
        help="Path to upstream directory containing manifest.nix and lock.json",
    )
    parser.add_argument(
        "--package",
        action="append",
        default=[],
        help="Update only the specified package(s) (repeatable)",
    )
    parser.add_argument("--force", action="store_true", help="Re-prefetch even if commit rev is unchanged")
    parser.add_argument("--check", action="store_true", help="Check for available upstream updates without writing lock.json")
    parser.add_argument("--summary-file", type=Path, help="Optional file to write a Markdown update summary")
    parser.add_argument("--workers", type=int, default=16, help="Concurrent git/prefetch workers")
    args = parser.parse_args()

    upstream_dir = args.dir.resolve()
    manifest_path = upstream_dir / "manifest.nix"
    lock_path = upstream_dir / "lock.json"

    if not manifest_path.is_file():
        print(f"error: manifest not found at {manifest_path}", file=sys.stderr)
        return 2

    manifest = load_manifest(manifest_path)
    builtins_set = set(manifest["builtinPackages"])
    native_set = set(manifest["nixNativePackages"])
    custom_recipes = manifest.get("customRecipes", {})
    extra_requires: dict[str, list[str]] = manifest.get("extraRequires", {})
    extra_files: dict[str, str] = manifest.get("extraFiles", {})
    direct_packages = list(manifest["packages"])
    target_packages = set(args.package)

    old_lock = {"schemaVersion": 1, "packages": {}}
    if lock_path.is_file():
        old_lock = json.loads(lock_path.read_text(encoding="utf-8"))
    old_pkgs: dict[str, dict] = old_lock.get("packages", {})

    cache_root = Path(os.environ.get("XDG_CACHE_HOME", Path.home() / ".cache")) / "nix-emacs-upstream"
    print("Syncing upstream recipe registries (MELPA, GNU ELPA, NonGNU ELPA)...", flush=True)
    melpa_recipes_dir = sync_melpa_recipes(cache_root)
    gnu_elpa = load_elpa_registry(GNU_ELPA_PACKAGES_URLS, "gnu-elpa", GNU_ELPA_GIT, "externals")
    nongnu_elpa = load_elpa_registry(NONGNU_ELPA_PACKAGES_URLS, "nongnu-elpa", NONGNU_ELPA_GIT, "elpa")

    resolved: dict[str, dict] = {}
    head_cache: dict[tuple[str, str | None], str] = {}
    prefetch_cache: dict[tuple[str, str], tuple[str, str, str]] = {}
    pending = list(dict.fromkeys(direct_packages))

    with tempfile.TemporaryDirectory(prefix="nix-emacs-prefetch-") as prefetch_tmp:
        prefetch_work_dir = Path(prefetch_tmp)
        while pending:
            wave = [p for p in pending if p not in resolved and p not in builtins_set and p not in native_set]
            pending = []
            if not wave:
                break

            # 1. Resolve recipe for each package in this wave.
            wave_recipes = {
                name: resolve_recipe(name, custom_recipes, extra_files, melpa_recipes_dir, gnu_elpa, nongnu_elpa)
                for name in wave
            }

            # 2. Determine which repos need git ls-remote.
            ls_remote_keys = set()
            for name, rec in wave_recipes.items():
                # If --package is specified, reuse existing rev for untouched packages.
                if target_packages and name not in target_packages and name in old_pkgs:
                    continue
                key = (rec["url"], rec.get("branch"))
                if key not in head_cache:
                    ls_remote_keys.add(key)

            if ls_remote_keys:
                print(f"Checking upstream Git HEAD for {len(ls_remote_keys)} repositories...", flush=True)
                with ThreadPoolExecutor(max_workers=args.workers) as pool:
                    futs = {pool.submit(ls_remote_head, url, branch): (url, branch) for url, branch in ls_remote_keys}
                    for fut in as_completed(futs):
                        key = futs[fut]
                        head_cache[key] = fut.result()

            # 3. Determine which packages need prefetching.
            to_prefetch_keys: dict[tuple[str, str], dict] = {}
            wave_revs: dict[str, str] = {}
            reused: set[str] = set()

            for name, rec in wave_recipes.items():
                if target_packages and name not in target_packages and name in old_pkgs:
                    rev = old_pkgs[name]["rev"]
                else:
                    rev = head_cache[(rec["url"], rec.get("branch"))]
                wave_revs[name] = rev

                prev = old_pkgs.get(name)
                same_recipe = (
                    prev is not None
                    and not args.force
                    and prev.get("rev") == rev
                    and prev.get("fetcher") == rec["fetcher"]
                    and prev.get("url") == rec["url"]
                    and isinstance(prev.get("requires"), list)
                )
                if same_recipe:
                    merged_reqs = sorted(
                        {
                            r
                            for r in list(prev["requires"]) + list(extra_requires.get(name, []))
                            if r and r != name and r not in builtins_set
                        }
                    )
                    updated_prev = dict(prev)
                    updated_prev["requires"] = merged_reqs
                    if rec.get("files") is not None:
                        updated_prev["files"] = rec["files"]
                    else:
                        updated_prev.pop("files", None)
                    resolved[name] = updated_prev
                    reused.add(name)
                    for dep in merged_reqs:
                        if dep not in resolved and dep not in builtins_set and dep not in native_set:
                            pending.append(dep)
                else:
                    pkey = (rec["url"], rev)
                    if pkey not in prefetch_cache:
                        to_prefetch_keys[pkey] = (rec, prev.get("date") if prev and prev.get("rev") == rev else None)

            # 4. Prefetch new/changed sources in parallel.
            if to_prefetch_keys:
                print(f"Prefetching {len(to_prefetch_keys)} upstream Git sources into Nix store...", flush=True)
                with ThreadPoolExecutor(max_workers=min(args.workers, 8)) as pool:
                    futs = {
                        pool.submit(prefetch_source, rec, rev, prefetch_work_dir, fallback_date): (url, rev)
                        for (url, rev), (rec, fallback_date) in to_prefetch_keys.items()
                    }
                    for fut in as_completed(futs):
                        pkey = futs[fut]
                        prefetch_cache[pkey] = fut.result()

            # 5. Extract Package-Requires via Emacs for newly prefetched packages.
            need_reqs = []
            for name, rec in wave_recipes.items():
                if name in reused:
                    continue
                rev = wave_revs[name]
                _, store_path, _ = prefetch_cache[(rec["url"], rev)]
                need_reqs.append({"name": name, "path": store_path})

            extracted = extract_dependencies_batch(need_reqs)

            for name, rec in wave_recipes.items():
                if name in reused:
                    continue
                rev = wave_revs[name]
                sri_hash, _, date_str = prefetch_cache[(rec["url"], rev)]
                raw_reqs = list(extracted.get(name, [])) + list(extra_requires.get(name, []))
                reqs = sorted({r for r in raw_reqs if r and r != name and r not in builtins_set})

                entry = {
                    "source": rec["source"],
                    "fetcher": rec["fetcher"],
                    "url": rec["url"],
                    "rev": rev,
                    "date": date_str,
                    "hash": sri_hash,
                    "requires": reqs,
                }
                if rec["fetcher"] == "github":
                    entry["owner"] = rec["owner"]
                    entry["repo"] = rec["repo"]
                if rec.get("branch"):
                    entry["branch"] = rec["branch"]
                if rec.get("files") is not None:
                    entry["files"] = rec["files"]

                resolved[name] = entry
                for dep in reqs:
                    if dep not in resolved and dep not in builtins_set and dep not in native_set:
                        pending.append(dep)

    # Sort deterministically.
    sorted_packages = {k: resolved[k] for k in sorted(resolved)}

    added = sorted(set(sorted_packages) - set(old_pkgs))
    removed = sorted(set(old_pkgs) - set(sorted_packages))
    updated = sorted(
        k
        for k in set(sorted_packages) & set(old_pkgs)
        if sorted_packages[k]["rev"] != old_pkgs[k].get("rev")
        or sorted_packages[k]["hash"] != old_pkgs[k].get("hash")
        or sorted_packages[k].get("files") != old_pkgs[k].get("files")
        or sorted_packages[k]["requires"] != old_pkgs[k].get("requires")
    )

    print(
        f"\nResolved {len(sorted_packages)} upstream packages: "
        f"{len(updated)} updated, {len(added)} added, {len(removed)} removed, "
        f"{len(sorted_packages) - len(updated) - len(added)} unchanged."
    )

    summary_lines = []
    if updated:
        summary_lines.append("### Updated packages")
        for k in updated:
            old_rev = (old_pkgs[k].get("rev") or "")[:8]
            new_rev = sorted_packages[k]["rev"][:8]
            summary_lines.append(f"- `{k}`: `{old_rev}` -> `{new_rev}`")
    if added:
        summary_lines.append("### Added packages")
        for k in added:
            summary_lines.append(f"- `{k}` (`{sorted_packages[k]['rev'][:8]}`)")
    if removed:
        summary_lines.append("### Removed packages")
        for k in removed:
            summary_lines.append(f"- `{k}`")

    if args.summary_file:
        args.summary_file.write_text("\n".join(summary_lines) + "\n", encoding="utf-8")

    if args.check:
        if updated or added or removed:
            for line in summary_lines:
                print(line)
            return 1
        return 0

    new_lock = {
        "schemaVersion": 1,
        "generatedAt": datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ"),
        "packages": sorted_packages,
    }
    lock_path.write_text(json.dumps(new_lock, indent=2, sort_keys=False) + "\n", encoding="utf-8")
    print(f"Wrote {lock_path}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
