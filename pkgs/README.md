# Upstream-Tracked Packages (`pkgs/manifest.nix` + `pkgs/lock.json`)

Keep lagging `nixpkgs` packages on their latest **stable** upstream releases by adding their names to **one plain list** in [`pkgs/manifest.nix`](manifest.nix)—no per-package folders, no Nix derivations, and no manual hashes.

## Quick Start: Adding a Package

1. Add the `nixpkgs` attribute name (or dotted path like `"python3Packages.httpx"`) to `packages` in [`pkgs/manifest.nix`](manifest.nix):
   ```nix
   {
     packages = [
       "brave"
       "brave-origin"
       "ripgrep"
       "python3Packages.httpx"
     ];
     hints = { ... };
   }
   ```
2. Either:
   - **Commit and push to `master`**: [`.github/workflows/upstream-packages-update.yml`](../.github/workflows/upstream-packages-update.yml) triggers automatically on `pkgs/manifest.nix` changes, updates `pkgs/lock.json`, test-builds every bumped package, and auto-merges the PR; **or**
   - **Run locally right away**:
     ```bash
     nix run .#update-upstream-packages -- ripgrep
     ```

## Removing a Package

Delete its name from `packages` in [`pkgs/manifest.nix`](manifest.nix). The overlay stops overriding it immediately, and the next updater run removes its entry from `pkgs/lock.json`.

## How It Works

- **Auto-discovery from `nixpkgs`:** [`pkgs/update.py`](update.py) inspects each listed `nixpkgs` package (`src`, tag prefix, and secondary dependency FODs) and automatically queries GitHub, GitLab, Forgejo/Codeberg, PyPI, crates.io, npm, or RubyGems for the latest **stable** release (skipping alpha/beta/rc/dev/nightly tags and drafts).
- **Nix-verified hashes & build testing:** Source and dependency hashes (Cargo `fetchCargoVendor`/`cargoDeps`, Go `goModules`/`vendorHash`, npm, pnpm, Yarn, Mix, Zig, Maven, Composer) are computed directly by Nix and written to [`pkgs/lock.json`](lock.json). All bumped packages are batch-built in parallel before saving.
- **No-downgrade guard & auto-clearing:** Whenever `nixpkgs >= lock`, [`overlays/default.nix`](../overlays/default.nix) automatically serves the `nixpkgs` package (`cache.nixos.org`). On the next run, the updater clears that caught-up entry from `pkgs/lock.json` while keeping the package name in `pkgs/manifest.nix` so future upstream releases are picked up automatically.
- **Failure isolation:** If a package fails to resolve or fails to build, it keeps its previous working pin in `pkgs/lock.json` (or stays on `nixpkgs` if newly added), all other packages still update, and the error is reported in the CLI/PR summary.
- **Dotted attribute paths:** Supports top-level packages (`"brave"`), Python sets (`"python3Packages.foo"` via `python3.override { packageOverrides = ...; }`), `overrideScope` sets (`luaPackages`, `haskellPackages`), and arbitrary nested attrsets (`vimPlugins.foo`, `a.b.c`).

## Optional 1-Line `hints` (Non-Standard Upstreams Only)

Only add an entry under `hints` in [`pkgs/manifest.nix`](manifest.nix) if a package's upstream version cannot be guessed from `nixpkgs`'s `src` alone (for example, Brave mixes desktop, origin, beta, nightly, and Android tags in one GitHub repository):

| Hint Key | Purpose | Example |
| :--- | :--- | :--- |
| `versionUrl` | Plain-text or HTML URL returning the latest version | `brave.versionUrl = "https://versions.brave.com/latest/release-linux-x64.version";` |
| `redirectUrl` | HTTP 3xx URL whose `Location` header contains the version (requires `regex`) | `foo.redirectUrl = "https://example.com/latest";` |
| `regex` | Capture group 1 regex for `versionUrl` or `redirectUrl` | `foo.regex = "/v([0-9.]+)/";` |
| `stripPrefix` | Prefix to strip from extracted version | `foo.stripPrefix = "v";` |
| `url` | Alternate forge repo URL when `src` uses a CDN/mirror | `foo.url = "https://github.com/org/foo";` |
| `tagPrefix` | Explicit tag prefix override (auto-detected by default) | `foo.tagPrefix = "rust-v";` |
| `srcUrl` | Custom download URL template containing `${version}` | `foo.srcUrl = "https://cdn.example.com/foo-${version}.tar.xz";` |
| `versionRegex` | Filter regex for GitHub/GitLab/Codeberg release/tag names | `foo.versionRegex = "^cli-v([0-9.]+)$";` |

## CLI Commands

```bash
# Offline status table (nixpkgs vs lock.json vs effective source)
nix run .#update-upstream-packages -- --status

# Dry-run: check latest stable upstream versions without editing pkgs/lock.json
nix run .#update-upstream-packages -- --check

# Update all packages in pkgs/manifest.nix (prefetch + parallel build test)
nix run .#update-upstream-packages

# Update specific package(s) only
nix run .#update-upstream-packages -- brave brave-origin

# Fast hash-only update without local test-build
nix run .#update-upstream-packages -- --no-build ripgrep
```

For daily CI schedule, auto-merge setup, and optional private binary caches (`Mic92/hestia@v3`, `niks3` + R2, FlakeHub Cache), see [`docs/Instructions.md`](../docs/Instructions.md#11-github-actions-automation--upstream-packages-pkgs).
