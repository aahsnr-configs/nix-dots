# How GitHub Workflows Are Set Up in `rfaulhaber/dotfiles`

A plain-English breakdown of the GitHub Actions setup in [`rfaulhaber/dotfiles`](https://github.com/rfaulhaber/dotfiles) (a NixOS + macOS + Doom Emacs dotfiles repo managing 8 machines).

---

## The Big Picture

Instead of doing heavy Nix builds on GitHub's cloud servers, this repo splits work into **two worlds**:

1. **GitHub's cloud runners** (`ubuntu-latest`, `macos-latest`) do **safe, fast, or macOS-only work**:
   - Checking Pull Requests (evaluating Nix configs and linting Doom Emacs Elisp) — safe even for untrusted forks because cloud runners cannot touch the home network.
   - Building the single macOS machine (`eos`), because none of the author's Linux home servers can build Apple Silicon (`aarch64-darwin`).
2. **Self-hosted home runners** (`vulcan` for `x86_64-linux`, `prometheus` Raspberry Pi 5 for `aarch64-linux`) do **heavy Linux builds and scheduled updates**:
   - Building every Linux machine directly into the home server's `/nix/store`.
   - Because each runner host also runs **Harmonia** (a Nix binary cache), building a machine automatically caches it for the whole home fleet. When the author later runs `deploy-rs` or `nixos-rebuild`, machines just download the pre-built result instead of compiling.

```mermaid
flowchart LR
  PR["Pull Request"] --> Eval["eval.yml\n(GitHub Ubuntu)"]
  PR --> Doom["doom-lint.yml\n(GitHub Ubuntu)"]

  Main["Push to main"] --> BuildLinux["build-and-cache.yml\n7 Linux hosts\n(Self-hosted vulcan + prometheus)"]
  BuildLinux --> Harmonia["Host /nix/store\nserved by Harmonia"]

  Main --> EosEval["eos-eval\n(GitHub macOS)"]
  EosEval --> EosCheck["eos-check\n(Self-hosted vulcan)"]
  EosCheck -- "missing from cache" --> EosBuild["eos build + sign\n(GitHub macOS)"]
  EosBuild --> EosPub["eos-publish\n(Self-hosted vulcan :4966)"]

  Nightly["Daily 00:00 UTC"] --> FlakeUp["flake-update.yml\n(Self-hosted)"]
  Weekly["Sunday 04:00 UTC"] --> OciUp["oci-update.yml\n(Self-hosted)"]
```

---

## Single Source of Truth: `.github/hosts.json`

Every workflow reads [`.github/hosts.json`](https://github.com/rfaulhaber/dotfiles/blob/main/.github/hosts.json) so adding or removing a Linux host only takes a one-line edit:

| Host | Runner Label | Runs On | Architecture |
| --- | --- | --- | --- |
| `hyperion`, `atlas`, `janus`, `vulcan` | `nix` | `vulcan` (home server) | `x86_64-linux` |
| `prometheus`, `pallas`, `hecate` | `nix-aarch64` | `prometheus` (Raspberry Pi 5) | `aarch64-linux` |

*(The macOS machine `eos` is intentionally left out of `hosts.json` and handled separately in `build-and-cache.yml`.)*

[`.github/actionlint.yaml`](https://github.com/rfaulhaber/dotfiles/blob/main/.github/actionlint.yaml) registers `nix` and `nix-aarch64` as valid self-hosted labels so `actionlint` does not complain.

---

## The 5 Workflows Explained Simply

### 1. [`eval.yml`](https://github.com/rfaulhaber/dotfiles/blob/main/.github/workflows/eval.yml) — Fast PR Sanity Check
- **When it runs:** Every Pull Request and every push to `main`.
- **Where it runs:** GitHub-hosted `ubuntu-latest` (never touches the home LAN, so fork PRs are safe).
- **What it does:**
  1. Reads `.github/hosts.json` with `jq` to build a 7-host matrix.
  2. Installs Nix (`DeterminateSystems/nix-installer-action@v22`) and evaluates (`nix eval`) every Linux host's system derivation. Even `aarch64-linux` hosts can be *evaluated* on `x86_64` Ubuntu.
  3. Collects both `config.warnings` and `lib.warn` messages from stderr, uploads them as artifacts, and runs a final `warnings` job that deduplicates them across all 7 hosts into clean GitHub PR annotations and a job summary.

### 2. [`doom-lint.yml`](https://github.com/rfaulhaber/dotfiles/blob/main/.github/workflows/doom-lint.yml) — Doom Emacs Elisp Check
- **When it runs:** Pull Requests and pushes to `main` that touch `doom.d/**`, `.github/scripts/check-doom-elisp.nu`, or `doom-lint.yml`.
- **Where it runs:** GitHub-hosted `ubuntu-latest`.
- **What it does:** Runs [`check-doom-elisp.nu`](https://github.com/rfaulhaber/dotfiles/blob/main/.github/scripts/check-doom-elisp.nu) using `emacs-nox` in two quick passes:
  1. **Reader pass** over every `doom.d/**/*.el` file (catches unbalanced parentheses and syntax errors).
  2. **Byte-compile pass** over `doom.d/autoload/*.el` only, turning real bug warnings (wrong argument counts, empty bodies, obsolete forms) into hard errors while ignoring missing-package noise.

### 3. [`build-and-cache.yml`](https://github.com/rfaulhaber/dotfiles/blob/main/.github/workflows/build-and-cache.yml) — Build & Cache Every Machine
- **When it runs:** Pushes to `main` (and manual dispatch). Cancels older in-flight runs if a new commit is pushed.
- **What it does in two parallel tracks:**
  - **Linux track (`hosts` → `build`):** Builds all 7 Linux hosts in parallel on `vulcan` (`nix`) and `prometheus` (`nix-aarch64`). Because the runners talk directly to each host's Nix daemon, the built closures land straight in `/nix/store`, where Harmonia immediately serves them to the rest of the fleet.
  - **macOS track (`eos-eval` → `eos-check` → `eos` → `eos-publish`):**
    1. A GitHub-hosted `macos-latest` runner evaluates `eos`'s output path (Linux can't evaluate it due to Doom Emacs import-from-derivation).
    2. `vulcan` checks if `/var/lib/eos-cache/<hash>.narinfo` already exists. If it does, **the ~1-hour macOS build is skipped**.
    3. If missing, `macos-latest` builds `eos`, runs [`eos-cache-export.nu`](https://github.com/rfaulhaber/dotfiles/blob/main/.github/scripts/eos-cache-export.nu) to export **only the paths not already on public caches**, signs them with the `EOS_CACHE_SIGNING_KEY` secret, and uploads an uncompressed artifact.
    4. `vulcan` downloads the artifact and runs [`eos-cache-publish.nu`](https://github.com/rfaulhaber/dotfiles/blob/main/.github/scripts/eos-cache-publish.nu) to atomically place the files into `/var/lib/eos-cache` (served statically on port `4966` over Netbird, pruned after 14 days by [`nix/hosts/vulcan/eos-cache.nix`](https://github.com/rfaulhaber/dotfiles/blob/main/nix/hosts/vulcan/eos-cache.nix)).

### 4. [`flake-update.yml`](https://github.com/rfaulhaber/dotfiles/blob/main/.github/workflows/flake-update.yml) — Daily Flake Update + Full Build Gate
- **When it runs:** Daily at `00:00 UTC` (and manual dispatch). Never cancels mid-run (`cancel-in-progress: false`) so it doesn't leave an orphan branch without a PR.
- **Where it runs:** Self-hosted runners (`vulcan` and `prometheus`).
- **What it does (3 stages):**
  1. **`prepare`:** [`check-nixpkgs-stale.nu`](https://github.com/rfaulhaber/dotfiles/blob/main/.github/scripts/check-nixpkgs-stale.nu) checks if `nixos-unstable` has moved since `flake.lock`. If yes, [`update-inputs.nu`](https://github.com/rfaulhaber/dotfiles/blob/main/.github/scripts/update-inputs.nu) runs `nix flake update`, records the before/after input diff, and pushes a date-stamped branch `flake-update-YYYYMMDD`.
  2. **`build`:** Builds all 7 Linux hosts against that update branch (`fail-fast: false`, so one broken host doesn't hide the rest). Each host writes a JSON report with pass/fail status, build time, last 20 lines of error output if failed, and eval warnings — **and caches the built closures in `/nix/store` along the way**.
  3. **`finalize`:** [`merge-reports.nu`](https://github.com/rfaulhaber/dotfiles/blob/main/.github/scripts/merge-reports.nu) verifies all 7 hosts reported in, then [`create-pr.nu`](https://github.com/rfaulhaber/dotfiles/blob/main/.github/scripts/create-pr.nu) opens (or updates) a PR with an input-diff table, a per-host pass/fail table with expandable error logs, and deduplicated warnings.

### 5. [`oci-update.yml`](https://github.com/rfaulhaber/dotfiles/blob/main/.github/workflows/oci-update.yml) — Weekly Container Digest Refresh
- **When it runs:** Weekly on Sunday at `04:00 UTC` (and manual dispatch, with an optional `dry_run` toggle).
- **Where it runs:** Self-hosted `vulcan` (`nix`) — partly to reuse the local Nix store and partly to avoid Docker Hub anonymous rate limits on GitHub's shared IPs.
- **What it does:**
  1. Runs `bin/update-oci-digests.nu` with `skopeo` to check pinned container images in `nix/hosts/*/oci-images.json`.
  2. If any digests moved, [`commit-oci-digests.nu`](https://github.com/rfaulhaber/dotfiles/blob/main/.github/scripts/commit-oci-digests.nu) pushes an `oci-update-YYYYMMDD` branch.
  3. [`oci-create-pr.nu`](https://github.com/rfaulhaber/dotfiles/blob/main/.github/scripts/oci-create-pr.nu) opens (or updates) a PR grouped by host, calling out any hosts that failed `nix eval`, any retired tags that couldn't be fetched, and any pinned versions that have newer upstream releases.

---

## How Self-Hosted Runners & Security Are Set Up

Defined declaratively in [`nix/modules/linux/services/github-runner/default.nix`](https://github.com/rfaulhaber/dotfiles/blob/main/nix/modules/linux/services/github-runner/default.nix):

- **Ephemeral runners (`ephemeral = true`):** Each runner wipes its state and re-registers after every single job using a SOPS-managed fine-grained PAT (`Administration: read/write`), so nothing leaks between jobs on a public repo.
- **`allowed-users`, never `trusted-users`:** The runner systemd `DynamicUser`s can ask the host Nix daemon to build derivations, but **cannot** pass custom `extra-substituters` or unsigned paths via `NIX_CONFIG`.
- **PRs never run on self-hosted runners:** Because the repo is public, untrusted PRs only run `eval.yml` and `doom-lint.yml` on GitHub's cloud VMs. Self-hosted runners only execute trusted code (`main` pushes and scheduled jobs).
- **Minimal PATH + Nushell helpers:** Almost all workflow logic lives in clean, testable Nushell scripts under [`.github/scripts/`](https://github.com/rfaulhaber/dotfiles/tree/main/.github/scripts) rather than inline Bash YAML. Extra tools like `skopeo` or `emacs-nox` are pulled on demand via `nix shell`.
- **Only two secrets / tokens needed:**
  1. `GITHUB_TOKEN` (built-in) — used for pushing update branches, calling the GitHub API, and opening PRs (the author reviews and merges them manually, so no `AUTO_MERGE_TOKEN` PAT is needed in GitHub Secrets).
  2. `EOS_CACHE_SIGNING_KEY` (repo secret) — signs the macOS binary cache exported from `macos-latest`.
  3. *(On the NixOS hosts via SOPS, not in GitHub Secrets)*: a fine-grained PAT with `Administration: read/write` so the ephemeral self-hosted runners can re-register themselves.
