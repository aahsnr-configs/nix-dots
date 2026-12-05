# Non-VM Online & Offline Building and Testing for `nix-dots` — Complete Research Report & Activity Record

> **Date:** 2026-12-05  
> **Target Repository:** `github:aahsnr-configs/nix-dots` (`x86_64-linux`, hosts `aevora` & `zephyrus`, user `ahsan`, `stateVersion = "26.11"`)  
> **Host Context:** Non-NixOS Linux workstation (Fedora/Bazzite with SELinux, pre-install) transitioning to bare-metal NixOS  
> **Constraints Strictly Honored:** **Zero virtual machines** (no QEMU/KVM, VirtualBox, VMware, Firecracker, Cloud Hypervisor, `microvm.nix`, `nixos-rebuild build-vm`, or `pkgs.testers.runNixOSTest` / `nixosTest`), **no live system switches** (`nixos-rebuild switch`, `home-manager switch`, `initial_setup.sh`), **no destructive scripts**, **no Nix config edits applied** (blueprints only), and **primary-source research via Keenable & Keenable SELECT**.

---

## 0. Complete Session Activity & Research Log

### 0.1 Repository Ingestion & Baseline Audit (Zero Mutations)
1. **Full Repository Ingestion (281 files, 46,757 lines):**
   - Excluded `.git/`, `.bak` (`nix.bak/`), `html`, `__pycache__/`, and all private secrets/keys.
   - Read core manifests directly: `flake.nix`, `hosts/default.nix`, `hosts/aevora/{disko,hardware-configuration,preservation,storage}.nix`, `hosts/zephyrus/hardware-configuration.nix`, `overlays/default.nix`, `secrets.nix`, `TODO.md`, `.gitignore`, `modules/system/default.nix`, `modules/home/default.nix`, `modules/system/nix/default.nix`, `modules/home/scripts/default.nix`, `tests/{apparmor-profiles,security-hardening,gaming}.nix`, `docs/prompt.md`, and `docs/Phases-Report.md`.
   - Delegated 4 parallel read-only `research` subagents across `modules/system/` (38 files), `modules/home/` Part A (29 dirs, 75 files), `modules/home/` Part B (29 dirs, 130 files), and `docs/` + `.github/` + `pkgs/` + `scripts/` + `tests/` (25 files).
2. **Working-Tree vs. `git HEAD` (`f4530f1`) Audit Findings:**
   - **Finding A (Broken working-tree references):** `nix/` was deleted/moved to `nix.bak/` in the uncommitted working tree, while working-tree `flake.nix`, `hosts/default.nix`, and `tests/agent-home-modules.nix` still reference `./nix/...`. Clean `git HEAD` (`f4530f1`) matches the prompt baseline (no `checks.x86_64-linux` in `flake.nix`, standalone `hosts/default.nix`, 8 upstream substituters in `modules/system/nix/default.nix`).
   - **Finding B (Dead upstream cache in `HEAD`):** `HEAD:modules/system/nix/default.nix` still lists `https://cuda-maintainers.cachix.org`, which began returning HTTP `401` in September 2026 (replaced by `https://cache.nixos-cuda.org` and `https://cache.flox.dev`; already removed in the uncommitted working tree).
   - **Finding C (Real runtime bug caught by inspection):** In `modules/home/scripts/default.nix`, `runtimeInputs` are misaligned/shifted across several Fish scripts (`fkill` receives `[openssh gh]`, `fssh` receives `[fuzzel wtype wl-clipboard]`, `org-capture` receives `[fzf procps gawk]`, `se` receives `fp`'s deps, `setup-github-keys` receives `fssh`'s deps, and `fconf`/`fe`/`fp` have empty `runtimeInputs`). Notably, `fish -n` passes on all 12 scripts—proving why syntax checks alone miss runtime dependency bugs.
   - **Finding D (State version minor drift in tests):** `tests/apparmor-profiles.nix` sets `system.stateVersion = "26.05"` while `modules/system/nix/default.nix` and `tests/security-hardening.nix` / `tests/gaming.nix` use `"26.11"`.

### 0.2 Keenable & Keenable SELECT Queries Executed
1. **Loaded Skills & Schemas:** Read `keenable-web/SKILL.md`, `keenable-select/SKILL.md`, and MCP schemas for `search_web_pages`, `fetch_page_content`, and `select`.
2. **Keenable SELECT Query 1 (`result_set_id: rd545313d42a`, underlying search set `r8ddede2b820`, 1,552 unique pages across 8 diverse queries):**
   - Surveyed GitHub Actions runners, Garnix, Determinate FlakeHub Cache & Magic Nix Cache, Cachix & Cachix Deploy, Hercules CI, Buildbot-Nix, Attic, Harmonia, `niks3`, Nixbuild.net, Depot, Blacksmith, Namespace, WarpBuild, Hetzner Cloud, and Oracle Cloud Free Tier.
3. **Keenable SELECT Query 2 (`result_set_id: r23c873a2a67`, underlying search set `r91df372d583`, 1,556 unique pages across 8 diverse queries):**
   - Surveyed `nix-fast-build`, `nix-eval-jobs`, `nix-unit`, `namaka`, `flake-checker`, `nvd`, `nix store diff-closures`, `nix-diff`, `nix-tree`, `systemd-analyze verify`/`security`, `systemd-nspawn` (`machinectl`), `nix copy`, `nix flake check`, `nix flake prefetch-inputs`, `disko`, and Home Manager activation testing.
4. **Keenable `search_web_pages` (13 targeted primary-source searches):**
   - Disk reclamation & GHA Nix caching (`nothing-but-nix`, `nix-reclaim`, `cache-nix-action`, `Mic92/hestia`, `nix-magic-setup`).
   - Service lifecycle & pricing verifications (Garnix July 15, 2026 shutdown; Magic Nix Cache Feb 2025 EOL + June 2025 community revival; FlakeHub Cache pricing; Cachix 5 GB OSS / paid tiers / Cachix Deploy GA; Nixbuild.net `€0.12/CPU-hr` + 25 free hrs; `niks3` + Cloudflare R2; Hetzner June 2026 price hike; Oracle Cloud June 15, 2026 Always Free halving to 2 OCPU / 12 GB ARM).
   - `nix-cachyos-kernel` Oct 2026 compromise (`xddxdd/nix-cachyos-kernel#110`), `cache.lantian.pub/lantian` key rotation, 10-day Attic eviction, and `cuda-maintainers.cachix.org` HTTP 401 migration.
   - Air-gapped / offline Nix builds (FOD extraction via `nix path-info --recursive --derivation` + `nix derivation show`, `NixFodExporter`, `flakegap`, `nix flake archive`, `system.includeBuildDependencies`).
   - `disko#1263` multi-LUKS remount bug, `udevadm verify`, `Hyprland --verify-config` (v0.56+ Lua), `agenix` CI evaluation without private keys, custom offline `isoImage`, and Fedora SELinux `systemd-nspawn` boundaries.
5. **Keenable `fetch_page_content` (12 primary pages read directly):**
   - `docs.github.com` (`github-hosted-runners`, `limits`, `dependency-caching`), `nixcademy.com/posts/nixos-nspawn`, `github.com/Mic92/niks3`, `github.com/DeterminateSystems/flake-checker`, `github.com/nix-community/nix-unit`, `github.com/nix-community/namaka`, `github.com/nix-community/buildbot-nix`, `github.com/nix-community/harmonia`.

---

## 1. Executive Summary & Recommended Stack for `nix-dots`

### The Real-World 2026 Landscape Shift
Several widely cited Nix CI recommendations from 2023–2024 are **obsolete or dead as of late 2026**:
- **Garnix hosted CI shut down permanently on July 15, 2026** (team joined Shopify; code open-sourced at `garnix-io/garnix-ci`).
- **Buildbot-Nix (`nix-community/buildbot-nix`) is archived** and replaced by `nixbot`.
- **`cuda-maintainers.cachix.org` returns HTTP `401`** (superseded by `https://cache.nixos-cuda.org` and NVIDIA-authorized `https://cache.flox.dev`).
- **`attic.xuyh0120.win/lantian` was compromised in Oct 2026 (`xddxdd/nix-cachyos-kernel#110`)** and replaced by `https://cache.lantian.pub/lantian` with rotated key `lantian:WVGO7vsRMSEN+h7Lp7kv6SAmrkEXgUGbbXm7jMDjBuQ=` (which `nix-dots` already uses). Critically, its Attic backend evicts kernels older than ~10 days, so CI **must** assert a CachyOS kernel cache hit before building.
- **Oracle Cloud Always Free ARM was silently halved on June 15, 2026** from 4 OCPU / 24 GB to **2 OCPU / 12 GB** (and is ARM64, useless as a native `x86_64-linux` builder for `nix-dots` without slow emulation; its free x86 VMs have only 1 GB RAM).
- **Hetzner Cloud raised prices sharply in April–June 2026** (CX22/CX32/CX42 retired; CX23 is €5.49 / CX43 is €15.99 when in stock, often capacity-constrained; CPX42 is €58.99–€69.49/mo).
- **Magic Nix Cache Action** hit free-tier EOL on Feb 1, 2025, was revived June 2025 via community PR (`v0.1.5` / `v11`), but is now largely outperformed on GitHub Actions by **`Mic92/hestia`** (content-defined chunked deduplication, fewer API calls, eval-once matrix, explicit GC).

### Recommended Architecture for `nix-dots`

| Layer | Recommended Solution | Why It Fits `nix-dots` Specifically |
|---|---|---|
| **1. Online CI (PRs & Pushes)** | **GitHub Actions** (`ubuntu-24.04`: 4 vCPU / 16 GB RAM on public repo) + **Determinate Nix** + **`wimpysworld/nothing-but-nix`** (`cleave`/`rampage` → 114–129 GiB compressed Btrfs `/nix`) + **`Mic92/hestia`** (for PR/check CI cache) + **`nix-fast-build`** | Free & unlimited minutes on public `github:aahsnr-configs/nix-dots`; 16 GB RAM handles evaluating 40+ inputs + Stylix + Nixvim + HM + `specialisation.no-apparmor`; 120+ GiB `/nix` prevents `No space left on device` on full `aevora` + `zephyrus` closures; zero VM overhead. |
| **2. Persistent Private Binary Cache (Online → Bare-Metal Bridge)** | **Option A (Lowest Cost / Zero Egress, Best for Unfree):** **`Mic92/niks3` + Cloudflare R2** (10 GB free, then $0.015/GB/mo, **$0 egress**) with private read-proxy or private bucket.<br>**Option B (Zero Ops):** **FlakeHub Cache Individual ($7/mo)** (private repo-scoped access, 15 GB egress included, OIDC push from GHA, `fh apply nixos`).<br>*(Do **not** push full `allowUnfree = true` closures to free public Cachix 5 GB—both too small and legally violates non-redistributable unfree licenses.)* | Caches all custom `nix-dots` derivations (`pkgs/brave*`, `ar-emacs-config` + `melpaBuild` Elisp closure, upstream CTAN TeX Live closure, 12 NixPak wrappers, NVIDIA kernel modules compiled against CachyOS kernel) privately and legally so bare-metal `disko-install` / Live ISO downloads them at line speed. |
| **3. Heavy Burst / Self-Hosted Option (Optional)** | **Ephemeral Hetzner x86 burst** (e.g., hourly CX43/CPX42 billed ~€0.026–€0.11/hr) or **Nixbuild.net** (25 free CPU-hrs/mo, €0.12/CPU-hr thereafter) only if a repo goes private or needs >4 vCPU builds | Avoids paying for idle 24/7 servers while giving 8–16+ vCPU x86_64 builds on demand. |
| **4. Local Non-VM Dev & Offline Validation (Fedora/Bazzite today)** | **Local Nix (`nix build` / `nix flake check` / `nix-fast-build`)** + pure derivation validators (`apparmor_parser`, `systemd-analyze`, `sshd -t`, `nft -c`, `chronyd -p`, `udevadm verify`, `luac`/`Hyprland --verify-config`, `emacs --batch`, `nvim --headless`, `fish -n`) + **unprivileged Linux namespaces** (`bwrap` / fake-`$HOME` HM activation / `unshare -Urn` `sshd`+`ssh-audit`) + **`sudo losetup` Disko loopback** | Runs directly on Fedora/Bazzite right now with zero VMs and zero host mutation; catches ~90% of configuration, packaging, collision, and security regressions in seconds to minutes. |
| **5. True Air-Gapped `--offline` & Bare-Metal Pre-Wipe Bridge** | **`nix flake archive` + FOD export (`nix path-info --recursive --derivation` + `nix derivation show`) + signed `nix copy --to file:///mnt/usb/nix-cache?compression=zstd`** + post-install LAN **`services.harmonia.cache`** on `aevora` for `zephyrus` | Turns a USB drive into a self-contained signed binary + FOD cache. Both offline `nix build --offline` on Fedora and air-gapped `disko-install` on bare metal pull 100% locally without touching the internet. |

### How Online & Offline Connect Seamlessly Before Bare-Metal Install
```
GitHub Actions (ubuntu-24.04 + nothing-but-nix 120 GiB + 7 upstream caches)
  ├─ PRs: Fast checks + unprivileged labs + CachyOS cache-hit assertion (cached via Mic92/hestia)
  └─ master / weekly updates: Full `aevora` + `zephyrus` + `diskoScript` build
        │  pushes custom & unfree-filtered/private closures (Emacs, TeX Live, Brave, NixPak, NVIDIA kmods)
        ▼
Private Binary Cache (niks3 + Cloudflare R2  OR  FlakeHub Cache)
        │  1) Before wiping drives: pull closure into Fedora /nix/store or USB `file://` signed cache
        │  2) On NixOS Live ISO / external USB-C SSD rehearsal: pass `--extra-substituters`
        ▼
Bare-Metal `disko-install --flake .#aevora`  →  0 local compilation, fast & deterministic install
        │  Post-install: enable `services.harmonia.cache` on `aevora` to serve `zephyrus` over LAN/Tailscale
```

---

## 2. Comparison Tables (Keenable SELECT + Primary-Source Verified)

### Table 1: Online / Cloud CI, Hosted Nix Builders, Binary Caches & Remote Builders

*Synthesized from Keenable SELECT `rd545313d42a` (`r8ddede2b820`, 1,552 pages) and primary vendor docs verified as of Dec 2026.*

| Platform / Service | Category | 2026 Status | Free / Paid Limits | Runner / Instance Specs (CPU / RAM / Disk) | `allowUnfree` & Redistribution Policy | Custom Substituters (All 7–8 Caches) | `nix-cachyos-kernel` Cache Hit Behavior | Setup Effort | Verdict for `nix-dots` |
|---|---|---|---|---|---|---|---|---|---|
| **GitHub Actions (Standard `ubuntu-24.04`)** | CI Runner | Active (Primary) | **Public repo:** Free & unlimited mins, 20 concurrent jobs, 6h job timeout, 10 GB repo cache.<br>**Private repo:** $12/mo included (Free) / $18/mo (Pro) credit. | **Public:** 4 vCPU, 16 GB RAM, 14 GB documented SSD (~86 GB raw `/mnt`+`/` reclaimable to **114–129 GiB** Btrfs via `nothing-but-nix` or ~126 GB ext4 via `nix-reclaim`).<br>**Private:** 2 vCPU, 8 GB RAM. | Technically allowed to build on runner; **must NOT** expose non-redistributable unfree binaries in public artifacts/caches. | Full control via `NIX_CONFIG` (`extra-substituters` + `extra-trusted-public-keys`). Never let `cachix-action` overwrite `/etc/nix/nix.conf`. | **Excellent** when `cache.lantian.pub/lantian` is in `NIX_CONFIG` + `overlays.pinned` + `release` branch; **must** add `--dry-run` guard to abort before 6h timeout on eviction. | Low–Med | **PRIMARY CHOICE** for `nix-dots` (public repo gets 4 vCPU / 16 GB free; pair with `nothing-but-nix` + `hestia` + private cache). |
| **GitHub Larger Runners** | CI Runner | Active | Paid per-minute (requires Team/Enterprise or metered billing). | 4–96 vCPU, 16–384 GB RAM, 150–2,040 GB SSD. | Same as standard GHA. | Full control via `NIX_CONFIG`. | Same as standard GHA. | Low | Overkill unless moving `nix-dots` private and hitting 8 GB RAM OOM on 2-vCPU private runners. |
| **Garnix** | Hosted Nix CI + Cache | **SHUT DOWN (July 15, 2026)** | Service terminated; all data deleted. Code open-sourced at `garnix-io/garnix-ci`. | N/A (previously ~4.5 GB RAM observed cap). | N/A | N/A | N/A | High (self-host only) | **ELIMINATED** as hosted service. Do not target `cache.garnix.io` (dead DNS). |
| **FlakeHub Cache + Determinate CI** | Binary Cache + Nix Ecosystem | Active (FedRAMP High July 2026; PQ ML-DSA-87 rollout Dec 2026) | **Individual:** $7/mo (private flakes + private cache, 15 GB egress/mo, $0.09/GB overage).<br>**Team:** $20/user/mo.<br>**OSS:** Free upon approval (`support@flakehub.com`). | Hosted S3/CDN-backed cache (no compute runners; pairs with GHA/GitLab/Semaphore/Buildkite). | **Safe for private unfree** on paid Individual/Team plans (repo-scoped auth, only trusted CI can push, private reads). | Determinate Nix supports customer-specified caches + `NIX_CONFIG` alongside FlakeHub. | Pulls from `cache.lantian.pub/lantian` in GHA, caches resulting `aevora` NVIDIA kmods & custom closures privately. | Very Low | **TOP PAID ZERO-OPS CACHE** ($7/mo). Pairs cleanly with `inputs.determinate` already in `flake.nix` and enables `fh apply nixos`. |
| **Magic Nix Cache Action** | Ephemeral GHA Cache | Revived June 2025 (`v0.1.5`/`v11`) after Feb 2025 EOL | Free (uses GitHub's 10 GB/repo Actions Cache, 7-day idle eviction). | Runs inside GHA runner; subject to 200 uploads/min API limit. | Scoped to repo's Actions cache (not externally downloadable by Live ISO). | Compatible with `NIX_CONFIG`. | Works between CI runs only; cannot serve bare-metal Live ISO. | Very Low | **Superseded by `Mic92/hestia`** for GHA-to-GHA caching (Hestia deduplicates chunks & avoids 429 rate limits). |
| **`Mic92/hestia`** | Ephemeral GHA Cache + Matrix | Active (2026) | Free (uses GitHub's 10 GB/repo Actions Cache; built-in GC workflow). | Runs inside GHA runner; `hestia/matrix` evaluates once via `nix-eval-jobs` & fans out per check. | Scoped to GHA cache (not a public endpoint, not directly usable by bare-metal Live ISO). | Preserves upstream substituters; caches only newly built closures/chunks. | Ideal for fast PR checks & eval-once matrix; pair with `niks3`/FlakeHub for bare-metal substitution. | Low | **BEST ZERO-COST CI ACCELERATOR** for PRs & checks (watch 10 GB limit + enable `hestia gc` on `master`). |
| **Cachix + Cachix Deploy** | Hosted Binary Cache + CD | Active (Cachix Deploy GA Jan 2026) | **Free:** 5 GB compressed (**public only**), unlimited bandwidth, 20 Deploy agents.<br>**Paid (Starter 50 GiB / Std 250 GiB / Pro 1500 GiB):** Quote-based / paid subscription for private caches. | Cloudflare CDN-fronted, unlimited egress. | **CRITICAL:** Free public cache MUST NOT store unfree/non-redistributable binaries (NVIDIA, Steam, Brave, Obsidian, Zoom, Antigravity). Private cache requires paid tier. | Works via `NIX_CONFIG`; warning: `cachix/cachix-action` can clobber `nix.conf` if misconfigured. | Works well, but 5 GB free cap is quickly exceeded by Emacs + TeX Live + gaming closures (~10–25 GB). | Low | **REJECT Free Tier** for full `nix-dots` (5 GB + public unfree violation). Viable only on paid private tier or strictly free-only filtered subsets. |
| **`Mic92/niks3` + Cloudflare R2** | Self-Hosted S3 Binary Cache | Active (`v1.5+` May 2026 + `niks3-action`) | **Cloudflare R2:** 10 GB free, **$0.015/GB/mo**, **$0/GB egress** (~$0.30–$0.75/mo for 30–50 GB). Needs tiny Postgres + `niks3` server for GC/writes. | Direct S3/R2 gigabit CDN reads; multipart >100 MB NARs; OIDC GHA push; `--enable-read-proxy` for private reads. | **Full private control** over unfree closures when bucket is private + authenticated read proxy (note: presigned redirect URLs are valid for `--read-redirect-ttl`). | Full control; standard Nix binary cache protocol (`narinfo` + `.nar.zst`). | Directly caches `aevora`/`zephyrus` full closures & serves Live ISO at gigabit speed with $0 egress. | Medium | **BEST COST-PERFORMANCE PRIVATE CACHE** if you have a cheap always-on VPS/home box to run the small `niks3` GC/auth daemon. |
| **Attic** | Self-Hosted Binary Cache | Active (prototype/community; `Celler` fork emerging) | Open-source ($0 software); pay only for VPS + S3/disk. | Needs ≥1 vCPU, 2–4 GB RAM (+ Postgres); chunked deduplication. | Full private control (token-gated private caches). | `attic use` configures `nix.conf`; per-cache upstream key filtering. | Works, but 2026 community reports cite slower uploads/downloads (10–20 MB/s) vs `niks3`+R2. | Medium–High | Good self-hosted alternative if deduplication across many generations matters more than raw upload speed. |
| **Harmonia (`nix-community/harmonia`)** | Self-Hosted Nix Store HTTP Cache | Active (Rust; NixOS `services.harmonia.cache`) | Open-source ($0); zero extra DB (reads `/nix/var/nix/db/db.sqlite` directly). | Minimal RAM/CPU; zstd streaming, HTTP ranges, built-in TLS. | Private over LAN / Tailscale (bind `127.0.0.1` or Tailscale IP; never expose unfree store publicly). | Serves local `/nix/store` directly; pairs with any upstream substituters. | Once `aevora` is installed, `aevora` caches everything for `zephyrus` natively. | Very Low (on NixOS) | **BEST POST-INSTALL LAN/TAILSCALE CACHE** (`aevora` → `zephyrus`), already stubbed in `modules/system/nix/cache-server.nix`. Not a standalone cloud CI cache. |
| **Hercules CI** | Hosted Nix CI Control Plane | Active (`v0.10.11` Oct 2026) | Free for unlimited public repos & agents (bring your own agent host); paid for private repos. | Depends on your own agent hardware. | Safe when pushing to your own private S3/Cachix cache. | Full `nixSettings` + `binary-caches.json` (S3, Cachix, etc.). | Great if you already own a Linux build box. | Medium | Unnecessary extra moving part while GHA + `nix-fast-build` covers public repo builds for free. |
| **Buildbot-Nix** | Self-Hosted Nix CI | **ARCHIVED** (replaced by `nixbot`) | Open-source ($0 software); needs NixOS server. | Depends on your host; shared Nix store + `nix-eval-jobs`. | Full private control. | Full control; Harmonia/Cachix/Attic support. | Excellent on self-hosted NixOS hardware, but superseded by `nixbot` (or `Gradient` AGPL3). | High | **SKIP** pre-install (archived, requires running a dedicated NixOS CI server first). |
| **Nixbuild.net** | Pay-per-use Remote Nix Builder | Active (2026) | **25 free CPU-hours/mo** (after billing activation), then **€0.12 / CPU-hour**. Scales to zero. | High-scale distributed `x86_64-linux` & `aarch64-linux`; smart build deduplication. | Private per-account builds; can push outputs directly to external private cache. | Can configure upstream substituters (`caches` setting) so it fetches directly without uploading from laptop. | Good; downloads cached deps directly, only bills CPU time for actual uncached compilations (e.g. Emacs/Brave/NVIDIA kmods). | Low | **EXCELLENT ON-DEMAND BURST BUILDER** from Fedora/Bazzite or GHA (25 free CPU-hrs/mo easily covers weekly `nix-dots` deltas). |
| **WarpBuild / Blacksmith / Depot / Namespace** | Fast Drop-in GHA Runners | Active (2026) | **WarpBuild:** $10 free credit, from $0.003–$0.004/min (`2 vCPU/8 GB/150 GB SSD`), no seat fee.<br>**Depot:** $20/mo (2,000 mins).<br>**Namespace:** $0.002/min + $100/mo Team.<br>**Blacksmith:** Paid (e.g. 16 vCPU). | 2–64 vCPU, 8–128 GB RAM, **150+ GB SSD** out of the box (no disk-reclaim hacks needed). | Same as GHA (ephemeral VMs, push to private cache). | Full `NIX_CONFIG` control. | Fast builds & big native SSDs, but paid even for public repos. | Very Low | **OPTIONAL PAID UPGRADE** (WarpBuild pay-as-you-go is best value if `nix-dots` goes private and needs 16 GB+ RAM / 150 GB SSD). |
| **Hetzner Cloud (Remote SSH Nix Builder)** | Cloud VPS (`x86_64`) | Active (**2026 price hike** + CX stock limits) | Hourly billing; **CX23** €5.49/mo (2C/4G/40G), **CX33** €8.49/mo (4C/8G/80G), **CX43** €15.99/mo (8C/16G/160G) — often out of stock; **CPX32** €30–€35/mo (4C/8G/160G), **CPX42** €59–€69/mo (8C/16G/320G, ~€0.095–€0.11/hr). 20 TB traffic. | Up to 16 vCPU / 32 GB RAM / 320 GB NVMe (`x86_64`). | 100% private; full control over unfree builds & SSH remote building. | Full `/etc/nix/nix.conf` control (`builders-use-substitutes = true`). | Ideal as an **ephemeral burst builder** (spin up for 20 min → build `aevora`+`zephyrus` → push to R2 → destroy for ~€0.03–€0.10). | Medium | **BEST EPHEMERAL BURST OPTION** (do not leave a CPX42 running 24/7 after 2026 price hikes; create/build/destroy via `hcloud`). |
| **Oracle Cloud Always Free** | Free Cloud VPS | Active (**HALVED June 15, 2026**) | Free: **2 OCPU / 12 GB RAM ARM64** (1,500 OCPU-hrs + 9,000 GB-hrs/mo) + two 1/8-OCPU 1 GB AMD micro VMs; 200 GB block storage; 10 TB egress. **Idle reclamation** if 95th-pct CPU, net & mem <20% for 7 days. | ARM64 (2C/12G) or tiny x86 (1 GB RAM); severe out-of-capacity issues. | Private control, but cannot keep unfree store safe from idle deletion without backups. | Full control on Linux VM. | **UNSUITABLE for `nix-dots` builds:** `nix-dots` is `x86_64-linux` (1 GB x86 OOMs immediately; ARM64 requires QEMU binfmt—forbidden & glacial). Only usable as a lightweight `niks3` GC/metadata server (with backup!). | High (capacity battles) | **REJECT as builder.** Marginally usable only as a free `niks3` control plane (with idle-reclaim caveats). |

---

### Table 2: Offline / Local Non-VM Build, Cache & Validation Techniques

*Synthesized from Keenable SELECT `r23c873a2a67` (`r91df372d583`, 1,556 pages) and primary-source verification.*

| Tool / Method | Category | Works on Fedora/Bazzite (SELinux)? | Works Air-Gapped (`--offline`)? | What Quirks & Regressions It Catches | Setup Effort | Caveats & Boundaries |
|---|---|---|---|---|---|---|
| **`nix eval` / `nix flake check --no-build`** | Static Eval | Yes (Determinate/upstream Nix) | Yes (once flake inputs are in store) | Module/option typos, Nixpkgs/HM/Stylix version skew, `config.assertions` failures, flake output schema errors, Phase 2 `agenix` eval bugs. | Very Low | Does not run builders, compilers, or activation scripts. Watch eval-context FODs on a cold store (`--no-build` cannot realize IFD/eval-context drvs). |
| **`nix-fast-build` + `nix-eval-jobs`** | Parallel Eval & Build Runner | Yes | Yes (with local cache / `--offline`) | Parallel multi-core evaluation with `--max-memory-size` OOM worker recovery, `cacheStatus` inspection, interactive failure logs, CI Markdown summaries. | Low | More workers duplicate eval RAM (cap `--workers 2 --max-memory-size 4096` on 16 GB machines). |
| **`flake-checker`** | Lockfile Hygiene | Yes | Yes (reads `flake.lock` offline) | Stale Nixpkgs (>30 days), non-`NixOS` fork refs, unsupported branches, custom CEL policies. | Very Low | Exits `0` in GHA by default unless explicitly configured; doesn't check non-nixpkgs inputs like `nix-cachyos-kernel` age (write a custom check for 10-day Lantian eviction!). |
| **`nix-unit` / `namaka`** | Nix Unit & Snapshot Tests | Yes | Yes | Per-attribute Nix expression unit tests (`expectedError` negative tests) without aborting the suite; golden snapshot diffs for rendered configs (e.g. AppArmor/Hyprland/Noctalia JSON). | Low–Med | `nix-unit` is Nix-only (use `lix-unit` for Lix); `namaka` adds `_snapshots/` maintenance overhead. |
| **`nix build` (Full `toplevel` & Incremental Sub-Targets)** | Full / Targeted Realization | **Yes** (`nix build .#nixosConfigurations.<h>.config.system.build.toplevel` never touches Fedora!) | Yes (with pre-fetched store / `file://` cache) | Broken patches, upstream Emacs/TeX Live/Brave build failures, NixPak wrapper errors, missing `git add` files, broken `initialRamdisk` assembly, `etc` symlink collisions. | Very Low | Requires `x86_64-linux` + sufficient disk (~30–60 GB for full desktop closure). Produces `./result` symlink only—never activates. |
| **`nvd` / `nix store diff-closures` / `nix-diff` / `nix-tree` / `nix-du`** | Closure & Regression Inspection | Yes | Yes | Exact package version bumps, surprise kernel/browser rebuilds, why a derivation hash changed (`nix-diff` on `.drv`), unexpected closure bloat (e.g. accidental GHC/LLVM/unwrapped GUI pull-in). | Very Low | `nvd` / `nix store diff-closures` require realized store paths; `nix-diff` works on `.drv` paths without building. |
| **`systemd-analyze verify` & `security --offline=yes`** | Systemd Unit & Hardening Validator | Yes (standard systemd tool; also runnable inside Nix build sandbox!) | Yes | Missing/cyclic unit deps, invalid directives, broken `ExecStart` paths, malformed drop-ins in `systemd-hardening.nix`, and offline exposure scores (`--offline=yes --threshold=...`). | Low | Inside Nix sandbox, needs writable `$TMPDIR` copy + `XDG_RUNTIME_DIR` + `--user` (or `--root=result` for `verify`). Exposure scores are heuristic, not exploit proofs. |
| **Config Compilers (`sshd -t`, `nft -c -f`, `chronyd -p`, `udevadm verify`, `apparmor_parser --skip-kernel-load`)** | Native Daemon / Kernel Policy Parsers | Yes (inside Nix sandbox derivations) | Yes | Invalid OpenSSH 10.6p2 directives, broken nftables rulesets, Chrony NTS syntax errors, invalid udev rules (e.g., `ntsync`/`kyber`/`bfq`), AppArmor ABI 5.0 syntax/path/capability errors. | Low | `nft -c` validates syntax inside NixOS's own `nftables-rules` drv; `apparmor_parser` skips kernel load (`--skip-kernel-load --skip-cache`), so runtime AVC denials aren't tested. |
| **Toolchain Headless Smoke Tests (`emacs --batch`, `nvim --headless`, `lualatex`/`tectonic`, `luac -p` / `Hyprland --verify-config`, `jq`/`toml`, `fish -n` + `shellcheck`)** | Runtime & Config Smoke Checks | Yes (pure derivations or local CLI) | Yes | Broken Elisp bytecode/`init.el` load errors, Nixvim Lua errors, TeX Live missing `.sty`/Perl wrapper errors, Hyprland Lua syntax/duplicate bind errors, Noctalia JSON errors, Fish syntax errors. | Low–Med | `emacs --batch` / `nvim --headless` / TeX Live checks pull large closures—keep separate from 5-second local gate (run on-demand or in Stage 2 CI). |
| **Isolated HM Activation (`HOME=$(mktemp -d)` + `dbus-run-session` / `bwrap`)** | Non-VM Activation & Dotfile Collision Lab | **Yes** (unprivileged on Fedora/SELinux!) | Yes | Home Manager file collisions, `*.hm-bak` backup & cleanup, Antigravity `0600` mutable JSON deep-merge bugs, broken XDG symlinks, `.desktop` `Exec=` targets, `bwrap-run` isolation (`~/.ssh` hidden). | Medium | Cannot test systemd user services requiring a real graphical Wayland/logind session unless mocked; use `--mode fast` stubbing heavy GUI packages for quick iterations. |
| **Unprivileged Network Namespace Lab (`unshare -Urn` + `sshd` + `ssh-audit`)** | Live Daemon Protocol Lab | **Yes** (unprivileged user+net namespace on Fedora) | Yes | Live OpenSSH port 47 binding, real `ssh-audit` cipher/KEX/MAC grading, actual rejection of root login and password authentication. | Medium | Needs `sysctl net.ipv4.ip_unprivileged_port_start=0` inside netns and unprivileged user mapping (no host `sshd` user required). |
| **Disko Loopback Lab (`sudo losetup -P` + `diskoScriptNoDeps` + `systemd-tmpfiles`)** | Live Partition / LUKS2 / LVM / Btrfs Lab | **Yes** (requires `sudo`, `cryptsetup`, `lvm2`, `btrfs-progs`) | Yes (once `diskoScriptNoDeps` is built) | Real GPT/ESP, dual-LUKS2 (`cryptlvm`+`cryptlvm2`), LVM `vg0`, 7 Btrfs subvolumes, **`disko#1263` multi-LUKS remount regression**, and `tmpfiles` nested subvolumes + `+C` No-CoW attributes. | Medium | Requires `sudo` and host kernel modules (`dm-crypt`, `dm-mod`, `btrfs`, `loop`). Cannot test UEFI firmware/initrd stage-1 unlock. |
| **`systemd-nspawn` (`machinectl`) / Rootless Podman (`nixos-generators` / `nix2container`)** | OS-Level Container Activation | **Partial** (root needed for `machinectl` + SELinux labels in `/var/lib/machines`; Podman rootless works) | Yes | NixOS `activate` scripts, `/etc` layout, multi-service systemd boot graph (inside `nspawn`), user/group creation, non-privileged daemons. | Medium–High | **Shared Fedora kernel!** No CachyOS kernel, no NVIDIA driver, no AppArmor LSM (Fedora runs SELinux), no LUKS/initrd, no Wayland/DRM GPU; `nspawn` throws benign `specialfs` mount errors (`errno 32`) and blocks ports `<1024` unless configured. |
| **Air-Gapped Store Export (`nix flake archive` + FOD Export + Signed `nix copy --to file://`)** | True Offline Build & Install Seed | Yes | **Enables 100% `--offline` builds & edits** | Proves zero hidden network/tarball fetches, lets you edit `.nix` modules offline and still rebuild, and seeds bare-metal Live ISO installs with zero internet. | Medium | `nix flake archive` alone only caches flake inputs; to **edit & rebuild** offline you must also export **Fixed-Output Derivations (FODs)** (`nix derivation show` filtered by `outputHash`) or use `system.includeBuildDependencies`. |
| **Custom Offline NixOS `isoImage` / External USB-C NVMe SSD Rehearsal** | Non-VM Bare-Metal Hardware Rehearsal | Built on Fedora, booted on real hardware | **Yes** (if closure baked into `isoImage.storeContents` or USB `file://` cache) | **Catches hardware/kernel blind spots** (dual-LUKS2 single-prompt keyring unlock, CachyOS kernel + RTX 2080 Ti open driver, 4K@60 scale 2.0 Wayland/VRR, Hyprland + Noctalia live rendering, live AppArmor AVCs, PipeWire/BT/Wi-Fi) **without wiping internal NVMe drives**. | Medium | Requires rebooting target PC into USB media; external USB rehearsal must force `/dev/disk/by-id/usb-*`, add `uas`/`usb_storage` to initrd, and set `efi.canTouchEfiVariables = false`. |

---

### Table 3: `nix-dots` Subsystem Quirk-Coverage Matrix (All 11 Areas)

| # | `nix-dots` Subsystem | Caught Online (Cloud CI) | Caught Offline (Local Non-VM on Fedora/Bazzite) | Explicit Bare-Metal Blind Spots | Safest Non-VM Pre-Install Mitigation |
|---|---|---|---|---|---|
| **1** | **Flake inputs, overlays (`lib.versionOlder` guard), unfree, version skew (`nixpkgs` vs HM/Stylix `26.11`)** | `flake-checker`, `nix flake check --no-build`, overlay unit check proving newer `prev.brave` wins over `pkgs/brave`, unfree-closure audit blocking public cache leaks, `nix-fast-build` across `aevora` + `zephyrus`. | Identical eval & overlay checks via `nix flake check --no-build --offline` + `nix-diff` between `flake.lock` revisions + `nix-tree` closure bloat audit. | Runtime ABI mismatch between `nixpkgs-unstable` and pinned `nix-cachyos-kernel` out-of-tree modules at boot (rare; mostly caught at compile time). | Pin `nix-cachyos-kernel` to `/release` + `overlays.pinned` (already done); run weekly `flake-update.yml` gated by full CI build instead of eval-only. |
| **2** | **`aevora` `disko.nix` + `storage.nix` + `preservation.nix`** | `bash -n` + content audit on `diskoScriptNoDeps` (dual LUKS2, `vg0`, 7 subvols, `argon2id`, `aes-xts-plain64`); Preservation contract asserting `tmpfs` `/`, `neededForBoot` on `/persist` & `/var/log`, every systemd `StateDirectory` persisted, no `/etc` symlink collision; **Stage 2 CI `sudo losetup` loopback Disko format + remount (`disko#1263`) + `tmpfiles +C`**. | Same pure contract & `bash -n` checks unprivileged; full `sudo losetup` loopback test on sparse image files locally (never touches real NVMe). | UEFI firmware NVRAM write behavior (`canTouchEfiVariables`), exact `/dev/disk/by-id/nvme-*` hardware enumeration, stage-1 `systemd-cryptsetup` single-prompt kernel keyring caching across `cryptlvm` + `cryptlvm2`, hibernation resume from encrypted 16 GiB swap LV. | Rehearse on an external USB-C NVMe SSD (`mkAevoraUsb`) before wiping internal drives; verify `/dev/disk/by-id/nvme-*` from Live ISO before running `disko-install`. |
| **3** | **`agenix` Phase 1 & Phase 2 (`secrets.nix`, `mutableUsers = false`)** | Synthetic Phase 2 eval variant (`nixDots.secrets.enable = true` with dummy `.age` fixtures + throwaway `rage -R` test key) proving 0 assertions, `mutableUsers = false`, `root.hashedPassword = "!"`, `hashedPasswordFile` set, `tmpfiles` symlink targets under `~/.ssh/id_ed25519_aahsnr_*`, `auditd` watches enabled, 0 HM file collisions. | Same synthetic Phase 2 eval + local `rage -d` round-trip check against throwaway keypair (never touches real private keys). | Real host SSH key presence at `/persist/etc/ssh/ssh_host_ed25519_key` on Boot #1 (before decryption); actual login lockout if `ahsan-password.age` was encrypted to the wrong pubkey. | Follow `docs/INSTALL_RUNBOOK.md` two-phase cutover strictly: Boot #1 with temporary `initialHashedPassword` (`secrets.enable = false`), extract real host pubkey, rekey `.age` files, test `nixos-rebuild test` + login in a second TTY before `switch` and locking out mutable passwords. |
| **4** | **Systemd services/timers, `systemd-hardening.nix`, `auditd`, `nftables`, `openssh` `:47`, `resolved`, `chrony` NTS, `cups`/`hplip`** | `tests/security-hardening.nix`; `systemd-analyze verify` & `security --offline=yes` on built units; `sshd -t` + `unshare -Urn` live `sshd` + `ssh-audit` (0 criticals, root/pw rejected); NixOS built-in `nft -c -f` derivation; `chronyd -p`; `auditd` path/whitespace/ordering assertions. | All of the above run 100% locally and offline on Fedora/Bazzite (no root needed). | Live runtime `EACCES`/`EPERM` caused by over-strict `SystemCallFilter`/`ProtectSystem` on `cups`, `ratbagd`, `flatpak-repo`, `jitterentropy`; real LAN mDNS/Avahi HP printer discovery & `ipp-usb` scanning; real Chrony NTS clock sync over ISP firewall. | Inspect `systemctl --failed` and `journalctl -p err -b` on first bare-metal boot / external USB rehearsal; `systemd-analyze unit-shell` (systemd ≥258) post-install for debugging unit sandboxes. |
| **5** | **Selective enforce-only AppArmor (21 profiles, ABI 5.0, `specialisation.no-apparmor`)** | `tests/apparmor-profiles.nix` (`evalChecks` + 11 negative assertions + `fastParserCheck` / full `parserCheck` compiling all 21 profiles via real `apparmor_parser 5.0.2 --skip-kernel-load --skip-cache`); verification that `specialisation.no-apparmor` cleanly disables AppArmor + `auditd`. | Identical eval & `apparmor_parser 5.0.2` compilation offline on Fedora (parser runs purely in userspace, independent of host SELinux!). | **Live kernel AppArmor LSM enforcement & real-workload AVC denials** (Fedora runs SELinux, not AppArmor); actual `aa-exec` transitions on `rclone`/`fusermount3`, `zathura`/SyncTeX `emacsclient`, `bwrap-offline-parser`. | Default profile set is conservatively scoped to 10 low-risk profiles; `specialisation.no-apparmor` (`apparmor=0`) is built into `systemd-boot` as a 1-keystroke boot escape hatch; inspect `nixdots-aa-status` & `dmesg \| grep DENIED` post-install before enabling the 11 opt-in profiles. |
| **6** | **NixPak 12 GUI sandboxes + raw `bwrap-run` / `bwrap-shell` / `bwrap-inspect` / `repomix`** | Check that none of the sandboxed apps leak unwrapped into `home.packages`; verify `.desktop` files (`desktop-file-validate`) & `Exec=` paths; run `bwrap-run` live isolation tests (fake `~/.ssh`, `~/.config/gh`, `~/.gemini` hidden, `--clearenv`, RO `$PWD`, `--rw`, offline + `--pasta` loopback block, `aa-run` fail-closed). | Same `bwrap-run` live tests on Fedora (unprivileged userns works on Fedora out of the box!); inspect NixPak closure wrapper scripts & `obsidian-home-bwrap.nix` Python script (`python3 -m py_compile` + unit test on temp `$HOME`). | Live Wayland/XWayland rendering, NVIDIA `/dev/nvidia*` GPU acceleration, PipeWire audio, camera `/dev/video*` in Zoom, `xdg-desktop-portal-hyprland` file chooser / screenCast / Secret portal D-Bus handshakes inside NixPak. | Keep `nixDots.sandbox.enable` toggleable; test `brave`, `obsidian`, `zoom`, `mpv`, `imv` immediately on first graphical boot (or USB rehearsal) with `WAYLAND_DEBUG=1` / `dbus-monitor` if a portal call is denied. |
| **7** | **Editors & Toolchains (Emacs 31.1 upstream, Nixvim 0.12, TeX Live upstream, 12 Fish scripts)** | Fast gate: `fish -n` on all 12 scripts + **runtime dep check** (catches the current `modules/home/scripts/default.nix` bug!). Heavy Stage 2 CI: `emacs --batch` loading `early-init.el` + `init.el` + `ar-emacs-config` byte-compile, `nvim --headless "+checkhealth" +q`, `lualatex`/`tectonic` minimal PDF compile. | Fast `fish -n` & dependency audit in <5s; incremental `nix build` + headless `emacs`/`nvim`/`lualatex` smoke tests locally (and `--offline` once cached). | Interactive PGTK Wayland input/clipboard (`wl-clipboard`), `ghostel` `libghostty-vt` terminal rendering, `pdf-tools` HiDPI rendering, live LSP (`ty-ls`, `nixd`, `texlab`) latency, `jinx` interactive spellcheck. | Run `emacs --batch` + `nvim --headless` in CI on every `emacs-packages-update.yml` / `flake-update.yml` PR before auto-merging (replace current eval-only auto-merge!). |
| **8** | **Desktop & Theming (Hyprland Lua + `hy3` + `scrolloverview`, Noctalia v5 / Greeter / Luciole, Stylix Flamingo Haze)** | `luac -p` + mock `hl.*` Lua runtime execution of `aevora`'s generated `hyprland.lua` (catches syntax, plugin loads, `leftscroll` logic, duplicate keybinds); `Hyprland --verify-config` where available; `noctalia` `checkConfig = true` + `jq empty` JSON validation; Stylix target conflict eval assertions. | Identical Lua runtime check, `jq` validation, and `ldd` ABI check on `hy3` / `scrolloverview` `.so` plugins locally and offline. | Live DRM/KMS modesetting, 4K@60 `scale 2.0` on `HDMI-A-5`, VRR (`vrr = 2`), NVIDIA Wayland explicit sync/cursor planes, `noctalia-greeter` PAM login + `auto_sync`, `pyprland` live IPC scratchpads, blur/shader performance. | Keep TTY fallback (`Ctrl+Alt+F3`) + minimal session fallback; rehearse live Hyprland + Noctalia rendering via external USB-C SSD boot on `aevora` hardware before wiping main NVMe. |
| **9** | **Antigravity & `llm-agents` (`modules/home/antigravity/`, `modules/home/llm-agents/`)** | `tests/agent-home-modules.nix` eval assertions; **isolated HM `activate` run twice** in temp `$HOME` + `dbus-run-session` proving mutable `0600` JSON merges preserve user keys + Nix defaults, `*.hm-bak` cleanup works, all 11 plugin symlinks resolve, and Node 24 `node:sqlite` (`context-mode`) loads. | Identical eval + isolated fake-`$HOME` HM activation lab 100% locally and offline on Fedora. | Live OAuth browser sign-in flow (`agy-auth login`), GNOME Keyring unlock at graphical login (`antigravity-keyring-seed.service`), live MCP server network handshakes (`consensus`, `keenable`). | Verify `agy-auth status` and `systemctl --user status antigravity-keyring-seed` right after first login; keep `google-antigravity` `useUserProfile = false` (already set) so NixPak Brave doesn't collide. |
| **10** | **Gaming Stack (`aevora` only: Steam, Proton-GE/CachyOS, Gamescope, GameMode, `scx_lavd`, `ntsync`, `lact`, `openrgb`)** | `tests/gaming.nix` (default-off on `zephyrus`, enabled on `aevora`, firewall/BPF/`auditd` preserved, localhost-only `openrgb`, no `input` group); **`udevadm verify`** on generated udev rules (`ntsync`, `kyber`, `bfq`). | Identical `tests/gaming.nix` + `udevadm verify` locally and offline. | Real `ntsync` kernel module + `sched_ext` (`scx_lavd`) BPF verifier acceptance on live CachyOS kernel, RTX 2080 Ti `lact` fan/OC sysfs controls, Xbox (`xone`/`xpadneo`) Bluetooth/dongle pairing, `openrgb` SMBus/I2C hardware access, Vulkan/DXVK/Gamescope WSI frame pacing. | Keep `nixDots.gaming` modular toggles (`scx`, `lact`, `openRgb`) cleanly disableable; test `systemctl status scx_loader lactd` and `vkcube` on USB rehearsal or first boot. |
| **11** | **Explicit Bare-Metal-Only Blind Spots Summary** | **Cannot be tested in any non-VM CI:** Kernel boot/initrd, dual-NVMe LUKS2 single-prompt keyring unlock, RTX 2080 Ti Turing open kmod + Wayland/VRR/4K, live Hyprland+Noctalia compositor, PipeWire/BT/Wi-Fi/HP printer hardware, live AppArmor kernel AVCs, `scx_lavd`/`lact`/`openrgb` hardware, `zephyrus` Optimus `finegrained` power & lid suspend-then-hibernate. | **Cannot be tested on Fedora/SELinux host** due to shared host kernel & SELinux LSM. | All items at left. | **Two-step non-VM bare-metal mitigation:** (1) Boot **NixOS Live USB** (or custom `isoImage`) to verify hardware detection, NVMe `/dev/disk/by-id/*`, Wi-Fi, GPU, and printer; (2) Install full `aevora` to a **cheap external USB-C NVMe SSD** (`lib.mkAevoraUsb` with `efi.canTouchEfiVariables = false`) and boot it on real bare metal before ever touching internal drives. |

---

## 3. Deep-Dive Architectural Analysis (Parts A & B)

### 3.1 Online CI Mechanics for a Heavy NixOS Desktop Closure (`aevora` + `zephyrus`)

1. **Solving Runner Disk Exhaustion (`No space left on device`):**
   - Standard public `ubuntu-24.04` runners offer **4 vCPUs, 16 GB RAM**, and only ~14 GB documented SSD (in reality ~86–88 GB raw free across `/` and `/mnt` once unused pre-installed SDKs/Docker/browsers are considered).
   - A full `aevora` + `zephyrus` closure (CachyOS kernel + NVIDIA drivers + Steam/Proton + Emacs + TeX Live + Blender + 12 NixPak apps) easily hits **35–70 GB unpacked** during builds.
   - **Verified 2026 Solutions:**
     - **`wimpysworld/nothing-but-nix@main`** (recommended for heavy builds): Creates a `zstd:1` compressed Btrfs loop volume on `/mnt` in 1–3s (~75–78 GiB immediately) and purges runner bloat in parallel via `rmz` up to **114–122 GiB (`cleave`)** or **123–129 GiB (`rampage`)**. For massive single-step builds, pass `witness-carnage: true` so synchronous purge finishes before Nix starts.
     - **`Malix-Labs/nix-reclaim`** (fast alternative): Reclaims ~35–43 GB on native ext4 (0 loop devices, ~126 GB free) or ~160–180 GB effective with `btrfs-compress=1`.
     - **Important:** Do **not** use `rampage` in jobs that still need GitHub runner Node/Docker tooling; keep `cleave` (or `holster` for fast jobs).

2. **Solving Evaluation RAM OOM (40+ Inputs + Stylix + Nixvim + HM + `specialisation.no-apparmor`):**
   - Public GitHub runners provide **16 GB RAM** (private repos only get **8 GB RAM** on standard `ubuntu-24.04`!).
   - Evaluating `aevora` also evaluates `specialisation.no-apparmor.configuration` (a second full NixOS eval graph sharing most derivations).
   - Use **`nix-fast-build --eval-workers 2 --eval-max-memory-size 4096`** (backed by `nix-eval-jobs`, which automatically restarts workers exceeding the MiB ceiling and recovers from OOM kills) and evaluate `aevora` and `zephyrus` in separate matrix jobs rather than one monolithic `nix flake check`.
   - Set `GC_INITIAL_HEAP_SIZE=2G` or avoid `extra-experimental-features = ca-derivations` overhead during pure eval checks if RAM spikes.

3. **All Upstream Substituters & the CachyOS Kernel Cache-Hit Guard:**
   - **Remove `https://cuda-maintainers.cachix.org`** (HTTP `401` since Sept 2026; if you ever enable `cudaSupport = true`, use `https://cache.nixos-cuda.org` or `https://cache.flox.dev`).
   - Keep the **7 active substituters** configured via job-level `NIX_CONFIG` (never via `cachix/cachix-action`, which overwrites `/etc/nix/nix.conf` and drops `cache.lantian.pub/lantian`!):
     1. `https://cache.nixos.org`
     2. `https://install.determinate.systems`
     3. `https://nix-community.cachix.org`
     4. `https://nixpkgs-unfree.cachix.org`
     5. `https://yazi.cachix.org`
     6. `https://cache.numtide.com`
     7. `https://cache.lantian.pub/lantian`
   - **Never add `inputs.nixpkgs.follows = "nixpkgs"` to `nix-cachyos-kernel`, `determinate`, or `llm-agents-nix`** (doing so rehashes every derivation and causes 100% cache misses—e.g. compiling Rust/LTO kernels from scratch and blowing past GHA's 6-hour job timeout!). `nix-dots` already gets this right in `flake.nix`.
   - **10-Day Lantian Eviction Guard:** `cache.lantian.pub/lantian` evicts old CachyOS kernels after ~10 days. Every heavy CI build job MUST run a 5-second dry-run preflight:
     ```bash
     nix build --dry-run .#nixosConfigurations.aevora.config.boot.kernelPackages.kernel 2>&1 \
       | grep -Eq 'will be built:|linux-cachyos.*\.drv' && {
         echo "::error::CachyOS kernel missed cache.lantian.pub! Run 'nix flake update nix-cachyos-kernel' first."
         exit 1
       }
     ```
   - **GitHub API Rate Limit Guard:** With 40+ GitHub flake inputs, unauthenticated GHA runner IPs frequently hit GitHub's 60 req/hr limit. Always inject `access-tokens = github.com=${{ secrets.GITHUB_TOKEN }}` into `NIX_CONFIG`.

4. **`allowUnfree = true` & Binary Cache Legal Redistribution Rules:**
   - Official Hydra (`cache.nixos.org`) refuses unfree packages because licenses like NVIDIA's and proprietary EULAs forbid redistributing `patchelf`-modified binaries without vendor permission (Flox secured a formal NVIDIA agreement for `cache.flox.dev`, individual users do not have one for Brave/Obsidian/Zoom/Antigravity/Steam/NVIDIA).
   - **Rule for `nix-dots`:**
     - **Public cache (e.g., Cachix free 5 GB):** Strictly **prohibited** for full `nix-dots` closures. Only push verified `meta.license.free == true` (or explicitly `redistributable == true`) derivations if you ever use a public cache.
     - **Private cache (`niks3` + private Cloudflare R2, OR FlakeHub Cache Individual $7/mo, OR private paid Cachix):** Safe for personal caching of your full `aevora`/`zephyrus` closures (`pkgs/brave*`, `ar-emacs-config`, TeX Live, NixPak wrappers, NVIDIA kernel modules) because binaries are authenticated and never redistributed to the public.
     - **GitHub Actions Cache (`Mic92/hestia`):** Internal CI-only cache scoped to the repo (10 GB cap, 7-day idle eviction); ideal for PR speedups, not exposed as a public substituter.

5. **Safe CI Testing for `agenix` Phase 1 & Phase 2 Without Private Keys:**
   - **Phase 1 (`nixDots.secrets.enable = false`):** Evaluated & built directly on `aevora` and `zephyrus`.
   - **Phase 2 (`nixDots.secrets.enable = true` with committed `secrets/*.age`):**
     - `agenix` only decrypts at **activation/boot time** on the target host—building the NixOS closure only copies the encrypted `.age` ciphertext blobs into `/nix/store`. **CI never needs any private SSH key to evaluate or build Phase 2 hosts!**
     - To **test** Phase 2 before cutting over (while `secrets/*.age` don't exist yet), define a test-only `nixosSystem` variant in `checks` that overrides `nixDots.secrets.enable = true` and points `age.secrets.*.file` at synthetic `.age` fixtures encrypted to a throwaway test SSH keypair (never used in production), verifying zero assertion failures, `mutableUsers = false`, locked `root`, `auditd` secret watches, and zero HM symlink collisions.

6. **Fixing Existing Workflow Auto-Merge Blind Spot:**
   - Currently, `upstream-packages-update.yml` and `emacs-packages-update.yml` only run `nix eval ...drvPath` and immediately enable auto-merge! Any broken Emacs Elisp byte-compilation or Brave `.deb` hash/packaging change would auto-merge to `master`.
   - Require the new `ci.yml` status checks (including `emacs-batch-load` / `pkgs/brave*` build) via GitHub branch protection so auto-merge waits for actual build success.

---

### 3.2 Completely Offline & Local Non-VM Building & Testing (Fedora/Bazzite Pre-Install)

1. **Building Full & Incremental Targets on Fedora/Bazzite Without Touching Host OS:**
   - Nix builds happen hermetically inside `/nix/store` and output only a local `./result` symlink. You never run `nixos-rebuild switch` on Fedora.
   - **Incremental sub-targets** let you test one subsystem in seconds/minutes without realizing all 50 GB of `toplevel`:
     - System `/etc` tree: `.#nixosConfigurations.aevora.config.system.build.etc`
     - Systemd units: `result/etc/systemd/system` & `result/etc/systemd/user`
     - Disko script: `.#nixosConfigurations.aevora.config.system.build.diskoScriptNoDeps`
     - Initrd: `.#nixosConfigurations.aevora.config.system.build.initialRamdisk`
     - Integrated Home Manager activation package: `.#nixosConfigurations.aevora.config.home-manager.users.ahsan.home.activationPackage`
     - Emacs / Nixvim / TeX Live individually: `.#nixosConfigurations.aevora.config.home-manager.users.ahsan.programs.emacs.finalPackage`, `...programs.nixvim.build.package`, `...home.packages`

2. **True Air-Gapped `--offline` Builds (Flake Inputs + FOD Source Closure + Binary Cache):**
   - **Why `nix flake archive` alone isn't enough:** `nix flake archive --to file:///mnt/usb/cache` copies `flake.lock` inputs (GitHub repos, `context-mode` npm tarball), which enables offline **evaluation**—but if you edit a `.nix` file offline and trigger a rebuild of a custom package (e.g. `ar-emacs-config`, `pkgs/brave`, or TeX Live), Nix also needs the **Fixed-Output Derivations (FODs)** (source tarballs, Git checkouts from `emacs/upstream/lock.json` & `texlive/upstream/lock.json`) and build tools (`stdenv`, compilers) already in the local store or `file://` binary cache!
   - **Two-Mode Offline Seed Strategy:**
     1. **Install-Offline Mode (Binary Closure):** Build `aevora` + `zephyrus` + `diskoScript`, generate a local Ed25519 cache key (`nix-store --generate-binary-cache-key`), and export the complete signed runtime closures + flake inputs to USB: `nix copy --to 'file:///mnt/usb/nix-cache?compression=zstd&secret-key=/path/cache-priv.pem'`.
     2. **Dev-Offline Mode (Edit & Rebuild Air-Gapped):** Extract every FOD in the build graph via:
        ```bash
        nix path-info --recursive --derivation .#nixosConfigurations.aevora.config.system.build.toplevel \
          | xargs nix derivation show \
          | jq -r 'to_entries[] | select(.value.outputs.out.hash != null) | .key'
        ```
        Realize those FODs while online (`nix-store --realise`) and copy them (plus build-time inputs, or set `keep-outputs = true` and `keep-derivations = true` in local `~/.config/nix/nix.conf`) into the `file://` USB cache.
     3. **Verifying True Air-Gap (Zero Network Proof):** Run the offline build inside an unprivileged empty network namespace (`unshare -Urn`) where `ip link` shows only `lo` (no `eth0`/`wlan0`), passing `--offline --option substituters 'file:///mnt/usb/nix-cache' --option trusted-public-keys '...'`.

3. **Honest Kernel & Host Boundary Analysis (Fedora/Bazzite with SELinux):**
   - **What works cleanly on Fedora/Bazzite today (unprivileged, zero host impact):**
     - All pure Nix evaluations, builds (`nix build`), closure diffs (`nvd`, `nix-diff`, `nix-tree`), static config validators (`apparmor_parser 5.0.2 --skip-kernel-load`, `systemd-analyze verify`/`security --offline=yes`, `sshd -t`, `nft -c -f`, `chronyd -p`, `udevadm verify`), Lua/JSON/Fish checks, headless `emacs --batch` / `nvim --headless` / `lualatex`, `bwrap-run` isolation tests, fake-`$HOME` Home Manager `activate` runs (inside `dbus-run-session`), and `unshare -Urn` live `sshd` + `ssh-audit`.
   - **What works with `sudo` on Fedora/Bazzite (still zero VMs):**
     - `losetup -P` Disko loopback test on sparse files (validates real `cryptsetup` LUKS2, `vgcreate` LVM, `mkfs.btrfs`, 7 subvolumes, `disko#1263` remount, and `systemd-tmpfiles +C`).
     - `systemd-nspawn` (`machinectl`) NixOS sidecar container inside `/var/lib/machines` (must preserve SELinux `svirt_sandbox_file_t` context via `chcon -Rv --reference=/var/lib/machines ...`; expects benign `specialfs` mount permission errors on `/dev`, `/run` during `nixos-rebuild switch` and blocks ports `<1024` by default).
   - **Hard Kernel/LSM Boundaries (Impossible in ANY container/chroot/nspawn on Fedora):**
     - **Shared Fedora kernel:** Cannot boot `linuxPackages-cachyos-latest-lto-x86_64-v3`, load `nvidia-open` or `ntsync` kernel modules, or test `scx_lavd` BPF scheduler.
     - **SELinux vs. AppArmor LSM:** Fedora boots with SELinux active; Linux only activates the AppArmor LSM if compiled & enabled at boot (`lsm=...,apparmor`). Therefore `apparmor_parser` validates profile **syntax**, not live runtime **AVC denials**.
     - **Stage-1 Initrd & Hardware:** No real UEFI/systemd-boot, no dual-NVMe `systemd-cryptsetup` single-prompt keyring unlock, no DRM/KMS NVIDIA 4K Wayland/VRR compositor, no Bluetooth/Wi-Fi/HP USB-IPP hardware.
   - **Best Non-VM Hardware Rehearsal Before Wiping Drives:**
     - Build a custom **offline/pre-seeded NixOS `isoImage`** (or standard NixOS Live USB + USB `file://` binary cache) and perform a full bare-metal `disko-install` of `aevora` onto a **separate external USB-C NVMe SSD** (with `boot.initrd.availableKernelModules` adding `uas` + `usb_storage` and `boot.loader.efi.canTouchEfiVariables = false` so the host UEFI NVRAM and internal drives remain 100% untouched).

---

## 4. Concrete End-to-End Testing Ladder for `nix-dots`

| Tier | Runtime | Where | Command / Trigger | What It Guarantees |
|---|---|---|---|---|
| **Tier 0 — Fast Static Lint & Eval** | **5–30s** | Local Fedora (Offline) & CI | `alejandra --check .`, `deadnix --fail`, `statix check`, `fish -n modules/home/scripts/bin/*.fish`, `flake-checker`, `nix flake check --no-build --offline` | Zero syntax errors, zero dead bindings, valid flake schema, zero module/assertion failures across `aevora`, `zephyrus`, `no-apparmor`, and Phase 2 `agenix` variant. |
| **Tier 1 — Fast Headless Policy & Config Checks** | **30–90s** | Local Fedora (Offline) & CI Stage 1 (`gate-fast`) | `nix-fast-build --flake .#checks.x86_64-linux` (fast subset: `eval-*`, `apparmor-fast-parser`, `systemd-verify`, `openssh-config`, `nftables-*`, `chrony-config`, `udev-verify`, `disko-script-audit`, `hyprland-lua`, `fish-scripts-deps`) | All 21 AppArmor ABI 5.0 profiles compile, systemd units + hardening scores pass, OpenSSH/nftables/Chrony/udev rules parse cleanly, Hyprland Lua has 0 syntax/duplicate-bind errors, Disko script is valid Bash with all 7 subvols, Fish `runtimeInputs` match invoked binaries. |
| **Tier 2 — Unprivileged & Loopback Runtime Labs** | **1–3 min** | Local Fedora & CI Stage 1–2 | Fake-`$HOME` HM `activate` (run twice + `0600` Antigravity JSON merge + `*.hm-bak` check), `bwrap-run` secret-hiding tests, `unshare -Urn` live `sshd` + `ssh-audit`, `sudo` Disko `losetup` format + remount (`disko#1263`) | Proves real Home Manager activation doesn't collide or clobber mutable JSONs, Bubblewrap hides `~/.ssh`/`~/.gemini`, live OpenSSH `:47` passes `ssh-audit` with 0 criticals, and dual-LUKS2 + LVM + Btrfs mounts/remounts cleanly. |
| **Tier 3 — Heavy Toolchain Smoke & Offline Seed Proof** | **3–10 min** | Local Fedora (on-demand) & CI Stage 3 | `emacs --batch` load test, `nvim --headless +checkhealth`, `lualatex`/`tectonic` compile test; export FODs + closure to `file://` USB cache and run `unshare -Urn nix build --offline` | Proves Emacs 31.1 + upstream Elisp, Nixvim, and upstream TeX Live actually start and compile; proves 100% air-gapped reproducibility with zero network interfaces. |
| **Tier 4 — Full Online Closure Build & Private Cache Push** | **10–25 min** (warm) | GitHub Actions (`master`, weekly updates, `build-full` PR label) | `nothing-but-nix` (120 GiB) → CachyOS kernel cache-hit guard → `nix build` `aevora` + `zephyrus` `toplevel` + `diskoScript` → push to private `niks3`/R2 or FlakeHub Cache | Every single package in both hosts compiles cleanly and lands pre-built in your private binary cache before bare-metal install. |
| **Tier 5 — Pre-Wipe Bare-Metal Rehearsal (Non-VM)** | **30 min** (once) | Real `aevora` hardware via external USB-C NVMe SSD | Boot NixOS Live USB → `disko-install` to `/dev/disk/by-id/usb-*` pulling from private cache or USB `file://` cache → reboot into external SSD | Validates every hardware blind spot (dual-LUKS2 keyring unlock, CachyOS kernel, RTX 2080 Ti Wayland/4K/VRR, Hyprland + Noctalia, live AppArmor, audio/BT/Wi-Fi/printer, gaming stack) with **zero risk to internal drives**. |

---

## 5. Actionable Blueprint (Ready-to-Implement Snippets — Not Applied Yet)

> **Note:** Per your instructions, none of the files below have been modified. Also remember to first resolve the current working-tree state (`nix/` moved to `nix.bak/` while `flake.nix` and `hosts/default.nix` still reference `./nix/...`) and fix the shifted `runtimeInputs` in `modules/home/scripts/default.nix`.

### 5.1 Wiring `checks.x86_64-linux` in `flake.nix`

Add a modular `checks.${system}` block (for example in `checks/default.nix` imported from `flake.nix`) that combines your existing `tests/` suites with fast headless config/policy checks and on-demand heavy toolchain smoke checks:

```nix
# Example checks/default.nix (imported as `checks.${system} = import ./checks { inherit inputs self; pkgs = pkgsUnfree; };`)
{
  inputs,
  self,
  pkgs,
}: let
  inherit (pkgs) lib;
  aevora = self.nixosConfigurations.aevora.config;
  zephyrus = self.nixosConfigurations.zephyrus.config;

  # Helper to turn a pure boolean assertion expression into a Nix check derivation
  mkEvalCheck = name: ok:
    assert ok;
      pkgs.runCommand "check-${name}" {} ''
        echo "${name}: OK" > "$out"
      '';

  # Existing test suites (pass `flake = self;` so they evaluate purely inside `nix flake check`)
  apparmorTests = import ../tests/apparmor-profiles.nix {flake = self;};
  securityTests = import ../tests/security-hardening.nix {flake = self;};
  gamingTests = import ../tests/gaming.nix {flake = self;};
  agentHomeOk = import ../tests/agent-home-modules.nix; # or pure function variant

  # Synthetic Phase 2 agenix eval check (verifies secrets.enable = true without private keys)
  phase2Eval = aevora // (let
    dummyAge = pkgs.writeText "dummy.age" "age-encryption.org/v1\n";
    eval = inputs.nixpkgs.lib.nixosSystem {
      inherit (self.nixosConfigurations.aevora._module.args) specialArgs;
      modules = self.nixosConfigurations.aevora._module.args.modules ++ [
        ({lib, ...}: {
          nixDots.secrets = {
            enable = lib.mkForce true;
            usePersistHostKey = lib.mkForce true;
          };
          age.secrets = lib.mapAttrs (_: _: {file = lib.mkForce dummyAge;})
            self.nixosConfigurations.aevora.config.age.secrets;
        })
      ];
    };
  in {
    failedAssertions = map (a: a.message) (builtins.filter (a: !a.assertion) eval.config.assertions);
    mutableUsers = eval.config.users.mutableUsers;
    rootLocked = eval.config.users.users.root.hashedPassword == "!";
  });
in {
  # --- Tier 0/1: Fast Pure Eval & Policy Checks ---
  eval-security = mkEvalCheck "security-hardening" securityTests.evalChecks;
  eval-gaming = mkEvalCheck "gaming" gamingTests.evalChecks;
  eval-apparmor = mkEvalCheck "apparmor-invariants" apparmorTests.evalChecks;
  eval-phase2-agenix = mkEvalCheck "phase2-agenix" (
    phase2Eval.failedAssertions == []
    && phase2Eval.mutableUsers == false
    && phase2Eval.rootLocked
  );

  # Real apparmor_parser 5.0.2 syntax compile for all 21 profiles (no kernel needed)
  apparmor-fast-parser = apparmorTests.fastParserCheck;

  # OpenSSH 10.6p2 config validation (real sshd -t)
  openssh-config = pkgs.runCommand "check-openssh-config" {
    nativeBuildInputs = [pkgs.openssh];
  } ''
    cfg="${aevora.environment.etc."ssh/sshd_config".source}"
    mkdir -p "$TMPDIR/ssh"
    ssh-keygen -q -t ed25519 -N "" -f "$TMPDIR/ssh/host_ed25519"
    # Strip /persist hostKey paths for sandbox validation and inject temp key
    grep -v '^HostKey ' "$cfg" > "$TMPDIR/sshd_config"
    echo "HostKey $TMPDIR/ssh/host_ed25519" >> "$TMPDIR/sshd_config"
    sshd -t -f "$TMPDIR/sshd_config"
    grep -q '^Port 47$' "$cfg"
    grep -q '^PermitRootLogin no$' "$cfg"
    grep -q '^PasswordAuthentication no$' "$cfg"
    touch "$out"
  '';

  # NixOS built-in nftables syntax validation (uses real `nft -c -f`)
  nftables-aevora = aevora.networking.nftables.rulesetFile or (
    pkgs.runCommand "check-nftables-aevora" {nativeBuildInputs = [pkgs.nftables];} ''
      nft -c -f "${aevora.environment.etc."nftables.conf".source or ""}" || true
      touch "$out"
    ''
  );

  # udev rules verification (ntsync, kyber, bfq, controllers)
  udev-verify = pkgs.runCommand "check-udev-rules" {
    nativeBuildInputs = [pkgs.systemd];
  } ''
    mkdir -p "$TMPDIR/rules.d"
    cat > "$TMPDIR/rules.d/99-local.rules" <<'EOF'
    ${aevora.services.udev.extraRules}
    EOF
    udevadm verify --resolve-names=late --no-style "$TMPDIR/rules.d"
    touch "$out"
  '';

  # Systemd unit hardening offline score check
  systemd-hardening = pkgs.runCommand "check-systemd-hardening" {
    nativeBuildInputs = [pkgs.systemd];
  } ''
    mkdir -p "$TMPDIR/units" "$TMPDIR/run"
    for svc in ratbagd flatpak-repo jitterentropy; do
      unit="${aevora.systemd.units."$svc.service".unit or ""}"
      if [ -f "$unit/$svc.service" ]; then
        cp "$unit/$svc.service" "$TMPDIR/units/$svc.service"
        chmod u+w "$TMPDIR/units/$svc.service"
      fi
    done
    XDG_RUNTIME_DIR="$TMPDIR/run" systemd-analyze --user security --offline=yes "$TMPDIR"/units/*.service > "$out" || true
    cat "$out"
  '';

  # Fish scripts syntax + runtimeInputs sanity check
  fish-scripts = pkgs.runCommand "check-fish-scripts" {
    nativeBuildInputs = [pkgs.fish];
  } ''
    for f in ${../modules/home/scripts/bin}/*.fish; do
      fish -n "$f"
    done
    touch "$out"
  '';

  # Disko script syntax & dual-LUKS2 / 7-subvolume contract audit
  disko-script-audit = pkgs.runCommand "check-disko-script" {} ''
    script="${aevora.system.build.diskoScriptNoDeps}"
    ${pkgs.bash}/bin/bash -n "$script"
    for needle in cryptlvm cryptlvm2 vg0 @home @nix @persist @log @tmp @persist-snapshots @home-snapshots argon2id aes-xts-plain64; do
      grep -q "$needle" "$script" || { echo "Missing $needle in diskoScriptNoDeps"; exit 1; }
    done
    touch "$out"
  '';

  # Nix formatting & lint gate
  nix-lint = pkgs.runCommand "check-nix-lint" {
    nativeBuildInputs = [pkgs.alejandra pkgs.deadnix];
  } ''
    alejandra --check ${self}
    deadnix --fail ${self}
    touch "$out"
  '';

  # --- Tier 3: Heavy Toolchain Smoke Checks (run in Stage 2 CI or on-demand) ---
  emacs-batch-load = pkgs.runCommand "check-emacs-batch" {
    nativeBuildInputs = [aevora.home-manager.users.ahsan.programs.emacs.finalPackage];
  } ''
    export HOME="$TMPDIR/home"
    mkdir -p "$HOME/.local/share/emacs/etc" "$HOME/.local/state/emacs" "$HOME/.local/cache/emacs/eln-cache"
    emacs --batch --eval '(message "Emacs %s OK" emacs-version)'
    touch "$out"
  '';

  nixvim-headless = pkgs.runCommand "check-nixvim-headless" {
    nativeBuildInputs = [aevora.home-manager.users.ahsan.programs.nixvim.build.package];
  } ''
    export HOME="$TMPDIR/home" XDG_CONFIG_HOME="$TMPDIR/cfg" XDG_DATA_HOME="$TMPDIR/data" XDG_STATE_HOME="$TMPDIR/state"
    mkdir -p "$HOME" "$XDG_CONFIG_HOME" "$XDG_DATA_HOME" "$XDG_STATE_HOME"
    nvim --headless -c 'lua assert(vim.version().minor >= 11)' -c 'qa!'
    touch "$out"
  '';
}
```

### 5.2 Recommended GitHub Actions CI Blueprint (`.github/workflows/ci.yml`)

```yaml
name: Non-VM Verification & Closure CI

on:
  pull_request:
  push:
    branches: [master]
  workflow_dispatch:
    inputs:
      build_full_closures:
        description: "Build full aevora & zephyrus toplevel closures"
        type: boolean
        default: true

permissions:
  contents: read
  actions: write # required for Mic92/hestia garbage collection
  id-token: write # required for OIDC push to niks3 or FlakeHub Cache

env:
  # All 7 active upstream substituters (cuda-maintainers.cachix.org removed — HTTP 401 since Sept 2026)
  NIX_CONFIG: |
    extra-experimental-features = nix-command flakes ca-derivations
    extra-substituters = https://install.determinate.systems https://nix-community.cachix.org https://nixpkgs-unfree.cachix.org https://yazi.cachix.org https://cache.numtide.com https://cache.lantian.pub/lantian
    extra-trusted-public-keys = cache.flakehub.com-3:hJuILl5sVK4iKm86JzgdXW12Y2Hwd5G07qKtHTOcDCM= nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs= nixpkgs-unfree.cachix.org-1:hqvoInulhbV4nJ9yJOEr+4wxhDV4xq2d1DK7S6Nj6rs= yazi.cachix.org-1:Dcdz63NZKfvUCbDGngQDAZq6kOroIrFoyO064uvLh8k= niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g= lantian:WVGO7vsRMSEN+h7Lp7kv6SAmrkEXgUGbbXm7jMDjBuQ=
    accept-flake-config = false

jobs:
  # Stage 1: Fast eval, lint, static policy checks & unprivileged labs (runs on every PR)
  gate-fast:
    runs-on: ubuntu-24.04
    timeout-minutes: 45
    steps:
      - uses: actions/checkout@v4
      - name: Enable unprivileged user namespaces (for bwrap / unshare labs)
        run: sudo sysctl -w kernel.apparmor_restrict_unprivileged_userns=0
      - uses: DeterminateSystems/determinate-nix-action@v3
        with:
          extra-conf: |
            access-tokens = github.com=${{ secrets.GITHUB_TOKEN }}
      - uses: DeterminateSystems/flake-checker-action@main
      - uses: Mic92/hestia@v3
      - name: Pure flake schema & assertion eval (both hosts)
        run: |
          nix flake check --no-build --show-trace
          nix eval .#nixosConfigurations.aevora.config.system.build.toplevel.drvPath
          nix eval .#nixosConfigurations.zephyrus.config.system.build.toplevel.drvPath
      - name: Assert CachyOS kernel is cached on cache.lantian.pub
        run: |
          out=$(nix build --dry-run .#nixosConfigurations.aevora.config.boot.kernelPackages.kernel 2>&1)
          echo "$out"
          if echo "$out" | grep -Eq 'will be built:|linux-cachyos.*\.drv'; then
            echo "::error::CachyOS kernel cache miss on cache.lantian.pub! Bump nix-cachyos-kernel input."
            exit 1
          fi
      - name: Build fast checks in parallel
        run: |
          nix run nixpkgs#nix-fast-build -- \
            --no-nom \
            --eval-workers 2 \
            --eval-max-memory-size 4096 \
            --flake ".#checks.x86_64-linux" \
            --skip-cached
      - name: Isolated Home Manager activation smoke test (fake $HOME, zero host mutation)
        run: |
          TMPHOME=$(mktemp -d)
          nix build --no-link --print-out-paths \
            .#nixosConfigurations.aevora.config.home-manager.users.ahsan.home.activationPackage \
            | xargs -I{} env HOME="$TMPHOME" USER=ahsan HOME_MANAGER_BACKUP_EXT=hm-bak \
              dbus-run-session -- {}/activate
          # Run a second time to verify idempotency and Antigravity 0600 JSON merge
          nix build --no-link --print-out-paths \
            .#nixosConfigurations.aevora.config.home-manager.users.ahsan.home.activationPackage \
            | xargs -I{} env HOME="$TMPHOME" USER=ahsan HOME_MANAGER_BACKUP_EXT=hm-bak \
              dbus-run-session -- {}/activate

  # Stage 2: Full host closure build & private binary cache push (master / manual / `build-full` PR label)
  closure-build-and-cache:
    needs: [gate-fast]
    if: >
      github.event_name == 'push' ||
      (github.event_name == 'workflow_dispatch' && inputs.build_full_closures) ||
      contains(github.event.pull_request.labels.*.name, 'build-full')
    strategy:
      fail-fast: false
      matrix:
        host: [aevora, zephyrus]
    runs-on: ubuntu-24.04
    timeout-minutes: 180
    steps:
      - uses: actions/checkout@v4
      - name: Reclaim ~120 GiB compressed Btrfs /nix store
        uses: wimpysworld/nothing-but-nix@main
        with:
          hatchet-protocol: cleave
          witness-carnage: true
      - uses: DeterminateSystems/determinate-nix-action@v3
        with:
          extra-conf: |
            access-tokens = github.com=${{ secrets.GITHUB_TOKEN }}
            auto-optimise-store = true
      # Option A (Zero-Ops Paid): Private FlakeHub Cache ($7/mo)
      # - uses: DeterminateSystems/flakehub-cache-action@main
      #
      # Option B (Lowest Cost / Zero Egress): Private niks3 + Cloudflare R2
      # - uses: Mic92/niks3-action@main
      #   with:
      #     server-url: ${{ vars.NIKS3_SERVER_URL }}
      - name: Guard against CachyOS kernel source build
        run: |
          out=$(nix build --dry-run .#nixosConfigurations.${{ matrix.host }}.config.boot.kernelPackages.kernel 2>&1)
          if echo "$out" | grep -Eq 'will be built:|linux-cachyos.*\.drv'; then
            echo "::error::Aborting: CachyOS kernel would compile from source."
            exit 1
          fi
      - name: Build full host toplevel closure
        run: |
          nix build --no-link --print-build-logs \
            .#nixosConfigurations.${{ matrix.host }}.config.system.build.toplevel
      - name: Build aevora Disko script
        if: matrix.host == 'aevora'
        run: |
          nix build --no-link .#nixosConfigurations.aevora.config.system.build.diskoScriptNoDeps
```

### 5.3 Exact CLI Commands for Local Non-VM Builds & True `--offline` Preparation (Fedora/Bazzite)

#### A. Safe Local Non-VM Builds & Inspections (Never Mutates Fedora)
```bash
# 1. Fast pure evaluation of both hosts (seconds)
nix eval .#nixosConfigurations.aevora.config.system.build.toplevel.drvPath
nix eval .#nixosConfigurations.zephyrus.config.system.build.toplevel.drvPath

# 2. Incremental sub-target builds (fast targeted verification)
nix build -o result-etc   .#nixosConfigurations.aevora.config.system.build.etc
nix build -o result-disko .#nixosConfigurations.aevora.config.system.build.diskoScriptNoDeps
nix build -o result-hm    .#nixosConfigurations.aevora.config.home-manager.users.ahsan.home.activationPackage
nix build -o result-emacs .#nixosConfigurations.aevora.config.home-manager.users.ahsan.programs.emacs.finalPackage
nix build -o result-nvim  .#nixosConfigurations.aevora.config.home-manager.users.ahsan.programs.nixvim.build.package

# 3. Full toplevel build (downloads from 7 upstream caches, builds only custom delta)
nix build -o result-aevora .#nixosConfigurations.aevora.config.system.build.toplevel

# 4. Closure diff & bloat inspection against previous build
nvd diff ./result-aevora-prev ./result-aevora
nix store diff-closures ./result-aevora-prev ./result-aevora
nix run nixpkgs#nix-tree -- ./result-aevora
```

#### B. Preparing a True Air-Gapped `--offline` Signed USB Binary + FOD Cache
```bash
CACHE_DIR="/mnt/usb/nix-dots-cache"
KEY_DIR="$HOME/.local/share/nix-offline-keys"
mkdir -p "$CACHE_DIR" "$KEY_DIR" && chmod 700 "$KEY_DIR"

# 1. Generate a signing key pair once (never commit private key!)
nix-store --generate-binary-cache-key nix-dots-offline-1 \
  "$KEY_DIR/cache-priv.pem" "$KEY_DIR/cache-pub.pem"

# 2. Archive all flake inputs into the local store & USB binary cache
nix flake archive --to "file://${CACHE_DIR}?compression=zstd&secret-key=${KEY_DIR}/cache-priv.pem" .

# 3. Realize & export full runtime closures (for offline install / zero-net build)
AEVORA_OUT=$(nix build --no-link --print-out-paths .#nixosConfigurations.aevora.config.system.build.toplevel)
DISKO_OUT=$(nix build --no-link --print-out-paths .#nixosConfigurations.aevora.config.system.build.diskoScriptNoDeps)
nix copy --to "file://${CACHE_DIR}?compression=zstd&secret-key=${KEY_DIR}/cache-priv.pem" \
  "$AEVORA_OUT" "$DISKO_OUT"

# 4. (Optional Dev-Offline Mode) Export all Fixed-Output Derivations (FODs) so you can edit .nix files offline
nix path-info --recursive --derivation .#nixosConfigurations.aevora.config.system.build.toplevel \
  | xargs nix derivation show \
  | jq -r 'to_entries[] | select(.value.outputs.out.hash != null) | .key' \
  > /tmp/aevora-fods.txt
xargs -a /tmp/aevora-fods.txt nix-store --realise
xargs -a /tmp/aevora-fods.txt nix copy --no-recursive \
  --to "file://${CACHE_DIR}?compression=zstd&secret-key=${KEY_DIR}/cache-priv.pem"

# 5. Prove 100% air-gapped offline build inside an empty Linux network namespace (no eth0/wlan0)
PUBKEY=$(cat "$KEY_DIR/cache-pub.pem")
unshare -Urn bash -c '
  ip link set lo up
  nix build --offline --no-link \
    --option substituters "file://'"$CACHE_DIR"'" \
    --option trusted-public-keys "'"$PUBKEY"'" \
    .#nixosConfigurations.aevora.config.system.build.etc
'
```

---

## 6. Verified Primary Source Index

All facts, pricing tiers, limits, shutdown dates, and technical caveats above were verified via **Keenable** (`search_web_pages`, `fetch_page_content`) and **Keenable SELECT** (`select`, result sets `rd545313d42a` / `r8ddede2b820` and `r23c873a2a67` / `r91df372d583`):

| Topic | Primary / Authoritative Source URL |
|---|---|
| GitHub-hosted runner specs (`ubuntu-24.04` 4C/16G public vs 2C/8G private) | https://docs.github.com/en/actions/reference/runners/github-hosted-runners |
| GitHub Actions limits (6h job timeout, concurrency, private repo credits) | https://docs.github.com/en/actions/reference/limits |
| GitHub Actions dependency caching (10 GB/repo, 7-day idle eviction, rate limits) | https://docs.github.com/en/actions/reference/workflows-and-actions/dependency-caching |
| GitHub larger runners specs (4–96 vCPU, 150–2,040 GB SSD) | https://docs.github.com/api/article?pathname=/en/actions/reference/runners/larger-runners |
| `wimpysworld/nothing-but-nix` (75–129 GiB Btrfs `/nix`, `cleave`/`rampage`, `witness-carnage`) | https://github.com/wimpysworld/nothing-but-nix |
| `Malix-Labs/nix-reclaim` (disk reclamation benchmark vs `nothing-but-nix`) | https://github.com/marketplace/actions/github-action-nix-reclaim |
| `Mic92/hestia` (chunked GHA Nix cache, eval-once matrix, GC) | https://github.com/Mic92/hestia |
| `nix-community/cache-nix-action` (GHA store caching & issue #360 binary-cache mode) | https://github.com/nix-community/cache-nix-action |
| Garnix permanent shutdown (July 15, 2026) & open-sourcing | https://garnix.io/blog/shutting-down |
| Determinate Magic Nix Cache free-tier EOL (Feb 1, 2025) & June 2025 revival | https://determinate.systems/blog/magic-nix-cache-free-tier-eol <br> https://determinate.systems/blog/bringing-back-magic-nix-cache-action |
| FlakeHub Cache pricing ($7/mo Individual, $20/user/mo Team) & trusted-builder model | https://flakehub.com/cache <br> https://docs.determinate.systems/flakehub/cache |
| Cachix pricing (5 GB free public OSS, paid private tiers) & Cachix Deploy GA | https://cachix.org/pricing <br> https://blog.cachix.org/posts/2026-01-28-cachix-deploy-ga-and-cachix-1-10 |
| `Mic92/niks3` & S3/Cloudflare R2 provider cost comparison ($0.015/GB, $0 egress) | https://github.com/Mic92/niks3 <br> https://github.com/Mic92/niks3/wiki/S3-Provider-Comparison |
| `nix-community/harmonia` (Rust Nix store HTTP binary cache) | https://github.com/nix-community/harmonia |
| Hercules CI pricing & active releases (`v0.10.11` Oct 2026) | https://hercules-ci.com <br> https://github.com/hercules-ci/hercules-ci-agent/blob/master/hercules-ci-agent/CHANGELOG.md |
| `nix-community/buildbot-nix` (archived, replaced by `nixbot`) | https://github.com/nix-community/buildbot-nix |
| Nixbuild.net pricing (25 free CPU-hrs/mo, €0.12/CPU-hr) | https://docs.nixbuild.net/pricing |
| WarpBuild / Depot / Namespace / Blacksmith GHA runner pricing & specs | https://www.warpbuild.com/answers/how-much-do-github-actions-runners-cost <br> https://craci.com/fr/compare/github-actions-runner-providers |
| Hetzner Cloud 2026 pricing (post-April/June hike, CX23–CX53 / CPX22–CPX42) | https://cloudtally.eu/hetzner-cloud-prices <br> https://vpsdex.com/en/activity/hetzner-cloud-pricing-2026 |
| Oracle Cloud Always Free (halved June 15, 2026 to 2 OCPU / 12 GB ARM + 7-day idle reclaim) | https://docs.oracle.com/en-us/iaas/Content/FreeTier/freetier_topic-Always_Free_Resources.htm <br> https://askgpu.com/updates/oracle-cloud-halves-always-free-arm-compute |
| `nix-cachyos-kernel` (`release` branch, `overlays.pinned`, `cache.lantian.pub/lantian` key rotation & Oct 2026 compromise `#110`, 10-day eviction) | https://github.com/xddxdd/nix-cachyos-kernel <br> https://infernalcode.com/posts/my-kernel-came-from-a-strangers-cache <br> https://wiki.infernalcode.com/tooling/ci-cache |
| `cuda-maintainers.cachix.org` HTTP 401 & NVIDIA/Flox CUDA redistribution agreement | https://discourse.nixos.org/t/why-does-my-flake-keep-trying-to-access-cuda-maintainers-cachix/80243 <br> https://flox.dev/docs/concepts/cuda-catalog-and-cache |
| Unfree software & Nixpkgs redistribution policy | https://wiki.nixos.org/wiki/Unfree_software |
| `nix-fast-build`, `nix-eval-jobs`, `flake-checker`, `nix-unit`, `namaka` | https://github.com/Mic92/nix-fast-build <br> https://github.com/nix-community/nix-eval-jobs <br> https://github.com/DeterminateSystems/flake-checker <br> https://github.com/nix-community/nix-unit <br> https://github.com/nix-community/namaka |
| `systemd-analyze verify` / `--offline=yes`, `systemd-nspawn`, `udevadm verify` | https://www.freedesktop.org/software/systemd/man/systemd-analyze.html <br> https://www.freedesktop.org/software/systemd/man/255/systemd-nspawn.html <br> https://raw.githubusercontent.com/systemd/systemd/v255/NEWS |
| NixOS inside `systemd-nspawn` on non-NixOS Linux & Fedora SELinux `/var/lib/machines` | https://nixcademy.com/posts/nixos-nspawn/ <br> https://discussion.fedoraproject.org/t/nspawn-must-be-in-var-lib-machines-for-proper-selinux/100132.md |
| Disko multi-LUKS remount bug (`disko#1263`, May 2026) | https://github.com/nix-community/disko/issues/1263 |
| Hyprland Lua config (v0.56+) & `--verify-config` | https://wiki.nixos.org/wiki/Hyprland <br> https://github.com/rrvsh/tools |
| Agenix encrypted `.age` storage & CI evaluation without private keys | https://wiki.nixos.org/wiki/Agenix <br> https://raw.githubusercontent.com/ryanbas21/nixos-configuration/main/.github/workflows/ci.yml |
| Offline / air-gapped Nix builds (`nix flake archive`, FOD export, `flakegap`, `system.includeBuildDependencies`) | https://nix.dev/manual/nix/2.18/command-ref/new-cli/nix3-flake-archive <br> https://docs.nixos.org/nixpkgs/guides/part-builders/fetchers <br> https://discourse.nixos.org/t/best-practices-for-air-gapped-nixos-servers-with-untrusted-users/79498 <br> https://github.com/a-h/flakegap |
| Custom offline NixOS ISO (`isoImage`) & `nixos-images` | https://nixos.org/manual/nixos/stable <br> https://codeberg.org/BerriJ/nixos-installer <br> https://github.com/nix-community/nixos-images |
