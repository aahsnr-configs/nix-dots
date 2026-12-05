# Research Prompt: Non-VM Online & Offline Building and Testing for `nix-dots`

> **Execution mode:** Thorough web research + concrete architectural plan tailored to this repository (`nix-dots`). Do **not** run live system switches (`nixos-rebuild switch` / `home-manager switch`), destructive scripts, or modify host state. Read relevant files in this repo first so every recommendation aligns with the actual codebase.

---

## 1. Objective

Thoroughly research practical, battle-tested ways to **build, validate, and stress-test my `nix-dots` NixOS + Home Manager flake completely online (cloud/CI/remote builders) and completely offline (locally / air-gapped)** so I can uncover and eliminate evaluation errors, broken builds, packaging regressions, activation collisions, and runtime configuration quirks **before** installing `nix-dots` onto my main bare-metal systems.

---

## 2. Hard Constraints

1. **Zero virtual machines of any kind:**
   - Strictly exclude QEMU/KVM, VirtualBox, VMware, Cloud Hypervisor, Firecracker, `microvm.nix`, `nixos-rebuild build-vm`, and NixOS VM-backed integration tests (`pkgs.testers.runNixOSTest` / `nixosTest` / `makeTest`).
   - Do **not** suggest VM workarounds or hosted VM-based NixOS test runners. Every method must work without launching a VM.
2. **Research tools (required):**
   - Use **Keenable** (`search_web_pages` and `fetch_page_content`) for deep primary-source research (Nix/NixOS manuals, GitHub repos/workflows, RFCs, Nixpkgs tooling, CI runner docs, container/chroot caveats, community guides).
   - Use **Keenable SELECT** (`select`) to survey and compare cloud CI platforms, Nix build services, binary caches, offline caching tools, and non-VM NixOS validation tools in structured tables.
   - Cite authoritative primary source URLs for all claims, limits, pricing/free-tier quotas, and caveats.
3. **Host context:**
   - I am currently developing and testing from a **non-NixOS Linux host** (Fedora/Bazzite with SELinux, pre-install) and want a workflow that works **right now before wiping my main drives**, as well as seamlessly **after** installing NixOS.

---

## 3. `nix-dots` Project Context (Account for All of This)

Your research and recommendations must directly accommodate the size, complexity, and specific architecture of `nix-dots` (`x86_64-linux`, user `ahsan`, `stateVersion = "26.11"`, repo `github:aahsnr-configs/nix-dots`):

### Hosts & Architecture (`flake.nix`, `hosts/default.nix`)

- **`aevora` (primary desktop):** Intel 13th gen Raptor Lake (`x86_64-v3`) + NVIDIA RTX 2080 Ti (Turing, open NVIDIA kernel module). Ephemeral `tmpfs` `/` (`4G`) via `nix-community/preservation` (`hosts/aevora/preservation.nix`), dual-NVMe Disko layout (`hosts/aevora/disko.nix`: LUKS2 `cryptlvm` + `cryptlvm2` → LVM `vg0` → `16G` swap LV + Btrfs pool with 7 subvolumes), Snapper, `beesd`, and a Bazzite-inspired gaming stack (`nixDots.gaming`: Steam, Proton-GE, Proton-CachyOS, Gamescope, GameMode, `ntsync`, `scx_loader`/`scx_lavd`, `lact`, `input-remapper`, `openrgb`, `xone`/`xpadneo`).
- **`zephyrus` (laptop):** ASUS ROG Zephyrus GA401 (`nixos-hardware.nixosModules.asus-zephyrus-ga401`), AMD + NVIDIA Optimus (`finegrained = true`), persistent LUKS ext4 root, gaming stack disabled.
- **Integrated Home Manager:** Wired inside both NixOS hosts (`useGlobalPkgs = true`, `useUserPackages = true`, `backupFileExtension = "hm-bak"`). There are no standalone `homeConfigurations` currently.

### Heavy Closure & Build Characteristics

- **40+ flake inputs** (`nixpkgs/nixos-unstable`, `home-manager`, `determinate` via FlakeHub, `nix-cachyos-kernel/release` LTO `x86_64-v3`, `emacs-overlay`, `hyprland` + `hy3` + `hyprland-scroll-overview` + `pyprland`, `noctalia` v5 + `noctalia-greeter` + `noctalia-plugins` + `luciole`, `stylix`, `nixvim`, `nixpak`, `agenix`, `disko`, `preservation`, `antigravity-nix`, `llm-agents-nix`, `zen-browser`, `schizofox`, plus non-flake plugin sources including an npm tarball `context-mode`).
- **`allowUnfree = true`** (NVIDIA drivers, Steam, Brave, Obsidian, Zoom, Antigravity, HPLIP plugin, etc.).
- **8 upstream substituters** (`modules/system/nix/default.nix`): `cache.nixos.org`, `install.determinate.systems`, `nix-community.cachix.org`, `nixpkgs-unfree.cachix.org`, `cuda-maintainers.cachix.org`, `yazi.cachix.org`, `cache.numtide.com`, `cache.lantian.pub/lantian` (for `nix-cachyos-kernel`).
- **Custom locally built derivations (not in upstream caches unless I cache them):**
  - `pkgs/brave` and `pkgs/brave-origin` via `overlays/default.nix` (with `lib.versionOlder` no-downgrade guard).
  - **Custom upstream Emacs build (`modules/home/emacs/`):** `emacs-pgtk` + pure-Elisp packages compiled from pinned Git sources (`upstream/lock.json` via `melpaBuild`) + byte-compiled `ar-emacs-config` (`LSP_USE_PLISTS=true`) + all tree-sitter grammars.
  - **Custom upstream TeX Live build (`modules/home/texlive/`):** CTAN `tlnet` tarballs + custom Git sources merged onto Nixpkgs's base scheme.
  - **12 NixPak-sandboxed GUI apps (`modules/home/nixpak/`):** `brave`, `brave-origin`, `obsidian`, `obsidian-offline`, `zoom`, `ferdium`, `ticktick`, `appflowy`, `onlyoffice-desktopeditors`, `blender`, `mpv`, `imv`, `transmission-qt` (Bubblewrap + `xdg-dbus-proxy` + `pasta`).
  - **Antigravity & AI agent stack (`modules/home/antigravity/`, `modules/home/llm-agents/`):** `google-antigravity` (`buildFHSEnv`), `google-antigravity-cli`, 11 atomic plugins under `~/.gemini/config/plugins/`, mutable `0600` JSON deep-merge activation scripts, `systemd.user` env/keyring seed units.
  - **Security & confinement stack:** Selective enforce-only AppArmor (21 profiles, ABI 5.0, `apparmor_parser 5.0.2`), `auditd` (`audit 4.2.1`), `nftables`, `systemd-resolved`, `chrony` NTS, `specialisation.no-apparmor`, raw Bubblewrap CLI wrappers (`modules/home/bwrap/`), and custom Fish scripts (`modules/home/scripts/bin/*.fish`).
  - **Two-phase `agenix` secrets (`secrets.nix`, `modules/system/secrets/`):** Currently Phase 1 (`nixDots.secrets.enable = false`, no `secrets/*.age` committed yet); Phase 2 will commit encrypted `.age` files that CI/offline builders must evaluate and build around **without** possessing private decryption keys.

### What Already Exists (Build on This, Don't Repeat Basics)

- **Existing local tests (`tests/`):** `agent-home-modules.nix`, `apparmor-profiles.nix` (eval invariants + `fastParserCheck` / `parserCheck` with real `apparmor_parser 5.0.2`), `security-hardening.nix`, and `gaming.nix`, plus `nix-instantiate --parse`, `alejandra`, `statix`, `deadnix`, and `fish -n`.
- **Current gaps:**
  - `flake.nix` currently exposes **no `checks.x86_64-linux`**.
  - Existing `.github/workflows/` (`flake-update.yml`, `upstream-packages-update.yml`, `emacs-packages-update.yml`) run on `ubuntu-latest` and only do `nix eval ...toplevel.drvPath` (they do **not** actually `nix build` full `aevora`/`zephyrus` system closures or run `tests/` on PRs/pushes).
  - `docs/TESTING.md` already documents post-install `nixos-rebuild test`/`boot`/`specialisation` and an external USB SSD bare-metal rehearsal; `docs/nixos_research_dossier.md` (Sections 04–09) previously gave a high-level CI/CD overview. Go significantly deeper into **actually building and quirk-testing the full `nix-dots` closure both online and offline without VMs**.

---

## 4. Research Scope & Questions to Answer

### Part A — Completely Online Building & Testing (Cloud / Hosted CI / Remote Builders)

1. **Full-closure cloud builds for large NixOS desktop configs (`aevora` + `zephyrus`):**
   - Compare concrete platforms/architectures using **Keenable SELECT**: GitHub Actions (standard vs. larger/ARM/self-hosted runners, with disk-space reclamation like `jlumbroso/free-disk-space` or `easimon/maximize-build-space`), **Garnix**, **Hercules CI**, **Buildbot-Nix**, **FlakeHub / Determinate CI**, **Cachix Deploy / Cachix**, **Attic**, **Magic Nix Cache / Nixbuild.net / Depot / Blacksmith / Namespace / WarpBuild**, and **remote SSH Nix builders** (e.g., cheap bare-metal/VPS Linux builders like Hetzner/Oracle Cloud Free Tier).
   - Specifically investigate how each option handles `nix-dots`'s real constraints:
     - Very large closures (gaming + NVIDIA + CachyOS kernel + Emacs + TeX Live + Blender + Electron/NixPak apps + `specialisation.no-apparmor` doubling system eval/build size).
     - Runner disk exhaustion (`No space left on device`), RAM OOM during evaluation of 40+ inputs + Stylix + Nixvim + HM, and job timeouts.
     - Pulling from all **8 third-party binary caches** (especially `cache.lantian.pub/lantian` and `install.determinate.systems`) so CI never wastes hours compiling the CachyOS LTO kernel or NVIDIA modules from scratch.
     - `allowUnfree = true` restrictions on hosted services (e.g., Garnix/Cachix/GitHub public vs. private repos and unfree license redistribution rules!).
     - Caching my custom derivations (`pkgs/brave*`, `ar-emacs-config` + upstream Emacs packages, upstream TeX Live packages, NixPak wrappers) so that when I run `disko-install` on bare metal, the Live ISO downloads pre-built binaries from my cache instead of compiling locally.
     - Building and testing both **Phase 1** (`nixDots.secrets.enable = false`) and **Phase 2** (`nixDots.secrets.enable = true` with encrypted `.age` files) safely in CI without exposing private keys.
2. **Automated PR/push test pipelines:**
   - Best practices for structuring `checks.x86_64-linux` (and tools like `nix-fast-build`, `flake-checker`, `nix-eval-jobs`, `nix-unit`, `namaka`, `check-flake`) to run fast eval/lint/unit checks in parallel before heavy closure builds.

### Part B — Completely Offline & Local Non-VM Building & Testing

1. **True offline / air-gapped building (`--offline`) & local caching:**
   - How to pre-fetch all flake inputs, fixed-output derivations (including `modules/home/emacs/upstream/lock.json`, `modules/home/texlive/upstream/lock.json`, `context-mode` npm tarball, and `pkgs/brave*`), and runtime closures into a local binary cache (`file://`, `nix copy`, local `harmonia` / `attic` / `nix-serve` / `nix store make-content-addressed` / USB drive cache) so `nix-dots` can be built and even installed completely offline.
   - How to run `nix build` of full `aevora` / `zephyrus` `toplevel` (and incremental sub-targets like `home-manager.users.ahsan.home.activationPackage`, `programs.emacs.finalPackage`, `programs.nixvim.build.package`, `environment.etc`, `system.build.etc`, `system.build.initialRamdisk`, `system.build.diskoScript`) locally from a **non-NixOS Linux host** (Fedora/Bazzite with Nix installed) without touching the host OS.
2. **Non-VM static, derivation, and runtime/container validation tools:**
   - **Closure & config inspection:** `nvd`, `nix-diff`, `nix-tree`, `nix-du`, `nix derivation show`, inspecting generated `/etc` trees (`result/etc`), systemd unit verification via **`systemd-analyze verify`** against the built `result/etc/systemd/system` and user units, `sshd -t` against generated `sshd_config`, `nft -c -f` against generated nftables rulesets, `auditctl` / rule syntax checks, `apparmor_parser --skip-kernel-load` (extending `tests/apparmor-profiles.nix`), `hy3`/Hyprland/Noctalia/Nixvim/Emacs batch-load (`emacs --batch`) & Lua/JSON/TOML/YAML schema checks, `shellcheck` + `fish -n` on custom scripts and generated activation scripts!
   - **Home Manager & activation testing without a VM:** Testing `activationPackage` in an isolated temporary `$HOME` / Bubblewrap sandbox or rootless Podman/OCI container (`nixos-generators` / `nix2container` / `dockerTools` / `systemd-nspawn` / `chroot` / `nixos-enter`) to catch file collisions, `*.hm-bak` issues, mutable Antigravity JSON deep-merge bugs, symlink loops, and broken desktop entries.
   - **Honest kernel/host boundary analysis:** Clearly document what `systemd-nspawn`, rootless Podman, and `chroot` **can** and **cannot** test on a Fedora/SELinux host (shared host kernel → no CachyOS kernel, no NVIDIA kernel module, no AppArmor LSM enforcement if host runs SELinux, no real LUKS2/Disko/initrd boot, no Wayland/DRM GPU passthrough), plus non-VM hardware-level workarounds (e.g., NixOS Live USB with pre-populated local Nix store / custom `isoImage` / external USB-C NVMe SSD rehearsal / `kexec` tarball if relevant).

### Part C — `nix-dots` Quirk-Elimination Matrix (Pre-Install Coverage Audit)

Map every major subsystem in `nix-dots` to **exact non-VM tests** (both online and offline) that catch real quirks before bare-metal install:

1. Flake inputs, overlays (`lib.versionOlder` guard), unfree licensing, and nixpkgs/HM/Stylix version skew (`nixpkgs 27.05` vs `hm/stylix 26.11`).
2. `aevora` `disko.nix` + `storage.nix` + `preservation.nix` (partition script inspection, mount ordering, `neededForBoot`, `/etc` bind-mount collisions, tmpfiles syntax).
3. `agenix` Phase 1 & Phase 2 (`secrets.nix` validation, tmpfiles symlink paths, `mutableUsers = false` lockout prevention on ephemeral `/`).
4. Systemd services, timers, `systemd-hardening.nix` drop-ins, `auditd` rules, `nftables` firewall, `openssh` port 47, `systemd-resolved`, `chrony` NTS, `cups`/`hplip`.
5. Selective enforce-only AppArmor (21 profiles, `apparmor_parser`, `specialisation.no-apparmor` consistency).
6. NixPak 12 GUI sandboxes + raw `bwrap-run`/`bwrap-shell`/`bwrap-inspect` wrappers (closure verification, desktop file `Exec=` validation, non-GUI CLI isolation checks inside bwrap).
7. Editors & toolchains: Emacs (`emacs --batch` loading `early-init.el`/`init.el`/`ar-emacs-config` byte-compilation), Nixvim (headless `nvim --headless +checkhealth` / startup smoke test), TeX Live (`pdflatex`/`lualatex`/`tectonic` smoke test), Fish scripts (`fish -n`).
8. Desktop & theming: Hyprland config syntax (`hyprland --verify-config` or parser), Noctalia v5 / Greeter / Luciole JSON/schema validation, Stylix target conflict assertions.
9. Antigravity & `llm-agents`: `tests/agent-home-modules.nix`, mutable JSON merge script execution in a scratch `$HOME`, plugin directory layout & `*.hm-bak` cleanup verification.
10. Gaming stack (`aevora` only): `tests/gaming.nix`, udev rule syntax (`udevadm verify`), Steam/Gamescope/scx-loader config validation.
11. **Explicit blind spots:** List the exact quirks that **cannot** be caught without booting on bare metal (LUKS2 single-prompt keyring unlock across dual NVMe, RTX 2080 Ti open driver + Wayland/VRR/4K scaling, Hyprland + Noctalia live rendering, PipeWire/Bluetooth/Wi-Fi/HP printer hardware, live AppArmor AVC denials under real workloads, `scx_lavd`/`lact`/`openrgb` hardware sensors) and the safest non-VM pre-install mitigations for each.

---

## 5. Required Deliverable Format

Produce a clear, deeply researched, zero-fluff technical report containing:

1. **Executive Summary & Recommended Stack for `nix-dots`** (best online setup + best offline setup + how they connect via caching so bare-metal install is fast and painless).
2. **Comparison Tables (built via Keenable SELECT):**
   - Table 1: **Online / Cloud CI & Remote Build Options** (platform, free/paid limits, disk/RAM caps, unfree support, custom cache compatibility, `nix-cachyos-kernel` cache hit behavior, setup effort, verdict for `nix-dots`).
   - Table 2: **Offline / Local Non-VM Build & Test Techniques** (tool/method, works on Fedora/non-NixOS host?, works air-gapped `--offline`?, catches what quirks?, setup effort, caveats).
   - Table 3: **`nix-dots` Subsystem Quirk-Coverage Matrix** (all 11 areas above: caught online, caught offline, blind spots, mitigation).
3. **Concrete End-to-End Testing Ladder for `nix-dots`** (ordered from 5-second local checks → headless derivation/activation/smoke tests → offline store pre-fetch → full online CI closure build + cache push → final pre-wipe bare-metal rehearsal).
4. **Actionable Blueprint (Ready-to-Implement Snippets, Do Not Apply Yet):**
   - How to wire `checks.x86_64-linux` in `flake.nix` (combining existing `tests/*` + new headless smoke tests like `systemd-analyze verify`, `sshd -t`, `nft -c`, `udevadm verify`, `emacs --batch`, `nvim --headless`, `fish -n`, and HM activation dry-run).
   - Concrete GitHub Actions (or recommended CI) workflow design with disk reclamation, Determinate Nix, all 8 substituters, `nix-fast-build`, and binary cache push (respecting unfree redistribution rules).
   - Exact CLI commands for local non-VM builds and true `--offline` cache preparation.
5. **Verified Primary Source Index** (every URL fetched/referenced via Keenable & Keenable SELECT).

_**Record EVERYTHING you do and write in RECORD.md in doc/**_
