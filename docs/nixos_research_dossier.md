# NixOS configuration, CI/CD & security architecture

**Technical research dossier / 30 November 2026**

> A consolidated record of the discussion: encrypted Btrfs storage, Agenix, community-popular personal configurations, Misterio77's Foundry, Nix-native CI/CD, binary caches, pull deployments, secure generation promotion, personal Hyprland, Neovim and Noctalia configurations, and AppArmor-based declarative mandatory access control. Extended with comprehensive Impermanence and Agenix research, plus GitHub SSH and GnuPG credential protection.

**Tags:** `NixOS` · `Disko · LUKS2 · Btrfs` · `Agenix · Secure Boot` · `Nixbot · GitHub Actions` · `Keenable + SELECT` · `Hyprland · Neovim · Noctalia` · `AppArmor · MAC · FSP` · `Impermanence · Agenix · SSH · GnuPG`

_Research consolidated from the conversation. November 2026 source snapshots; not a live audit._

---

## Table of Contents

- [00 / Summary — Executive overview](#00--summary--executive-overview)
- [01 / Storage & Secrets — Comprehensive LUKS, Btrfs and Agenix configurations](#01--storage--secrets--comprehensive-luks-btrfs-and-agenix-configurations)
- [02 / Repository Popularity — Most popular and most forked personal configurations](#02--repository-popularity--most-popular-and-most-forked-personal-configurations)
- [03 / Community Evidence — Well-regarded configurations and what to study](#03--community-evidence--well-regarded-configurations-and-what-to-study)
- [04 / Foundry CI/CD — What Misterio77 actually implements](#04--foundry-cicd--what-misterio77-actually-implements)
- [05 / Build Artifact — What CI builds: a NixOS system closure](#05--build-artifact--what-ci-builds-a-nixos-system-closure)
- [06 / Implementation — How to build your own NixOS in CI/CD](#06--implementation--how-to-build-your-own-nixos-in-cicd)
- [07 / Architecture Comparison — Updated comparison including Misterio77's implementation](#07--architecture-comparison--updated-comparison-including-misterio77s-implementation)
- [08 / Delivery — How pull-based deployment works](#08--delivery--how-pull-based-deployment-works)
- [09 / Release Engineering — A proper controlled release pipeline](#09--release-engineering--a-proper-controlled-release-pipeline)
- [10 / Storage & Security — CI build responsibilities versus local sensitive state](#10--storage--security--ci-build-responsibilities-versus-local-sensitive-state)
- [11 / Recommended Roadmap — Recommended stack for your NixOS project](#11--recommended-roadmap--recommended-stack-for-your-nixos-project)
- [12 / Source Index — Research sources, limitations and verification](#12--source-index--research-sources-limitations-and-verification)
- [13 / Desktop Configurations — Personal NixOS configurations: Hyprland, Neovim and Noctalia](#13--desktop-configurations--personal-nixos-configurations-hyprland-neovim-and-noctalia)
- [14 / AppArmor & Mandatory Access Control — AppArmor research and declarative security architecture](#14--apparmor--mandatory-access-control--apparmor-research-and-declarative-security-architecture)
- [15 / Impermanence & Agenix — Impermanence and Agenix — comprehensive research](#15--impermanence--agenix--impermanence-and-agenix--comprehensive-research)
- [16 / SSH & GnuPG — Protecting GitHub SSH and GnuPG credentials with Agenix](#16--ssh--gnupg--protecting-github-ssh-and-gnupg-credentials-with-agenix)

---

## 00 / SUMMARY — Executive overview

The conversation started with a search for real, publicly available NixOS configurations implementing LUKS, Btrfs and Agenix together. It expanded to community reputation, repository popularity and the architecture behind Misterio77's centralized NixOS builds. The earlier exchange explicitly added his actual architecture to the CI/CD comparison. The subsequent desktop research identifies personal configurations using Hyprland, Neovim and Noctalia together; see [section 13](#13--desktop-configurations--personal-nixos-configurations-hyprland-neovim-and-noctalia). The AppArmor research extends the dossier with a source-level module analysis, upstream profile porting strategies, AI-agent isolation, D-Bus mediation, and an experimental full-system-policy roadmap; see [section 14](#14--apparmor--mandatory-access-control--apparmor-research-and-declarative-security-architecture).

- **9** — Storage and secrets configuration references
- **20** — Popular personal configuration candidates
- **5** — Compared CI/CD architectures

### Storage lifecycle

[ryanbas21/nixos-configuration](https://github.com/ryanbas21/nixos-configuration) — LUKS2, Disko, Snapper, TPM2 and Agenix.

### Overall configuration

[ryan4yin/nix-config](https://github.com/ryan4yin/nix-config) — Comprehensive system modules, security, encrypted storage and desktop environments.

### Centralized builds

[Misterio77/Foundry](https://github.com/Misterio77/Foundry) — Nixbot CI, an independent binary cache and host pull deployment.

**Principal conclusion:** a NixOS configuration can be built in CI and distributed as an exact system closure, without producing a custom ISO or container image for every update. A protected release process and human-controlled activation can keep CI and coding agents from needing administrator access to the desktop.

**New chapters:** [Impermanence and Agenix](#15--impermanence--agenix--impermanence-and-agenix--comprehensive-research) covers 46 topics from root resets to CI/CD and recovery. [GitHub SSH / GnuPG protection](#16--ssh--gnupg--protecting-github-ssh-and-gnupg-credentials-with-agenix) addresses individual private keys, passphrase separation, runtime deployment and coding-agent containment.

> **Scope:** This is a structured consolidation of the conversation's substantive findings, not a verbatim chat transcript or a fresh web search. All repository statistics are snapshots from the prior Keenable research. Example code is illustrative and has not been executed.

---

## 01 / STORAGE & SECRETS — Comprehensive LUKS, Btrfs and Agenix configurations

> **Original request:** Search using Keenable for public GitHub NixOS configs with the most comprehensive LUKS, Btrfs and Agenix setup; identify several repositories.

These are ranked for relevance to encrypted storage, declarative provisioning, recovery and secret management, not simply by star count.

### 01 / ryanbas21/nixos-configuration

- **Role:** Best storage lifecycle reference
- **URL:** https://github.com/ryanbas21/nixos-configuration
- **Details:** LUKS2, TPM2, Disko, Snapper and system/user Agenix. Snapper root and home; Nix excluded. Hourly snapshots with daily cleanup (5 hourly, 7 daily, 4 weekly, 3 monthly). Root is Btrfs top-level subvolume ID 5, with nested home and Nix. VM Disko tests use a keyfile in place of a physical TPM; they are not proof of hardware TPM behavior. System Agenix uses host SSH identity; user configuration uses an identity such as `~/.ssh/id_borg`. Secure Boot not verified.
- **Relevant repository paths:** [modules/system/snapper.nix](https://github.com/ryanbas21/nixos-configuration/blob/main/modules/system/snapper.nix) · [modules/disko-tests.nix](https://github.com/ryanbas21/nixos-configuration/blob/main/modules/disko-tests.nix) · [modules/disko.nix](https://github.com/ryanbas21/nixos-configuration/blob/main/modules/disko.nix) · [docs/machines.md](https://github.com/ryanbas21/nixos-configuration/blob/main/docs/machines.md) · [docs/secrets.md](https://github.com/ryanbas21/nixos-configuration/blob/main/docs/secrets.md) · [docs/bootstrap.md](https://github.com/ryanbas21/nixos-configuration/blob/main/docs/bootstrap.md)

### 02 / ryan4yin/nix-config

- **Role:** Best overall mature system
- **URL:** https://github.com/ryan4yin/nix-config
- **Details:** Disko, LUKS2 with Argon2id and AES-XTS, compressed Btrfs, tmpfs root, persistent and snapshot subvolumes; multiple machines, Agenix, security and backup documentation. Lanzaboote on supported systems; TPM2 documentation for selected hosts (PCR 0+7 in earlier review). Niri and Noctalia. Actual secrets can reside in a separate private repository. Snapper not confirmed.
- **Relevant repository paths:** [hosts/idols-ai/disko-fs.nix](https://github.com/ryan4yin/nix-config/blob/main/hosts/idols-ai/disko-fs.nix) · [docs/SECURITY.md](https://github.com/ryan4yin/nix-config/blob/main/docs/SECURITY.md) · [docs/BACKUP.md](https://github.com/ryan4yin/nix-config/blob/main/docs/BACKUP.md) · [secrets/README.md](https://github.com/ryan4yin/nix-config/blob/main/secrets/README.md)

### 03 / jnsgruk/nixos-config

- **Role:** Best TPM2 and Secure Boot reference
- **URL:** https://github.com/jnsgruk/nixos-config
- **Details:** Disko, Btrfs, Agenix and TPM-assisted unlock. The author documents systemd initrd, Lanzaboote, LUKS and PCR selection (0+2+7+12 in the 2024 article). Consult current TPM guidance before adopting that policy. The later GitHub API search reported the repository archived.
- **Relevant repository paths:** [host](https://github.com/jnsgruk/nixos-config/tree/main/host) · [secrets](https://github.com/jnsgruk/nixos-config/tree/main/secrets)
- **Author's article:** [NixOS Secure Boot and TPM-backed full disk encryption](https://jnsgr.uk/2024/04/nixos-secure-boot-tpm-fde/)

### 04 / NotAShelf/nyx

- **Role:** Reusable modular architecture
- **URL:** https://github.com/NotAShelf/nyx
- **Details:** FDE, Agenix, optional Btrfs rollback and impermanence, modular profiles, roles, and firewall. Exact Disko/TPM/Secure Boot configuration was not confirmed.
- **Relevant repository paths:** [modules](https://github.com/NotAShelf/nyx/tree/main/modules) · [hosts](https://github.com/NotAShelf/nyx/tree/main/hosts) · [parts](https://github.com/NotAShelf/nyx/tree/main/parts) · [secrets](https://github.com/NotAShelf/nyx/tree/main/secrets)

### 05 / Linuxury/nixos-config

- **Role:** Snapshot and secrets organization
- **URL:** https://github.com/Linuxury/nixos-config
- **Details:** Earlier search described `@`, `@home`, `@nix`, `@log`, `@cache`, `@snapshots` and `@swap`, Snapper retention and LUKS. Later README retrieval was inconsistent, so those details are less certain. The secrets documentation describes host/group recipients, SSH keys, `/run/agenix` and `age.secrets` definitions.
- **Relevant repository paths:** [docs/06-secrets.md](https://github.com/Linuxury/nixos-config/blob/main/docs/06-secrets.md)

### 06 / Spirizeon/berzinix

- **Role:** Desktop and multi-disk layout
- **URL:** https://github.com/Spirizeon/berzinix
- **Details:** Disko GPT layout with 2 GiB EFI, LUKS cryptroot, compressed Btrfs subvolumes for root/home/nix/persist/log/lib/swap, 64 GiB swap in the examined host, and additional game/data disks. Hyprland, Niri, Noctalia, SOPS and Agenix references.
- **Relevant repository paths:** [hosts/terra/disk-config.nix](https://github.com/Spirizeon/berzinix/blob/main/hosts/terra/disk-config.nix)

### 07 / ciferkey/NixOS-Config

- **Role:** Hardware-backed secret management
- **URL:** https://github.com/ciferkey/NixOS-Config
- **Details:** Framework AMD laptop (nixie) with Btrfs, LUKS, Lanzaboote and hibernation, plus `agenix-rekey` with YubiKey-backed age. Desktop uses ext4, so do not generalize the laptop storage configuration to every host.

### 08 / bydmiller/nixos-configs

- **Role:** Impermanence and system hardening
- **URL:** https://github.com/bydmiller/nixos-configs
- **Details:** Disko, LUKS, Btrfs root/home/nix/persist/log/snapshots, blank-root snapshot, impermanence, kernel hardening and Agenix. Earlier `sukhmancs` URL redirected here; do not count as a second independent configuration.

### 09 / erahhal/nixcfg

- **Role:** Additional candidate
- **URL:** https://github.com/erahhal/nixcfg
- **Details:** README advertises Disko, LUKS/Btrfs, Lanzaboote and Agenix/SOPS. Less detailed source-level verification than the top references.

### The requested top three — full links

1. https://github.com/ryanbas21/nixos-configuration
2. https://github.com/ryan4yin/nix-config
3. https://github.com/jnsgruk/nixos-config

### Storage design reference matrix

| Repository                                                                        | LUKS + Btrfs                  | Disko        | Agenix       | Additional design                                              |
| --------------------------------------------------------------------------------- | ----------------------------- | ------------ | ------------ | -------------------------------------------------------------- |
| [ryanbas21/nixos-configuration](https://github.com/ryanbas21/nixos-configuration) | Yes                           | Yes          | Yes          | TPM2, Snapper, VM tests                                        |
| [ryan4yin/nix-config](https://github.com/ryan4yin/nix-config)                     | Yes                           | Yes          | Yes          | tmpfs root, persistent data, Secure Boot/TPM on selected hosts |
| [jnsgruk/nixos-config](https://github.com/jnsgruk/nixos-config)                   | Yes                           | Yes          | Yes          | Lanzaboote, TPM2; archived                                     |
| [NotAShelf/nyx](https://github.com/NotAShelf/nyx)                                 | FDE + optional Btrfs rollback | Not verified | Yes          | Profiles, roles, impermanence                                  |
| [Linuxury/nixos-config](https://github.com/Linuxury/nixos-config)                 | Reported; inconsistent README | Not verified | Yes          | Reported Snapper layout                                        |
| [Spirizeon/berzinix](https://github.com/Spirizeon/berzinix)                       | Yes                           | Yes          | Referenced   | Multiple disks, desktop stack                                  |
| [ciferkey/NixOS-Config](https://github.com/ciferkey/NixOS-Config)                 | Laptop                        | Not verified | agenix-rekey | YubiKey, hibernation                                           |
| [bydmiller/nixos-configs](https://github.com/bydmiller/nixos-configs)             | Yes                           | Yes          | Yes          | Blank-root rollback                                            |
| [erahhal/nixcfg](https://github.com/erahhal/nixcfg)                               | README                        | README       | README       | Secure Boot                                                    |

### Two NVMe drives, encryption and snapshots

Use the upstream Disko examples as the starting point for a dual-NVMe encrypted Btrfs layout. The RAID example defines separate LUKS devices, an EFI partition on the first disk and Btrfs data RAID1. A production design still needs a deliberate metadata profile, EFI redundancy strategy, recovery procedure, subvolume layout, key enrollment and tested boot path. Do not copy its example keyfile into production.

```text
NVMe SSD 1 + NVMe SSD 2
  (Physical disks; stable device identifiers and independent LUKS containers)
    ↓
LUKS2 mapping
  (Decrypt on the actual machine; TPM2 enrollment or passphrase recovery)
    ↓
Btrfs pool
  (Choose data and metadata profiles; validate degraded operation)
    ↓
Subvolumes
  (System root, home, Nix store, persistent state, snapshots and other data)
    ↓
Snapper / NixOS generations
  (Separate filesystem recovery from system-configuration rollback)
```

> **Important distinction:** NixOS generation rollback is not a Btrfs snapshot rollback. Snapper does not automatically make all snapshots bootable from GRUB. None of the reviewed personal configurations was verified as a complete bootable-GRUB Snapper solution for the proposed two-drive system. Agenix runtime secrets also cannot normally unlock the root filesystem before that filesystem is accessible.

Related references: [Disko LUKS Btrfs RAID example](https://github.com/nix-community/disko/blob/master/example/luks-btrfs-raid.nix) · [LUKS Btrfs subvolume example](https://github.com/nix-community/disko/blob/master/example/luks-btrfs-subvolumes.nix) · [Agenix bootstrap discussion](https://github.com/nix-community/disko/issues/657) · [Snapper](https://github.com/openSUSE/snapper) · [grub-btrfs](https://github.com/Antynea/grub-btrfs).

### Additional discovered candidates

These were not selected for the main shortlist because one or more requirements lacked confirmation:

- [richardgill/nix](https://github.com/richardgill/nix) — Remote root unlock, Secure Boot/TPM2 and Disko Btrfs; Agenix unconfirmed.
- [Nebucatnetzer/nixos](https://github.com/Nebucatnetzer/nixos) — Disko addition, LUKS/Btrfs and Agenix input.
- [Lyndeno/nix-config](https://github.com/Lyndeno/nix-config) — LUKS root, Btrfs mirrored data drives, Agenix and Secure Boot; encrypted Btrfs root unverified.
- [GGG-KILLER/nixos-configs](https://github.com/GGG-KILLER/nixos-configs) — LUKS2 Btrfs with Disko and initrd SSH/passphrase unlock; normal Agenix unverified.
- [saylesss88/my-flake](https://github.com/saylesss88/my-flake) — LUKS/Disko/Btrfs, Agenix unverified.

---

## 02 / REPOSITORY POPULARITY — Most popular and most forked personal configurations

> **Follow-up request:** Search Keenable for the most popular, well-reviewed and most forked NixOS configurations in the community.

Ranking is based on GitHub star counts among the discovered candidates. Templates and distributions are evaluated separately. Popularity is not an independent security audit.

### Stars — top 12 candidates

_(GitHub source snapshots retrieved through Keenable. Counts are approximate as of the research period.)_

| Rank | Repository                                                                                                | Stars | Forks |
| ---- | --------------------------------------------------------------------------------------------------------- | ----: | ----: |
| 1    | [mitchellh/nixos-config](https://github.com/mitchellh/nixos-config)                                       | 3,136 |   243 |
| 2    | [ryan4yin/nix-config](https://github.com/ryan4yin/nix-config)                                             | 2,128 |   101 |
| 3    | [hlissner/dotfiles](https://github.com/hlissner/dotfiles)                                                 | 1,956 |   101 |
| 4    | [Misterio77/Foundry](https://github.com/Misterio77/Foundry)                                               | 1,354 |    57 |
| 5    | [fufexan/dotfiles](https://github.com/fufexan/dotfiles)                                                   | 1,161 |    53 |
| 6    | [gvolpe/nix-config](https://github.com/gvolpe/nix-config)                                                 | 1,126 |    79 |
| 7    | [max-baz/dotfiles](https://github.com/max-baz/dotfiles)                                                   | 1,087 |    92 |
| 8    | [librephoenix/nixos-config](https://github.com/librephoenix/nixos-config)                                 | 1,045 |    69 |
| 9    | [XNM1/linux-nixos-hyprland-config-dotfiles](https://github.com/XNM1/linux-nixos-hyprland-config-dotfiles) |   949 |    54 |
| 10   | [Frost-Phoenix/nixos-config](https://github.com/Frost-Phoenix/nixos-config) (archived)                    |   942 |    85 |
| 11   | [sioodmy/nixus](https://github.com/sioodmy/nixus)                                                         |   923 |    27 |
| 12   | [linuxmobile/shin](https://github.com/linuxmobile/shin)                                                   |   886 |    48 |
| 13   | [Mic92/dotfiles](https://github.com/Mic92/dotfiles)                                                       |   790 |    40 |
| 14   | [MatthiasBenaets/nix-config](https://github.com/MatthiasBenaets/nix-config)                               |   747 |    63 |
| 15   | [EmergentMind/nix-config](https://github.com/EmergentMind/nix-config)                                     |   660 |    40 |
| 16   | [Sly-Harvey/NixOS](https://github.com/Sly-Harvey/NixOS)                                                   |   619 |    58 |
| 17   | [notusknot/dotfiles-nix](https://github.com/notusknot/dotfiles-nix)                                       |   616 |    35 |
| 18   | [anotherhadi/nixy](https://github.com/anotherhadi/nixy)                                                   |   567 |   141 |
| 19   | [colemickens/nixcfg](https://github.com/colemickens/nixcfg)                                               |   493 |    10 |
| 20   | [NotAShelf/nyx](https://github.com/NotAShelf/nyx)                                                         |   437 |    12 |

### Forks — most forked discovered personal configurations

_(GitHub source snapshots retrieved through Keenable. Counts are approximate as of the research period.)_

1. [mitchellh/nixos-config](https://github.com/mitchellh/nixos-config) — 243 forks
2. [anotherhadi/nixy](https://github.com/anotherhadi/nixy) — 141 forks
3. [ryan4yin/nix-config](https://github.com/ryan4yin/nix-config) — 101 forks
4. [hlissner/dotfiles](https://github.com/hlissner/dotfiles) — 101 forks
5. [max-baz/dotfiles](https://github.com/max-baz/dotfiles) — 92 forks
6. [Frost-Phoenix/nixos-config](https://github.com/Frost-Phoenix/nixos-config) — 85 forks
7. [gvolpe/nix-config](https://github.com/gvolpe/nix-config) — 79 forks
8. [rasendubi/dotfiles](https://github.com/rasendubi/dotfiles) — 78 forks
9. [librephoenix/nixos-config](https://github.com/librephoenix/nixos-config) — 69 forks
10. [MatthiasBenaets/nix-config](https://github.com/MatthiasBenaets/nix-config) — 63 forks

**Notable:** `anotherhadi/nixy` has 141 forks despite only 567 stars, evidence that users adapt it relatively often. Forks do not prove that installations are active. Frost-Phoenix is archived; use only as a historical reference.

### Popular starter templates (separate category)

| Repository                                                                          | Stars | Forks |
| ----------------------------------------------------------------------------------- | ----: | ----: |
| [Misterio77/nix-starter-configs](https://github.com/Misterio77/nix-starter-configs) | 3,864 |   173 |
| [dustinlyons/nixos-config](https://github.com/dustinlyons/nixos-config)             | 3,653 |   196 |
| [srid/nixos-config](https://github.com/srid/nixos-config)                           |   589 |    27 |
| [JaKooLit/NixOS-Hyprland](https://github.com/JaKooLit/NixOS-Hyprland)               |   393 |    51 |

JaKooLit is archived. These templates are useful but not equivalent to an actively used personal multi-host configuration. GitHub search results also contain tools such as Home Manager and educational resources such as the NixOS & Flakes Book; they were excluded from the personal-config ranking.

---

## 03 / COMMUNITY EVIDENCE — Well-regarded configurations and what to study

### [mitchellh/nixos-config](https://github.com/mitchellh/nixos-config)

_3,136 stars · 243 forks_  
Mitchell Hashimoto's configuration is the most starred and forked identified personal candidate. Straightforward Nix practices, development VMs, provisioning, Home Manager, Neovim and multi-architecture hosts. The primary workflow is NixOS VMs on macOS rather than a bare-metal Linux desktop.

### [ryan4yin/nix-config](https://github.com/ryan4yin/nix-config)

_2,128 stars · 101 forks_  
Comprehensive desktop/server modules, Disko, LUKS2, Btrfs, Agenix, NVIDIA, selected Secure Boot/TPM configurations, Niri, Noctalia, backup and security documentation. The author also maintains the NixOS & Flakes Book.

### [hlissner/dotfiles](https://github.com/hlissner/dotfiles)

_1,956 stars · 101 forks_  
Henrik Lissner, Doom Emacs creator. Influential for custom abstractions, security hardening, Agenix, reusable modules, system-management commands, Hyprland and Doom Emacs. Author explicitly calls the setup experimental, not a distribution or general framework.

### [Misterio77/Foundry](https://github.com/Misterio77/Foundry)

_1,354 stars · 57 forks_  
Formerly `Misterio77/nix-config`. Widely referenced modular organization, encrypted Btrfs, Disko, Lanzaboote, impermanence, SOPS, declarative self-hosting and pull-based multi-host deployment.

### [XNM1/linux-nixos-hyprland-config-dotfiles](https://github.com/XNM1/linux-nixos-hyprland-config-dotfiles)

_949 stars · 54 forks_  
AppArmor and kernel LSM hardening, Hyprland, Zen kernel, Podman, Tailscale, YubiKey, development tooling and local AI services. Particularly relevant for desktop security architecture.

### [linuxmobile/shin](https://github.com/linuxmobile/shin)

_886 stars · 48 forks_  
Niri, Noctalia, Fish, Foot, Yazi and Helix. Examined README described a move away from Home Manager toward a pure NixOS configuration.

### [Mic92/dotfiles](https://github.com/Mic92/dotfiles)

_790 stars · 40 forks_  
Prominent contributor associated with `sops-nix` and `nixos-anywhere`; infrastructure, system administration and automation reference.

### [EmergentMind/nix-config](https://github.com/EmergentMind/nix-config)

_660 stars · 40 forks_  
Documented multi-user/multi-host reproducible deployment, Disko, SOPS, `nixos-anywhere` and modular organization.

### [anotherhadi/nixy](https://github.com/anotherhadi/nixy)

_567 stars · 141 forks_  
Hardened, minimalist dendritic setup, Sway and terminal applications; earlier versions focused on Hyprland. Strong fork count.

### [MatthiasBenaets/nix-config](https://github.com/MatthiasBenaets/nix-config)

_747 stars · 63 forks_  
Dendritic pattern, `flake-parts`, `import-tree`, automatic module discovery, standalone applications and NixOS/nix-darwin/Home Manager configurations.

### Community reputation observed

| Repository   | Community evidence                                                                                |
| ------------ | ------------------------------------------------------------------------------------------------- |
| Misterio77   | Frequently recommended for structure and modularity; independent Discourse and Reddit discussion. |
| ryan4yin     | Frequently referenced for documentation and examples; the book is a popular learning resource.    |
| hlissner     | Influential modular setup; other maintainers cite it for structure and hardening.                 |
| LibrePhoenix | Educational videos often recommended for detailed explanations.                                   |
| fufexan      | Referenced by NixOS and Wayland maintainers.                                                      |
| Mic92        | Strong technical reputation in the wider Nix ecosystem.                                           |

GitHub has no standardized review score for dotfiles. These are qualitative signals derived from community discussions and acknowledgements, not invented ratings or comprehensive polling.

### Shortlist tailored to the desktop project

| Configuration                                                                                             | Focus                               |
| --------------------------------------------------------------------------------------------------------- | ----------------------------------- |
| [ryan4yin/nix-config](https://github.com/ryan4yin/nix-config)                                             | Comprehensive system implementation |
| [hlissner/dotfiles](https://github.com/hlissner/dotfiles)                                                 | Hardening and custom abstractions   |
| [Misterio77/Foundry](https://github.com/Misterio77/Foundry)                                               | Storage, deployment and modularity  |
| [XNM1/linux-nixos-hyprland-config-dotfiles](https://github.com/XNM1/linux-nixos-hyprland-config-dotfiles) | AppArmor and desktop hardening      |
| [linuxmobile/shin](https://github.com/linuxmobile/shin)                                                   | Noctalia integration                |
| [anotherhadi/nixy](https://github.com/anotherhadi/nixy)                                                   | Hardened dendritic architecture     |
| [MatthiasBenaets/nix-config](https://github.com/MatthiasBenaets/nix-config)                               | Modern module organization          |
| [Mic92/dotfiles](https://github.com/Mic92/dotfiles)                                                       | Infrastructure                      |
| [NotAShelf/nyx](https://github.com/NotAShelf/nyx)                                                         | Reusable system modules             |
| [ryanbas21/nixos-configuration](https://github.com/ryanbas21/nixos-configuration)                         | TPM2, Snapper and storage testing   |

**Three popular repositories to study deeply:** [ryan4yin/nix-config](https://github.com/ryan4yin/nix-config), [hlissner/dotfiles](https://github.com/hlissner/dotfiles) and [Misterio77/Foundry](https://github.com/Misterio77/Foundry). For the specific storage requirements, retain ryanbas21 and the jnsgruk article as complementary references.

---

## 04 / FOUNDRY CI/CD — What Misterio77 actually implements

> **Follow-up request:** Explain in simple terms whether Foundry builds NixOS through CI/CD and how to implement a similar system, using Keenable and Keenable SELECT.

> CI/CD polls my self-hosted Git, builds every host, and drives pull deployment through an independent binary cache.

**Yes.** This is a centralized NixOS system build and distribution process. You edit your configuration; the CI service sees a new commit, evaluates and builds the relevant host systems, publishes the resulting store objects, and the target computers retrieve the updates. It resembles the earlier Fedora bootc/Halcyon workflow conceptually, but the artifact is a Nix store closure instead of an OCI image.

```text
You edit configuration
  (Packages, kernel, drivers, security, desktop)
    ↓
Self-hosted Git
  (Foundry monorepo and pinned flake.lock)
    ↓
Nixbot CI
  (Polls Git, discovers CI jobs and builds each host)
    ↓
Independent binary cache
  (Serves prebuilt Nix store objects)
    ↓
Desktop · Laptop · Servers
  (Each host pulls its appropriate system and activates locally)
```

| Term              | Simple meaning                                                     |
| ----------------- | ------------------------------------------------------------------ |
| CI                | Automatically check, test and build changes.                       |
| CD                | Automatically deliver or deploy successful builds.                 |
| Poll Git          | Periodically check for new commits.                                |
| Build every host  | Build separate NixOS systems for each declared host.               |
| Binary cache      | Repository of prebuilt Nix store objects.                          |
| Pull deployment   | Target systems retrieve updates rather than CI connecting to them. |
| Independent cache | Cache distribution is separate from the CI system.                 |

### Verified implementation

| Component         | Foundry implementation                                                     |
| ----------------- | -------------------------------------------------------------------------- |
| Git repository    | Self-hosted Git                                                            |
| CI/CD engine      | [Mic92/nixbot](https://github.com/Mic92/nixbot)                            |
| Build definitions | Nix flakes                                                                 |
| CI configuration  | [ci.nix](https://github.com/Misterio77/Foundry/blob/main/ci.nix)           |
| Job selector      | [nixbot.toml](https://github.com/Misterio77/Foundry/blob/main/nixbot.toml) |
| Binary cache      | [cache.m7.rs](https://cache.m7.rs)                                         |
| Deployment        | Pull-based                                                                 |
| Trust             | Configured cache public key                                                |
| Secrets           | SOPS-nix                                                                   |

Foundry maps each NixOS host to its system toplevel. It also builds `system-manager` configurations, eligible packages and Home Manager activation packages.

**Foundry / `ci.nix` — relevant host definition:**

```nix
hosts =
  lib.mapAttrs
    (_: cfg: cfg.config.system.build.toplevel)
    outputs.nixosConfigurations
  // outputs.systemConfigs;
```

**Example flake outputs — conceptual:**

```nix
nixosConfigurations = {
  desktop = ...;
  laptop = ...;
  server = ...;
};
```

**Foundry / `nixbot.toml`:**

```toml
attribute = "ciJobs"
```

The [flake](https://github.com/Misterio77/Foundry/blob/main/flake.nix) includes `Mic92/nixbot` and adds the cache URL with a trusted public signing key. Nixbot is a standalone Nix-native CI service, a rewrite of `buildbot-nix`, with automatic build triggering, Nix sandbox builds, parallel evaluation/builds, Hercules CI effects, Cachix and Harmonia support. Attic is integrated through a separate store-watching service.

Public CI dashboard: [ci.m7.rs/repos/pull_based/m7/Foundry](https://ci.m7.rs/repos/pull_based/m7/Foundry). The link was verified in the README, but access to the dashboard was blocked. The initially supplied `FoundryNixbot` GitHub URL returned 404; the valid project is [Foundry](https://github.com/Misterio77/Foundry).

> **Verification boundary:** Foundry also has a [deploy.sh](https://github.com/Misterio77/Foundry/blob/main/deploy.sh) for rapid manual SSH-based test deployments. That helper is not evidence of the exact pull mechanism. The actual cache backend and client-side deployment implementation were not conclusively verified. Do not assume the cache is Harmonia, or copy the helper's signature-bypass and SSH-forwarding options into the proposed release pipeline.

---

## 05 / BUILD ARTIFACT — What CI builds: a NixOS system closure

**Build a NixOS system from a flake:**

```bash
nix build \
  .#nixosConfigurations.desktop.config.system.build.toplevel
```

**Example result path — placeholder:**

```text
/nix/store/<hash>-nixos-system-desktop-26.11
```

The resulting store path refers to the immutable system generation and its dependency closure. Store objects can be reused by different systems and generations, so unchanged components do not have to be rebuilt or fetched again.

```text
System toplevel store path (NixOS generation and referenced runtime closure)
    ↓
├── Linux kernel (Kernel modules and initrd)
├── System software (systemd, libraries and drivers)
├── Desktop environment (Hyprland, Noctalia and applications)
├── Security policy (AppArmor, firewall and settings)
├── System services (Units and service definitions)
└── Activation scripts (Apply the generation and configuration)
```

Actual user data, live databases, LUKS master keys, TPM enrollment state and properly managed decrypted Agenix secrets are not intended to be included. Never place plaintext secrets in Nix expressions or store paths. Integrated Home Manager configurations may be part of the system build; independent Home Manager outputs may be built separately.

### Comparison with Fedora bootc

| Capability       | Fedora bootc                    | NixOS                                                 |
| ---------------- | ------------------------------- | ----------------------------------------------------- |
| Build definition | Containerfile / BlueBuild       | Nix configuration                                     |
| Pinning          | Image and package references    | `flake.lock`                                          |
| Output           | OCI image                       | System closure                                        |
| Distribution     | Container registry              | Nix binary cache                                      |
| Signing          | Cosign and image policies       | Nix store signatures + separate release authorization |
| Update           | `bootc upgrade`                 | NixOS generation deployment                           |
| Rollback         | Previous deployment             | Previous generation                                   |
| Multiple hosts   | Shared or separate images       | Native flake outputs                                  |
| Mutable state    | Separate persistent directories | Separate mutable state                                |
| Reboot           | Generally needed                | Depends on change                                     |

---

## 06 / IMPLEMENTATION — How to build your own NixOS in CI/CD

### Option A — GitHub Actions + Cachix

The recommended initial approach for a single desktop. GitHub supplies hosted CI runners and Cachix supplies a hosted binary cache, so neither a separate physical server nor a VPS is inherently required. Hosted quotas, cache capacity, private-cache pricing and build time still need review.

```text
GitHub (NixOS configuration repository)
    ↓
GitHub Actions (Evaluate, test and build)
    ↓
Cachix (Signed binary cache)
    ↓
NixOS desktop (Retrieve approved generations; human activates)
```

#### Step 1 / Repository layout

```text
nixos-config/
├── .github/workflows/
│   ├── ci.yml
│   └── release.yml
├── hosts/desktop/
│   ├── hardware-configuration.nix
│   ├── disko.nix
│   └── default.nix
├── modules/
│   ├── security/
│   ├── storage/
│   ├── desktop/
│   └── deployment/
├── secrets/                 # encrypted material only
├── tests/
├── ci.nix
├── flake.nix
└── flake.lock
```

#### Step 2 / Expose build outputs

`ci.nix`:

```nix
{ lib, nixosConfigurations }:

lib.mapAttrs
  (_: host: host.config.system.build.toplevel)
  nixosConfigurations
```

Inside flake outputs:

```nix
ciJobs = import ./ci.nix {
  inherit (nixpkgs) lib;
  inherit (self) nixosConfigurations;
};
```

Build desktop output:

```bash
nix build .#ciJobs.desktop
```

#### Step 3 / Basic build and cache workflow

Based on the Cachix action documentation retrieved during the conversation. This is an illustrative build workflow, not the finished staged production pipeline described later. Action tags and versions are the prior research snapshot, not a new verification.

`.github/workflows/build.yml`:

```yaml
name: Build NixOS

on:
  push:
    branches: [main]
  workflow_dispatch:

permissions:
  contents: read

jobs:
  build:
    runs-on: ubuntu-latest
    environment: production-cache

    steps:
      - uses: actions/checkout@v7

      - uses: cachix/install-nix-action@v31

      - uses: cachix/cachix-action@v17
        with:
          name: YOUR_CACHE_NAME
          authToken: ${{ secrets.CACHIX_AUTH_TOKEN }}

      - name: Check flake
        run: nix flake check --no-build --no-update-lock-file

      - name: Build NixOS
        run: |
          nix build \
            .#nixosConfigurations.desktop.config.system.build.toplevel \
            --no-update-lock-file \
            --print-build-logs

      - name: Record system path
        run: |
          readlink -f result | tee system-path.txt
          git rev-parse HEAD | tee revision.txt
```

> **Before production:** pin actions by reviewed commit SHA, create protected environments and separate staging/production credentials, run actual VM tests (the no-build check only evaluates), explicitly publish and verify the full required closure, and retain signed release metadata. The default Cachix action may upload newly built paths during a build, not only after tests pass; do not treat cache publication as authorization. The recorded text files alone are not signed or uploaded release artifacts.

#### Step 4 / Trust your cache

`modules/deployment/cache.nix`:

```nix
{
  nix.settings = {
    extra-substituters = [
      "https://YOUR_CACHE_NAME.cachix.org"
    ];

    extra-trusted-public-keys = [
      "YOUR_CACHE_NAME.cachix.org-1:YOUR_PUBLIC_KEY"
    ];

    require-sigs = true;
  };
}
```

Replace the placeholders with the actual cache name and public key. For a private cache, configure read credentials securely on the consumer, not in a public Nix expression. Do not give the desktop cache-write credentials.

#### Step 5 / Build from available cache objects, without local compilation

On the NixOS desktop — use the approved checked-out revision:

```bash
nixos-rebuild build \
  --flake .#desktop \
  --option max-jobs 0
```

With zero local jobs, Nix will fail when it needs to build and has no allowed remote builder. This is not proof of exact artifact deployment: for stricter delivery, retrieve the exact approved system path using a verified release manifest, enforce cache-only retrieval (disable other builders), verify the closure and stage it for boot using the trusted human operator. Building and privileged activation are separate.

### Option B — GitHub Actions + self-hosted Attic

Keep GitHub for source and builds, operate the binary cache yourself on a VPS or other suitable server. [Attic](https://github.com/zhaofengli/attic) provides multi-tenancy, server-managed signing, deduplication, garbage collection and S3-compatible storage. The upstream README described it as an early prototype during the research; assess suitability and retention policy. [Attic documentation](https://docs.attic.rs).

```text
GitHub Actions (Build system closures)
    ↓
Attic on your VPS (Upload and serve signed store paths)
    ↓
NixOS desktop (Read-only cache access)
```

### Option C — Nixbot + Harmonia

Closer to the Foundry design, though the exact Foundry backend is unverified. Use Nixbot as a Nix-native self-hosted CI service and [Harmonia](https://github.com/nix-community/harmonia) to serve a backing Nix store over HTTP(S). You could host Harmonia independently by transferring completed closures into its backing store and retaining them. Signing keys and HTTPS must be configured; do not assume automatic trust.

```text
Forgejo / Git (Self-hosted or external Git)
    ↓
Nixbot (Nix-native job discovery and builds)
    ↓
Harmonia (Signed cache over HTTPS)
    ↓
Target NixOS hosts (Pull deployment)
```

Useful references: [Nixbot](https://github.com/Mic92/nixbot) · [Harmonia](https://github.com/nix-community/harmonia) · [Forgejo](https://codeberg.org/forgejo/forgejo) · [Attic integration example](https://github.com/Mic92/nixbot/blob/main/examples/attic-watch-store.nix).

### Option D — Hydra

[Hydra](https://github.com/NixOS/hydra) is the traditional Nix-native continuous build system, with declarative jobs, dependency-aware scheduling and distributed builders. For a personal configuration, consider GitHub Actions or Nixbot first to reduce setup complexity. Hydra can be combined with an independent cache and pull deployment, but those choices require integration.

---

## 07 / ARCHITECTURE COMPARISON — Updated comparison including Misterio77's implementation

> **Final follow-up:** Add what Misterio77 implements to the comparison of available solutions table.

The fifth column is intentionally separate: Foundry's actual cache backend and host-side deployment mechanism were not conclusively identified.

| Capability                  | Actions + Cachix | Actions + Attic  | Nixbot + Harmonia      | Hydra                  | Misterio77 / Foundry                   |
| --------------------------- | ---------------- | ---------------- | ---------------------- | ---------------------- | -------------------------------------- |
| NixOS system builds         | Yes              | Yes              | Yes                    | Yes                    | Yes                                    |
| CI/CD engine                | GitHub Actions   | GitHub Actions   | Nixbot                 | Hydra                  | Nixbot                                 |
| Git hosting                 | GitHub           | GitHub           | Self-hosted / external | Self-hosted / external | Self-hosted Git                        |
| Binary cache                | Cachix           | Attic            | Harmonia               | Configurable           | Independent cache (backend unverified) |
| Self-hosted cache           | No               | Yes              | Yes                    | Possible               | Yes, described as independently hosted |
| Self-hosted CI              | Optional         | Optional         | Yes                    | Yes                    | Yes                                    |
| Nix-native job discovery    | Custom           | Custom           | Native                 | Native                 | Native via `ciJobs`                    |
| Automatic host discovery    | Custom           | Custom           | Supported              | Supported              | Yes                                    |
| Signed build results        | Yes              | Yes              | Configurable           | Configurable           | Trusted cache key configured           |
| Multi-host builds           | Yes              | Yes              | Yes                    | Yes                    | Yes                                    |
| Distributed builders        | Configurable     | Configurable     | Supported              | Supported              | Not verified                           |
| Pull deployment             | Additional setup | Additional setup | Additional setup       | Additional setup       | Implemented                            |
| Independent CI/cache        | Yes              | Yes              | Configurable           | Configurable           | Yes                                    |
| Secrets management          | Configurable     | Configurable     | Configurable           | Configurable           | SOPS-nix                               |
| Initial complexity          | Low              | Medium           | High                   | High                   | Very high                              |
| Maintenance burden          | Low              | Medium           | High                   | High                   | Very high                              |
| Infrastructure control      | Medium           | High             | Very high              | Very high              | Very high                              |
| External service dependency | High             | Medium           | Low                    | Low                    | Low                                    |

_Complexity and control are qualitative judgments for a typical personal deployment, not measured scores. "Independent" means separate distribution infrastructure/service, not necessarily separate physical hardware._

### Five architectures side-by-side

- **Actions + Cachix:** GitHub → GitHub Actions → Cachix → NixOS hosts
- **Actions + Attic:** GitHub → GitHub Actions → Self-hosted Attic → NixOS hosts
- **Nixbot + Harmonia:** Git repository → Self-hosted Nixbot → Harmonia → NixOS hosts
- **Hydra:** Git repository → Self-hosted Hydra → Configured binary cache → NixOS hosts
- **Misterio77 / actual architecture:** Self-hosted Git (Foundry monorepo) → Nixbot / `ci.m7.rs` (Poll, discover hosts, build) → Independent binary cache / `cache.m7.rs` (Cache backend unverified) → Desktop · Laptop · Servers (Pull deployment)

| Priority                              | Recommended option               |
| ------------------------------------- | -------------------------------- |
| Easiest initial setup                 | GitHub Actions + Cachix          |
| No additional server                  | GitHub Actions + Cachix          |
| Own your cache                        | GitHub Actions + Attic           |
| Nix-native self-hosted infrastructure | Nixbot + Harmonia                |
| Large-scale build infrastructure      | Hydra                            |
| Maximum infrastructure independence   | Misterio77-inspired architecture |
| Long-term sovereignty                 | Misterio77-inspired architecture |

---

## 08 / DELIVERY — How pull-based deployment works

A build is not a deployment. Once a successful CI run publishes the system closure, the host needs a way to select, retrieve and activate it. Git-polling tools evaluate the approved configuration; path-based tools can instead fetch the exact approved closure.

| Tool                                                                          | Deployment approach                                     |
| ----------------------------------------------------------------------------- | ------------------------------------------------------- |
| `nixos-rebuild`                                                               | Native manual deployment                                |
| `system.autoUpgrade`                                                          | Scheduled native upgrades                               |
| [nlewo/comin](https://github.com/nlewo/comin)                                 | Pull-based GitOps                                       |
| [hlsb-fulda/nixos-autodeploy](https://github.com/hlsb-fulda/nixos-autodeploy) | Fetch prebuilt system paths from a URL                  |
| [scarisey/pullix](https://github.com/scarisey/pullix)                         | Pull-based Git deployment with test and production refs |
| [Cachix Deploy](https://docs.cachix.org/deploy/)                              | Agent-based delivery                                    |
| [serokell/deploy-rs](https://github.com/serokell/deploy-rs)                   | SSH push-based deployment                               |
| [zhaofengli/colmena](https://github.com/zhaofengli/colmena)                   | Multi-host push-based deployment                        |

[nixos-autodeploy](https://github.com/hlsb-fulda/nixos-autodeploy) is especially relevant to exact prebuilt-generation delivery: CI builds a system, pushes the closure to a cache and publishes the exact system path; a target retrieves it. Its documented behavior includes avoiding upgrades when the system diverges from upstream.

### Native automatic upgrades — illustrative, not recommended yet

```nix
{
  system.autoUpgrade = {
    enable = true;
    flake = "github:YOUR_USERNAME/YOUR_REPO#desktop";
    dates = "daily";
    allowReboot = false;
    flags = [
      "--option"
      "max-jobs"
      "0"
    ];
  };
}
```

> **Do not enable this blindly:** this follows a moving Git reference. CI may not have finished publishing. Disabling reboots does not stop live system activation. A protected release reference or signed manifest that names the approved closure is safer for a primary desktop. Keep remote builds disabled too when enforcing cache-only updates.

---

## 09 / RELEASE ENGINEERING — A proper controlled release pipeline

Separate building, testing, approval, publication and activation. A successful build should not by itself authorize replacing the running OS.

1. **01 / Development:** Edit a branch; commit configuration and lockfile changes.
2. **02 / Validation:** Format, lint, evaluate and run configuration assertions.
3. **03 / System build:** Build the exact toplevel closures, per host and architecture.
4. **04 / Testing:** Run relevant NixOS VM tests and security checks; fail closed.
5. **05 / Staging cache:** Publish candidates to a non-production trust boundary.
6. **06 / Human approval:** Review the exact commit, tests and proposed system change.
7. **07 / Release promotion:** Verify closure availability, publish approved paths and signed release metadata.
8. **08 / Pull deployment:** Desktop verifies host identity, signature, sequence/freshness and approved path; retrieves from trusted cache.
9. **09 / Activation:** Trusted operator stages the new generation; reboots if required.
10. **10 / Recovery:** Retain known-good generations, rollback target and separate filesystem backups/snapshots.

### Implementation reference discovered by Keenable SELECT

#### [marcothedood/nixos-fleet-pipeline](https://github.com/marcothedood/nixos-fleet-pipeline)

Its documentation describes CI building and VM-testing the exact per-host closures, publishing signed objects to Attic, publishing a deployment manifest, and running a local systemd pull agent. The agent disables local builds, checks manifest sequence numbers to avoid stale/replayed releases, verifies cache signatures, checks system health, rolls back to the remembered previous path, coordinates garbage collection, exposes Prometheus metrics, and stages boot-time changes for certain systemd transitions.

The project is a useful implementation reference; this conversation did not independently execute, audit or validate its claims. Adapt its design rather than granting an unreviewed automatic agent privileged control of your main computer.

### Additional evidence from SELECT

The research also located examples of GitHub Actions with `deploy-rs` (push via SSH), Nix-native post-build hooks for signed S3 caches, staging/production Attic cache separation, and native auto-upgrade scheduling. These support the feasibility of centralized builds and cache distribution but have distinct trust and activation models.

---

## 10 / STORAGE & SECURITY — CI build responsibilities versus local sensitive state

Build-time declarations and physical provisioning are distinct. CI can evaluate Disko definitions, package LUKS tooling, generate boot configuration, and include encrypted Agenix inputs. It should never partition the live SSDs or have access to the hardware-backed secret material.

### Build infrastructure

- Kernel and drivers
- AppArmor profiles
- System packages
- Desktop configuration
- Encrypted Agenix files
- Disko definitions

### Physical NixOS machine

- LUKS master keys and recovery credentials
- TPM2 enrollment state
- Agenix private identities
- Secure Boot private keys
- Personal files and live databases
- Btrfs snapshots

| Feature    | CI builds configuration? | Sensitive state stays local?                                    |
| ---------- | ------------------------ | --------------------------------------------------------------- |
| LUKS2      | Yes                      | Yes                                                             |
| TPM2       | Yes                      | Yes                                                             |
| Btrfs      | Yes                      | Yes                                                             |
| Snapper    | Yes                      | Yes                                                             |
| Agenix     | Yes                      | Yes                                                             |
| Lanzaboote | Yes                      | Yes — key-dependent signing/activation must be designed locally |
| AppArmor   | Yes                      | Yes where applicable                                            |
| NVIDIA     | Yes                      | Hardware testing local                                          |

> **Cache privacy:** a public cache exposes Nix store contents, which may include hardware identifiers, hostnames, public keys, configuration details and encrypted secrets. Local LUKS encryption does not protect uploaded data. Avoid embedding sensitive host metadata; use a private cache when appropriate. Signed store objects authenticate the publisher under the configured trust key; they do not prove the release has been approved, nor do they replace Secure Boot.

### Mandatory safeguards proposed in the conversation

- Separate staging and production cache trust boundaries and protect the production publisher.
- Signed Git commits, protected release branches, reviewed CI action pins, isolated untrusted PR jobs.
- Signed binary cache objects and independently signed release manifests identifying exact approved host paths and commit IDs.
- Verify host identity, commit, signature, freshness/sequence and closure availability before deployment. Never bypass signature checks for production.
- No plaintext Agenix secrets in CI or the Nix store; no LUKS, TPM or Secure Boot private keys in GitHub Actions.
- No CI SSH credentials with administrative access to your desktop; coding agents remain nonprivileged, and trusted human controls activation.
- Keep production credentials out of untrusted PR jobs and do not expose them to unreviewed builds.
- Retain previous system generations and garbage-collection roots; maintain independent Btrfs/Snapper recovery and off-device backups.
- Physically test NVIDIA, Secure Boot, TPM and storage recovery; VM tests cannot fully replace hardware qualification.

---

## 11 / RECOMMENDED ROADMAP — Recommended stack for your NixOS project

| Layer                    | Recommended implementation                                                 |
| ------------------------ | -------------------------------------------------------------------------- |
| Source control           | GitHub                                                                     |
| CI                       | GitHub Actions initially                                                   |
| Build definitions        | Native Nix flakes; lock inputs                                             |
| Testing                  | NixOS VM tests and configuration checks                                    |
| Initial cache            | Cachix                                                                     |
| Future self-hosted cache | Attic or Harmonia                                                          |
| Release authorization    | Signed manifests + human approval                                          |
| Secrets                  | Agenix                                                                     |
| Storage                  | Disko + LUKS2 + Btrfs + Snapper                                            |
| Boot security            | Lanzaboote + TPM2, subject to hardware compatibility and bootloader design |
| Delivery                 | Verified pull-based deployment                                             |
| Activation               | Trusted human operator                                                     |

| Phase          | Objective                                                            |
| -------------- | -------------------------------------------------------------------- |
| 01 / Build     | GitHub Actions successfully builds your NixOS configuration.         |
| 02 / Cache     | Signed cache distribution and exact-generation retrieval.            |
| 03 / Promotion | Automated tests, security checks and controlled release publication. |
| 04 / Delivery  | Pull deployment, rollback and recovery integration.                  |

Start small. First make a reproducible closure for a single host; establish a signed cache and exact-release workflow; only then consider self-hosted Git, Nixbot and an independent cache. Changing the CI infrastructure later need not fundamentally change the NixOS configuration.

**Bottom line:** you can achieve a CI/CD-built operating system with NixOS without maintaining a separate Linux distribution or granting coding agents root access. The workstation becomes a consumer of approved, prebuilt system generations.

---

## 12 / SOURCE INDEX — Research sources, limitations and verification

_Sources were consulted through Keenable web/document retrieval, Keenable SELECT and (for Foundry) the GitHub connector in the earlier conversation. These are linked for review; the HTML generation did not run a fresh search or perform live builds. Repository snapshots may differ from current upstream counts or branch layouts._

1. **GitHub dotfiles search — stars:** https://github.com/search?q=topic%3Anixos+topic%3Adotfiles&type=repositories&s=stars&o=desc
2. **GitHub dotfiles search — forks:** https://github.com/search?q=topic%3Anixos+topic%3Adotfiles&type=repositories&s=forks&o=desc
3. **GitHub API — tagged repositories:** https://api.github.com/search/repositories?q=topic%3Anixos+topic%3Adotfiles&sort=stars&order=desc&per_page=30
4. **GitHub API — configurations by forks:** https://api.github.com/search/repositories?q=nixos-config+in%3Aname&sort=forks&order=desc&per_page=30
5. **NixOS Discourse — configuration templates:** https://discourse.nixos.org/t/nixos-configuration-template/22576.md
6. **Reddit — configuration structure recommendations:** https://reddit.com/r/NixOS/comments/1jy58ww/hi_guys_im_new_to_nixos_and_want_to_hear_your
7. **Reddit — new user switching to NixOS:** https://reddit.com/r/NixOS/comments/123hysg/new_user_switching_to_nixos
8. **Reddit — opinionated configs:** https://reddit.com/r/NixOS/comments/1igd1ep/suggestions_for_opinionated_configs
9. **Jackdbd — configuration references:** https://github.com/jackdbd/nix-config
10. **NixOS Discourse — dendritic structure:** https://discourse.nixos.org/t/search-for-best-dotfiles-structure-dendritic-edition/75134
11. **NixOS & Flakes Book:** https://nixos-and-flakes.thiscute.world/
12. **Foundry:** https://github.com/Misterio77/Foundry
13. **Foundry CI definition:** https://github.com/Misterio77/Foundry/blob/main/ci.nix
14. **Foundry job selector:** https://github.com/Misterio77/Foundry/blob/main/nixbot.toml
15. **Foundry flake:** https://github.com/Misterio77/Foundry/blob/main/flake.nix
16. **Foundry CI dashboard (access blocked):** https://ci.m7.rs/repos/pull_based/m7/Foundry
17. **Nixbot:** https://github.com/Mic92/nixbot
18. **Harmonia:** https://github.com/nix-community/harmonia
19. **Attic:** https://github.com/zhaofengli/attic
20. **Hydra:** https://github.com/NixOS/hydra
21. **NixOS fleet pipeline:** https://github.com/marcothedood/nixos-fleet-pipeline
22. **NixOS autodeploy:** https://github.com/hlsb-fulda/nixos-autodeploy
23. **Cachix action:** https://github.com/cachix/cachix-action
24. **Cachix GitHub Actions docs:** https://docs.cachix.org/continuous-integration-setup/github-actions.html
25. **Nix CI tutorial:** https://nix.dev/tutorials/nixos/continuous-integration-github-actions
26. **NixOS CI wiki:** https://wiki.nixos.org/wiki/Continuous_Integration_(CI)
27. **Nix post-build hook and signing:** https://nix.dev/manual/nix/2.36/advanced-topics/post-build-hook.html
28. **Nix copy reference:** https://nix.dev/manual/nix/2.36/command-ref/new-cli/nix3-copy.html
29. **Native auto-upgrade module:** https://github.com/NixOS/nixpkgs/blob/nixos-26.11/nixos/modules/tasks/auto-upgrade.nix
30. **NixOS Discourse — auto-updating deployed systems:** https://discourse.nixos.org/t/best-practices-for-auto-updating-remotely-deployed-systems/67535
31. **NixOS Discourse — CI/CD rebuilds:** https://discourse.nixos.org/t/ci-cd-rebuilds-via-github/36059
32. **Example of build and push deploy-rs:** https://github.com/piabrota/nix-os/blob/main/docs/DEPLOY.md
33. **Separate CI and production cache example:** https://github.com/logos-co/setup-nix-cache-action
34. **Agenix:** https://github.com/ryantm/agenix
35. **Agenix-rekey:** https://github.com/oddlama/agenix-rekey
36. **Disko:** https://github.com/nix-community/disko
37. **Lanzaboote:** https://github.com/nix-community/lanzaboote
38. **Impermanence:** https://github.com/nix-community/impermanence
39. **Snapper:** https://github.com/openSUSE/snapper
40. **grub-btrfs:** https://github.com/Antynea/grub-btrfs

> **Limitations and editorial decisions:** The ranking is not an exhaustive census and is not a security score. Some repos are mirrors, archived, renamed, or have migrated away from GitHub. Source-level storage validation varied by repository. Foundry's cache backend, exact deployment client, and operating CI state were not established. No production build, VM test, live deployment or hardware check was performed. Code uses placeholders and is not safe to deploy unchanged. The initial conversation was consolidated rather than reproduced verbatim; redundant tables were merged, verification caveats retained and the latest five-column comparison preserved.

---

## 13 / DESKTOP CONFIGURATIONS — Personal NixOS configurations: Hyprland, Neovim and Noctalia

> **Original request:** Find popular NixOS configurations from actual people with Hyprland, Neovim and Noctalia setups. Use Keenable for this task.

I searched GitHub using **Keenable**, focusing on personal, real-world NixOS configurations that integrate all three requirements:

- **Hyprland** — Wayland compositor.
- **Noctalia** — desktop shell, status bar and desktop utilities.
- **Neovim** — preferably with a substantial configuration rather than merely being installed.

I also prioritized Nix Flakes, Home Manager, modular architecture, reproducibility and GitHub popularity.

### 1. Best matching NixOS configurations

#### MatthiasBenaets/nix-config

- **Metrics:** 744 stars · 65 forks · Best overall match
- **URL:** https://github.com/MatthiasBenaets/nix-config
- **Overview:** This is the strongest popular match I found. It is a genuine personal configuration covering NixOS, macOS, desktops, laptops and virtual machines.

| Component               | Implementation      |
| ----------------------- | ------------------- |
| Window manager          | Hyprland            |
| Desktop shell           | Noctalia            |
| Editor                  | Neovim via Nixvim   |
| Terminal                | Kitty               |
| Shell                   | Zsh + Powerlevel10k |
| Nix Flakes              | Yes                 |
| Multi-host              | Yes                 |
| Standalone applications | Yes                 |

Both the author's `beelink` desktop and `work` laptop explicitly use Hyprland and Noctalia. **Why it is worth studying:** Its modular configuration and standalone Neovim package make it an excellent architectural reference for building your own NixOS configuration. [Explore configuration modules](https://github.com/MatthiasBenaets/nix-config/tree/master/modules).

#### zekzekus/dotfiles

- **Metrics:** 65 stars · 12 forks
- **URL:** https://github.com/zekzekus/dotfiles
- **Overview:** A particularly interesting personal configuration because it supports multiple desktop environments and operating systems without tightly coupling everything together.

| Component       | Implementation          |
| --------------- | ----------------------- |
| Window managers | Hyprland and Niri       |
| Desktop shell   | Noctalia                |
| Editor          | Custom Lua-based Neovim |
| Terminal        | Ghostty                 |
| Theming         | Stylix, Kanagawa        |
| Home Manager    | Yes                     |
| Nix Flakes      | Yes                     |
| Lock screen     | Hyprlock                |
| Multi-platform  | NixOS, Linux, macOS     |

It also supports live editing of Neovim and Noctalia configuration files without rebuilding the entire system. Useful directories: [Nix configuration](https://github.com/zekzekus/dotfiles/tree/master/nix) · [Neovim](https://github.com/zekzekus/dotfiles/tree/master/nvim) · [Noctalia](https://github.com/zekzekus/dotfiles/tree/master/noctalia).

#### SpitfireGG/hyprFlake

- **Metrics:** 20 stars · 1 fork
- **URL:** https://github.com/SpitfireGG/HyprNix
- **Overview:** A desktop-focused NixOS rice with a combination of declarative Nix configuration and traditional dotfiles.

| Component      | Implementation  |
| -------------- | --------------- |
| OS             | NixOS unstable  |
| Window manager | Hyprland        |
| Desktop shell  | Noctalia        |
| Editor         | Nixvim          |
| Terminal       | Ghostty         |
| Shell          | Fish + Starship |
| Browser        | Zen Browser     |
| Multiplexer    | tmux            |
| File managers  | Ranger, Thunar  |
| Launcher       | Rofi            |

It is particularly useful if you want Neovim configured entirely through Nix while retaining conventional Hyprland configuration files. [Desktop screenshots](https://github.com/SpitfireGG/hyprFlake/tree/main/assets) · [Nixvim configuration](https://github.com/SpitfireGG/hyprFlake/tree/main/archbishop/nixvim).

### 2. Other matching personal configurations

| Repository                                                                    | Stars      | Neovim setup | Notable features                                            |
| ----------------------------------------------------------------------------- | ---------- | ------------ | ----------------------------------------------------------- |
| [amadejkastelic/nixos-config](https://github.com/amadejkastelic/nixos-config) | 4          | Home Manager | Flake-parts, sops-nix, AI agents, multi-host                |
| [Tiizzel/nixHypr](https://github.com/Tiizzel/nixHypr)                         | 1          | Neovim + Zed | Import-tree, live dotfile editing, selectable desktop shell |
| [Calsjunior/dotfiles](https://github.com/Calsjunior/dotfiles)                 | Unverified | LazyVim      | Modular enable/disable options, Hyprland Lua, Noctalia TOML |
| [zahidkizmaz/dotfiles](https://github.com/zahidkizmaz/dotfiles)               | Unverified | Neovim       | Cross-platform configuration, GNU Stow, Nushell             |
| [AuricViolet/violet-nix](https://github.com/AuricViolet/violet-nix)           | Unverified | Nixvim       | Noctalia v5, CachyOS kernel, SCX, low-latency audio         |

VioletNix and Calsjunior are particularly interesting, although I could not verify that all three components are simultaneously enabled on their current personal hosts.

### 3. Personal-configuration-derived projects

#### ZaneyOS

- **URL:** https://gitlab.com/Zaney/zaneyos
- **Stack:** Hyprland · Noctalia · Nixvim · Home Manager
- **Overview:** A reproducible, customizable NixOS desktop configuration derived from a personal setup. Noctalia is selectable through the configuration. Particularly useful for studying desktop integration and centralized configuration variables.

#### dwilliam62/hyprland-btw

- **Metrics:** 13 stars · 4 forks
- **URL:** https://github.com/dwilliam62/hyprland-btw
- **Stack:** Hyprland · Noctalia v5 · Neovim · Home Manager
- **Overview:** A relatively simple configuration that is easy to understand. Includes NVIDIA support, Flatpak, AppImage support and alternative Waybar integration. Its latest [changelog](https://github.com/dwilliam62/hyprland-btw/blob/main/CHANGELOG.md) indicates that Bugsvim has replaced the earlier active Nixvim configuration.

### 4. Popularity comparison

_GitHub stars among matching configurations with verified counts (retrieved through Keenable in November 2026):_

1. [MatthiasBenaets/nix-config](https://github.com/MatthiasBenaets/nix-config) — 744
2. [zekzekus/dotfiles](https://github.com/zekzekus/dotfiles) — 65
3. [SpitfireGG/hyprFlake](https://github.com/SpitfireGG/hyprFlake) — 20
4. [dwilliam62/hyprland-btw](https://github.com/dwilliam62/hyprland-btw) — 13
5. [amadejkastelic/nixos-config](https://github.com/amadejkastelic/nixos-config) — 4
6. [Tiizzel/nixHypr](https://github.com/Tiizzel/nixHypr) — 1

### 5. Highly popular configurations worth borrowing from

These do **not** meet all three requirements, so they are separated rather than misrepresented as exact matches.

| Repository                                                                  | Stars | Reason to study                                  |
| --------------------------------------------------------------------------- | ----: | ------------------------------------------------ |
| [ryan4yin/nix-config](https://github.com/ryan4yin/nix-config)               | 2,116 | Security, AI agents, NVIDIA, system architecture |
| [yutkat/dotfiles](https://github.com/yutkat/dotfiles)                       | 1,004 | Extensive Neovim configuration                   |
| [Frost-Phoenix/nixos-config](https://github.com/Frost-Phoenix/nixos-config) |   943 | Hyprland desktop design; archived                |
| [notusknot/dotfiles-nix](https://github.com/notusknot/dotfiles-nix)         |   617 | Lightweight, modular NixOS architecture          |
| [anotherhadi/nixy](https://github.com/anotherhadi/nixy)                     |   567 | Dendritic architecture, security hardening       |
| [redyf/nixdots](https://github.com/redyf/nixdots)                           |   353 | Modular host and profile management              |
| [oddlama/nix-config](https://github.com/oddlama/nix-config)                 |   273 | Extensive Nixvim and Noctalia configurations     |

Ryan4yin and oddlama currently use Niri rather than Hyprland. Anotherhadi has moved to Sway.

### 6. What I would use for your custom NixOS configuration

Considering your interest in security hardening, declarative system management, scientific computing and AI coding agents, I would combine the architectural ideas from several repositories rather than fork a single configuration.

```text
Your NixOS configuration (Flakes + modular architecture)
├── System architecture      → MatthiasBenaets
├── Security & hardening     → ryan4yin / nixy
├── Hyprland                 → SpitfireGG
├── Noctalia                 → VioletNix / zekzekus
├── Neovim / Nixvim          → Matthias / oddlama
└── Kernel & performance     → VioletNix
        ↓
Integrated personal system
```

| Component                       | Reference repository                                                                                               |
| ------------------------------- | ------------------------------------------------------------------------------------------------------------------ |
| Main configuration architecture | [MatthiasBenaets](https://github.com/MatthiasBenaets/nix-config)                                                   |
| NixOS security hardening        | [ryan4yin](https://github.com/ryan4yin/nix-config), [anotherhadi](https://github.com/anotherhadi/nixy)             |
| Hyprland configuration          | [SpitfireGG](https://github.com/SpitfireGG/HyprNix)                                                                |
| Noctalia v5 integration         | [AuricViolet](https://github.com/AuricViolet/violet-nix)                                                           |
| Declarative Neovim              | [MatthiasBenaets](https://github.com/MatthiasBenaets/nix-config), [oddlama](https://github.com/oddlama/nix-config) |
| Live-editable dotfiles          | [zekzekus](https://github.com/zekzekus/dotfiles)                                                                   |
| Optimized kernel and scheduling | [AuricViolet](https://github.com/AuricViolet/violet-nix)                                                           |
| AI coding agent management      | [ryan4yin](https://github.com/ryan4yin/nix-config)                                                                 |
| Secrets management              | [amadejkastelic](https://github.com/amadejkastelic/nixos-config)                                                   |
| Automatic module discovery      | [Tiizzel](https://github.com/Tiizzel/nixHypr)                                                                      |

**Start with these five repositories:**

```bash
git clone https://github.com/MatthiasBenaets/nix-config.git matthias
git clone https://github.com/zekzekus/dotfiles.git zekzekus
git clone https://github.com/AuricViolet/violet-nix.git violet
git clone https://github.com/ryan4yin/nix-config.git ryan
git clone https://github.com/oddlama/nix-config.git oddlama
```

Cloning these is sufficient for studying their implementation; there is no need to execute their installation scripts.

One important distinction when borrowing Noctalia configurations is the transition from the older Quickshell-based Noctalia v4 to the newer v5. I would prioritize v5 implementations for a new system instead of inheriting older configuration formats.

**My first choice is `MatthiasBenaets/nix-config`.** It has by far the strongest combination of popularity, genuine personal usage, modularity and the exact desktop requirements.

> **Research and verification limitations:** The research was conducted through Keenable. Star counts are indexed snapshots, and repository descriptions, configuration structure and relevant changelogs were inspected, but the configurations were not built or executed. Counts in this section reflect the separate desktop research and may differ from earlier snapshots in this document; earlier figures are intentionally preserved. Unknown popularity counts and unverified active-host combinations are not treated as confirmed.

---

## 14 / APPARMOR & MANDATORY ACCESS CONTROL — AppArmor research and declarative security architecture

> **Original request:** Look at https://github.com/NixOS/nixpkgs/blob/master/nixos/modules/security/apparmor.nix and determine how far we can go setting up apparmor using nixos. Also https://github.com/roddhjav/apparmor.d for custom profiles. Use keenable for both websearch and docsearch.

**AppArmor on NixOS — Capabilities, upstream profile integration, and a path toward declarative system-wide confinement**  
_Research date: 29 Nov 2026 · Source: Nixpkgs master · Design only · not deployed_

- **1,500+** Upstream profiles
- **5.0.2** Inspected `libapparmor` version
- **3** Native policy states (`disable`, `complain`, `enforce`)

NixOS has the potential to become a comprehensively AppArmor-hardened Linux distribution, with almost all security policies managed declaratively. Its existing module is a strong foundation, but native policy management is not the same as a mature, comprehensive NixOS-specific policy collection. The [roddhjav/apparmor.d](https://github.com/roddhjav/apparmor.d) project could help fill that gap after adaptation to the Nix filesystem architecture.

### 01 Overall feasibility

| Security capability                         | Feasibility on NixOS         |
| ------------------------------------------- | ---------------------------- |
| Kernel-enforced mandatory access control    | Native                       |
| Declarative AppArmor profiles               | Native                       |
| Per-application enforcement settings        | Native                       |
| Custom profile files                        | Native                       |
| Reusable security abstractions              | Native                       |
| Automatic policy reloading                  | Native                       |
| Nix package dependency-aware policies       | Supported                    |
| Systemd service confinement                 | Supported                    |
| AI coding agent confinement                 | Highly feasible              |
| Credential and sensitive file protection    | Highly feasible              |
| Browser and desktop application confinement | Feasible with adaptation     |
| Podman and container confinement            | Feasible with integration    |
| KDE and GNOME confinement                   | Requires substantial testing |
| Importing all 1,500+ upstream profiles      | Requires porting             |
| Full system policy (FSP)                    | Experimental integration     |
| Security policy versioning and rollback     | Feasible with qualifications |

Package definitions, executable paths, dependencies, services and policy can be generated from the same declarative configuration, making this a promising foundation for reproducible security.

### 02 The native NixOS AppArmor module

```text
NixOS configuration (Flakes · modules · policies)
    ├── Native profiles (Nixpkgs)
    ├── Ported profiles (AppArmor.d)
    └── Custom profiles (Local policy)
        ↓
Generated AppArmor policies (Nix store paths and dependencies)
        ↓
AppArmor parser
        ↓
Linux kernel — AppArmor LSM (Mandatory access control enforcement)
```

#### 2.1 Native configuration options

| Option                                        | Purpose                               | Default                      |
| --------------------------------------------- | ------------------------------------- | ---------------------------- |
| `security.apparmor.enable`                    | Activate AppArmor                     | `false`                      |
| `security.apparmor.policies`                  | Register application policies         | Empty                        |
| `policies.<name>.state`                       | Enforcement mode                      | `enforce`                    |
| `policies.<name>.profile`                     | Inline profile contents               | —                            |
| `policies.<name>.path`                        | External profile file                 | `null`                       |
| `security.apparmor.includes`                  | Custom abstractions and includes      | Module-provided includes     |
| `security.apparmor.packages`                  | Additional policy include directories | Includes `apparmor-profiles` |
| `security.apparmor.enableCache`               | Cache compiled profiles               | `false`                      |
| `security.apparmor.killUnconfinedConfinables` | Terminate newly confinable processes  | `false`                      |

**Policy states:**

- **`disable`**: Exclude the policy from the managed active set.
- **`complain`**: Observe most violations without blocking. Explicit deny rules can still apply.
- **`enforce`**: Apply mandatory access restrictions through the kernel.

Older examples using `policies.<name>.enable` and `.enforce` should not be copied: the current module uses `state`. The older `security.apparmor.profiles` option has been removed. Each registered policy must define exactly one of `path` or `profile`; names cannot contain slashes.

#### 2.2 Automatic integration

- Kernel parameter `apparmor=1` and AppArmor in the LSM configuration.
- AppArmor utilities, generated `/etc/apparmor.d/`, and parser configuration.
- Systemd `apparmor.service` for startup, reload, replacement and removal of policies.
- Configuration for `aa-logprof` and audit-driven development.

The generated policy directory is normally read-only; the source of truth remains the Nix configuration. Enabling AppArmor on a running system requires rebooting to activate it in the kernel. Previously unconfined processes generally need to be restarted; the optional automatic termination feature is limited to exact-path unnamed profiles. Caching is disabled by default because store path changes can accumulate stale cached policies.

#### 2.3 Userspace version

The inspected `libapparmor` package on master specifies **5.0.2**. Actual mediation depends on the selected kernel, userspace and policy ABI.

_Sources:_ [apparmor.nix](https://github.com/NixOS/nixpkgs/blob/master/nixos/modules/security/apparmor.nix) · [includes.nix](https://github.com/NixOS/nixpkgs/blob/master/nixos/modules/security/apparmor/includes.nix) · [profiles.nix](https://github.com/NixOS/nixpkgs/blob/master/nixos/modules/security/apparmor/profiles.nix) · [libapparmor](https://github.com/NixOS/nixpkgs/blob/master/pkgs/by-name/li/libapparmor/package.nix)

### 03 How extensively can AppArmor restrict the system?

| Resource or operation                                 | Confinement capability          |
| ----------------------------------------------------- | ------------------------------- |
| File reads                                            | Yes                             |
| File writes and deletion                              | Yes                             |
| Executing programs                                    | Yes                             |
| Child process confinement                             | Yes                             |
| Shared library mapping                                | Yes                             |
| Linux capabilities                                    | Yes                             |
| Network socket access                                 | Yes                             |
| Unix sockets                                          | Kernel/ABI dependent            |
| D-Bus communication                                   | Kernel/ABI and broker dependent |
| Process signalling                                    | Yes                             |
| Process tracing and inspection                        | Yes                             |
| Filesystem mounting                                   | Yes                             |
| User namespaces                                       | Kernel/ABI dependent            |
| Resource limits                                       | Within supported rules          |
| Profile transitions                                   | Yes                             |
| Role-based confinement                                | Possible with PAM integration   |
| Domain or URL filtering                               | Requires additional tooling     |
| Protection against unrestricted system administrators | Not a default guarantee         |

NixOS accepts AppArmor profile text and invokes the parser, so it does not fundamentally limit policy to a small subset of the language. Most advanced features can be expressed without rewriting the module, subject to kernel and userspace support.

_Sources:_ [AppArmor 5.0 policy language](https://apparmor.net/man/5.0/apparmor.d)

### 04 Nix-aware AppArmor policies

Traditional Linux shares executable and library directories (`/usr/bin/firefox`, `/usr/bin/python`, `/usr/lib/libssl.so`, `/usr/share/`). NixOS uses distinct store paths for package outputs (`/nix/store/hash1-firefox/bin/firefox`, `/nix/store/hash2-python/bin/python`, `/nix/store/hash3-openssl/lib/libssl.so`).

#### 4.1 `apparmorRulesFromClosure`

Nixpkgs provides `pkgs.apparmorRulesFromClosure`. It enumerates package dependencies using `closureInfo` and creates policy rules for their exact store paths. Its default templates are:

```apparmor
$path r
$path/etc/** r
$path/share/** mr
$path/lib/**.so* mr
$path/lib64/**.so* mr
$path/lib/** r
$path/lib64/** r
$path/libexec/** ixr
```

The helper supports replacement of `baseRules` and extension via `additionalRules`. An illustrative GNU Hello profile:

```nix
{ pkgs, lib, ... }:

{
  security.apparmor.enable = true;

  security.apparmor.policies.hello = {
    state = "complain";
    profile = ''
      include <tunables/global>

      profile hello ${lib.getExe pkgs.hello} {
        include <abstractions/base>
        include "${pkgs.apparmorRulesFromClosure {
          name = "hello";
        } [ pkgs.hello ]}"
        ${lib.getExe pkgs.hello} mr,
      }
    '';
  };
}
```

Unrelated resources (unrelated packages, private user files) receive no permission from the closure helper itself; the full profile must avoid granting them elsewhere. This helper is already used for Miniflux, Transmission, iputils and privileged wrappers. It does not automatically grant every resource required by an application and is not a complete policy generator.

_Sources:_ [Helper implementation](https://github.com/NixOS/nixpkgs/blob/master/pkgs/by-name/li/libapparmor/apparmorRulesFromClosure.nix) · [Miniflux module](https://github.com/NixOS/nixpkgs/blob/master/nixos/modules/services/web-apps/miniflux.nix) · [Security wrappers](https://github.com/NixOS/nixpkgs/blob/master/nixos/modules/security/wrappers/default.nix)

### 05 AppArmor.d upstream profile collection

**AppArmor.d** — Community-maintained Linux security policies · GPL-2.0 · [Repository](https://github.com/roddhjav/apparmor.d) · [Documentation](https://apparmor.pujol.io/)

- **1,500+** Available profiles (upstream claim)
- **4** Officially listed target distributions: Arch Linux, Ubuntu 26.04, Debian 13, openSUSE Tumbleweed (**NixOS: Porting required**)

| Category                  | Examples                             |
| ------------------------- | ------------------------------------ |
| Core operating system     | Systemd and utilities                |
| Authentication            | PAM, Polkit                          |
| Networking                | NetworkManager, OpenVPN              |
| Communication             | D-Bus, Bluetooth                     |
| Audio                     | PipeWire, PulseAudio                 |
| Desktop environments      | GNOME, KDE, XFCE                     |
| Display managers          | GDM, SDDM, LightDM                   |
| Graphical infrastructure  | Xwayland, desktop services           |
| Applications              | Browsers, file managers              |
| Sandboxing infrastructure | Flatpak and other sandbox managers   |
| User roles                | Administrative and interactive users |

NixOS is not officially listed as a supported target. Upstream warns that the project remains under development. XFCE coverage is partial.

#### 5.1 Already packaged in Nixpkgs — but not fully ported

| Property                       | Inspected value                |
| ------------------------------ | ------------------------------ |
| Package                        | `pkgs.roddhjav-apparmor-rules` |
| Version                        | `0-unstable-2025-10-25`        |
| Source                         | GitHub                         |
| Configures upstream            | No                             |
| Runs upstream build            | No                             |
| NixOS-specific path adaptation | No                             |
| Copies profile sources         | Yes                            |

```nix
dontConfigure = true;
dontBuild = true;
```

The package is a collection of profile sources, not a complete NixOS port. Adding it as an include package does not activate its profiles:

```nix
security.apparmor = {
  enable = true;
  packages = [ pkgs.roddhjav-apparmor-rules ];
};
```

Individual policies must still be registered through `security.apparmor.policies`.

_Sources:_ [Upstream README](https://github.com/roddhjav/apparmor.d) · [Package definition](https://github.com/NixOS/nixpkgs/blob/master/pkgs/by-name/ro/roddhjav-apparmor-rules/package.nix)

### 06 Integration strategies

- **A — Import individual profiles** _(Complexity: low)_: Select upstream profiles, adapt executable paths and dependencies, and register them with the existing module. Best for a manageable initial set.
- **B — Native NixOS port** _(Complexity: high)_: Maintain pinned source, NixOS-specific preprocessing and path adaptation, and a declarative profile selection module. Best for comprehensive desktop hardening.
- **C — Full system policy** _(Complexity: very high)_: Extend B with early loading, systemd confinement, mandatory transitions and PAM roles. A long-term OS security project.

**Recommended architecture:** Option B as the target, Option A as the initial implementation method.

#### 6.1 NixOS-specific profile preprocessing

The upstream Go-based `aa-prebuild` tool handles distribution configuration, ABI selection, profile merging, enforcement settings and full system policy preparation. NixOS is not currently a documented target; extend or wrap preprocessing to handle its architecture.

| Upstream assumption      | NixOS adaptation                                 |
| ------------------------ | ------------------------------------------------ |
| `/usr/bin/program`       | Exact Nix package executable                     |
| `/usr/lib/`              | Selected package dependencies                    |
| `/usr/share/`            | Package-specific data paths                      |
| `/etc/`                  | Generated NixOS configuration paths              |
| `/usr/sbin/`             | Actual service executables                       |
| Setuid executables       | NixOS security wrappers                          |
| Systemd executable paths | Generated unit definitions                       |
| Conventional launchers   | NixOS package wrappers                           |
| Profile transitions      | Stable names and generation-specific attachments |

#### 6.2 Avoid globally trusting the Nix store

Examples to avoid as broad trust rules:

```apparmor
/nix/store/*/bin/firefox
/nix/store/** r,
```

Broad name-based paths do not establish that a package is the intended trusted derivation. Users with Nix daemon access may introduce arbitrary package names. Generate rules from explicit references, exact executables, approved closures, service definitions and scoped permissions instead. Do not assume a dependency closure is itself a complete security boundary.

_Sources:_ [Upstream build documentation](https://apparmor.pujol.io/development/build) · [NixOS roadmap discussion](https://discourse.nixos.org/t/apparmor-on-nixos-roadmap/57217.md?page=2)

### 07 Existing community work

- **[LordGrimmauld/aa-alias-manager](https://github.com/LordGrimmauld/aa-alias-manager):** Generates alias rules from NixOS generations. Provides a flake/module; large alias sets can cause parser performance problems.
- **[LordGrimmauld/apparmor-dev](https://github.com/LordGrimmauld/apparmor-dev):** Nix development tooling for upstream AppArmor builds and regression tests. Its overlay can invalidate substantial portions of the binary cache.
- **[AppArmor and apparmor.d on NixOS](https://hedgedoc.grimmauld.de/s/hWcvJEniW):** Technical investigation of path patching, application wrappers and a dedicated module. Some syntax predates the current module.
- **[AppArmor on NixOS roadmap](https://discourse.nixos.org/t/apparmor-on-nixos-roadmap/57217/1):** Maintainer-led discussion of integration, tests, generation, performance and unresolved architectural issues.

### 08 Full system policy (FSP)

Traditional AppArmor leaves applications unconfined unless a corresponding policy is applied. Full system policy attempts to reverse that model for the system execution hierarchy. AppArmor.d supplies special profiles in the `_full` and `_roles` groups.

| Requirement                               | Native module sufficient?          |
| ----------------------------------------- | ---------------------------------- |
| Ordinary application profiles             | Yes                                |
| Profiles before ordinary services         | Generally yes                      |
| Early load before PID 1 confinement       | No complete native FSP integration |
| Confining systemd itself                  | Custom work                        |
| Mandatory service transitions             | Custom policies                    |
| PAM-based interactive user confinement    | Custom integration                 |
| Administrative roles                      | Custom integration                 |
| Nix daemon confinement                    | Custom policies                    |
| Preventing arbitrary unconfined execution | Custom architecture                |
| Secure Boot and recovery                  | Additional work                    |

The current module loads profiles with `apparmor.service`; it does not itself implement the early-policy-loading architecture required by FSP. Upstream requires early policy load, reboot, coverage of system services and sandbox managers, and PAM-based roles for interactive shells. PID 1 is confined last in the development sequence. Upstream describes FSP as experimental and tested primarily on servers. Do not enable it directly on a production desktop.

_Sources:_ [Full system policy](https://apparmor.pujol.io/full-system-policy) · [Build documentation](https://apparmor.pujol.io/development/build)

### 09 AI coding agent confinement

| Application         | Proposed confinement                        |
| ------------------- | ------------------------------------------- |
| Pi Coding Agent     | Workspace and selected tools                |
| Codex               | Project-specific filesystem access          |
| Antigravity Desktop | Desktop, backend and child-process policies |
| Antigravity CLI     | Dedicated terminal agent policy             |
| MCP servers         | Per-server resource permissions             |
| Python              | Agent-specific execution domain             |
| Node.js             | Agent-specific execution domain             |
| Git                 | Repository-specific permissions             |
| Scientific tools    | Dedicated working directories and resources |

**Proposed agent-specific security boundary (kernel-enforced):**

- **Trusted desktop session** → **AI coding agent** (spawns Shell, Python, MCP tools)
- **Allowed:** Project workspace, Approved tools, Required API access, Isolated runtime data
- **Restricted:** SSH and GPG keys, Other credentials, Unrelated home files, Host administration

| Mode        | Behavior                                           |
| ----------- | -------------------------------------------------- |
| `ix`        | Child inherits confinement                         |
| `px` / `Px` | Child enters another profile                       |
| `cx` / `Cx` | Child enters a designated subprofile               |
| `ux` / `Ux` | Child executes unconfined — undesirable for agents |

Qualify every entry point and transition: browser authentication, IPC, credential brokers, desktop integration and external services. A process directly authenticating to a service needs the credential or an authenticated channel; AppArmor cannot conceal a token from the same process that needs to read it. A trusted, unconfined desktop is an architectural choice, not a security guarantee.

#### 9.1 Systemd integration

```nix
systemd.services.example-agent = {
  requires = [ "apparmor.service" ];
  after = [ "apparmor.service" ];

  serviceConfig = {
    AppArmorProfile = "example-agent";
    NoNewPrivileges = true;
    ProtectSystem = "strict";
    PrivateTmp = true;
    ProtectKernelModules = true;
    ProtectKernelTunables = true;
    ProtectControlGroups = true;
    RestrictSUIDSGID = true;
  };
};
```

This is a partial service configuration. `AppArmorProfile` is a system-service directive, not a general solution for unprivileged systemd user units. For desktop/user services, use attachments or `aa-exec` launchers and test alternative entry points. If AppArmor is disabled, the systemd directive has no effect; verify active kernel enforcement separately.

_Sources:_ [systemd.exec](https://www.freedesktop.org/software/systemd/man/latest/systemd.exec.html) · [AppArmor profile reference](https://apparmor.net/reference/profiles-quick-reference)

### 10 D-Bus confinement

```nix
services.dbus.apparmor = "enabled";
```

| Value      | Behavior                    |
| ---------- | --------------------------- |
| `disabled` | Disable mediation (default) |
| `enabled`  | Enable when supported       |
| `required` | Require detected support    |

The inspected NixOS module defaults to `dbus-broker`. Upstream Linux 6.17 introduced D-Bus mediation, but documented issues indicate effective mediation on upstream kernels needs AppArmor 5.x userspace and an appropriate ABI (5.0 or later). Verify broker, kernel, ABI and actual deny behavior together. Setting the option alone does not establish enforcement.

_Sources:_ [NixOS D-Bus module](https://github.com/NixOS/nixpkgs/blob/master/nixos/modules/services/system/dbus.nix) · [Debian bug #1128786](https://bugs-devel.debian.org/1128786)

### 11 Repository architecture

Proposed repository tree:

```text
modules/
└── security/
    └── apparmor/
        ├── default.nix
        ├── settings.nix
        ├── policy-generator.nix
        ├── abstractions.nix
        ├── dbus.nix
        ├── systemd.nix
        ├── recovery.nix
        ├── profiles/
        │   ├── system/
        │   ├── desktop/
        │   ├── browsers/
        │   ├── agents/
        │   │   ├── codex.nix
        │   │   ├── antigravity-desktop.nix
        │   │   ├── antigravity-cli.nix
        │   │   └── pi.nix
        │   ├── scientific/
        │   └── containers/
        ├── upstream/
        │   ├── apparmor-d.nix
        │   ├── patches/
        │   └── profile-registry.nix
        └── tests/
            ├── policy-loading.nix
            ├── file-isolation.nix
            ├── process-transitions.nix
            └── desktop-integration.nix
flake.nix
flake.lock
```

Proposed custom API (not existing Nixpkgs options):

```nix
hardening.apparmor = {
  enable = true;
  upstream = {
    enable = true;
    provider = "apparmor.d";
  };
  profiles = {
    firefox = "enforce";
    chromium = "enforce";
    thunderbird = "enforce";
    networkmanager = "complain";
    pipewire = "complain";
    plasma = "complain";
    codex = "enforce";
    antigravity-desktop = "enforce";
    antigravity-cli = "enforce";
  };
  fullSystemPolicy.enable = false;
};
```

Once implemented, this high-level module would translate into native `security.apparmor` options. Enforcement states shown here are eventual qualified targets, not permission to deploy untested policies.

### 12 Defense in depth

Complementary layers of security:

1. **Application-level permissions:** Agent approvals · tool restrictions
2. **Process isolation:** systemd · namespaces · seccomp
3. **Mandatory access control:** AppArmor · Landlock where supported
4. **Declarative system integrity:** Nix store · pinned package closures
5. **Platform security:** Secure Boot · encryption · kernel hardening

| Technology      | Primary responsibility                      |
| --------------- | ------------------------------------------- |
| AppArmor        | Mandatory process access restrictions       |
| Landlock / Nono | Additional per-process sandboxing           |
| Systemd         | Service execution environment and isolation |
| Seccomp         | System call restrictions                    |
| Bubblewrap      | Filesystem and namespace isolation          |
| Flatpak         | Desktop application sandboxing              |
| nftables        | Network access control                      |
| Nix             | Reproducible software and policy generation |
| Secure Boot     | Boot-chain integrity                        |
| LUKS            | Data protection at rest                     |

AppArmor can be the primary MAC system while Nono remains an optional independent layer where useful. Verify compatibility and effective stacking on the chosen kernel.

### 13 Implementation roadmap and qualification

1. **01 — Native foundation** _(Native capabilities)_: Enable AppArmor and audit logging, verify kernel features, establish recovery and testing.
2. **02 — Targeted application confinement** _(Custom profiles)_: Develop profiles for agents, browsers, selected network services and high-risk applications.
3. **03 — AppArmor.d integration** _(Porting work)_: Package preprocessing, adapt store paths, implement registry and local overrides.
4. **04 — Desktop and system services** _(Integration testing)_: Qualify KDE or GNOME, PipeWire, NetworkManager, D-Bus, Polkit, Flatpak and containers.
5. **05 — Automated security qualification** _(Regression tests)_: Test attachment, prohibited reads, child confinement, updates, rollback and recovery.
6. **06 — Experimental full system policy** _(Advanced research)_: Investigate early loading, PID 1 confinement, PAM roles and default-deny service execution.

#### Testing requirements

Every profile must pass positive and negative tests before enforcement. Successful launch alone is insufficient. Verify actual kernel attachment, permitted and denied resources, child transitions and correctness across updates. Use VM tests before production, including synthetic credentials and negative IPC tests.

Runtime inspection (some commands require privileges):

```bash
cat /sys/kernel/security/lsm
aa-status
cat /proc/self/attr/current
systemctl status apparmor.service
journalctl -k -g 'apparmor='
```

Inspect the target process via `/proc/PID/attr/current` as well: the shell's own label does not prove that the target is confined. Review audit logs and transfer justified rule changes back to declarative sources.

Audit-driven policy development:

```bash
journalctl -b --since today --grep audit: | aa-logprof
```

### 14 Recovery and rollback

```nix
{ lib, ... }:

{
  specialisation.no-apparmor.configuration = {
    security.apparmor.enable = lib.mkForce false;
  };
}
```

This recovery specialisation is illustrative. Disable dependent enforcement settings where needed, including required D-Bus mediation, and check that the specialisation really boots in the intended mode. Keep a known-good generation and an offline recovery plan. NixOS generation rollback is not a transactional rollback of live kernel policy; reboot into the desired generation for major changes.

### 15 NixOS versus conventional AppArmor distributions

_Qualitative engineering comparison, not measured security benchmarks._

| Feature                           | NixOS               | Ubuntu          | openSUSE           |
| --------------------------------- | ------------------- | --------------- | ------------------ |
| Native AppArmor support           | Yes                 | Yes             | Yes                |
| Declarative profile management    | Excellent           | Manual/custom   | Manual/custom      |
| AppArmor.d compatibility          | Requires porting    | Upstream target | Upstream target    |
| Exact dependency-aware generation | Native Nix helper   | Custom work     | Custom work        |
| Reproducible policy sources       | Excellent potential | Possible        | Possible           |
| Ready-made profile coverage       | Limited             | More mature     | More mature        |
| Policy generation rollback        | System generations  | Custom          | Snapshots possible |
| Full system policy                | Experimental port   | Experimental    | Experimental       |
| Initial integration effort        | High                | Lower           | Lower              |
| Long-term customization potential | Excellent           | High            | High               |

### 16 Final assessment

**Engineering assessment** _(Qualitative ratings derived from source inspection, not benchmark scores)_:

- Declarative configuration: **5/5 (Excellent)**
- Custom application confinement: **5/5 (Excellent)**
- Dependency-aware security: **5/5 (Excellent)**
- Systemd integration: **4/5 (Strong)**
- AI agent isolation potential: **5/5 (Excellent)**
- Ready-made profile coverage: **2/5 (Limited)**
- AppArmor.d compatibility today: **2/5 (Limited)**
- Full system policy readiness: **1/5 (Experimental)**
- Long-term customization potential: **5/5 (Excellent)**

**Recommendation:** Build a NixOS-native AppArmor framework, rather than installing AppArmor.d unchanged. Combine native management, a properly ported profile collection, closure-aware generation, custom agent and sensitive application policies, independent systemd hardening, automated regression tests and declarative recovery. Explore full system policy only after the selective architecture is qualified.

> **Scope and limitations:** Research inspected moving Nixpkgs master, not a user-selected pinned revision. Examples have not been evaluated, built or tested in a NixOS VM. Full system policy, desktop compatibility and effective D-Bus mediation remain qualification requirements. No repositories or system configurations were modified. Diagrams are illustrative and ratings are qualitative.

The greatest advantage is not the number of profiles currently available, but the ability to generate security policies as an integral part of the operating system configuration itself.

---

## 15 / IMPERMANENCE & AGENIX — Impermanence and Agenix — comprehensive research

> **Original request:** I have two topics for you to research on NixOS: I need to give comprehensive information impermanence and agenix in nixos. Explain what are they, their purposes to me, how most people use it, etc. Give all the descriptions. Use keenable and keenable select for websearch and docsearch.

### 1. Overview and responsibilities

Impermanence and Agenix address complementary gaps in declarative NixOS. Impermanence controls what mutable state survives reboots; Agenix controls encrypted storage and runtime delivery of confidential information. Both integrate with NixOS, flakes and Home Manager, and are compatible with Disko and CI/CD. Neither requires Btrfs or LUKS; neither replaces access control. Public dotfiles are possible with precautions.

| Technology           | Responsibility                                                      |
| -------------------- | ------------------------------------------------------------------- |
| NixOS + Home Manager | Declarative system and user configuration; packages and generations |
| Impermanence         | Explicitly retained mutable state, reduced configuration drift      |
| Agenix               | Encrypt secrets and deploy them to authorized recipients            |
| Disko + Btrfs        | Declarative storage and filesystem subvolumes                       |
| LUKS2                | Encryption at rest                                                  |

```text
NixOS + Home Manager (Declarative configuration)
    ↓
Impermanence (Opt-in state)
    ↓
Agenix (Encrypted secrets and runtime deployment)
    ↓
Disko + Btrfs (Storage provisioning and subvolumes)
    ↓
LUKS2 (Encryption at rest)
```

---

### Impermanence — state management

#### 2. What is Impermanence?

[nix-community/impermanence](https://github.com/nix-community/impermanence) implements opt-in persistence, closely associated with Graham Christensen's [Erase your darlings](https://grahamc.com/blog/erase-your-darlings/). Rather than allowing every mutable change to survive indefinitely, discard the contents of designated ephemeral filesystems at reboot unless explicitly retained. Old configuration, temporary files, caches and undocumented changes accumulate on conventional Linux. Impermanence makes clean state the default. It does not remove data in persistent filesystems or guarantee that no unwanted state remains.

#### 3. Why NixOS is suitable

NixOS already keeps packages and built system configurations in `/nix/store`. Activation reconstructs much of `/etc` and sets up system directories. A reboot need not reinstall or redownload the OS. Standard NixOS still retains mutable `/etc`, `/var`, `/home` and `/root` state; generations alone do not manage it. With an ephemeral root, unretained files disappear, while selected generations remain if `/nix` and boot files persist. Home can remain permanent or become ephemeral. Databases, logs, caches and state need an explicit policy.

#### 4. How the module actually works

Two pieces are required: a root filesystem reset mechanism (configured separately), and a persistent volume with the Impermanence module mapping paths through bind mounts or symlinks. Importing the module alone **does not wipe root**. Applications can write to normal paths such as `/var/log`, while the data physically resides in `/persist/var/log`. Files may use a bind mount or symlink depending on the module's `method` and the existence of the source.

- `/etc/ssh` ↔ `/persist/etc/ssh` (Host identity)
- `/var/log` ↔ `/persist/var/log` (Logs survive reboot)
- `/etc/machine-id` ↔ `/persist/etc/machine-id` (Machine identity survives)

#### 5. tmpfs, Btrfs and ZFS approaches

| Property                  | tmpfs root                            | Btrfs root reset                          | ZFS rollback                        |
| ------------------------- | ------------------------------------- | ----------------------------------------- | ----------------------------------- |
| Mechanism                 | Volatile root in RAM (potential swap) | Fresh root subvolume or pristine snapshot | Roll dataset back to blank snapshot |
| Complexity                | Low                                   | Medium                                    | Medium–high                         |
| Memory pressure           | Higher                                | Lower                                     | Workload-dependent; ZFS ARC         |
| Large temporary workloads | Limited by memory                     | Disk-backed                               | Disk-backed                         |
| Old root retention        | Normally none                         | Optional                                  | Optional                            |
| Recovery flexibility      | Limited                               | High with retained roots                  | High with snapshots                 |
| Disko compatible          | Yes                                   | Yes                                       | Yes                                 |

The upstream [Impermanence README](https://github.com/nix-community/impermanence/blob/master/README.org) describes tmpfs with a configurable size (e.g. 25% of RAM), and a systemd-initrd Btrfs example archiving old roots and removing roots older than 30 days. This retention is illustrative, not mandatory. ZFS is the original article's approach. For a GPU/scientific workstation, Btrfs avoids wasting RAM and lets large temporary jobs use disk; an unexpected reboot still loses unretained work unless previous roots are archived. Avoid copying old `postDeviceCommands` examples without validating resume and mount ordering.

#### 6. Disko, Btrfs and LUKS boot architecture

```text
UEFI / bootloader (Select NixOS generation)
    ↓
LUKS2 (Unlock NVMe storage)
    ↓
Btrfs initrd root reset (Archive or recreate root; do not touch persistent state)
    ↓
Mount persistent volumes (/nix, /persist, /home, /var/log as designed)
    ↓
Activate NixOS and Agenix (Restore declarative state and decrypt with early identities)
    ↓
Desktop and services (Retained data accessible at normal paths)
```

| Example subvolume    | Mount or function           | Policy                           |
| -------------------- | --------------------------- | -------------------------------- |
| EFI system partition | `/boot` or `/efi`           | Persistent, usually outside LUKS |
| `@root`              | `/`                         | Ephemeral                        |
| `@home`              | `/home`                     | Initially persistent             |
| `@nix`               | `/nix`                      | Persistent                       |
| `@persist`           | `/persist`                  | Persistent                       |
| `@log`               | `/var/log`                  | Persistent                       |
| `@cache`             | `/cache`                    | Optional persistent cache        |
| `@root-blank`        | Pristine read-only snapshot | Optional baseline                |

Boot order: UEFI/bootloader selects generation → unlock LUKS → early systemd initrd reset/archive root (after devices and resume handling, before `sysroot.mount`) → mount required volumes → activate NixOS and decrypt secrets in dependency order → start services and desktop. Root reset must never touch persistent subvolumes. Multi-drive RAID, redundancy, EFI placement, recovery and bootloader layout need their own design. See [Disko](https://github.com/nix-community/disko).

#### 7. Levels of strictness

| Level | Scope                                                       | Maintenance |
| ----- | ----------------------------------------------------------- | ----------- |
| 1     | Ephemeral system root; persistent home                      | Low         |
| 2     | Ephemeral root and home; selected user paths retained       | Moderate    |
| 3     | Strict opt-in persistence of nearly everything              | High        |
| 4     | Minimal-state appliance, essential identities and data only | Specialized |

Start at level 1 for a general-purpose workstation; level 2 is a possible later goal.

#### 8. Persistence inventory

| System path                                                  | Purpose and policy                                      |
| ------------------------------------------------------------ | ------------------------------------------------------- |
| `/nix`, `/boot` or `/efi`, `/persist`                        | Essential packages, boot and retained state             |
| `/etc/machine-id`                                            | Stable machine identity                                 |
| `/etc/ssh` host keys                                         | Stable SSH identity if used; secure private permissions |
| `/var/lib/nixos`                                             | UID/GID allocation state                                |
| `/var/log`                                                   | Audit and system history; retain                        |
| `/var/lib/systemd`                                           | Selected state; evaluate enabled services               |
| `/etc/nixos`                                                 | Persist if local configuration stored here              |
| `/etc/NetworkManager/system-connections`                     | Network profiles/credentials or declarative provision   |
| `/var/lib/bluetooth`, `/var/lib/iwd`                         | Pairing/Wi-Fi state, if used                            |
| `/var/lib/tailscale`                                         | Node identity, if used                                  |
| `/var/lib/flatpak`                                           | System Flatpak installations                            |
| `/var/lib/containers`, `/var/lib/docker`, `/var/lib/libvirt` | Containers, images, volumes, VMs if used                |
| `/var/lib/AccountsService`, `/var/lib/fwupd`                 | Evaluate desktop account/firmware state                 |
| `/tmp`, `/run`                                               | Normally ephemeral; do not persist runtime secrets      |

| Home path                                                            | Purpose and policy                                                               |
| -------------------------------------------------------------------- | -------------------------------------------------------------------------------- |
| `~/Documents`, `~/Downloads`, `~/Pictures`, `~/Videos`, `~/Projects` | Personal files and work; retain                                                  |
| `~/.ssh`, `~/.gnupg`, `~/.local/share/keyrings`                      | Securely retain selected identities/state; see credential follow-up              |
| `~/.config`, `~/.local/share`, `~/.local/state`                      | Selectively retain mutable application state; declare reproducible configuration |
| `~/.cache`                                                           | Select expensive or useful caches                                                |
| `~/.var/app`                                                         | User Flatpak data selectively                                                    |
| `~/.local/share/containers`                                          | Rootless Podman data                                                             |
| Shell history                                                        | Optional, privacy-sensitive                                                      |

Avoid blanket persistence of `/var` or `~/.config` if strictness is the objective; doing so retains obsolete and undocumented state. A normal persistent home is acceptable as an initial rollout. Inventory actual enabled services; no universal list exists.

#### 9. Desktop and scientific workloads

| Application               | Declarative approach                        | State to qualify                                                                                  |
| ------------------------- | ------------------------------------------- | ------------------------------------------------------------------------------------------------- |
| Hyprland / Noctalia       | Home Manager or supported modules           | Runtime settings and GUI state                                                                    |
| Neovim                    | Declarative config                          | Undo, sessions, plugin state                                                                      |
| Antigravity Desktop / CLI | Declarative install                         | Authentication, sessions, projects, settings; verify installed version rather than guessing paths |
| Chromium / Firefox        | Declarative preferences                     | Profiles, cookies, credentials                                                                    |
| Steam / NVIDIA            | Declarative installation and driver modules | Game libraries, saves, shader caches                                                              |
| CUDA                      | Development shells or Nix packages          | Compilation caches and datasets                                                                   |
| Podman                    | Modules                                     | Images and named volumes                                                                          |
| JupyterLab                | Development environment                     | Notebooks, data, settings                                                                         |
| Scientific computing      | Reproducible environments                   | Simulation outputs, models, research datasets                                                     |
| Git                       | Home Manager                                | Repositories, local changes, credentials                                                          |

A long computation can be lost if output is written to an unretained path. Explicitly retain scientific workspaces. Do not enable ephemeral home until important application state and OAuth login behavior are verified.

#### 10. Example module configuration

Add to the flake:

```nix
inputs.impermanence.url = "github:nix-community/impermanence";
# In nixosSystem modules:
modules = [
  impermanence.nixosModules.impermanence
  ./configuration.nix
  ./modules/impermanence.nix
];
```

Example `modules/impermanence.nix` (requires the underlying mount and separately implemented reset service):

```nix
{ ... }:
{
  fileSystems."/persist".neededForBoot = true;
  environment.persistence."/persist" = {
    enable = true;
    hideMounts = true;
    directories = [
      "/var/lib/nixos"
      "/var/log"
      "/var/lib/bluetooth"
      "/etc/NetworkManager/system-connections"
      { directory = "/etc/ssh"; mode = "0700"; }
    ];
    files = [ "/etc/machine-id" ];
  };
}
```

If `/var/log` is already a dedicated persistent mount, omit it here. Directory mode applies when creating the directory; existing ownership and permissions require separate verification. Keep required storage available early. For files rewritten by atomic rename, a bind-mounted file may behave unexpectedly; use the documented file method or persist a suitable parent after testing.

Selective user persistence example (`alice` is illustrative):

```nix
{
  environment.persistence."/persist".users.alice = {
    directories = [
      "Documents" "Downloads" "Pictures" "Projects"
      { directory = ".ssh"; mode = "0700"; }
      { directory = ".gnupg"; mode = "0700"; }
      { directory = ".local/share/keyrings"; mode = "0700"; }
    ];
    files = [ ".zsh_history" ];
  };
}
```

This is a baseline example, not the final credential policy; refine the SSH and GnuPG paths in the follow-up section.

#### 11. Home Manager integration

Home Manager recreates declarative configuration (Neovim, shell, keybindings, packages). Impermanence retains mutable application data (browser sessions, databases, files, credentials). Current upstream documentation describes automatic loading of the Home Manager persistence module when both the NixOS Impermanence module and the Home Manager NixOS module are imported. Older standalone/FUSE examples differ; follow the pinned revision.

```nix
{
  home.persistence."/persist" = {
    directories = [ "Documents" "Projects"
      { directory = ".ssh"; mode = "0700"; }
    ];
    files = [ ".zsh_history" ];
  };
}
```

#### 12. Snapper, filesystem snapshots and system generations

| Operation                  | Packages/config     | Browser and app database state    |
| -------------------------- | ------------------- | --------------------------------- |
| NixOS generation rollback  | Selects old closure | Usually unchanged                 |
| Impermanence reboot        | Selected generation | Resets only unretained state      |
| Btrfs snapshot restoration | Depends on layout   | Restores only included subvolumes |

Disko provisions storage, LUKS encrypts it, Btrfs snapshots capture subvolumes, Snapper manages snapshots, NixOS generations roll back declarative OS state, and Impermanence resets root. Keep root-reset logic distinct from Snapper retention; use Snapper for selected persistent subvolumes and independent encrypted backups for disaster recovery. Same-SSD snapshots are not backups. Bootable GRUB snapshots require explicit coordination; not automatic.

#### 13. Community adoption and real-world examples

| Source                                                                                                                         | Evidence                                                                                                                |
| ------------------------------------------------------------------------------------------------------------------------------ | ----------------------------------------------------------------------------------------------------------------------- |
| [Reddit opt-in state](https://reddit.com/r/NixOS/comments/su5bwl/whos_here_runs_nixos_with_opt_in_state)                       | Encrypted Btrfs, tmpfs, selective home persistence                                                                      |
| [2025 Impermanence discussion](https://reddit.com/r/NixOS/comments/1ndo35n/what_you_think_about_impermanence_on_nixos_in_2025) | Application settings, permissions and desktop quirks                                                                    |
| [Modern erase your darlings](https://reddit.com/r/NixOS/comments/1kqndop/modern_state_of_delete_your_darlings)                 | tmpfs and ZFS deployments with encrypted storage                                                                        |
| [Organizing /persist](https://discourse.nixos.org/t/how-do-you-organize-your-persist/28256)                                    | Different data and cache organization strategies                                                                        |
| [Guekka](https://guekka.github.io/nixos-server-1)                                                                              | Btrfs and boot-order lessons; manual migration                                                                          |
| [AntonHakansson/nixos-config](https://github.com/AntonHakansson/nixos-config)                                                  | ZFS blank snapshot, separate data/cache, Agenix                                                                         |
| [abdulrahman1s/nix-config](https://github.com/abdulrahman1s/nix-config/blob/master/system/impermanence.nix)                    | Ephemeral Btrfs root and home, direct Agenix identity, recovery from a pre-wipe snapshot, NVIDIA shader cache retention |
| [Swarsel/.dotfiles](https://github.com/Swarsel/.dotfiles/blob/main/modules/nixos/common/impermanence.nix)                      | Disko bootstrap creating blank snapshot                                                                                 |

#### 14. Security advantages and limits

Impermanence reduces unwanted persistent modifications in ephemeral paths and configuration drift; it may disrupt some malware persistence mechanisms. It does not stop malware during the session, prevent key theft, provide ACLs, sandbox applications, protect `/persist`, verify boot, protect against root compromise or securely erase SSD contents. Archived roots, snapshots, swap and backups can retain data. Malware may compromise persistent browser data, development projects, configuration or boot infrastructure. Preserve security logs, and combine with LUKS, Secure Boot, AppArmor, Nono, systemd service isolation and Agenix.

#### 15. Trade-offs

| Advantages                                   | Disadvantages                               |
| -------------------------------------------- | ------------------------------------------- |
| Clean root; reproducibility; explicit state  | Initial setup and ongoing maintenance       |
| Easier experimentation and targeted backups  | Data-loss risk without migration and backup |
| Reduced configuration drift                  | Boot ordering and permission issues         |
| Better understanding of application behavior | Application quirks and snapshot lifecycle   |

---

### Agenix — secrets management

#### 16. What is Agenix?

[Agenix](https://github.com/ryantm/agenix) combines [age](https://github.com/FiloSottile/age) encryption with NixOS, Home Manager and nix-darwin. It stores encrypted files and automatically decrypts them for authorized machines/users. See [official documentation](https://ryantm.github.io/agenix/).

#### 17. Why NixOS needs secrets management

A plaintext password or token embedded in a Nix expression can end up in Git, generated configuration, evaluation output or the normally world-readable Nix store. A private repository alone does not fix store exposure. With Agenix, ciphertext enters the build and plaintext is produced outside the store, at runtime. Never read plaintext into generated Nix expressions.

#### 18. How age encryption works

Age supports native age recipients and compatible SSH keys, commonly Ed25519. Public keys encrypt; matching private identities decrypt. A secret can have multiple recipients; **any one** authorized identity can decrypt. Public keys are cryptographically public but may be correlatable. Verify recipient keys through trusted channels. Age's newer hybrid post-quantum capability does not make ordinary SSH-recipient Agenix ciphertext post-quantum safe.

#### 19. Suitable secrets and exclusions

| Secret                                                              | Suitability                                                   |
| ------------------------------------------------------------------- | ------------------------------------------------------------- |
| API keys, password hashes, database passwords                       | Yes                                                           |
| WireGuard and SSH private keys                                      | Yes, except the required bootstrap identity                   |
| TLS private keys                                                    | Yes; manage lifecycle                                         |
| Binary cache signing keys, backup passwords, Git access tokens      | Yes                                                           |
| Environment files, private configuration files, service credentials | Yes                                                           |
| Browser login sessions and automatically refreshed OAuth tokens     | Prefer application-native storage                             |
| Entire application databases                                        | Generally unsuitable                                          |
| Root LUKS unlock key                                                | Not through ordinary runtime Agenix; circular boot dependency |

#### 20. CLI, module and runtime lifecycle

CLI creates/edits/rekeys `.age` files; modules decrypt during system activation/early services or user activation. Git and `/nix/store` contain ciphertext; the private identity remains in protected persistent storage; `/run/agenix.d` holds the current decrypted generation, `/run/agenix` points to it. Current upstream system module uses tmpfs with `noswap` on supported kernels outside containers, or ramfs fallback in relevant environments. Home Manager uses the user runtime directory. Default mode `0400`; custom non-symlink destinations may write to disk. See [module code](https://github.com/ryantm/agenix/blob/main/modules/age.nix).

#### 21. Host, user, dedicated and recovery identities

| Identity                            | Scope / purpose                                                                    |
| ----------------------------------- | ---------------------------------------------------------------------------------- |
| `/etc/ssh/ssh_host_ed25519_key`     | Default compatible host SSH identity for system-level secrets when OpenSSH enabled |
| `/persist/keys/agenix/host-ed25519` | Dedicated machine decryption identity; independent of SSH host authentication      |
| `~/.ssh/id_ed25519`                 | Default compatible user identity for Home Manager                                  |
| Dedicated user identity             | Separates decryption from GitHub SSH authentication                                |
| Administrator                       | Secret editing and recipient management                                            |
| Offline recovery                    | Recover authorized secrets if a device fails                                       |

SSH server is not required when explicitly supplying a compatible dedicated identity. Private identity must be readable at runtime, not imported as a Nix path literal. Keep host and user scopes separate.

#### 22. Multi-host recipient matrix

| Secret            | Desktop | Laptop | Server | Recovery |
| ----------------- | ------- | ------ | ------ | -------- |
| Desktop API key   | Yes     | No     | No     | Yes      |
| Personal backup   | Yes     | Yes    | No     | Yes      |
| Laptop VPN        | No      | Yes    | No     | Yes      |
| Database password | No      | No     | Yes    | Yes      |
| Cache signing key | No      | No     | Yes    | Yes      |
| Shared credential | Yes     | Yes    | Yes    | Yes      |

Each recipient can independently decrypt, not a threshold scheme. Keep blast radius limited; recovery identity access must be deliberate.

#### 23. Basic implementation

```nix
inputs.agenix.url = "github:ryantm/agenix";
# Add to nixosSystem modules:
modules = [ agenix.nixosModules.default ./configuration.nix ./modules/secrets.nix ];
```

Current upstream docs use `agenix-rules.nix`. Older examples use `secrets.nix`; automatic legacy discovery and `RULES` are deprecated in the reviewed upstream revision. Rules are CLI input, not runtime configuration. Example `secrets/agenix-rules.nix`:

```nix
let
  desktop = "ssh-ed25519 REPLACE_WITH_DESKTOP_PUBLIC_KEY";
  administrator = "ssh-ed25519 REPLACE_WITH_ADMIN_PUBLIC_KEY";
  recovery = "ssh-ed25519 REPLACE_WITH_RECOVERY_PUBLIC_KEY";
in {
  "desktop-password.age".publicKeys = [ desktop administrator recovery ];
  "backup-password.age".publicKeys = [ desktop administrator recovery ];
}
```

Create/edit from the secrets directory:

```bash
nix run github:ryantm/agenix -- -e desktop-password.age
```

```nix
{ config, ... }:
{
  age.secrets.desktop-password = {
    file = ../secrets/desktop-password.age;
    owner = "root";
    group = "root";
    mode = "0400";
  };
  users.mutableUsers = false;
  users.users.alice = {
    isNormalUser = true;
    hashedPasswordFile = config.age.secrets.desktop-password.path;
  };
}
```

Test cold boot, login and rescue paths before depending on Agenix for user passwords. See [tutorial](https://ryantm.github.io/agenix/tutorial/).

#### 24. Module options and defaults

| Option                       | Purpose / default (reviewed upstream)                             |
| ---------------------------- | ----------------------------------------------------------------- |
| `age.enable`                 | Enabled automatically when a secret is enabled                    |
| `age.identityPaths`          | Compatible OpenSSH host keys if enabled, otherwise explicitly set |
| `age.secrets`                | Attribute set, empty by default                                   |
| `age.secrets.<name>.enable`  | True                                                              |
| `age.secrets.<name>.file`    | Required encrypted source                                         |
| `age.secrets.<name>.name`    | Attribute name by default                                         |
| `age.secrets.<name>.path`    | `/run/agenix/<name>`                                              |
| `age.secrets.<name>.owner`   | Root by default                                                   |
| `age.secrets.<name>.group`   | Owner group or root                                               |
| `age.secrets.<name>.mode`    | `0400`                                                            |
| `age.secrets.<name>.symlink` | True, prefer default                                              |
| `age.secretsDir`             | `/run/agenix`                                                     |
| `age.secretsMountPoint`      | `/run/agenix.d`                                                   |
| `age.ageBin`                 | `age` executable                                                  |
| `age.verbosity`              | Detailed; quiet/summary/progress alternatives                     |

See [module and CLI reference](https://ryantm.github.io/agenix/reference/).

#### 25. CLI commands

| Command                                | Purpose                                                           |
| -------------------------------------- | ----------------------------------------------------------------- |
| `agenix -e secret.age`                 | Create or edit                                                    |
| `agenix -e secret.age -i /path/to/key` | Edit using specified identity                                     |
| `agenix -r`                            | Rekey all rules-defined secrets                                   |
| `agenix -c`                            | Check supported SSH recipient tags against rules (no private key) |
| `agenix -d secret.age`                 | Decrypt to stdout; avoid terminal logs                            |
| `agenix --help`                        | Help                                                              |

#### 26. Home Manager secrets

```nix
{ config, ... }:
{
  age.identityPaths = [ "${config.home.homeDirectory}/.ssh/agenix" ];
  age.secrets.backup-password = {
    file = ../../secrets/backup-password.age;
    mode = "0400";
  };
}
```

Import `agenix.homeManagerModules.default` in the relevant Home Manager module list. System scope defaults to `/run/agenix` and supports system owners/groups and login hashes; user scope defaults to `$XDG_RUNTIME_DIR/agenix` (Linux), decrypts with user identities, and is suited to personal credentials.

---

### Integrating both projects

#### 27. Stable identities are essential

If the SSH host private key vanishes on every root reset and is regenerated, ciphertext encrypted to the previous public key cannot be decrypted by the new one. Maintain the decryption identity on persistent storage, plus a separately authorized recovery identity.

#### 28. Recommended identity path and runtime deployment

```nix
{
  fileSystems."/persist".neededForBoot = true;
  age.identityPaths = [ "/persist/keys/agenix/host-ed25519" ];
}
```

Private identity must exist at that exact runtime path with restrictive permissions and be a recipient of the ciphertext. Use the actual persistent path, not a bind mount that may become available too late.

#### 29. Critical boot ordering issue

- **Problematic ordering:** Mount `/persist` → Agenix starts (bind-mounted key not ready) → SSH bind mount later (decryption already failed).
- **Corrected ordering:** Mount `/persist` early (`neededForBoot`) → Read identity directly (persistent key path available) → Agenix succeeds (dependent services can start).

Sources: [NixOS Discourse](https://discourse.nixos.org/t/impermanence-agenix-host-keys-login-password/70881), [Reddit report](https://reddit.com/r/NixOS/comments/1g3cb19/agenix_secrets_only_decrypted_after_nixos_rebuild), [NixOS Agenix wiki](https://wiki.nixos.org/wiki/Agenix).

#### 30. Public dotfiles and private repository choices

| Data                                                     | Publication policy                                                            |
| -------------------------------------------------------- | ----------------------------------------------------------------------------- |
| Encrypted `.age` files                                   | Generally acceptable under threat model; historical ciphertext remains public |
| Public keys, recipient rules, filenames                  | Cryptographically public but reveal metadata and correlation                  |
| NixOS modules                                            | Publish after review                                                          |
| Private keys, recovery keys, plaintext passwords, tokens | Never publish                                                                 |
| Unencrypted password hashes                              | Avoid publishing                                                              |
| Device identifiers and internal topology                 | Consider privacy                                                              |

#### 31. SSD identifiers and evaluation-time inputs

Agenix runtime decryption is too late for ordinary Disko device selection (`disko.devices.disk.main.device`). Use public parameterized storage modules with a private machine input/local hardware configuration supplying `/dev/disk/by-id/...` values.

#### 32. CI/CD integration

| CI action                                                             | Host secret identity required?                       |
| --------------------------------------------------------------------- | ---------------------------------------------------- |
| Evaluate/build, lint, package compilation, supported recipient checks | No                                                   |
| Publish encrypted closures to signed cache                            | No; publisher uses distinct narrow cache credentials |
| Runtime credential decryption                                         | Yes, only on the target                              |
| Edit or rekey existing ciphertext                                     | Trusted administrator identity required              |

---

### Advanced Agenix

#### 33. Agenix-rekey

[agenix-rekey](https://github.com/oddlama/agenix-rekey) extends Agenix for flakes, derives host recipient assignments and creates host-specific ciphertext from master identities. Supports secret generators (passphrases, random strings, SSH keys), hardware-backed master administration and rekeying.

#### 34. Hardware-backed administration

A YubiKey or supported token can protect administrator or recovery identities; ordinary SSH authentication with a hardware key does not imply age decryption support. See [age-plugin-yubikey](https://github.com/str4d/age-plugin-yubikey) and Agenix-rekey documentation.

#### 35. Private key recovery

If all authorized identities are lost, ciphertext cannot be recovered without the original secret from another source. If a recovery key remains, decrypt and re-encrypt for a new host. Do not rely on one key on one SSD.

#### 36. Rekeying is not credential rotation

Rekeying changes who can decrypt new ciphertext; credential rotation changes the underlying password, API token or private key. Old Git history may still be decryptable by a stolen identity. Remove compromised recipients and rotate original credentials, not just ciphertext.

#### 37. Security limitations

Agenix is not a centralized vault: no dynamic issuance, automatic token expiration, centralized access audit, real-time revocation, automatic sandboxing or protection against compromised root/authorized application exfiltration. Age detects ciphertext tampering, but anyone with the public recipient key can create a replacement ciphertext: no inherent trusted-sender authentication. The [upstream threat model](https://ryantm.github.io/agenix/threat-model-warnings/) states no professional security audit.

#### 38. Common mistakes

| Mistake                                               | Consequence / mitigation                           |
| ----------------------------------------------------- | -------------------------------------------------- |
| Commit private identity; put plaintext in expressions | Secret exposure; avoid both                        |
| Read decrypted path during Nix evaluation             | Potential store exposure; services read at runtime |
| Identity not persisted / available early              | Boot decryption failure                            |
| Same identity for all hosts                           | Larger compromise blast radius                     |
| Broad file permissions                                | Unauthorized local access                          |
| No recovery identity                                  | Irrecoverable ciphertext                           |
| Rekey without credential rotation                     | Historical secrets may remain usable               |
| Persist `/run/agenix`                                 | Unnecessary plaintext retention                    |
| Give CI private host identities                       | Increased exposure                                 |
| Unverified public recipients                          | Encryption to wrong party                          |
| Assume service reloads automatically                  | Stale credentials; test reload/restart behavior    |

```nix
# WRONG: a Nix path can copy the private file to the store.
age.identityPaths = [ ./keys/private-key ];
# CORRECT: a runtime string, with identity pre-provisioned.
age.identityPaths = [ "/persist/keys/agenix/private-key" ];
# WRONG: do not read plaintext at evaluation time.
builtins.readFile config.age.secrets.api-key.path
```

---

### Alternatives and references

#### 39. Agenix versus SOPS-nix

| Capability                   | Agenix                                        | SOPS-nix                           |
| ---------------------------- | --------------------------------------------- | ---------------------------------- |
| Backend                      | age                                           | SOPS supported backends            |
| File model                   | Individual files                              | Structured YAML/JSON and files     |
| Field-level encryption       | Not primary model                             | Yes                                |
| Native age keys              | Appropriate configuration; verify CLI support | Yes                                |
| SSH-oriented workflow        | Straightforward                               | Supported via suitable integration |
| Binary secrets               | Yes                                           | Yes                                |
| GPG / cloud KMS              | Not native                                    | Supported                          |
| Runtime files / Home Manager | Yes                                           | Yes                                |
| Templating                   | Usually custom                                | Built-in                           |
| Multi-host rekey             | Extension                                     | Different management model         |
| Learning curve               | Lower                                         | Moderate                           |

See [sops-nix](https://github.com/Mic92/sops-nix) and [SOPS](https://github.com/getsops/sops).

#### 40. Actual configurations to study

| Repository                                                                                                  | Relevant practices                                                                   |
| ----------------------------------------------------------------------------------------------------------- | ------------------------------------------------------------------------------------ |
| [ryan4yin/nix-config](https://github.com/ryan4yin/nix-config/blob/main/secrets/README.md)                   | Private secrets flake, machine identities, admin and offline recovery                |
| [ryanbas21/nixos-configuration](https://github.com/ryanbas21/nixos-configuration/blob/main/docs/secrets.md) | System vs user scopes, encrypted Git files, cache credentials, rotation and recovery |
| [AntonHakansson/nixos-config](https://github.com/AntonHakansson/nixos-config)                               | Encrypted ZFS, opt-in persistence, separate cache and data, Agenix                   |
| [abdulrahman1s/nix-config](https://github.com/abdulrahman1s/nix-config/blob/master/system/impermanence.nix) | Btrfs root/home, GPU caches and early identity path                                  |
| [Swarsel/.dotfiles](https://github.com/Swarsel/.dotfiles)                                                   | Disko and initial pristine snapshot                                                  |

#### 41. Proposed workstation architecture

Public Git and private flake → CI/CD + signed cache (no host decryption keys) → NixOS + Home Manager → AppArmor / Nono / systemd → Agenix → Impermanence / Btrfs / Snapper → Disko / LUKS2 / NVMe → Independent backup.

#### 42. Repository organization

```text
nixos-config/
├── flake.nix
├── flake.lock
├── hosts/desktop/{default,hardware}.nix
├── modules/
│   ├── storage/{disko,btrfs,impermanence,root-reset,snapper}.nix
│   ├── security/{agenix,apparmor,sandboxing,secure-boot}.nix
│   ├── desktop/{hyprland,noctalia}.nix
│   └── services/
├── home/{default,persistence,development,secrets}.nix
├── tests/{persistence,secrets}.nix
├── docs/
└── .github/workflows/

nixos-private/
├── flake.nix
├── hardware/desktop-disks.nix
└── secrets/
    ├── agenix-rules.nix
    ├── login-password.age
    ├── backup-password.age
    └── service-credentials.age

# On local machine only; never committed:
/persist/keys/agenix/host-ed25519
/persist/etc/ssh/host-identities
```

#### 43. Implementation roadmap (Checklist)

- [ ] **Storage foundation** — Disko, LUKS2, Btrfs and bootloader
- [ ] **Declarative NixOS** — Flakes, system modules and Home Manager
- [ ] **Recovery infrastructure** — Test backups, rescue boot and snapshot recovery
- [ ] **System persistence policy** — Define retained paths before enabling reset
- [ ] **Agenix** — Dedicated identities, ciphertext and offline recovery
- [ ] **Integration testing** — Mount ordering, deployment and permissions
- [ ] **Ephemeral Btrfs root** — Enable tested early-boot reset
- [ ] **Desktop qualification** — Login, GPU caches, applications, science
- [ ] **Selective home persistence** — Optional ephemeral home transition
- [ ] **CI/CD** — Build tests, signed cache, controlled activation

#### 44. Acceptance tests (Checklist)

- [ ] **Unretained root file** — Disappears after reboot
- [ ] **Retained root file** — Survives reboot
- [ ] **Personal documents** — Remain intact
- [ ] **Generation rollback** — Works correctly
- [ ] **SSH host fingerprint** — Remains stable
- [ ] **Agenix identity** — Survives reboot
- [ ] **Agenix secrets** — Deploy on cold boot
- [ ] **User login** — Works after reboot
- [ ] **Permissions** — Match policy
- [ ] **Unauthorized read** — Denied
- [ ] **Application sessions** — Retained as intended
- [ ] **Recipient removal** — Correct rekey
- [ ] **Recovery identity** — Restore selected secrets
- [ ] **CI without private key** — Build succeeds
- [ ] **Security logs** — Survive reboot
- [ ] **Btrfs snapshot recovery** — No damage to retained data
- [ ] **Hibernation** — No unsafe root changes
- [ ] **Backup restore** — Independent of original SSDs

#### 45. Reading and documentation

| Impermanence                                                                                       | Agenix                                                                                                                                                                                              |
| -------------------------------------------------------------------------------------------------- | --------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| [Upstream repository](https://github.com/nix-community/impermanence)                               | [Upstream repository](https://github.com/ryantm/agenix)                                                                                                                                             |
| [README and module examples](https://github.com/nix-community/impermanence/blob/master/README.org) | [Official docs](https://ryantm.github.io/agenix/)                                                                                                                                                   |
| [NixOS wiki](https://wiki.nixos.org/wiki/Impermanence)                                             | [Tutorial](https://ryantm.github.io/agenix/tutorial/)                                                                                                                                               |
| [Erase your darlings](https://grahamc.com/blog/erase-your-darlings/)                               | [Flake installation](https://ryantm.github.io/agenix/install-via-flakes/)                                                                                                                           |
| [tmpfs root guide](https://elis.nu/blog/2020/05/nixos-tmpfs-as-root/)                              | [Module and CLI reference](https://ryantm.github.io/agenix/reference/)                                                                                                                              |
| [Impermanent NixOS](https://willbush.dev/blog/impermanent-nixos/)                                  | [Threat model](https://ryantm.github.io/agenix/threat-model-warnings/)                                                                                                                              |
| [Disko](https://github.com/nix-community/disko)                                                    | [Module source](https://github.com/ryantm/agenix/blob/main/modules/age.nix)                                                                                                                         |
| [NixOS manual](https://nixos.org/manual/nixos/stable/)                                             | [age](https://github.com/FiloSottile/age), [Agenix-rekey](https://github.com/oddlama/agenix-rekey), [SOPS-nix](https://github.com/Mic92/sops-nix), [NixOS wiki](https://wiki.nixos.org/wiki/Agenix) |

#### 46. Final assessment and research caveats

Strongly recommend Btrfs-backed ephemeral root with persistent logs and machine identities, ordinary Agenix with dedicated host/user identities and offline recovery, private encrypted secrets inputs, selectively configured Snapper and CI/CD without host decryption credentials. Introduce ephemeral home and Agenix-rekey later if justified. Community findings are qualitative (Keenable SELECT's search merged 960 unique results, not 960 verified configurations); only a subset of concrete practices was reviewed. No configuration snippet was executed on the target machine; multi-NVMe topology, app paths, boot ordering and pinned revisions require verification. Do not treat root resets or secret deployment as a sandbox.

---

## 16 / SSH & GNUPG — Protecting GitHub SSH and GnuPG credentials with Agenix

> **Follow-up request:** Can agenix be used to protect ssh related private keys and gnupg passwords for github accounts? Like the `~/.ssh` and `~/.gnupg` folders

### 1. What Agenix can protect

Yes: Agenix can encrypt individual SSH private keys, GnuPG exported signing keys/subkeys and GitHub credentials. Do not automatically encrypt and restore entire mutable key directories; combine Agenix, Impermanence, LUKS2, Home Manager and native agents. A passphrase is different from a private key and GitHub account password. GitHub SSH authentication, SSH commit signing and OpenPGP signing are distinct capabilities.

| File or credential                    | Recommended management                                         |
| ------------------------------------- | -------------------------------------------------------------- |
| GitHub SSH authentication private key | Agenix, retain passphrase                                      |
| GitHub SSH signing private key        | Separate key via Agenix                                        |
| GPG signing private key               | Agenix-encrypted export with deliberate import mechanism       |
| SSH/GPG passphrase                    | Human input via agents/Pinentry; avoid automatic co-deployment |
| GitHub PAT                            | Agenix where runtime file is supported; limit scope/expiry     |
| GitHub CLI OAuth credentials          | Native credential storage; containment                         |
| `~/.ssh/config`                       | Home Manager                                                   |
| `~/.ssh/known_hosts`                  | Declarative or persistence                                     |
| GnuPG trust database                  | Impermanence, trusted backup                                   |
| Entire `~/.ssh` or `~/.gnupg`         | Not recommended as a single Agenix secret                      |

### 2. SSH directory and runtime deployment

| Path under `~/.ssh`                      | Policy                                                |
| ---------------------------------------- | ----------------------------------------------------- |
| `id_ed25519`, `github`, `github_signing` | Separate encrypted private key files with passphrases |
| `*.pub`                                  | Public keys; consider metadata privacy                |
| `config`                                 | Home Manager                                          |
| `known_hosts`                            | Declarative verification or Impermanence              |
| `authorized_keys`                        | NixOS for incoming SSH; public key data               |

Home Manager example:

```nix
{ config, ... }:
{
  age.identityPaths = [
    "${config.home.homeDirectory}/.local/share/agenix/identity"
  ];
  age.secrets.github-ssh = {
    file = ../../secrets/github-ssh.age;
    path = "${config.home.homeDirectory}/.ssh/github";
    mode = "0400";
    symlink = true;
  };
}
```

### 3. GnuPG directory and signing keys

| Path under `~/.gnupg`        | Policy                                                                |
| ---------------------------- | --------------------------------------------------------------------- |
| `private-keys-v1.d/`         | Sensitive agent-managed key material; protect, do not blindly replace |
| `openpgp-revocs.d/`          | Protect revocation certificates and back up offline                   |
| Public key database          | Persist as needed                                                     |
| `trustdb.gpg`                | Persist/reconstruct trusted ownertrust intentionally                  |
| `gpg.conf`, `gpg-agent.conf` | Home Manager                                                          |
| Agent sockets                | Runtime only; restrict access                                         |

| Approach                                                     | Benefits                                              | Complexity  |
| ------------------------------------------------------------ | ----------------------------------------------------- | ----------- |
| Persistent `.gnupg` on LUKS                                  | Conventional encrypted storage, passphrases           | Low         |
| Agenix-encrypted signing-subkey export, ephemeral GnuPG home | Reproducible recovery and separate ciphertext         | Medium–high |
| Hardware-backed signing                                      | Private signing key need not be stored on workstation | Medium      |

### 4. Passphrase separation

Automatically delivering both the private key and its passphrase to the same user or process weakens independent protection. Keep SSH and GnuPG passphrases human-entered through SSH agent, GPG agent and Pinentry.

### 5. Avoid circular identity dependencies

The key used by Agenix to decrypt ciphertext cannot be available only through that same ciphertext. Keep a separate dedicated decryption identity on protected LUKS persistent storage, outside Git and the Nix store. Keep a separately authorized recovery identity offline.

### 6. Protect credentials from coding agents

Agenix is encryption and runtime deployment, not mandatory process access control. Protect direct and backing paths, aliases and sockets:

```text
~/.ssh/
~/.gnupg/
~/.local/share/agenix/
/run/agenix/
/run/agenix.d/
/run/user/<UID>/agenix/
/run/user/<UID>/agenix.d/
/persist/keys/
/persist/home/<username>/.ssh/
/persist/home/<username>/.gnupg/
```

| Threat                                             | Agenix alone?                          |
| -------------------------------------------------- | -------------------------------------- |
| Repository cloned / ciphertext copied              | Protects under encryption threat model |
| Powered-off encrypted SSD theft                    | LUKS primarily                         |
| Agent reading deployed key or decryption identity  | No                                     |
| Agent using SSH socket or requesting GPG signature | No                                     |
| Unrestricted malware under same UID or root        | No                                     |

### 7. Proposed credential architecture

| Component                        | Responsibility                                               |
| -------------------------------- | ------------------------------------------------------------ |
| Agenix                           | Encrypted storage and runtime deployment                     |
| Impermanence                     | Stable decryption identities and selected state              |
| Home Manager                     | Git, SSH and GnuPG configuration                             |
| LUKS2                            | Encryption of persistent storage                             |
| SSH agent / GPG agent / Pinentry | Authentication, signing and passphrase handling              |
| AppArmor / Nono / systemd        | Tested process-level restrictions; protect sockets and paths |
| Offline backup                   | Recovery of identities, revocation material and credentials  |
| Optional YubiKey                 | Hardware-backed authentication/signing                       |

### 8. Hardware-backed keys

GitHub supports SSH and OpenPGP commit signing. A compatible hardware-backed SSH signing key may replace software GPG signing where OpenPGP compatibility is not required.

### 9. Final credential policy

Deploy individual SSH credentials via Agenix while retaining passphrase protection; keep GitHub authentication separate from commit signing. For GnuPG, keep primary private key offline and deploy only necessary signing subkeys if using software keys; consider hardware. Do not co-deploy passphrases by default. Persist the separate identity under LUKS, maintain offline recovery, manage configs declaratively, and selectively retain mutable keyring state. Explicitly restrict coding agents from private key paths, decryption identities and unrestricted agent sockets.

---

_NixOS research dossier · Configuration, CI/CD, AppArmor, Impermanence, Agenix and credentials · Conversation consolidation · November 2026_
