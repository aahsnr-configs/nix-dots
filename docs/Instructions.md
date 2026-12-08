# `nix-dots` — Complete Setup, Operations & Reference Guide

- Update all flake inputs (including CachyOS kernel):  
  `nix flake update`

- Then rebuild/switch as usual:
  `sudo nixos-rebuild switch --flake .#<host>`

Authoritative operational handbook for the `nix-dots` NixOS + Home Manager flake (`x86_64-linux`, user `ahsan`, `stateVersion = "27.05"`).

---

## 1. Repository & Host Architecture

| Host           | Role & Hardware                                               | Root & Storage                                                                                                                                                              | Host-Specific Modules                                                                                                                                                                 |
| :------------- | :------------------------------------------------------------ | :-------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | :------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ |
| **`aevora`**   | Desktop — Intel 13th gen (Raptor Lake) + RTX 2080 Ti (Turing) | Ephemeral `tmpfs` `/` (`4G`) + dual-NVMe LUKS2 → LVM (`vg0`) → `16G` swap LV + Btrfs (`@persist`, `@home`, `@nix`, `@log`, `@tmp`, `@persist-snapshots`, `@home-snapshots`) | [`hosts/aevora/configuration.nix`](../hosts/aevora/configuration.nix), [`hosts/aevora/disko.nix`](../hosts/aevora/disko.nix), [`hosts/aevora/storage.nix`](../hosts/aevora/storage.nix), [`hosts/aevora/preservation.nix`](../hosts/aevora/preservation.nix) |
| **`zephyrus`** | Laptop — ASUS ROG Zephyrus GA401 (AMD + NVIDIA RTX 3050 Ti Optimus, same CachyOS kernel & NVIDIA open `latest` driver as `aevora`) | Ephemeral `tmpfs` `/` (`4G`) + single-NVMe LUKS2 → LVM (`vg0`) → `16G` swap LV + Btrfs (`@persist`, `@home`, `@nix`, `@log`, `@tmp`, `@persist-snapshots`, `@home-snapshots`), `finegrained = true`, `power-profiles-daemon`, `AQ_DRM_DEVICES` AMD-first pin, closed/loopback-only SSH `:47`, AC-only `nixos-upgrade` & `beesd@root` | `nixos-hardware.nixosModules.asus-zephyrus-ga401`, [`hosts/zephyrus/configuration.nix`](../hosts/zephyrus/configuration.nix), [`hosts/zephyrus/disko.nix`](../hosts/zephyrus/disko.nix), [`hosts/zephyrus/storage.nix`](../hosts/zephyrus/storage.nix), [`hosts/zephyrus/preservation.nix`](../hosts/zephyrus/preservation.nix) |

### Key Directories

- [`flake.nix`](../flake.nix) / [`flake.lock`](../flake.lock) — Flake inputs, overlays, `nixosConfigurations`, `diskoConfigurations.{aevora,zephyrus}`, `lib.{mkHost,mkAevoraUsb,upstream,upstreamMeta,upstreamIntrospect}`, `checks`, `devShells`, and `apps` (`lab-*`, `closure-audit`, `pr-telemetry`, `offline-seed`, `hetzner-burst`, `update-*`).
- [`hosts/default.nix`](../hosts/default.nix) — Authoritative host definitions built via [`nix/lib/mkHost.nix`](../nix/lib/mkHost.nix) with integrated Home Manager wiring.
- [`nix/`](../nix/checks/default.nix) — Zero-VM 6-Pillar verification, simulation & distribution engine (`lib/`, `checks/contracts/`, `checks/artifacts/`, `labs/`, `cache/`, `infra/hetzner-burst/`).
- [`modules/system/default.nix`](../modules/system/default.nix) — Active NixOS system module import list.
- [`modules/home/default.nix`](../modules/home/default.nix) — Active Home Manager module import list.
- [`pkgs/manifest.nix`](../pkgs/manifest.nix), [`pkgs/lock.json`](../pkgs/lock.json), [`pkgs/lib.nix`](../pkgs/lib.nix) & [`overlays/default.nix`](../overlays/default.nix) — Single-list upstream package override manifest + auto-generated lockfile (supports top-level & dotted paths, auto-detects latest stable upstream releases from `nixpkgs` metadata, clears caught-up entries automatically, and enforces a `lib.versionOlder` no-downgrade guard; see [`pkgs/README.md`](../pkgs/README.md)).
- [`secrets.nix`](../secrets.nix) & [`modules/system/secrets/default.nix`](../modules/system/secrets/default.nix) — `agenix` recipient keys and runtime secret declarations.
- [`tests/agent-home-modules.nix`](../tests/agent-home-modules.nix), [`tests/apparmor-profiles.nix`](../tests/apparmor-profiles.nix), [`tests/security-hardening.nix`](../tests/security-hardening.nix) & [`tests/gaming.nix`](../tests/gaming.nix) — Focused Home Manager, AppArmor (`apparmor_parser`), security hardening, and gaming evaluation tests.

---

## 2. Installation, Rebuilding & System Upgrades

### Fresh Bare-Metal / VirtualBox Install (`aevora`)

See [`docs/INSTALL_RUNBOOK.md`](INSTALL_RUNBOOK.md) for the full LUKS2 dual-NVMe `disko-install` one-liner and quick install steps, [`docs/VM.md`](VM.md) for step-by-step VirtualBox 7.x hardware emulation (`VBoxManage` script, dual NVMe/SATA SSDs, `x86_64-v3` CPU profile, TPM 2.0, and the Hyprland + Noctalia `VMSVGA` VM override), and [`docs/TESTING.md`](TESTING.md) for the plain-English non-VM testing, `nixos-rebuild test`, `specialisation`, external-SSD rehearsal, and rollback guide.

### Applying Configuration Changes

Home Manager is integrated into each NixOS host (do **not** run a separate `home-manager switch`). Always stage newly created files first so Nix flakes can see them:

```bash
# Stage new/modified files (never stage plaintext private keys or .env files)
git status --short
git add <new-or-changed-paths>

# Apply on aevora
sudo nixos-rebuild switch --flake .#aevora

# Apply on zephyrus
sudo nixos-rebuild switch --flake .#zephyrus
```

### Automatic Upgrades, Binary Caches & Garbage Collection

Configured in [`modules/system/nix/default.nix`](../modules/system/nix/default.nix):

- **Auto-upgrade:** `system.autoUpgrade` builds `github:aahsnr-configs/nix-dots` daily at `04:00` (+ up to `45min` jitter) with `operation = "boot"` and `allowReboot = false` (new generation activates on your next reboot). On `zephyrus`, `nixos-upgrade.service` is gated by `ConditionACPower = true` so wake-ups on battery never trigger heavy rebuilds (note: with `Persistent = true`, a missed `04:00` run skipped on battery does not retry later that same day when plugged into AC).
- **Binary caches:** `cache.nixos.org`, Determinate FlakeHub, `nix-community`, `nixpkgs-unfree`, `cache.numtide.com`, and `cache.lantian.pub/lantian` (for `nix-cachyos-kernel`). *(Note: `cuda-maintainers.cachix.org` and unused `yazi.cachix.org` were removed.)*
- **Opt-in LAN/Tailscale Harmonia Cache & Remote Builder ([`modules/system/nix/cache-server.nix`](../modules/system/nix/cache-server.nix)):** Disabled by default (`nixDots.nixCacheServer.enable = false`). Once `aevora` is installed on bare metal, enabling it serves a signed Harmonia cache (`services.harmonia.cache`) and an optional `ssh-ng://nix-builder` remote builder to `zephyrus` and Live ISOs with zero cloud cost and full private unfree-package safety.
- **Garbage collection:** Automatic daily `nix.gc` deletes generations older than `14d`; store auto-frees up to `1GiB` if `< 100MiB` remains.
- **Deduplication:** Both `aevora` and `zephyrus` disable `nix.settings.auto-optimise-store` (via [`modules/system/storage/btrfs.nix`](../modules/system/storage/btrfs.nix)) because Btrfs `beesd` deduplicates across `/nix` at the block level (gated by `ConditionACPower = true` on `zephyrus`).

---

## 3. Impermanence & `agenix` Secrets Activation (Phase 2)

Both `aevora` and `zephyrus` mount `/` as an ephemeral `tmpfs` (`4G`) and preserve state via `preservation` ([`modules/system/storage/preservation.nix`](../modules/system/storage/preservation.nix) + [`hosts/aevora/preservation.nix`](../hosts/aevora/preservation.nix) / [`hosts/zephyrus/preservation.nix`](../hosts/zephyrus/preservation.nix)), while `@home` remains persistent on Btrfs. `agenix` ([`modules/system/secrets/default.nix`](../modules/system/secrets/default.nix)) is wired with `nixDots.secrets.enable = false` initially because Nix flakes require every referenced `.age` file to exist and be Git-tracked.

Complete the steps below **once** to encrypt your secrets and activate Phase 2.

### Step 1: Collect Public SSH Recipient Keys

1. **Create (or reuse) an offline admin/recovery Ed25519 key** (store its private key in your password manager / offline backup — never commit it):
   ```bash
   ssh-keygen -t ed25519 -a 100 -C "admin@recovery" -f ~/.ssh/id_ed25519_agenix_admin
   cat ~/.ssh/id_ed25519_agenix_admin.pub
   ```
2. **Read each host's SSH host public key**:
   ```bash
   # On aevora and zephyrus (persisted on @persist):
   cat /persist/etc/ssh/ssh_host_ed25519_key.pub
   ```
3. **Paste all 3 public keys into [`secrets.nix`](../secrets.nix)** replacing the `REPLACE_WITH_*` placeholders (`admin`, `aevora`, `zephyrus`).

### Step 2: Populate Non-Secret GitHub Public Keys (`allowed_signers`)

Copy each single-line public key (`ssh-ed25519 AAAA...`) from `~/.ssh/id_ed25519_aahsnr_{configs,personal,work,common,halcyon}.pub` into the matching `publicKey = "...";` field in [`modules/home/git/default.nix`](../modules/home/git/default.nix). Home Manager will declaratively generate `~/.ssh/id_ed25519_aahsnr_*.pub` and `~/.config/git/allowed_signers`.

### Step 3: Encrypt All Secrets into `secrets/*.age`

Run from the root of `nix-dots` (prefix with `nix run github:ryantm/agenix --` if `agenix` is not yet in `PATH`):

```bash
mkdir -p secrets

# 1. User login password hash (REQUIRED for ephemeral / on aevora)
mkpasswd -m yescrypt
agenix -e secrets/ahsan-password.age   # paste the single yescrypt hash line

# 2. Multi-account GitHub Ed25519 private keys (ported from git-setup v7.0.0)
for acc in configs personal work common halcyon; do
  age -R <(grep -oE 'ssh-ed25519 [^"]+' secrets.nix) \
    -o "secrets/ssh-key-${acc}.age" \
    "$HOME/.ssh/id_ed25519_aahsnr_${acc}"
done
# Or run `agenix -e secrets/ssh-key-<acc>.age` interactively for each account.

# 3. Optional secrets (encrypt only the ones you want to enable):
agenix -e secrets/gemini-api-key.age             # single line, no `export` prefix
agenix -e secrets/nix-access-tokens.age          # `access-tokens = github.com=ghp_...`
agenix -e secrets/atuin-key.age                  # contents of ~/.local/share/atuin/key
agy-auth export-age                              # encrypt live GNOME Keyring OAuth token -> secrets/antigravity-oauth-token.age
agenix -e secrets/antigravity-adc.age            # Google Cloud ADC / service-account JSON (for auth.mode = "adc")
agenix -e secrets/antigravity-plugin-secrets.age # optional ~/.config/antigravity/plugin-secrets.json
```

### Step 4: Back Up & Move Existing Plaintext SSH Private Keys

`agenix` decrypts secrets into `/run/agenix/<name>` (unswappable `ramfs`, mode `0400`), and `systemd-tmpfiles` creates symlinks at `/home/ahsan/.ssh/id_ed25519_aahsnr_<account>` (and `~/.local/share/atuin/key` if enabled) pointing to `/run/agenix/<name>` after `@home` is mounted. Move existing plaintext private keys into an offline/encrypted backup first so symlinks do not collide:

```bash
mkdir -p ~/ssh-key-backup && chmod 700 ~/ssh-key-backup
mv ~/.ssh/id_ed25519_aahsnr_{configs,personal,work,common,halcyon} ~/ssh-key-backup/
```

### Step 5: Stage `.age` Files, Enable Secrets & Rebuild

```bash
git add secrets.nix secrets/*.age
git status --short   # verify ONLY *.age and *.nix are staged
```

Enable `nixDots.secrets` in [`hosts/default.nix`](../hosts/default.nix) (or [`modules/system/secrets/default.nix`](../modules/system/secrets/default.nix)):

```nix
nixDots.secrets = {
  enable = true;
  # Optional secrets you encrypted:
  # geminiApiKey.enable = true;
  # nixAccessTokens.enable = true;
  # atuinKey.enable = true;
  # antigravityOauth.enable = true;
  # antigravityAdc.enable = true;
  # antigravityPluginSecrets.enable = true;
};
```

Then rebuild:

```bash
sudo nixos-rebuild switch --flake .#aevora   # or .#zephyrus
```

### Step 6: Verification & Disaster Recovery

```bash
findmnt / /persist /home /nix /var/log
ls -la /run/agenix ~/.ssh/id_ed25519_aahsnr_*
echo "$SSH_AUTH_SOCK" && ssh-add -l
sudo snapper list-configs
systemctl status beesd@root.service
```

- **Rekeying after adding/rotating a host key:** Update the `.pub` key in [`secrets.nix`](../secrets.nix), run `agenix -r -i ~/.ssh/id_ed25519_agenix_admin`, and commit the updated `secrets/*.age` files.
- **Bare-metal recovery on `aevora`:** Install via Disko, add `/persist/etc/ssh/ssh_host_ed25519_key.pub` to `secrets.nix`, rekey with `agenix -r -i <admin_key>`, push, and rebuild.
- **Mutable credentials (kept on `@home` / `@persist`, not `agenix`):** NetworkManager Wi-Fi profiles (`/etc/NetworkManager/system-connections`), Bluetooth pairings (`/var/lib/bluetooth`), `rclone` OAuth tokens (`~/.config/rclone/rclone.conf`), `gh` CLI login (`~/.config/gh/hosts.yml`), GNOME Keyring (`~/.local/share/keyrings`), and Antigravity/Gemini OAuth (`~/.gemini/`).

---

## 4. Application Sandboxing: NixPak (GUI), Bubblewrap (CLI) & AppArmor (MAC)

`nix-dots` uses a three-layer sandbox to isolate persistent `@home` credentials (`~/.ssh`, `/run/agenix`, `~/.config/rclone`, `~/.config/gh`, `~/.gemini`, `~/.gnupg`, keyring, `~/Git/*/.env`), persistence paths (`~/bin`, `~/go/bin`, `.git/hooks`, `.envrc`), and local privilege-escalation sockets (`/nix/var/nix/daemon-socket`, `/run/libvirt`, rootless `podman.sock`) from untrusted content, third-party plugins, and proprietary desktop apps.

### Layer 1: NixPak GUI Sandboxes ([`modules/home/nixpak/`](../modules/home/nixpak/default.nix))

All wrapped apps run with a cleared environment, method-filtered `xdg-dbus-proxy` portals, per-app `/tmp`, private `/dev/shm`, NVIDIA + Mesa GPU access, host fontconfig/themes, and `~/.local/cache` (`sloth.xdgCacheHome`).

| App                                     | Network Policy                                          | Writable Host Paths (beyond private `~/.var/app/<id>`)                            | Notes                                                                                                                                                                                                                                                                             |
| :-------------------------------------- | :------------------------------------------------------ | :-------------------------------------------------------------------------------- | :-------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| **`brave`**                             | Host loopback (`127.0.0.1` allowed for local dev)       | `~/.config/BraveSoftware/Brave-Browser`, `~/Downloads`                            | Secret Portal v12 cookies, media/screen-share portals, `BROWSER="brave"`                                                                                                                                                                                                          |
| **`brave-origin`**                      | `pasta` isolated loopback                               | `~/.config/BraveSoftware/Brave-Origin`, `~/Downloads`                             | Isolated backup browser, no media/camera grants                                                                                                                                                                                                                                   |
| **`obsidian`** & **`obsidian-offline`** | `pasta` (`obsidian`) / **`false`** (`obsidian-offline`) | `~/.config/obsidian` (`obsidian` only) + all non-dot top-level `~/*` folders (except `~/Git`, `~/bin`, `~/go`) | Dynamic default-deny dotfile `$HOME` via [`obsidian-home-bwrap.nix`](../modules/home/nixpak/modules/obsidian-home-bwrap.nix): open/create vaults in any folder under `~/` while 100% of dotfiles/secrets are invisible and dotfile persistence (`~/.zshenv`, `~/.ssh`) is blocked. `obsidian-offline` uses an isolated `appId` (`md.obsidian.ObsidianOffline`) and private config directory so it cannot hijack online Obsidian's `SingletonSocket` |
| **`zoom`**                              | `pasta` isolated loopback                               | `~/.zoom`, `zoom*.conf`, `~/Documents/Zoom`, `~/Downloads`                        | Hardened replacement for legacy `modules/home/zoom`: drops `~/Git`, injects `/.flatpak-info` into FHS bwrap, binds `/sys/class/drm` ro for screen-sharing                                                                                                                         |
| **`ferdium`**                           | `pasta` isolated loopback                               | `~/.config/Ferdium`, `~/Downloads`                                                | Wayland Ozone flags, screen-share/camera/inhibit/Secret portals, SNI tray, notifications, audio                                                                                                                                                                                   |
| **`ticktick`**                          | `pasta` isolated loopback                               | `~/.config/ticktick`, `~/Downloads`                                               | Wayland Ozone flags, SNI tray, notifications, audio                                                                                                                                                                                                                               |
| **`appflowy`**                          | `pasta` isolated loopback                               | `~/.local/share/AppFlowy`, `~/.config/appflowy`, `~/Documents`                    | File chooser, OpenURI, notifications                                                                                                                                                                                                                                              |
| **`onlyoffice-desktopeditors`**         | **`false` (offline)**                                   | `~/.config/onlyoffice`, `~/.local/share/onlyoffice`, `~/Documents`, `~/Downloads` | Fully offline local office editing; injects `/.flatpak-info` + X11 socket inside its FHS wrapper for Wayland/XWayland + portals                                                                                                                                                   |
| **`blender`**                           | `pasta` isolated loopback                               | `~/.config/blender`, `Documents`/`Downloads`/`Pictures`/`Videos`                  | Full NVIDIA + Mesa GPU, Wayland + X11 fallback, audio                                                                                                                                                                                                                             |
| **`mpv`**                               | `pasta` isolated loopback                               | `~/.config/mpv`, `~/.local/cache/mpv`, `~/.local/state/mpv`                       | Bundles `mpris`, `thumbnail`, `sponsorblock` scripts; media dirs (including Desktop, `~/Tmp`, `/run/media`) read-only; HM `mpv.conf` + Stylix Flamingo Haze preserved                                                                                                            |
| **`imv`** (+ `imv-dir`)                 | **`false` (offline)**                                   | Private XDG only                                                                  | Read-only `~/.config/imv` + media dirs (including Desktop, `/run/media`); custom vim keybinds + Stylix Flamingo Haze preserved; no audio/network                                                                                                                                 |
| **`transmission-qt`**                   | `pasta` isolated loopback                               | `~/.config/transmission`, `~/Downloads`                                           | Moved out of `modules/system/pkgs` so no unwrapped system binary shadows it                                                                                                                                                                                                       |

**Configurable NixPak options** (in Home Manager):

```nix
nixDots.sandbox = {
  enable = true;                 # false reverts to unwrapped packages
  brave.hostLoopback = true;     # false isolates Brave loopback with pasta too
  onlyoffice.network = false;    # true enables pasta-isolated network
  obsidian.excludeDirs = ["Git" "bin" "go"]; # remove "Git" if you open vaults inside ~/Git
};
```

**Hybrid Optimus (`zephyrus`) GPU behavior:** On `zephyrus` (`hardware.nvidia.prime.offload.enable = true`), NixPak leaves `/dev/nvidia*` unbound during normal app launches (except `blender`, which binds NVIDIA statically for CUDA/OptiX) so idle GUI apps do not wake the D3cold-suspended dGPU. Launching any NixPak app via `nvidia-offload <app>` dynamically forwards PRIME offload env vars and binds `/dev/nvidia*` on demand.

**Explicitly excluded from NixPak:** `bazaar` (FlatHub app store requires host Flatpak D-Bus/OSTree), `zen-browser` (HM/Stylix module + Firefox internal sandboxes), `schizofox` (uses its own outer bwrap sandbox on AMD-iGPU `zephyrus`; disabled only on NVIDIA-primary `aevora`), `zathura` (SyncTeX invokes `emacsclient`), `bitwarden-desktop`, `proton-vpn`, core dev toolchain (`emacs`, `nvim`, terminals, `yazi`, `lazygit`, `antigravity`, `llm-agents`), and container/VM runtimes (`podman`, `libvirt`, `virtualbox`). Zotero is intentionally omitted for now (to avoid `nixpkgs`'s EOL Firefox ESR 140 runtime) until packaged via a custom derivation.

### Layer 2: Raw Bubblewrap CLI Tools ([`modules/home/bwrap/default.nix`](../modules/home/bwrap/default.nix))

Built with `writeShellApplication` (`--unshare-all --new-session --die-with-parent --clearenv`, empty tmpfs `/home/sandbox` and `/tmp`, offline by default; refuses to bind-mount `$HOME` or `/` unless `--allow-home` is passed):

```bash
# Run any command offline with $PWD mounted read-only (default)
bwrap-run -- ls -la

# Allow writing inside $PWD and outbound pasta-isolated networking
bwrap-run --rw --pasta -- npm install

# Pass an extra read-only path or specific env var explicitly
bwrap-run --ro ~/Documents/ref --env LANG -- python3 script.py

# Drop into an interactive sandboxed shell in $PWD (--rw, offline by default)
bwrap-shell
bwrap-shell --pasta   # with isolated-loopback internet

# Inspect an untrusted download completely offline with $PWD read-only
bwrap-inspect pdftotext suspicious.pdf -
bwrap-inspect unzip -l archive.zip

# Stack Bubblewrap namespaces with an enforced AppArmor profile (fail-closed)
bwrap-run --aa-profile bwrap-offline-parser -- pdftotext suspicious.pdf -

# Transparently sandboxed repomix ($PWD rw, offline unless --remote is passed)
repomix               # runs offline in bwrap without access to ~/.ssh or $HOME
repomix --remote org/repo  # auto-enables --pasta isolated networking
```

Toggle via `nixDots.bwrap.enable = true;` (default `true`).

### Layer 3: Selective Enforced AppArmor Confinement ([`modules/system/security/apparmor/`](../modules/system/security/apparmor/default.nix) & [`modules/home/apparmor/`](../modules/home/apparmor/default.nix))

Declarative, **enforce-only** AppArmor MAC confinement (zero `complain` mode, enforced via Nix eval assertion) using `<abi/5.0>`, `enableCache = false` (avoids `/nix/store` `mtime=1` cache staleness), parallel `apparmor_parser --skip-cache` loading, removable media (`/run/media/*`) support for file/archive tools, and reinforced VFS link protections (`fs.protected_*`) in [`modules/system/kernel/hardening.nix`](../modules/system/kernel/hardening.nix).

- **Default-enabled (10 profiles, strictly `enforce`):**
  - System service: `clamav-freshclam` ([`services.nix`](../modules/system/security/apparmor/services.nix))
  - Path-attached offline CLI parsers (zero network, fontconfig + Yazi cache & `/run/media/*` enabled): `poppler-info` (`pdfinfo`, read-only), `poppler-utils` (`pdftotext`, `pdftoppm`, `pdfimages`), `resvg`, `file` (read-only libmagic classifier across non-secret paths, zero writes/exec/network), `unzip` (`unzip`, `zipinfo`), `p7zip` (`pkgs.p7zip.lib/lib/p7zip/{7z,7za,7zr}` real ELFs), `cabextract` ([`profiles-cli.nix`](../modules/system/security/apparmor/profiles-cli.nix))
  - Named `aa-exec` profiles (active only when invoked via `aa-run` or `bwrap-run --aa-profile`): `bwrap-offline-parser`, `ai-agent-restricted`
- **Opt-in presets (11 profiles, `enable = false` by default — flip to `true` or use `profileOverrides` to enforce):**
  - Services (`nixDots.apparmor.services.<name>.enable = true`): `ratbagd`, `avahi-daemon`, `ipp-usb`, `flatpak-repo`, `chronyd`
  - Path-attached NixOS CLI tools (`nixDots.apparmor.applications.<name>.enable = true`): `wget`, `jq` (read-only), `imagemagick` (`bin/magick`), `ffmpeg` (`ffmpeg`, `ffprobe`)
  - Path-attached Home Manager apps: `rclone` (`bin/.rclone-wrapped` + isolated `Cx -> fusermount3` child profile), `zathura` (`${pkgs.zathuraPkgs.zathura_core.bin}/bin/zathura` + SyncTeX `emacsclient`) in Home Manager `nixDots.apparmor.applications`
- **D-Bus note:** Locked `dbus-broker` v37 does not mediate AppArmor D-Bus peer rules (`services.dbus.apparmor` remains `"disabled"` while `services.dbus.implementation = "broker"`). Non-D-Bus profiles still block bus sockets directly, NixPak GUI apps use `xdg-dbus-proxy`, and profiles emit `<abi/5.0>` for future `dbus-broker` AppArmor support (or if switching to `services.dbus.implementation = "dbus"`).
- **Boot recovery:** `specialisation.no-apparmor` (enabled by default via `nixDots.apparmor.recoverySpecialisation`) adds a `no-apparmor` `systemd-boot` entry that cleanly disables both AppArmor and `auditd` (`apparmor=0`, `audit=0`) without leaving broken `Requires=apparmor.service` unit bindings.
- **Usage & diagnostics:**
  ```bash
  # Launch a command under a named enforced profile (fail-closed)
  aa-run ai-agent-restricted -- gemini
  bwrap-run --aa-profile bwrap-offline-parser -- pdftotext suspicious.pdf -

  # Check kernel AppArmor state, nixdots-* enforce/complain counts, and grouped AVC denials
  sudo nixdots-aa-status
  sudo aa-status
  ```
  With `auditd` active ([`modules/system/security/auditd.nix`](../modules/system/security/auditd.nix)), AppArmor AVC denials are recorded to `/var/log/audit/audit.log` and summarized automatically by both `sudo nixdots-aa-status` and `sudo nixdots-audit-report`.

### Post-Rebuild Sandbox Smoke Tests

```bash
# 1. CLI secret isolation (must fail with No such file or directory)
bwrap-run -- ls -la ~/.ssh /run/agenix

# 2. AppArmor enforce-mode verification (zero complain profiles; secret read denied)
sudo nixdots-aa-status
pdftotext ~/.ssh/config - 2>&1 | head -n 3   # expected: Permission denied
bwrap-run --aa-profile bwrap-offline-parser -- cat /proc/self/attr/current

# 3. Check Brave GPU & v12 Secret Portal cookie encryption
# Open brave://gpu in Brave, and verify:
jq '.os_crypt.portal.prev_init_success' ~/.config/BraveSoftware/Brave-Browser/"Local State"

# 4. Verify XDG MIME opens sandboxed Brave, imv, mpv, and Zoom
xdg-open https://example.com
```

---

## 5. Multi-Account Git, SSH & Keyring

Configured in [`modules/home/git/default.nix`](../modules/home/git/default.nix), [`modules/home/keyring/default.nix`](../modules/home/keyring/default.nix), and [`modules/system/openssh/default.nix`](../modules/system/openssh/default.nix):

- **5 Declarative GitHub Accounts** (ported from `git-setup` v7.0.0):
  - `~/Git/configs/` → `configs` (`aahsnr-configs`)
  - `~/Git/personal/` → `personal` (`aahsnr-personal`)
  - `~/Git/work/` → `work` (`aahsnr-work`)
  - `~/Git/common/` → `common` (`aahsnr-common`)
  - `~/Git/halcyon/` → `halcyon` (`halcyon-linux`)
  - Each directory automatically sets `user.email`, plus `core.sshCommand` once `nixDots.secrets.enable = true` and SSH commit signing (`user.signingkey`, `gpg.format = ssh`) once both `nixDots.secrets.enable = true` and `publicKey` are populated (so Phase 1 commits and pushes work immediately without keys).
- **Verify per-repo identity & SSH keys:**
  ```bash
  for acc in configs personal work common halcyon; do
    ssh -i "$HOME/.ssh/id_ed25519_aahsnr_${acc}" -o IdentitiesOnly=yes -T git@github.com || true
  done
  git -C ~/Git/configs/nix-dots config --get user.email
  git -C ~/Git/configs/nix-dots config --get core.sshCommand
  ```
- **Keyring & SSH agent:** `gnome-keyring` handles `secrets` only (`components = ["secrets"]`), while `services.ssh-agent.enable = true` owns `SSH_AUTH_SOCK` cleanly without `gpg-agent` conflicts.
- **OpenSSH server:** Listens on **port `47`**, key-only (`PasswordAuthentication = false`, `PubkeyAuthentication = true`, `PermitRootLogin = "no"`, `AllowUsers = ["ahsan"]`, `PermitTunnel = false`, `PermitUserEnvironment = false`, `GatewayPorts = "no"`, `LoginGraceTime = 30`, `AllowAgentForwarding = false`, `X11Forwarding = false`).

---

## 6. Desktop, Kernel, Hardware & Printing

- **Kernel & Swap:** `nix-cachyos-kernel` (`linuxPackages-cachyos-latest-lto-x86_64-v3`) with `systemd-boot`, Plymouth `square_hud`, TuneD (`tuned-ppd`) on `aevora` and `power-profiles-daemon` + `asusd` on `zephyrus` (with `asusctl 6.5.0`, inspect `/etc/asusd/asusd.ron` after first boot and set `change_platform_profile_on_ac`, `change_platform_profile_on_battery`, and `platform_profile_linked_epp` to `false` so `asusd` and `power-profiles-daemon` never race on CPU EPP; see optional `NVreg_EnableS0ixPowerManagement = 1` / `mt7921e.disable_aspm=Y` knobs and Linux 7.3 RTD3 check `/proc/driver/nvidia/gpus/*/power` if testing `s2idle` on `zephyrus`), and `zramSwap` (`zstd`, `50%` RAM, priority `100`) paired with `aevora`'s `16G` NVMe swap LV (priority `10`, `vm.swappiness = 100`, `vm.page-cluster = 0`).
- **Wayland Compositor & Shell:** Hyprland (`hy3`, `hyprland-scroll-overview`, `pyprland` — with conditional Hyprland 0.57 compatibility patches in [`modules/home/hypr/plugins.nix`](../modules/home/hypr/plugins.nix) and [`modules/home/hypr/patches/scrolloverview-hyprland-0.57.patch`](../modules/home/hypr/patches/scrolloverview-hyprland-0.57.patch), plus `AQ_DRM_DEVICES=/dev/dri/amd-igpu:/dev/dri/nvidia-dgpu` via udev symlinks on `zephyrus`) + Noctalia Shell v5 (adds the `battery` bar widget, `ui_scale = 1.0`, and `screen-off` idle timer on `zephyrus`; place your wallpaper at `~/Pictures/Wallpapers/astronaut.png`) + Noctalia Greeter (`greetd` PAM unlocks GNOME Keyring automatically; passwordless wallpaper/layout sync for `ahsan`) + Luciole file manager.
- **Theming:** Stylix (`Flamingo Haze` Base24 palette, `JetBrainsMono Nerd Font`, `Inter`, `Bibata-Modern-Ice` cursor) themes GTK, Qt, Hyprland, Zen Browser, terminals, editors, and CLI tools declaratively (with Noctalia Shell templates scoped strictly to `luciole` so Stylix/HM symlinks are never overwritten).
- **Dynamic Linker (`nix-ld`):** `programs.nix-ld.enable = true` ([`modules/system/misc/default.nix`](../modules/system/misc/default.nix)) provides standard C/SSL/zlib libraries so unpatched prebuilt binaries downloaded by `uv`, `pixi`, `asdf`, or language servers run cleanly on NixOS.
- **HP Printing & Scanning** ([`modules/system/printing/default.nix`](../modules/system/printing/default.nix)):
  - CUPS (`hplipWithPlugin`, `browsing = false`, `browsed.enable = false` so `cups-browsed.service` stays disabled), `avahi` (`nssmdns4`, `openFirewall = false` with LAN-scoped `udp/5353` firewall rules denying guests/containers/VPNs, and `deny-interfaces = ["wgpia0" "tun0" "virbr0" "podman0" "proton0"]`; note `ipp-usb` enables local Avahi user-service publishing for USB IPP discovery while HINFO/workstation/domain publishing stays off), `ipp-usb`, `hardware.sane` (`hplipWithPlugin` + `sane-airscan`), and `system-config-printer` are preconfigured.
  - First-time HP printer setup: run `hp-setup` (CLI/GUI) or open `system-config-printer`; diagnose with `hp-check` or `scanimage -L`.

---

## 7. Emacs, Neovim, VS Code & TeX Live

### Emacs (`modules/home/emacs/`)

- **Binary & packages architecture:**
  - **Emacs binary:** `inputs.emacs-overlay.packages.<system>.emacs-igc-pgtk` (Pure GTK native Wayland + MPS incremental/generational garbage collector). `emacs-overlay` intentionally omits `inputs.nixpkgs.follows = "nixpkgs"` in [`flake.nix`](../flake.nix) so the pre-built `emacs-igc-pgtk` binary matches `nix-community`'s Hydra lock and hits `https://nix-community.cachix.org` without local C/native-comp rebuilds.
  - **Elisp & native packages:** [`modules/system/nix/default.nix`](../modules/system/nix/default.nix) applies `emacs-overlay.overlays.package` (refreshed every 8 hours from upstream MELPA, GNU ELPA, and NonGNU ELPA). Package selection and the 9 custom upstream GitHub packages (absent from MELPA/ELPA and pinned as `flake = false` inputs in [`flake.nix`](../flake.nix)) live in [`modules/home/emacs/packages.nix`](../modules/home/emacs/packages.nix), with minimal compile-time overrides (`LSP_USE_PLISTS=true` and patching `emacs-zmq` so `emacs_module_init` preserves MPS's `SIGSEGV` barrier handler) in [`modules/home/emacs/overrides.nix`](../modules/home/emacs/overrides.nix).
  - **Native Elisp configuration:** All 14 config files under [`modules/home/emacs/config/`](../modules/home/emacs/config/init.el) are plain `.el` files (shared macros live in [`modules/home/emacs/config/ar-macros.el`](../modules/home/emacs/config/ar-macros.el)) backed by a single Nix-generated `ar-nix-env.el` exporting Stylix palette colors and XDG fallback paths, compiled into `ar-emacs-config`. Because MPS IGC handles memory collection incrementally, `gcmh` is not installed and legacy `gc-cons-*` tuning in [`early-init.el`](../modules/home/emacs/config/early-init.el) is guarded behind `(unless (featurep 'mps) ...)`.
- Restart the user daemon after a rebuild so it picks up the new `emacs-igc-pgtk` binary, `LSP_USE_PLISTS=true`, and compiled `ar-emacs-config`:
  ```bash
  systemctl --user restart emacs
  ```
- **`agent-shell` (`SPC o a p` / `SPC o a g` / `SPC o a a`):** Uses `GEMINI_API_KEY` automatically if exported (e.g., via `agenix` `geminiApiKey`) or reads `/run/agenix/gemini-api-key` directly, otherwise falls back to interactive OAuth (`:login t`; run `gemini` once in a terminal for OAuth).
- **`gptel` (`SPC o a ...`):** Uses `GEMINI_API_KEY`, `/run/agenix/gemini-api-key`, or `~/.authinfo.gpg` for `generativelanguage.googleapis.com`.
- **Migrating from Bazzite / Elpaca:** Back up or delete leftover `~/.local/share/emacs/elpaca` or `~/.emacs.d` so they do not shadow Nix-managed `~/.config/emacs`.
- **Updating & adding Emacs packages:**
  - Weekly updates are unified into [`.github/workflows/flake-update.yml`](../.github/workflows/flake-update.yml). To update manually:
    ```bash
    nix flake update emacs-overlay
    # Or update one of the 9 custom GitHub inputs (e.g., emacs-denote-merge):
    nix flake update emacs-denote-merge
    ```
  - To add a MELPA / GNU ELPA / NonGNU ELPA package: add its name to `archivePackageNames` in [`modules/home/emacs/packages.nix`](../modules/home/emacs/packages.nix).
  - To add a GitHub package absent from MELPA/ELPA: add a `flake = false` input `emacs-<name>` to [`flake.nix`](../flake.nix), add its recipe entry to `customSpecs` in [`modules/home/emacs/packages.nix`](../modules/home/emacs/packages.nix), and run `nix flake lock`.
- **Validate that Emacs packages are pulled from `emacs-overlay` (not stale `nixpkgs`):**
  1. Confirm `elpaPackages`, `nongnuPackages`, and `melpaPackages` resolve directly from `inputs.emacs-overlay` (and compare against plain `inputs.nixpkgs`):
     ```bash
     nix eval --no-write-lock-file --json '.#nixosConfigurations.aevora' --apply 'cfg: let
       ep = cfg.pkgs.emacsPackagesFor cfg.config.home-manager.users.ahsan.programs.emacs.package;
       overlayStore = toString cfg._module.specialArgs.inputs.emacs-overlay;
       overlayMelpa = builtins.fromJSON (builtins.readFile "${overlayStore}/repos/melpa/recipes-archive-melpa.json");
       magitRecipe = builtins.head (builtins.filter (x: x.ename == "magit") overlayMelpa);
       nixpkgsPlain = import cfg._module.specialArgs.inputs.nixpkgs { system = "x86_64-linux"; };
       epPlain = nixpkgsPlain.emacsPackagesFor nixpkgsPlain.emacs-pgtk;
     in {
       emacsOverlayStore = overlayStore;
       elpaFromOverlay = builtins.substring 0 (builtins.stringLength overlayStore) (builtins.unsafeGetAttrPos "vertico" ep.elpaPackages).file == overlayStore;
       nongnuFromOverlay = builtins.substring 0 (builtins.stringLength overlayStore) (builtins.unsafeGetAttrPos "evil" ep.nongnuPackages).file == overlayStore;
       melpaMagitRevMatchesOverlay = (ep.melpaPackages.magit.src.rev or "") == magitRecipe.unstable.commit;
       overlayMagitVer = ep.melpaPackages.magit.version;
       nixpkgsMagitVer = epPlain.melpaPackages.magit.version;
     }'
     ```
     All three `*FromOverlay` / `*MatchesOverlay` flags must be `true`, and `overlayMagitVer` tracks `emacs-overlay`'s 8-hourly snapshot rather than `nixpkgsMagitVer`.
  2. Confirm the actual installed Home Manager closure (`programs.emacs.finalPackage.deps.explicitRequires`) uses those exact `emacs-overlay` derivations across MELPA (`magit`), GNU ELPA (`denote`), and NonGNU ELPA (`org-contrib`):
     ```bash
     nix eval --no-write-lock-file --json '.#nixosConfigurations.aevora' --apply 'cfg: let
       ep = cfg.pkgs.emacsPackagesFor cfg.config.home-manager.users.ahsan.programs.emacs.package;
       installed = cfg.config.home-manager.users.ahsan.programs.emacs.finalPackage.deps.explicitRequires;
       findPkg = name: builtins.head (builtins.filter (x: (x.pname or "") == name) installed);
       instMagit = findPkg "magit";
       instDenote = findPkg "denote";
       instOrgContrib = findPkg "org-contrib";
     in {
       magitMatchesMelpaOverlay = instMagit.drvPath == ep.melpaPackages.magit.drvPath;
       denoteMatchesElpaOverlay = instDenote.drvPath == ep.elpaPackages.denote.drvPath;
       orgContribMatchesNongnuOverlay = instOrgContrib.drvPath == ep.nongnuPackages.org-contrib.drvPath;
       installedMagitRev = instMagit.src.rev or null;
       overlayMagitRev = ep.melpaPackages.magit.src.rev or null;
     }'
     ```
  3. Confirm `emacs-igc-pgtk` hits `https://nix-community.cachix.org` (dry-run — should list `emacs-igc-pgtk` under paths to be *fetched*, not *built*; allow ~30–90 min after a fresh `emacs-overlay` commit for Hydra to publish):
     ```bash
     nix build --dry-run --no-link \
       --option extra-substituters https://nix-community.cachix.org \
       --option extra-trusted-public-keys nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs= \
       '.#nixosConfigurations.aevora.config.home-manager.users.ahsan.programs.emacs.package'
     ```
- **Re-enabling legacy Doom Emacs ([`modules/home/doom/`](../modules/home/doom/default.nix)):** Re-add `nix-doom-emacs-unstraightened` to `flake.nix`, run `nix flake lock`, and uncomment `./doom` in [`modules/home/default.nix`](../modules/home/default.nix).

### Neovim (`modules/home/nvim/`)

- Managed declaratively via `nixvim` (Kickstart base, Wayland clipboard, `fd`/`ripgrep`/`git`), aliased to `vi`, `vim`, and `vimdiff` while Emacs (`emacsclient`) is the unified default `EDITOR` via `services.emacs.defaultEditor = true`.

### Visual Studio Code (`modules/home/vscode/`)

- **Declarative module ([`default.nix`](../modules/home/vscode/default.nix)):** Configures Home Manager's native `programs.vscode` directly (opt out per-host with `programs.vscode.enable = lib.mkForce false`). Wraps `pkgs.vscode` with native Wayland (`--ozone-platform-hint=auto`, `--enable-wayland-ime`, `--wayland-text-input-version=3`, `NIXOS_OZONE_WL=1`), `gnome-keyring` (`~/.vscode/argv.json`), and `--disable-telemetry`, while Stylix (`Flamingo Haze` + `JetBrainsMono Nerd Font`) themes the default profile automatically.
- **Zero telemetry & Antigravity-only AI ([`settings.nix`](../modules/home/vscode/settings.nix)):** Disables VS Code/extension telemetry, crash reporting (`enable-crash-reporter = false`), A/B experiments, auto-updates, and built-in Copilot/AI (`chat.disableAIFeatures = true`, `chat.agent.enabled = false`). Uses `"files.autoSave": "onFocusChange"` to avoid the upstream `Google.google-antigravity` inline-diff revert conflict with `"afterDelay"`.
- **Flake-first extensions & CLI ([`extensions.nix`](../modules/home/vscode/extensions.nix)):** Strictly declarative (`mutableExtensionsDir = false`), pulling extensions from `inputs.nix-vscode-extensions` filtered via `forVSCodeVersion` (using NixOS-patched `pkgs.vscode-extensions` only for native-binary `ms-python.debugpy` and `ms-toolsai.jupyter`), and symlinking `~/.gemini/bin/agy` directly to `inputs.antigravity-nix`'s `google-antigravity-cli`:
  - **AI:** `Google.google-antigravity` (credentials persist via `gnome-keyring`).
  - **Python & Jupyter:** `ms-python.python`, `ms-python.vscode-pylance`, `ms-python.debugpy`, `charliermarsh.ruff` (`${pkgs.ruff}/bin/ruff`), `ms-toolsai.jupyter` (+ `vscode-jupyter-cell-tags`, `vscode-jupyter-slideshow`, `jupyter-renderers`), `ms-toolsai.datawrangler`, `mechatroner.rainbow-csv`. (`ms-toolsai.jupyter-keymap` is omitted.)
  - **Vim & Leader:** `vscodevim.vim` (`jk` → `<Esc>`, `vim.sneak = true`, `vim.easymotion = false`) + `vspacecode.whichkey`.
  - **Nix, Git, Docs & Containers:** `jnoortheen.nix-ide` (`nil` + `alejandra`), `mkhl.direnv`, `usernamehw.errorlens`, `eamodio.gitlens`, `erancihan.vscode-git-graph`, `tamasfe.even-better-toml`, `yzhang.markdown-all-in-one`, `ms-vscode-remote.remote-ssh`, and `ms-vscode-remote.remote-containers` (pinned to `${pkgs.podman}/bin/podman` and `${pkgs.docker-compose}/bin/docker-compose`).
- **Targeted keybindings ([`keybindings.nix`](../modules/home/vscode/keybindings.nix)):** Preserves VS Code's standard defaults (so clipboard/undo/widget keys work everywhere) and layers only targeted Emacs popup helpers (`Alt+X`, `Ctrl+G`, `Ctrl+N`/`Ctrl+P`), Antigravity (`Ctrl+L`/`Ctrl+Shift+L`), Jupyter Notebook Vim ergonomics, Explorer/List Vim navigation, and `!whichkeyActive`-guarded `SPC` triggers.
- **Updating & validating:**
  ```bash
  # Update marketplace extensions & Antigravity CLI flake pins
  nix flake update nix-vscode-extensions antigravity-nix

  # Run the pure Home Manager VS Code contract check
  nix eval --no-write-lock-file .#checks.x86_64-linux.eval-vscode-home.name
  ```
  Contract assertions live in [`nix/checks/contracts/vscode-home-eval.nix`](../nix/checks/contracts/vscode-home-eval.nix).

### TeX Live (`modules/home/texlive/`)

- Uses Home Manager's native `programs.texlive` (`enable = lib.mkDefault true;`) combining Nixpkgs's `scheme-full` with strictly newer upstream CTAN `tlnet` packages locked in [`lock.json`](../modules/home/texlive/upstream/lock.json) (`schemaVersion = 2`, SRI `sha512-...` hashes, lazy `tex`/`texdoc`/`texsource`/`man`/`info`/`tlpkg` containers), plus `texlab`, `tectonic`, `ghostscript`, and `imagemagick`.
- Keeps binary- and kernel-coupled packages on Nixpkgs via `skipUpstream` in [`manifest.nix`](../modules/home/texlive/upstream/manifest.nix) (`biber`/`biber-ms`/`biblatex`, `minted`, `latex` [CTAN `latex-base`], `latex-bin`, `latexconfig`, `latex-fonts`, `l3*`, `amsmath`, `amscls`, `graphics*`, `tools`, `firstaid`, `latex-lab`, `cyrillic`, `psnfss`, `babel`, `pdfmanagement*`, `tagpdf`) so `biber` and prebuilt `.fmt` dumps stay compatible.
- `baseScheme` is keyed as `"~baseScheme"` in `programs.texlive.extraPackages` so `lib.attrValues` places it after every upstream override; packages equal to or older than Nixpkgs are skipped automatically.
- Script overrides live in [`overrides.nix`](../modules/home/texlive/upstream/overrides.nix) and [`patch-scripts.sed`](../modules/home/texlive/upstream/patch-scripts.sed) (injecting `ghostscript_headless` into `epstopdf` and using `pkgs.texlive.bin.luatex` for `makeglossaries-lite`).
- Dry-run (exits `1` when package/metadata/schema/archive updates are pending) or update locked upstream TeX Live packages from a verified `texlive.info/tlnet-archive` snapshot (sends the `texlive/` `User-Agent` prefix required by `texlive.info`, verifies SHA-512 + TUG GPG signature pinned to `C78B82D8C79512F79CC0D7C80D5E5D9106BAB6BC` via WKD, `hkps://` keyservers, or `tug.org/texlive/files/texlive.asc`):
  ```bash
  nix run .#update-texlive-packages -- --check
  nix run .#update-texlive-packages
  # Optional flags: --archive-date YYYY-MM-DD | --gpg-keyring texlive.asc | --skip-gpg | --allow-live-ctan | --dir <path>
  ```
- Covered by both `nix-lint` (`alejandra --check` + `deadnix --fail`) and `texlive-compile` (`pdflatex` with `amsmath`/`array`/`mathtools`/`siunitx`/`tcolorbox`/`biblatex`+`biber`/`glossaries`/`hyperref`, `latexmk`, `epstopdf`/`repstopdf`, and `xelatex`/`lualatex` with `fontspec`/`unicode-math`) in [`toolchains.nix`](../nix/checks/artifacts/toolchains.nix).

---

## 8. AI Agents & Antigravity

- **Antigravity ([`modules/home/antigravity/`](../modules/home/antigravity/default.nix)):** Unified declarative module (`nixDots.antigravity.*`) owning Antigravity CLI (`agy`), Antigravity 2.0 Desktop App (`google-antigravity`), optional IDE (`ide.enable = false` by default), shared configs, global rules, MCP servers, plugins, and authentication:
  - **Packages & Desktop App ([`app.nix`](../modules/home/antigravity/app.nix), [`cli.nix`](../modules/home/antigravity/cli.nix)):** Installs `google-antigravity` (defaulting `browserPkg` to NixPak-sandboxed Brave via `nixDots.sandbox.packages.brave` when `modules/home/nixpak` is enabled, or `pkgs.brave` standalone; `useUserProfile = false`) and `google-antigravity-cli` via Home Manager's built-in `programs.antigravity-cli`.
  - **Mutable JSON deep-merge (`mutableSettings = true`):** Merges declarative defaults into writable `0600` files for `~/.gemini/antigravity-cli/settings.json` (`tokyo night`, `vim`, `enableTerminalSandbox = true`, `proceed-in-sandbox`, `allowNonWorkspaceAccess = false`; configure Live Mode voice interactively via `/voice speaker <name>`), `~/.gemini/antigravity-cli/keybindings.json` (typed `action -> [hotkeys]`), `~/.gemini/config/config.json` (auto-synced `plugins.<name>.enabled` objects when `plugins.enable = true` + `userSettings`), and `~/.gemini/config/mcp_config.json` (`consensus` remote MCP), with `mkImpureConfigCleanup` when toggling `mutableSettings = false` and stale self-owned store-symlink cleanup when toggling back to `true`.
  - **Global rules ([`rules.nix`](../modules/home/antigravity/rules.nix), [`AGENTS.md`](../modules/home/antigravity/AGENTS.md)):** Declaratively deploys `~/.gemini/AGENTS.md` (shared by CLI and App) with plain-English structural conciseness rules (answer-first, localized diffs, zero filler, Auto-Clarity Exception for security/destructive actions) and single-owner tool routing for `agy-fast`, `rtk`, scoped `lean-ctx`, and `billion-context` (`bili`). OpenCode uses its own tool-agnostic [`modules/home/opencode/AGENTS.md`](../modules/home/opencode/AGENTS.md) so Antigravity-only MCP/tool names do not leak into OpenCode.
  - **Atomic plugins ([`plugins.nix`](../modules/home/antigravity/plugins.nix)):** Manages 7 default atomic Antigravity plugins under `~/.gemini/config/plugins/` (`agy-fast`, `agy-memory`, `keenable`, `keenable-select`, scoped MCP-only `lean-ctx` limited to `ctx_compose`/`ctx_callgraph`/`ctx_search` via `enabledTools` with `LEAN_CTX_NO_UPDATE_CHECK=1`, `pdfvision`, and `rtk`, installing `lean-ctx`, `pdfvision`, and `rtk` directly into `home.packages`) plus opt-in `context-mode` v2.2.7 (`plugins.contextMode = false` by default; `#1410` cwd wrapper falls back to `CONTEXT_MODE_FALLBACK_CWD`, `OLDPWD`, or `$HOME`; disables `ctx_execute` and `ctx_batch` via `disabledTools`; skill documents `ctx_index` + `ctx_search`). All synthetic `plugin.json` manifests include `version`, and `~/.config/rtk/config.toml` + `~/.config/lean-ctx/config.toml` are generated via `pkgs.formats.toml {}`. Cleans stale `*.hm-bak` entries after link generation.
  - **`billion-context` (`bili`) wire proxy config ([`default.nix`](../modules/home/antigravity/default.nix)):** Enabled by default (`nixDots.antigravity.bili.enable = true`) to generate `~/.config/billion-context/billion-context.json` via `pkgs.formats.json {}` (`autoUpdate = false`, `advisoryCheck = false`, `compress.maxContextLimit = "10%"` — a ratio in `(0, 1]` or percent string, ~105K tokens on the `1048576` window — and explicit `1048576` context windows for Antigravity Gemini 4 / orchestrator / worker model IDs working around upstream `#6963` while PR `#6969` is open). Install/update the `bili` binary via `npm install -g billion-context --prefix=~/.local`, launch `bili start` + `bili antigravity`, and verify with `/acp` and `curl -s http://127.0.0.1:8787/__bili/stats` (`unrecognizedPaths` empty). **Single-proxy rule:** never stack `rtk-proxy`, `lean-ctx proxy`, or `caveman-proxy` alongside `bili`.
  - **Unified Authentication ([`auth.nix`](../modules/home/antigravity/auth.nix)):** Defaults to `"oauth"` (GNOME Keyring `/org/freedesktop/secrets/collection/login`, `service=gemini`, `username=antigravity`, raw UTF-8 JSON stored verbatim per Linux `zalando/go-keyring`) with `antigravity-keyring-seed.service` (`agy-auth seed --wait`, ordered after `gnome-keyring-daemon.service`, collection-scoped and locked-keyring-aware), plus `agy-auth` (`status`, `seed [--force] [--wait]`, `export-age`, `login` — launches `agy`, which auto-starts OAuth when logged out). Also supports `"gemini-api-key"` (`modelProvider = lib.mkDefault "gemini"` when `cli.enable = true`, `systemctl --user import-environment GEMINI_API_KEY` at `default.target` without `argv` leakage, POSIX login-shell export via `home.sessionVariablesExtra`) and `"adc"` (App + CLI) modes, with atomic cleanup of stale systemd env vars and mutable `modelProvider` / `userSettings.enableAdc` keys when switching modes.
  - **Environment guards:** Scoped strictly to enabled features and exported to both `home.sessionVariables` and `systemd.user.sessionVariables`: `AGY_CLI_DISABLE_AUTO_UPDATE=true` and `AGY_CLI_AUTO_COMPACT_OVERRIDE=500K` (when `cli.enable = true`; interactive CLI v1.5.15+ only, ignored by `agy acp` and Desktop App), `AGY_FAST_AUTO_UPDATE=off` and `AGY_FAST_SPILL=1` (when `plugins.agyFast`), `RTK_TELEMETRY_DISABLED=1` (when `plugins.rtk`), `LEAN_CTX_NO_UPDATE_CHECK=1` (when `plugins.leanCtx`), and `ACP_AUTO_UPDATE=0` + `BILI_ADVISORY_CHECK=0` (when `bili.enable = true`).
  - **Allowlist note:** Because Antigravity evaluates command permissions after `PreToolUse` rewrites, include `rtk` twins (e.g. `command(rtk git status)`, never `command(rtk *)`) in the same `allow`/`ask`/`deny` list (`plugins.nix` emits an evaluation warning for missing twins; upstream `rtk#4916`).
- **Declarative Agent Skills ([`modules/home/skills/`](../modules/home/skills/default.nix), [`approved.nix`](../modules/home/skills/approved.nix)):** Single-source-of-truth, strict-allowlist `SKILL.md` module (`nixDots.skills.*`) backed solely by [`Kyure-A/agent-skills-nix`](https://github.com/Kyure-A/agent-skills-nix) (`enableAll = false`, zero default packs):
  - **Single read-only bundle:** Materializes `~/.agents/skills` as an atomic read-only symlink to `/nix/store` (`deploymentMode = "atomic-link"`, with `"symlink-tree"` / `"copy-tree"` fallback) so imperative `npx skills add` cannot drop unmanaged skills on disk. `targets.kilo` and `targets.claude` default to `false` (opt-in).
  - **Antigravity + OpenCode allowlist enforcement:** Writes `~/.gemini/config/skills.json` pointing to `/home/ahsan/.agents/skills` with an explicit `include_only` list of approved Antigravity skill IDs, exports `nixDots.skills.resolved` for OpenCode v2 `permissions`, and runs a non-destructive activation audit (`agentSkillsAuditStrayDirs`) warning on unmanaged entries in secondary skill folders.
  - **SHA-pinned approval gate:** Upstream skill repos in [`flake.nix`](../flake.nix) are pinned to exact 40-char commit SHAs (so weekly `nix flake update` never silently bumps skills), and `reviewedRev` is asserted at eval time against each locked input's `rev`. Currently approved (8): `nix-language`, `nix-workflow`, `home-manager`, `nixos-operations`, `nixpkgs-development` (`olafkfreund/nix-skills`), `source-driven-development`, `code-review-and-quality` (`addyosmani/agent-skills`), and `differential-review` (`trailofbits/skills`).
  - **Adding or bumping a skill:** Review `SKILL.md` + `scripts/`/`references/`, pin the commit SHA in [`flake.nix`](../flake.nix) (or place under [`modules/home/skills/local/`](../modules/home/skills/local/README.md) with `source = "local"; reviewedRev = "local";`), add an explicit entry in [`modules/home/skills/approved.nix`](../modules/home/skills/approved.nix), and run `nix build --no-link .#checks.x86_64-linux.eval-skills-home`.
- **OpenCode ([`modules/home/opencode/`](../modules/home/opencode/default.nix)):** Declarative `nixDots.opencode.*` wrapper around Home Manager's `programs.opencode` installing `opencode2` from `llm-agents-nix` (`mutableSettings = true`), deploying tool-agnostic [`AGENTS.md`](../modules/home/opencode/AGENTS.md) to `~/.config/opencode/AGENTS.md`, and generating OpenCode v2 `permissions` (`*` → `"ask"` by default, `"deny"` for strict lockdown; approved OpenCode skill IDs → `"allow"`).
- **LLM Agents ([`modules/home/llm-agents/default.nix`](../modules/home/llm-agents/default.nix)):** Installs `kilocode-cli`, `gemini-cli`, `t3code-desktop`, `zcode`, `plannotator`, `nono`, `pdfvision`, and `rtk` from `llm-agents-nix`.

---

## 9. Cloud Storage (`rclone`), Containers & Virtualization

### Google Drive FUSE Mount ([`modules/home/rclone/default.nix`](../modules/home/rclone/default.nix))

1. Run `rclone config` once and create a Google Drive remote named **`gdrive`** (credentials are stored writable in `~/.config/rclone/rclone.conf` so OAuth2 refresh works without entering `/nix/store`).
2. Start/verify the user mount (`~/GoogleDrive`):
   ```bash
   systemctl --user start rclone-gdrive
   systemctl --user status rclone-gdrive
   ```

### Podman & Distrobox ([`modules/system/virtualization/podman.nix`](../modules/system/virtualization/podman.nix))

- Rootless Podman with `dockerCompat = true`, `DOCKER_HOST=unix://$XDG_RUNTIME_DIR/podman/podman.sock`, `nvidia-container-toolkit`, `autoPrune`, and DNS enabled.
- Includes `distrobox` (preconfigured with Podman + read-only `/nix/store` and profile mounts), `boxbuddy`, `docker-compose`, `dive`, `podman-tui`, `pods`, and `xhost`.

### QEMU/KVM + `libvirt` ([`modules/system/virtualization/qemu.nix`](../modules/system/virtualization/qemu.nix))

- Preconfigured with `virt-manager`, `swtpm` (TPM 2.0 for Windows 11/Secure Boot), `virtiofsd`, SPICE USB redirection, `virtio-win`, least-privilege `virbr0` firewall rules (DHCP `67`/`547` + DNS `53` + NAT forward only; guests cannot reach host SSH/services), and `ahsan` in `kvm` + `libvirtd`.
- Enable the default NAT network once if not yet active:
  ```bash
  sudo virsh net-autostart default
  sudo virsh net-start default
  ```

### VirtualBox KVM Backend ([`modules/system/virtualization/virtualbox.nix`](../modules/system/virtualization/virtualbox.nix))

- Uses Cyberus VirtualBox-KVM (`enableKvm = true`, `addNetworkInterface = false`), allowing VirtualBox and QEMU/KVM to run simultaneously on the CachyOS LTO kernel without `vboxdrv`.
- **Rules:** Use NAT networking in VirtualBox VMs; never add `pkgs.virtualbox` to `environment.systemPackages` or enable `virtualisation.virtualbox.guest` on bare-metal hosts.

---

## 10. Custom Shell Scripts & Maintenance Tools

### Custom Scripts ([`modules/home/scripts/`](../modules/home/scripts/default.nix))

| Command       | Purpose                                                                                                                                   |
| :------------ | :---------------------------------------------------------------------------------------------------------------------------------------- |
| `git-setup`   | Multi-account GitHub Ed25519 SSH key & commit-signing bootstrapper (`v7.0.0`, pure Bash in [`modules/home/scripts/bash/git-setup`](../modules/home/scripts/bash/git-setup), packaged on `PATH` via `pkgs.writeShellApplication`) |
| `fconf`       | Fuzzy-find and edit config files under `~/.config` (or custom dir) using `fd` + `fzf` + `bat` ([`modules/home/scripts/python/fconf.py`](../modules/home/scripts/python/fconf.py)) |
| `fe`          | Fuzzy-find and open one or more files in `$EDITOR` using `fd` + `fzf` + `bat` ([`modules/home/scripts/python/fe.py`](../modules/home/scripts/python/fe.py)) |
| `fetch-image` | Fastfetch helper printing Universal Blue image label + signed/unsigned glyph; degrades gracefully on NixOS where `rpm-ostree` is absent ([`modules/home/scripts/python/fetch-image.py`](../modules/home/scripts/python/fetch-image.py)) |
| `ff`          | Fast case-insensitive filename search wrapper (`fd` with `find` fallback) ([`modules/home/scripts/python/ff.py`](../modules/home/scripts/python/ff.py)) |
| `fkill`       | Interactive process killer using `ps` + `fzf` with signal selection and dry-run support ([`modules/home/scripts/python/fkill.py`](../modules/home/scripts/python/fkill.py)) |
| `fp`          | Fuzzy-pick files/directories with `bat`/`tree` previews and print selected paths ([`modules/home/scripts/python/fp.py`](../modules/home/scripts/python/fp.py)) |
| `fssh`        | Interactive SSH host picker reading `~/.ssh/config` + `~/.ssh/config.d/*` via `fzf` ([`modules/home/scripts/python/fssh.py`](../modules/home/scripts/python/fssh.py)) |
| `rmi`         | Safer interactive `rm` wrapper with confirmation, recursive prompt, and dry-run support ([`modules/home/scripts/python/rmi.py`](../modules/home/scripts/python/rmi.py)) |
| `rmtmp`       | Root-only (`sudo rmtmp`) cleaner for aged files in `/tmp` and `/var/tmp` ([`modules/home/scripts/python/rmtmp.py`](../modules/home/scripts/python/rmtmp.py)) |
| `screenshot`  | Wayland screenshot utility (`grim` + `slurp` + `swappy`); `-r` region and `-f` fullscreen work on Hyprland, while `-w` window mode requires `niri` ([`modules/home/scripts/python/screenshot.py`](../modules/home/scripts/python/screenshot.py)) |
| `se`          | Interactive live content search (`rg` + `fzf` + `bat`) that opens matching file:line in `$EDITOR` ([`modules/home/scripts/python/se.py`](../modules/home/scripts/python/se.py)) |

### Topgrade ([`modules/home/topgrade/default.nix`](../modules/home/topgrade/default.nix))

Run `topgrade` to update non-Nix tools (Flatpaks, Podman images, language-local caches, etc.). Nix-managed subsystems (`system`, `nix`, `home_manager`, `emacs`, `vim`, `yazi`, `tmux`, `antigravity`, `hyprpm`, `tlmgr`, `atuin`, `asdf`, `pixi`, `uv`, `claude_code`, `codex`, `tldr`, `clam_av_db`, `firmware`) are intentionally disabled in Topgrade so they stay declarative.

---

## 11. GitHub Actions Automation & Upstream Packages (`pkgs/`)

### GitHub Actions Workflows (`.github/workflows/`)

| Workflow                                                                                              | Trigger / Schedule (UTC / Asia/Dhaka) | Action                                                                                                                                                                     |
| :---------------------------------------------------------------------------------------------------- | :------------------------------------ | :------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| [`.github/workflows/ci.yml`](../.github/workflows/ci.yml)                                             | PRs, pushes to `master`, manual       | 4-stage Zero-VM DAG: `gate-fast` (Pillars 1 & 2 including `eval-vscode-home`, Labs 1–3 & 6–8, offline proof + `Mic92/hestia@v3`), `lab-storage` (`lab-disko-loopback`), `pr-telemetry`, and `closure-build-and-cache` (`aevora` + `zephyrus` toplevels & `diskoScript`s, `nothing-but-nix@v12`, pluggable private cache push) |
| [`.github/workflows/hestia-gc.yml`](../.github/workflows/hestia-gc.yml)                               | Daily 01:30 UTC / 07:30, manual       | Prunes unused Hestia cache entries (`Mic92/hestia@v3` + `hestia gc`) within GitHub's 10 GB repository GHA cache quota                                                                          |
| [`.github/workflows/upstream-packages-update.yml`](../.github/workflows/upstream-packages-update.yml) | Daily 21:00 UTC / 03:00, push to `pkgs/manifest.nix`, manual | Updates `pkgs/lock.json` from `pkgs/manifest.nix` (with `Mic92/hestia@v3` cache), batch-builds bumped packages, runs `contract-upstream-packages`, evaluates both hosts, opens a PR, and automatically squash-merges it |
| [`.github/workflows/texlive-packages-update.yml`](../.github/workflows/texlive-packages-update.yml)   | Sat 21:00 UTC / Sun 03:00, push to `modules/home/texlive/upstream/{manifest,builder,overrides}.nix` or `update.py`, manual | Updates `modules/home/texlive/upstream/lock.json` from verified CTAN `tlnet` (SHA-512 + TUG GPG), verifies `texlive-compile` + dual-host eval, and opens an auto-merged PR gated on CI |
| [`.github/workflows/flake-update.yml`](../.github/workflows/flake-update.yml)                         | Sun 22:00 UTC / Mon 04:00, manual     | Runs `nix flake update` (including `emacs-overlay` and custom Emacs GitHub pins), evaluates `aevora` & `zephyrus` with job-level `NIX_CONFIG`, and opens a PR for CI verification |

### One-Time GitHub Repository Settings (for CI, Auto-Merge & Private Binary Caches)

See [`docs/github_workflow.md`](github_workflow.md) for the complete step-by-step GitHub UI setup checklist (rulesets, required check names, fine-grained `AUTO_MERGE_TOKEN` scopes, optional private cache secrets/variables, and first-run verification). Quick summary:

1. **Settings → General → Pull Requests:** Enable **Allow auto-merge** (enable branch protection requiring `ci.yml` status checks before merging automated update PRs).
2. **Settings → Actions → General → Workflow permissions:** Enable **Allow GitHub Actions to create and approve pull requests**.
3. **If your default branch has required status checks/approvals:** Create a fine-grained PAT (`Contents: Read and write`, `Pull requests: Read and write`) and store it as repository secret `AUTO_MERGE_TOKEN` (otherwise `GITHUB_TOKEN` PRs do not trigger `on: pull_request` workflows automatically).
4. **Optional private binary cache for full closures (`ci.yml`):** You only ever need `niks3`/R2 or FlakeHub later if you want your real PC (or Live ISO) to download pre-built custom packages from CI instead of building them locally. Leaving these unset skips only the upload step; CI still runs and verifies full builds.
   - **Self-hosted `niks3` + Cloudflare R2 / S3 (recommended for unfree packages):** Either set GitHub Variables `NIKS3_SERVER_URL` + `NIKS3_AUTH_MODE=oidc` (zero-secret GitHub OIDC via `Mic92/niks3-action@v1`) or set Variable `NIKS3_SERVER_URL` + Secret `NIKS3_AUTH_TOKEN` (static token file fallback).
   - **FlakeHub Cache:** Set GitHub Variable `FLAKEHUB_CACHE_ENABLED=true` and configure FlakeHub OIDC.

### How Automatic PR Merging Works (`upstream-packages-update.yml`)

Every automated `pkgs/lock.json` PR already passes three inline gates **before** the PR is opened: parallel `nix build` of every bumped package, `checks.x86_64-linux.contract-upstream-packages`, and full evaluation of both `aevora` and `zephyrus` `toplevel.drvPath`. The merge step then handles both protected and unprotected repositories safely:

| Repository State | What the Workflow Does | Required GitHub Setting(s) |
| :--- | :--- | :--- |
| **`master` has branch protection / required checks (Recommended)** | Runs `gh pr merge --auto --squash --delete-branch`. GitHub triggers `ci.yml`, waits until required checks pass, and squash-merges + deletes the branch automatically. | 1. **Settings → General → Pull Requests:** enable **Allow auto-merge** and **Allow squash merging**.<br>2. **Settings → Actions → General → Workflow permissions:** set **Read and write permissions** and enable **Allow GitHub Actions to create and approve pull requests**.<br>3. **Settings → Secrets and variables → Actions:** add repository secret `AUTO_MERGE_TOKEN` — a fine-grained PAT scoped to this repo with **Contents: Read and write** and **Pull requests: Read and write** (GitHub blocks default `GITHUB_TOKEN` PRs from triggering `on: pull_request` workflows like `ci.yml`). |
| **`master` has NO branch protection / required checks** | GitHub rejects `--auto` when no required checks exist (`clean status` / `protected branch rules not configured`). The workflow automatically falls back to immediate `gh pr merge --squash --delete-branch` (safe because all bumped packages were already test-built and evaluated inline). | Enable **Allow squash merging** and **Allow GitHub Actions to create and approve pull requests** (no `AUTO_MERGE_TOKEN` required unless you later add branch protection). |
| **`master` IS protected, but `Allow auto-merge` is OFF (or checks can't run)** | `--auto` fails, direct `--squash` is blocked server-side by GitHub branch protection (it **cannot** bypass required checks), and the workflow step exits non-zero loudly so the misconfiguration is visible instead of silently stalling. | Enable **Allow auto-merge** and add `AUTO_MERGE_TOKEN` as shown in row 1. |

> **No loop guarantee:** Pushing an edit to `pkgs/manifest.nix` triggers `upstream-packages-update.yml` automatically, whereas the auto-merged bot PR modifies only `pkgs/lock.json` (which does not match `paths: ["pkgs/manifest.nix"]`).

### Tracking & Updating Upstream Packages (`pkgs/manifest.nix`)

Add any lagging `nixpkgs` package name (or dotted path like `"python3Packages.httpx"`) to `packages` in [`pkgs/manifest.nix`](../pkgs/manifest.nix) and push to `master`—or run the updater locally right away. Caught-up entries are automatically cleared from `pkgs/lock.json` while staying in `pkgs/manifest.nix`. See [`pkgs/README.md`](../pkgs/README.md) for optional 1-line `hints`.

```bash
# Offline status table (nixpkgs vs lock.json vs effective source)
nix run .#update-upstream-packages -- --status

# Dry-run check against upstream without editing pkgs/lock.json
nix run .#update-upstream-packages -- --check

# Update all listed packages (prefetch verified hashes + parallel test-build)
nix run .#update-upstream-packages

# Update specific package(s) only (add --no-build to skip local build test)
nix run .#update-upstream-packages -- brave brave-origin
```

---

## 12. Local Validation & Editing Hygiene

Before committing edits (full host toplevel builds are best left to CI / target hosts; see [`docs/TESTING.md`](TESTING.md) for the everyday non-VM testing ladder and [`docs/EXTENDED_VERIFICATION.md`](EXTENDED_VERIFICATION.md) for `sudo` loopback Disko, online heavy checks/CI/Hetzner burst, full offline USB seeding, and bare-metal hardware verification):

```bash
# Full flake evaluation (hosts, checks, devShells, apps) without building host toplevels
nix flake check --no-build

# Fast Pillar 1 & 2 pure checks (see docs/TESTING.md for the full 6-Pillar catalog)
nix build --no-link \
  .#checks.x86_64-linux.contract-preservation \
  .#checks.x86_64-linux.contract-phase2-agenix \
  .#checks.x86_64-linux.contract-system-invariants \
  .#checks.x86_64-linux.contract-upstream-packages \
  .#checks.x86_64-linux.apparmor-fast-parser \
  .#checks.x86_64-linux.hyprland-lua-runtime \
  .#checks.x86_64-linux.systemd-hardening-scores \
  .#checks.x86_64-linux.openssh-config \
  .#checks.x86_64-linux.chrony-config \
  .#checks.x86_64-linux.nftables-aevora \
  .#checks.x86_64-linux.udev-verify \
  .#checks.x86_64-linux.disko-script-audit \
  .#checks.x86_64-linux.desktop-and-json-integrity \
  .#checks.x86_64-linux.shell-scripts \
  .#checks.x86_64-linux.nix-lint

# Zero-VM behavioral labs (unprivileged)
nix run .#lab-hm-activation -- --mode fast
nix run .#lab-sandboxes
nix run .#lab-netns-sshd
nix run .#lab-firewall-netns
nix run .#lab-dot-resolved
nix run .#lab-pia-wg-render

# Parse, format & lint changed Nix files (ignore Statix's `{...}:` -> `_:` style warning)
nix-instantiate --parse <changed-file.nix>
alejandra <changed-file.nix>
statix check <changed-file.nix>
deadnix --fail <changed-file.nix>

# Legacy scoped module & security test suites (still supported)
nix eval --impure --file tests/agent-home-modules.nix
nix eval --impure --file tests/apparmor-profiles.nix evalChecks
nix build --no-link --impure --file tests/apparmor-profiles.nix fastParserCheck
nix eval --impure --file tests/security-hardening.nix evalChecks
nix eval --impure --file tests/gaming.nix evalChecks
```

**Guardrails:**

- Never copy disk UUIDs, LUKS devices, or `hardware-configuration.nix` entries between `aevora` and `zephyrus`.
- Never commit plaintext private keys (`id_ed25519*`, `*.key`, `*.pem`) or `.env` files (`.gitignore` blocks them; only `*.age` and `*.pub` belong in Git).
- Use `stdenv.hostPlatform.system` (not legacy `system`) and keep unused module arguments as `{...}:`.

---

## 13. System Security, Hardening, `auditd` & AppArmor Operations Reference

This section summarizes the full host and user security posture in `nix-dots`, how to operate the `auditd` and enforce-only AppArmor subsystems, and how to verify or recover from security controls.

### 13.1 Host, Kernel, Network & Service Hardening Baseline

| Layer                               | Source Module                                                                                                                                                                                                                                   | Active Controls                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                        |
| :---------------------------------- | :---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | :--------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| **Boot & Disk**                     | [`modules/system/kernel/bootloader.nix`](../modules/system/kernel/bootloader.nix), [`hosts/aevora/disko.nix`](../hosts/aevora/disko.nix), [`hosts/aevora/preservation.nix`](../hosts/aevora/preservation.nix)                                   | Full-disk LUKS2 encryption (dual-NVMe on `aevora` with ephemeral `tmpfs` `/` via `preservation`; LUKS on `zephyrus`), root-only `/boot` ESP permissions (`fmask=0077,dmask=0077`, kernel-equivalent to `umask=0077`, enforced by Nix contract checks across `aevora`, `zephyrus`, and `aevora-usb`), `systemd-boot` with `editor = false`, `boot.tmp.cleanOnBoot = true`. Persistent state on `aevora` includes OpenSSH host keys directly on `/persist/etc/ssh/`, `/var/lib/swtpm-localca`, `/var/lib/ipp-usb`, `/var/lib/fwupd`, `/var/lib/chrony`, `/var/lib/colord`, `/var/lib/udisks2`, `/var/lib/lastlog`, and `/var/lib/logrotate` (`/var/log/audit` sits on the compressed `@log` subvolume). |
| **Kernel Memory, Exec & Coredumps** | [`modules/system/kernel/hardening.nix`](../modules/system/kernel/hardening.nix), [`modules/system/security/default.nix`](../modules/system/security/default.nix)                                                                                | Boot params: `page_alloc.shuffle=1`, `slab_nomerge`, `vsyscall=none`. Sysctls: `kernel.kptr_restrict = 2`, `kernel.dmesg_restrict = 1`, `kernel.yama.ptrace_scope = 1`, `kernel.perf_event_paranoid = 2`, `kernel.unprivileged_bpf_disabled = 2`, `net.core.bpf_jit_harden = 1`, `vm.unprivileged_userfaultfd = 0`, `dev.tty.ldisc_autoload = 0`, `kernel.kexec_load_disabled = 1` (blocks live kernel swap while preserving hibernation), `kernel.randomize_va_space = 2`, `vm.mmap_min_addr = 65536`, `fs.suid_dumpable = 0`, `kernel.sysrq = 0`. Zero-payload `systemd-coredump` (`Storage = "none"`, `ProcessSizeMax = 0`), `DefaultLimitCORE = "0"`, PAM soft + hard `core = 0`. |
| **VFS Aliasing Protection**         | [`modules/system/kernel/hardening.nix`](../modules/system/kernel/hardening.nix)                                                                                                                                                                 | `fs.protected_hardlinks = 1`, `fs.protected_symlinks = 1`, `fs.protected_fifos = 2`, `fs.protected_regular = 2` (reinforces path-based AppArmor MAC against link-aliasing attacks).                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    |
| **Firewall, DNS, Time & Firmware**  | [`modules/system/network/default.nix`](../modules/system/network/default.nix), [`modules/system/network/firewall.nix`](../modules/system/network/firewall.nix), [`modules/system/network/vpn-dns-fanout-dispatcher.sh`](../modules/system/network/vpn-dns-fanout-dispatcher.sh), [`modules/system/kernel/hardening.nix`](../modules/system/kernel/hardening.nix), [`modules/system/security/default.nix`](../modules/system/security/default.nix) | Hardened `nftables` firewall (`backend = "nftables"`, `rejectPackets = false`, `allowPing = false`, `filterForward = true` with explicit `virbr0`/`podman*` egress and bidirectional `virbr0`↔`podman*` inter-bridge drops, least-privilege `virbr0` DHCP/DNS-only input, LAN-scoped Avahi mDNS `udp/5353` denying guests/VPNs, `checkReversePath = "loose"`, bounded `rpfilter` drop logging via `extraReversePathFilterRules` (`logReversePathDrops = false`), `autoLoadConntrackHelpers = false`, `connectionTrackingModules = []`, non-SYN new TCP drops, rate-limited SYN drop logging, LAN/Tailscale CIDR-scoped + `4/min` per-IP rate-limited SSH `:47` (bounded `size 65535` dynamic sets using `update`, denying `virbr0`/`virbr[1-9]*`/`podman*`/`wgpia*`/`tun*`/`proton*`/`pvpn*`), and optional `nixDots.firewall.services.*` toggles (with the same interface denies for LAN-scoped toggles)). `systemd-resolved` uses SNI-authenticated Quad9 + Cloudflare DoT (`#dns.quad9.net`, `#cloudflare-dns.com`, `Domains = ["~."]` on `aevora`, cleared `Domains = []` on `zephyrus` so captive portals resolve DHCP DNS cleanly — PIA VPN `dns-search=~.;` still takes precedence while connected, and off-VPN queries run in parallel to DHCP + DoT), strict `DNSOverTLS = "true"` + outbound/forwarded `:53` plaintext-DNS, unpinned DoT (`tcp/853`), and off-tunnel DoQ (`udp/853`) leak guard (`nixdots-egress`) on `aevora`, `"opportunistic"` on `zephyrus` (captive-portal friendly), NetworkManager global defaults (`ipv6.ip6-privacy = 2`, `connection.mdns = 0`, `connection.llmnr = 0`; plus `wifi.macAddress = "stable"` and `dhcp-send-hostname = 0` on `zephyrus`), `connection-vpn-dot` exemption (`connection.dns-over-tls = 0` on `wireguard`/`tun`/`proton*`/`pvpn*`), `vpn-dns-fanout` NM dispatcher hook (clears global `Domains=` in `/run/systemd/resolved.conf.d/90-vpn-no-global-routing.conf` via `SIGHUP` while a VPN tunnel is up so queries never fan out to Quad9/Cloudflare in parallel), `DNSSEC = "false"` (relies on Quad9/Cloudflare upstream validation over authenticated DoT; avoids downgradeable `allow-downgrade` and missing RFC 5011 rollover), `LLMNR = "false"`, `MulticastDNS = "false"` (Avahi owns `.local` printers). `chrony` with `enableNTS = true` (`minsources 2`), `services.fwupd.enable = true`, IPv4/IPv6 `all`+`default` source routing & ICMP redirects disabled, IPv6 RFC 4941/8981 privacy extensions (`use_tempaddr = 2`), `icmp_echo_ignore_broadcasts = 1`, `tcp_syncookies = 1`, `tcp_rfc1337 = 1`, `bbr` + `cake` + `tcp_fastopen = 3`. |
| **Blacklisted Modules**             | [`modules/system/kernel/hardening.nix`](../modules/system/kernel/hardening.nix)                                                                                                                                                                 | Blocks unused network protocols (`ax25`, `netrom`, `rose`, `esp4`, `esp6`, `rxrpc`, `dccp`, `sctp`, `rds`, `tipc`, `appletalk`, `atm`) and 18 rare/legacy filesystems (`adfs`, `affs`, `bfs`, `befs`, `cramfs`, `efs`, `exofs`, `freevxfs`, `hfs`, `hpfs`, `jfs`, `minix`, `nilfs2`, `omfs`, `qnx4`, `qnx6`, `sysv`, `ufs`). `ntfs`/`ntfs3` is intentionally kept unblocked for Windows USB drives.                                                                                                                                                                                                                                                                                                                                                                       |
| **Auth, Sudo, Polkit & Hardware**   | [`modules/system/security/default.nix`](../modules/system/security/default.nix), [`modules/home/keyring/default.nix`](../modules/home/keyring/default.nix), [`modules/system/portal/default.nix`](../modules/system/portal/default.nix)         | `sudo` (`execWheelOnly = true`, `withInsults = true`, `use_pty`, `timestamp_timeout=5`, `passwd_tries=3`), `polkit` (reboot/power-off scoped to `subject.local && subject.active`), `rtkit`, `jitterentropy-rngd`, `hardware.ledger.enable = true`, `gnome-keyring` (`secrets` only with `pam.services.greetd.enableGnomeKeyring = true`; `ssh-agent` owns `SSH_AUTH_SOCK`), `xdg.portal` (`hyprland` + `gtk`, with `org.freedesktop.impl.portal.Secret` routed explicitly to `gnome-keyring`). `security.allowUserNamespaces = true` and `security.allowSimultaneousMultithreading = true` remain enabled for NixPak/bwrap/Podman and full desktop performance. |
| **Systemd Service Sandboxing**      | [`modules/system/security/systemd-hardening.nix`](../modules/system/security/systemd-hardening.nix), [`modules/system/printing/default.nix`](../modules/system/printing/default.nix)                                                            | Targeted systemd sandboxing drop-ins for `cups` (`cups-browsed` disabled via `browsing = false` + `browsed.enable = false`), `ratbagd`, `flatpak-repo`, and `jitterentropy`. |
| **OpenSSH Server**                  | [`modules/system/openssh/default.nix`](../modules/system/openssh/default.nix), [`modules/system/network/firewall.nix`](../modules/system/network/firewall.nix)                                                                                                                                                                   | Port `47`, `openFirewall = false` (`aevora` restricts firewall access to RFC1918 LAN + Tailscale `100.64.0.0/10` + IPv6 ULA/link-local with per-IP `4/min` nftables rate limiting and denies `virbr0`/`podman*` guests and commercial VPNs via `nixDots.firewall.ssh.denyInterfaces`; roaming `zephyrus` sets `nixDots.firewall.ssh.enable = false` and binds `sshd` to `127.0.0.1:47` since Tailscale is not enabled, closing `:47` on all network interfaces including CGNAT Wi-Fi while preserving host-key generation), key-only (`PasswordAuthentication = false`, `KbdInteractiveAuthentication = false`, `PubkeyAuthentication = true`, `AuthenticationMethods = "publickey"`), `PermitRootLogin = "no"`, `AllowUsers = ["ahsan"]`, `AllowGroups = ["wheel"]`, `DisableForwarding = true`, `PermitTunnel = false`, `PermitUserEnvironment = false`, `GatewayPorts = "no"`, `AllowTcpForwarding = false`, `AllowAgentForwarding = false`, `X11Forwarding = false`, `LoginGraceTime = 30`, `ClientAliveInterval = 300`, `ClientAliveCountMax = 2`, `MaxAuthTries = 3`, `MaxSessions = 2`, `PerSourcePenalties = "crash:90s authfail:15s invaliduser:30s noauth:1s grace-exceeded:15s max:10m min:15s"`, `TCPKeepAlive = false`, `UseDns = false`, `LogLevel = "VERBOSE"`. |
| **Linux Audit (`auditd`)**          | [`modules/system/security/auditd.nix`](../modules/system/security/auditd.nix)                                                                                                                                                                   | `audit-4.2.1` enabled by default (`backlogLimit = 8192`, `failureMode = "printk"`, `ENRICHED` logs capped at ~256 MiB on `@log`, `SUSPEND` on low disk, Boot #1 guaranteed paths, `nixdots-audit-report` CLI).                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                         |
| **Antivirus (`clamav`)**            | [`modules/system/security/default.nix`](../modules/system/security/default.nix), [`modules/system/security/apparmor/services.nix`](../modules/system/security/apparmor/services.nix)                                                            | Daily `clamav-freshclam` signature updates (`frequency = 1`), confined in **enforce** mode by `nixdots-clamav-freshclam`. Run on-demand scans with `clamscan -r --infected <path>`.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                    |

### 13.2 AppArmor Enforce-Only Invariants & Protected Boundaries

All `nixdots-*` profiles generated by [`modules/system/security/apparmor/default.nix`](../modules/system/security/apparmor/default.nix) are validated at Nix evaluation time:

- **Zero `complain` mode:** Every generated profile is strictly `enforce` (`security.apparmor.policies.*.state = "enforce"`). Even `nixDots.apparmor.profileOverrides` only accepts `"enforce"` or `"disable"`.
- **Modern ABI & fresh loads:** Emits `abi <abi/5.0>`, disables stale `/nix/store` profile caching (`enableCache = false`), and loads policies in parallel via `apparmor_parser --verbose --skip-cache`.
- **Safe execution & flags:** Forbids bare `attach_disconnected` (only `ipc` or `prefixed` with a mandatory `disconnectedModeRationale`) and forbids unconfined exec transitions (`ux`/`Ux`).
- **Explicit rationales:** Any use of `sensitiveAccess`, `extraRules`, or `disconnectedMode` requires a non-empty rationale string.

Every `nixdots-*` application profile automatically hard-denies all **15 `sensitiveGroups`** defined in [`modules/system/security/apparmor/lib.nix`](../modules/system/security/apparmor/lib.nix) unless explicitly opted in via `sensitiveAccess` + `elevatedAccessRationale`:

| Group              | Protected Paths / Interfaces                                                                                                                                                                               |
| :----------------- | :--------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `agenix`           | `/run/agenix{,.d}/**`, `/persist/etc/ssh/**`                                                                                                                                                               |
| `ssh-identities`   | `~/.ssh/id_*`, `~/.ssh/*.{key,p12,pem,pfx}`                                                                                                                                                                |
| `ssh-config`       | `~/.ssh/{config,known_hosts}{,.old}`                                                                                                                                                                       |
| `ssh-agent`        | `$XDG_RUNTIME_DIR/ssh-agent`                                                                                                                                                                               |
| `keyring`          | `$XDG_RUNTIME_DIR/keyring/**`, `~/.local/share/keyrings/**`, `org.freedesktop.secrets` D-Bus peer                                                                                                          |
| `rclone-auth`      | `~/.config/rclone/**`                                                                                                                                                                                      |
| `forge-auth`       | `~/.config/gh/**`                                                                                                                                                                                          |
| `atuin-key`        | `~/.local/share/atuin/key`                                                                                                                                                                                 |
| `gnupg`            | `~/.gnupg/**`, `$XDG_RUNTIME_DIR/gnupg/**`                                                                                                                                                                 |
| `bitwarden`        | `~/.config/Bitwarden/**`                                                                                                                                                                                   |
| `llm-credentials`  | `~/.gemini/**`, `~/.codex/**`, `~/.claude/**`, `~/.config/opencode/**`                                                                                                                                     |
| `nix-dots-repo`    | Write/exec denied on `~/Git/configs/nix-dots/**`                                                                                                                                                           |
| `repo-dotenv`      | `~/Git/**/.env`, `~/Git/**/.env.*`                                                                                                                                                                         |
| `user-persistence` | Write/exec denied on `~/bin`, `~/go/bin`, `~/.local/bin`, `~/.cargo/bin`, `~/.bun/bin`, `~/.cache/.bun/bin`, `~/.npm-global/bin`, `~/.config/{fish,systemd/user,autostart,hypr,direnv}`, shell rc files, `.git/hooks`, `.envrc` |
| `local-priv-esc`   | `/nix/var/nix/daemon-socket/**`, `/nix/var/determinate/**`, `/run/libvirt/**`, `$XDG_RUNTIME_DIR/podman/podman.sock`, `/run/wrappers/bin/**`                                                               |

### 13.3 Enabling Opt-In AppArmor Presets, Overrides & Custom Profiles

**Toggle any built-in profile per host with `profileOverrides`** (strictly `"enforce"` or `"disable"`, validated against known profile names):

```nix
nixDots.apparmor.profileOverrides = {
  ratbagd = "enforce";       # enable an opt-in daemon in enforce mode
  imagemagick = "enforce";   # enable an opt-in CLI parser in enforce mode
  p7zip = "disable";         # temporarily disable a default profile if needed
};
```

**Or flip individual opt-in presets directly** in [`hosts/default.nix`](../hosts/default.nix) or Home Manager:

```nix
# System services (NixOS)
nixDots.apparmor.services.ratbagd.enable = true;
nixDots.apparmor.services.avahi-daemon.enable = true;
nixDots.apparmor.services.ipp-usb.enable = true;
nixDots.apparmor.services.flatpak-repo.enable = true;
nixDots.apparmor.services.chronyd.enable = true;

# Path-attached CLI tools (NixOS)
nixDots.apparmor.applications.wget.enable = true;
nixDots.apparmor.applications.jq.enable = true;
nixDots.apparmor.applications.imagemagick.enable = true;
nixDots.apparmor.applications.ffmpeg.enable = true;

# Home Manager apps (bridged automatically into NixOS security.apparmor.policies)
# Inside home-manager.users.ahsan:
nixDots.apparmor.applications.rclone.enable = true;
nixDots.apparmor.applications.zathura.enable = true;
```

**Author a new custom enforce-only profile** (either a path-attached binary or a named `aa-exec` profile):

```nix
nixDots.apparmor.applications.my-tool = {
  enable = true;
  attachMode = "aa-exec"; # or "path" for automatic kernel attachment
  wrapCommand = true;     # installs a wrapper that invokes `aa-run nixdots-my-tool -- ...`
  package = pkgs.someTool;
  executable = "bin/some-tool";
  capabilities = ["terminal" "user-files-read"];
};
```

### 13.4 Linux Audit (`auditd`) Operations & Tuning

Configured in [`modules/system/security/auditd.nix`](../modules/system/security/auditd.nix) for `audit-4.2.1`:

- **What is recorded:** AppArmor `AVC` denials, modifications to `/home/ahsan/.ssh`, `/etc/apparmor.d`, `/etc/ssh`, `/etc/{passwd,shadow,group,sudoers}`, `/etc/pam.d`, `/etc/nix`, `/nix/var/nix/profiles/system`, `/etc/audit`, `/var/log/audit` (plus `/run/agenix*` write/attribute changes and host SSH key reads once `nixDots.secrets.enable = true`), kernel module / `kexec` syscalls, and user-session `root-session` (`execve`/`execveat` with `euid=0`), `ptrace`, `bpf`, privileged `mount` (`euid=0`), and time-change syscalls.
- **Desktop safety:** Logs rotate at `32 MiB × 8` (~256 MiB cap on `/var/log/audit`), low disk triggers `SYSLOG` (10%) then `SUSPEND` (5%)—never `HALT` or `SINGLE`—and `audit-rules-nixos.service` waits for `local-fs.target` + `systemd-tmpfiles-setup.service` so Boot #1 never fails on missing paths.
- **Optional per-host tuning:**
  ```nix
  nixDots.audit = {
    immutable = true;              # lock rules with -e 2 until reboot (enable only after live testing)
    excludeSystemServices = true;  # prepend `-a never,task -F auid=unset` for 0% daemon syscall overhead
    logAccessDenials = true;       # record user-session EACCES/EPERM file opens (noisier)
  };
  ```
- **Daily / incident inspection:**
  ```bash
  sudo nixdots-audit-report            # summary since today
  sudo nixdots-audit-report this-week  # summary for the current week
  sudo auditctl -s                     # verify enabled=1 and lost=0
  sudo auditctl -l                     # list all active kernel audit rules
  ```

### 13.5 Security Verification, Testing & Recovery

**Before rebuilding (local validation):**

```bash
# 1. Run AppArmor Nix evaluation invariants (21 profiles, overrides, recovery, and negative checks)
nix eval --impure --file tests/apparmor-profiles.nix evalChecks

# 2. Compile all 21 rendered nixdots-* profiles against real apparmor_parser 5.0.2
nix build --no-link --impure --file tests/apparmor-profiles.nix fastParserCheck

# 3. Run kernel, auditd, network, DNS, chrony, fwupd, auth & systemd hardening checks
nix eval --impure --file tests/security-hardening.nix evalChecks
```

**After rebuilding (live host security check):**

```bash
# 1. Verify AppArmor is active, all nixdots-* profiles are enforced, and 0 are in complain mode
sudo nixdots-aa-status

# 2. Verify auditd health, zero lost events, AppArmor AVCs, and recent security alerts
sudo nixdots-audit-report today

# 3. Verify nftables firewall, encrypted DNS, egress :53 guard, NTS time sync, firmware daemon, SSH port 47 & sysctls
sudo nft list ruleset
resolvectl status
resolvectl query --cache=no example.com
dig @8.8.8.8 example.com             # on aevora: should fail immediately (admin-prohibited by nixdots-egress)
chronyc -N authdata
fwupdmgr get-devices
ss -tlnp | grep ':47'
sysctl kernel.kptr_restrict kernel.dmesg_restrict kernel.yama.ptrace_scope kernel.unprivileged_bpf_disabled kernel.kexec_load_disabled fs.protected_hardlinks

# 4. Verify agenix secret permissions (Phase 2) and ClamAV updater timer
ls -la /run/agenix
systemctl status clamav-freshclam.timer
```

**Firewall & Encrypted DNS Day-to-Day Operations:**

- **Stop DHCP router DNS probes on persistent home profiles (run once per saved NetworkManager profile; persisted under `/etc/NetworkManager/system-connections` on `aevora`):**
  ```bash
  nmcli connection show
  nmcli connection modify "<CONNECTION_NAME>" ipv4.ignore-auto-dns yes ipv6.ignore-auto-dns yes
  nmcli connection up "<CONNECTION_NAME>"
  ```
- **Temporarily open a dev server port without rebuilding** (auto-clears on reboot or `reset`):
  ```bash
  sudo nixos-firewall-tool open tcp 8000
  sudo nixos-firewall-tool show
  sudo nixos-firewall-tool reset
  ```
- **Declarative LAN service toggles** in [`modules/system/network/firewall.nix`](../modules/system/network/firewall.nix) (all `false` by default): `nixDots.firewall.services.kdeConnect.enable`, `nixDots.firewall.services.syncthing.enable`, `nixDots.firewall.services.localSend.enable`, and `nixDots.firewall.ssh.restrictToPrivateCidrs`.
- **Captive portals (if strict DoT is ever enabled on a mobile link):** temporarily relax DoT on the Wi-Fi interface with `sudo resolvectl dnsovertls <iface> opportunistic` to complete portal login, then restore `sudo resolvectl dnsovertls <iface> yes`.
- **Wrong clock → no DNS (strict DoT on `aevora`):** TLS certificates fail validation when the RTC is badly wrong, which also stops `chrony` NTS from resolving its servers. Recover with `sudo resolvectl dnsovertls <iface> opportunistic`, fix the time (`sudo chronyc makestep` or `sudo date -s ...`), then restore `sudo resolvectl dnsovertls <iface> yes`.
- **Libvirt / Podman guests are isolated from host SSH and each other:** `nixDots.firewall.ssh.denyInterfaces` (`virbr0`, `virbr[1-9]*`, `podman*`, `wgpia*`, `tun*`, `proton*`, `pvpn*`) drops host `:47`, LAN-scoped service toggles, and mDNS `:5353` from those interfaces. Rootful Podman bridges (`podman*`) and `virbr0` NAT guests can forward to WAN, while lateral `virbr0`↔`podman*` and `virbr0`→`virbr[1-9]*` forwarding is explicitly dropped.
- **`log` rules cannot be tested in the netns lab** (nft `log` is silent in non-init network namespaces). After a rebuild, verify live: `sudo journalctl -k -g 'nixos-fw'`.

**Private Internet Access (PIA) VPN via NetworkManager — WireGuard default, OpenVPN fallback:**

Implemented by [`modules/system/network/vpn-pia.nix`](../modules/system/network/vpn-pia.nix) (`nixDots.vpn.pia.*`, enabled on both hosts in [`nix/lib/mkHost.nix`](../nix/lib/mkHost.nix)) plus the tray GUI in [`modules/home/network-manager-applet/default.nix`](../modules/home/network-manager-applet/default.nix). NetworkManager is only the VPN client; the servers are PIA's, so a PIA subscription is required.

- **How it works:** PIA WireGuard has no static configs. `pia-refresh@.service` (root, sandboxed, `LoadCredential`) logs in to PIA's API, picks the lowest-latency server per region, registers a fresh key (`addKey`), and writes runtime profiles `PIA WG <Region>` / `PIA OVPN <Region>` into `/run/NetworkManager/system-connections` (RAM only, `0600`, never in the Nix store or git). A timer refreshes them every 12 h (PIA's login token lasts 24 h); a polkit rule lets only `ahsan` start `pia-refresh@*.service`.
- **Regions:** `singapore` (default), `japan`, `india`, `hongkong` (`nixDots.vpn.pia.regions`).
- **Credentials (one-time, never in git):** the module reads `PIA_USER=` and `PIA_PASS=` lines.
  - *Phase 1 (agenix off, default):* `sudo install -d -m700 /etc/nixdots && sudo install -m600 /dev/stdin /etc/nixdots/pia.env` then type `PIA_USER=p1234567` + `PIA_PASS=...` and press Ctrl-D (`/etc/nixdots` is preserved on `aevora`).
  - *Phase 2 (agenix on):* `agenix -e secrets/pia-credentials.age` with the same two lines, then set `nixDots.secrets.piaCredentials.enable = true` (decrypts to root-only `/run/agenix/pia-credentials`, picked up automatically).
- **Connect / disconnect:** tray icon (nm-applet lists every `PIA WG …` / `PIA OVPN …` profile) or CLI/desktop entries `pia-connect [region] [wireguard|openvpn]` (WireGuard first, automatic OpenVPN fallback) and `pia-disconnect`. Both send desktop notifications via `notify-send` (`libnotify`) when `DISPLAY` or `WAYLAND_DISPLAY` is set. Nothing connects at boot. Re-run `pia-connect` whenever a connection goes stale: PIA expires WireGuard keys after inactivity, so it always registers a fresh key first.
- **DNS / IPv6:** every PIA profile sets `connection.dns-over-tls=0` (PIA's DNS is plaintext *inside* the tunnel; global strict DoT is untouched) and uses PIA's primary+secondary resolvers with a `~.` routing domain. While any VPN interface (`wgpia*`/`tun*`/`proton*`/`pvpn*`) is up, the `vpn-dns-fanout` NetworkManager dispatcher script writes `/run/systemd/resolved.conf.d/90-vpn-no-global-routing.conf` (`Domains=`) and reloads `systemd-resolved` via `SIGHUP` so queries never fan out to both PIA and global Quad9/Cloudflare in parallel; disconnect removes it and restores global `Domains=~.`. `wg*`/`tun*` are exempt from the egress `:53`/`:853` guard. The WireGuard profile routes `::/0` into the tunnel (dummy ULA address) so IPv6 is blackholed instead of leaking; OpenVPN has no IPv6, so IPv6 only stays fully blocked with the killswitch on.
- **Optional killswitch (off by default):** `nixDots.vpn.pia.killSwitch.enable = true` adds `table inet nixdots-vpn-killswitch` (`output` + `forward` hooks: rejects all non-tunnel host egress and drops non-tunnel VM/container forwarded egress except loopback, LAN/DHCP, PIA server IPs in the runtime nftables set `@pia_endpoints_v4` on `udp 1197/1337` — atomically populated by `pia-refresh` from PIA's `servers.json` `wg` + `ovpnudp` lists while preserving any live `wgpia*` peer — the refresh service's login/key registration via static group `pia-refresh` (`meta skgid 612`), and DoT `tcp/853` to pinned `networking.nameservers` IPs only; blocks off-tunnel `10.0.0.242`/`10.0.0.243` leaks). Only when the killswitch is enabled does `pia-refresh@.service` receive `CAP_NET_ADMIN`, `AF_NETLINK`, and `nftables`. Time sync (NTS) and normal browsing stop until the VPN is up; `nixDots.vpn.pia.killSwitch.allowDoT = false` removes the DoT hole (OpenVPN then cannot resolve PIA hostnames).
- **PIA CA:** pinned to immutable commit `fc2dd73a1ccfb5458c56a005b4592476d12f4875` + SHA256 (`ca.rsa.4096.crt` from PIA's official `manual-connections` repo, identical to `openvpn-strong.zip`); the build fails loudly if PIA ever rotates it.
- **Verify after a rebuild:**
  ```bash
  systemctl status pia-refresh.timer && sudo systemctl start pia-refresh@all.service
  nmcli -f NAME,TYPE connection show | grep PIA
  pia-connect                              # WireGuard + Singapore
  curl -s https://www.privateinternetaccess.com/site-api/exposed-check | head -c 200   # or check your IP
  resolvectl status wgpia0                 # DNS over TLS off, PIA DNS present
  curl -6 --max-time 5 https://ifconfig.co || echo "no IPv6 leak (expected)"
  pia-connect hongkong openvpn             # OpenVPN fallback path
  pia-disconnect
  ```
- **Tests (zero VM):** `nix run .#lab-pia-wg-render` (profile renderer + libnm validation), `nix run .#lab-firewall-netns` (rulesets incl. killswitch), `nix run .#lab-dot-resolved` (real `systemd-resolved`); see [`EXTENDED_VERIFICATION.md`](EXTENDED_VERIFICATION.md#labs-6-8-firewall-dot--pia-behavioural-labs-zero-vm).

**Emergency Boot Recovery (`no-apparmor` specialisation):**

- If an enforced AppArmor profile or `auditd` rule ever blocks boot or a critical service, reboot and select **`no-apparmor`** in the `systemd-boot` menu.
- This boots cleanly with `security.apparmor.enable = false`, `nixDots.apparmor.enable = false`, `nixDots.audit.enable = false`, `security.audit.enable = false`, `security.auditd.enable = false`, `apparmor=0`, `audit=0`, and all `AppArmorProfile=` systemd drops cleared so you can adjust config and rebuild.

**Known Upstream Caveats & Optional Future Phases:**

- **D-Bus mediation:** Locked `dbus-broker` v37 does not build with AppArmor support (`services.dbus.apparmor` stays `"disabled"` while `services.dbus.implementation = "broker"`). Profiles emit `abi <abi/5.0>` so D-Bus peer rules activate cleanly once upstream `dbus-broker` supports AppArmor (or if switching to `services.dbus.implementation = "dbus"`).
- **Phase 2 manual setup remaining:** Populate SSH recipient keys in [`secrets.nix`](../secrets.nix), encrypt `secrets/*.age`, populate non-secret GitHub `.pub` keys in [`modules/home/git/default.nix`](../modules/home/git/default.nix), and flip `nixDots.secrets.enable = true` (which also locks the `root` login password with `hashedPassword = "!"`).
- **Intentionally deferred optional security phases:** **Lanzaboote** UEFI Secure Boot (requires manual BIOS Setup Mode + `sbctl` key enrollment + testing NVIDIA/CachyOS kernel signing) and **USBGuard** (requires capturing live USB device IDs for keyboard/mouse/Ledger/HP printer first to avoid lockout).

---

## 14. Gaming Stack (Bazzite-Inspired, `aevora` & `zephyrus`)

Configured via [`modules/system/gaming/default.nix`](../modules/system/gaming/default.nix) (NixOS) and [`modules/home/gaming/default.nix`](../modules/home/gaming/default.nix) (Home Manager, gated automatically on `osConfig.nixDots.gaming.enable`). Enabled on both **`aevora`** ([`hosts/aevora/configuration.nix`](../hosts/aevora/configuration.nix)) and **`zephyrus`** ([`hosts/zephyrus/configuration.nix`](../hosts/zephyrus/configuration.nix)):
- `aevora` enables `scx`, `lact`, `inputRemapper`, and `peripherals.openRgb`.
- `zephyrus` enables `scx` and `inputRemapper`, while keeping `lact = false` (prevents `lactd` from holding the Optimus RTX 3050 Ti awake in D0 per `LACT#828`) and `peripherals.openRgb = false`.

### Included Features

- **Steam & Proton:** `programs.steam` with Wayland Steam Input (`extest`), `protontricks`, `proton-ge-bin`, `proton-cachyos-bin`, `programs.gamescope.enableWsi = true`, `mangohud`, `vkbasalt`, and `obs-vkcapture` (both 64-bit and 32-bit Vulkan layers).
- **Launchers & Wine Tooling:** `lutris`, `heroic`, `umu-launcher`, `protonup-qt`, `winetricks`, `goverlay`, `vkbasalt`, and `dualsensectl`.
- **Micro-Compositor & Performance:** `gamescope` (`capSysNice = false` for Wayland stability; priority handled by `gamemode` + `rtkit`), `gamemode` (with `ahsan` in `gamemode` group), `ntsync` kernel module (`MODE="0660", TAG+="uaccess"`), and Bazzite I/O scheduler udev rules (`kyber` for SATA SSDs, `bfq` for HDDs; NVMe stays `none`).
- **Controllers & Peripherals:** `xone` (Xbox USB/dongle), `xpadneo` (Xbox Bluetooth), `steam-hardware`, `services.lact` (GPU fan/power/OC; `/etc/lact` persisted on `aevora`), `services.input-remapper`, and `services.hardware.openrgb` (localhost-only SDK server; `/var/lib/OpenRGB` persisted on `aevora`).
- **`sched_ext` (`scx_loader`):** `services.scx-loader` with `scx_lavd` by default, working cleanly alongside `kernel.unprivileged_bpf_disabled = 2` (`scx_loader` runs as root with `CAP_BPF`), `net.core.bpf_jit_harden = 1` (unprivileged-only JIT hardening, zero overhead on `scx`), and `auditd` (`bpf-load` filters `auid>=1000` so daemon BPF loads never spam logs).
- **Hyprland Gaming Polish:** Fullscreen-only VRR (`misc.vrr = 2` in [`modules/home/hypr/settings.nix`](../modules/home/hypr/settings.nix)) and `SDL_VIDEODRIVER=wayland,x11` fallback in [`modules/home/hypr/env.nix`](../modules/home/hypr/env.nix).
- **Security Invariants:** All firewall-opening gaming options (`remotePlay`, `localNetworkGameTransfers`, `dedicatedServer`, `sunshine`) stay **off** by default, `gamescopeSession` stays **off** by default, and `ahsan` is never added to the `input` group.

### Useful Launch Options & Commands

```bash
# Steam per-game launch options:
gamemoderun mangohud %command%
gamemoderun mangohud gamescope -f -W 3840 -H 2160 --adaptive-sync -- %command%

# Toggle MangoHud overlay in-game: Shift_R + F12

# Switch or stop sched_ext scheduler live without rebooting:
scxctl get
scxctl switch --sched bpfland   # or lavd / rusty / cosmos
scxctl stop                     # falls back immediately to CachyOS BORE
```

### Verification

```bash
# Local Nix evaluation check (before rebuild):
nix eval --impure --file tests/gaming.nix evalChecks

# Live verification on aevora (after rebuild):
ls -l /dev/ntsync
gamemoded -t
scxctl get
systemctl status scx_loader lactd input-remapper openrgb
```
