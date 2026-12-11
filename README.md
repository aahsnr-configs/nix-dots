# nix-dots

Personal NixOS and Home Manager flake (`x86_64-linux`) for my desktop (`aevora`) and laptop (`zephyrus`). Both machines share an ephemeral `tmpfs` root (`/`) with Disko-managed LUKS2 + LVM + Btrfs storage, a Wayland desktop built around Hyprland and Noctalia v5, a CachyOS kernel with gaming tuning, strict AppArmor/nftables/NixPak hardening, and declarative setups for Emacs (`emacs-igc-pgtk`), Nixvim, VS Code, TeX Live, and AI coding tools.

## Hosts

- **`aevora` (Desktop):** Intel 13th-gen + RTX 2080 Ti, dual-NVMe LUKS2/LVM/Btrfs pool, `tuned-ppd`, strict DNS-over-TLS + egress DNS guard, LACT, and OpenRGB.
- **`zephyrus` (ASUS ROG Zephyrus G14):** AMD iGPU + RTX 3050 Ti (Optimus D3cold), single-NVMe LUKS2/LVM/Btrfs pool, `power-profiles-daemon`, roaming Wi-Fi/captive-portal DNS posture, and AC-gated background upgrades/dedup.

## Repository Layout

- `flake.nix` / `flake.lock` - Flake inputs, outputs, devShell, and updater apps.
- `hosts/` - Host definitions (`aevora`, `zephyrus`), hardware configs, Disko layouts, and per-host persistence.
- `modules/system/` - Shared NixOS modules (kernel, storage/preservation, networking/PIA VPN, AppArmor/auditd, gaming, virtualization).
- `modules/home/` - Shared Home Manager modules (Hyprland, Noctalia, NixPak/bwrap sandboxes, Emacs, Nixvim, VS Code, TeX Live, shell/CLI, custom scripts).
- `pkgs/` & `overlays/` - Manifest-driven upstream package overrides (`pkgs/manifest.nix`, `pkgs/lock.json`).
- `nix/` & `tests/` - Host factory (`nix/lib/`), local verification checks (`nix/checks/`), and closure cache auditor (`nix/cache/`).
- `docs/` - Full handbook ([`docs/Instructions.md`](docs/Instructions.md)), install & VM runbook ([`docs/INSTALL_RUNBOOK.md`](docs/INSTALL_RUNBOOK.md)), and testing guides ([`docs/TESTING.md`](docs/TESTING.md), [`docs/VM.md`](docs/VM.md)).

## Installing from a NixOS Live ISO (GUI or TUI)

Both the **NixOS Graphical ISO (GUI)** and the **NixOS Minimal ISO (TUI)** work with the exact same `disko-install` flake commands below.

> **Warning:** `disko-install` permanently wipes the target NVMe drive(s) you pass with `--disk`.

### 1. Boot the Live ISO and Connect to the Network

Boot a **NixOS 25.11+ live ISO in UEFI mode** (both hosts use `systemd-boot`; confirm UEFI with `ls /sys/firmware/efi/efivars`):

- **Graphical ISO (GUI):** Close the Calamares installer when it opens (do not run it; Disko manages partitioning and encryption). Connect to Ethernet or Wi-Fi from the desktop network menu, then open **Terminal** (GNOME) or **Konsole** (Plasma).
- **Minimal ISO (TUI):** You are logged in automatically as `nixos` with passwordless `sudo`. Ethernet connects via DHCP; for Wi-Fi, run `nmtui` or `nmcli device wifi connect "<SSID>" password "<PASSWORD>"` (on older `<=25.05` Minimal ISOs without NetworkManager, run `sudo systemctl start wpa_supplicant` and configure Wi-Fi via `wpa_cli`).

Verify your whole-disk NVMe device IDs (exclude `-part*` partition entries):

```bash
ls -la /dev/disk/by-id/nvme-* | grep -v -- '-part'
```

### 2. Set Login Credentials Before Installing

Because `/` is an ephemeral `tmpfs` (reset on every reboot without persisting `/etc/shadow`), running `passwd` inside `nixos-enter` after install will not survive reboot.

- **Phase 1 (first install before enabling `agenix` secrets):** Generate a password hash on the live ISO (`mkpasswd` is preinstalled) so `disko-install` bakes it into Generation 1 via `--system-config`:

  ```bash
  PASS_HASH=$(mkpasswd -m yescrypt)
  ```

  > **Note:** `--system-config` only applies to Generation 1. After first boot, set up Phase 2 (`agenix`) or add a declarative password/SSH key in your local flake **before** running `nixos-rebuild switch` or letting the 04:00 `nixos-upgrade` timer build Generation 2, otherwise rebooting into Generation 2 will lock you out (you can still roll back to Generation 1 in the `systemd-boot` menu).

- **Phase 2 (`nixDots.secrets.enable = true`):** Point `--flake` at your branch/clone where `nixDots.secrets.enable = true` and `secrets/ahsan-password.age` are committed, skip `PASS_HASH` / `--system-config`, set `sudo chown root:root /path/to/ssh_host_ed25519_key && sudo chmod 600 /path/to/ssh_host_ed25519_key` (`disko-install --extra-files` preserves source ownership), and pass `--extra-files /path/to/ssh_host_ed25519_key /persist/etc/ssh/ssh_host_ed25519_key`.

### 3. Configure Binary Caches and Run `disko-install`

Set the binary caches in the same shell (do not switch to `sudo -i` between steps) so the live ISO downloads pre-built CachyOS kernel, Emacs, and extra packages instead of compiling them from source:

```bash
EXTRA_SUBS="https://install.determinate.systems https://nix-community.cachix.org https://nixpkgs-unfree.cachix.org https://cache.numtide.com https://cache.lantian.pub/lantian"
EXTRA_KEYS="nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs= nixpkgs-unfree.cachix.org-1:hqvoInulhbV4nJ9yJOEr+4wxhDV4xq2d1DK7S6Nj6rs= cache.flakehub.com-3:hJuILl5sVK4iKm86JzgdXW12Y2Hwd5G07qKtHTOcDCM= niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g= lantian:WVGO7vsRMSEN+h7Lp7kv6SAmrkEXgUGbbXm7jMDjBuQ="
```

#### Install `aevora` (dual NVMe)

Disko will prompt for a LUKS2 passphrase on both `primary` and `secondary`: enter the **same passphrase** for both so `systemd-cryptsetup` unlocks both drives with one prompt at boot:

```bash
sudo nix --extra-experimental-features "nix-command flakes" \
  run 'github:nix-community/disko/latest#disko-install' -- \
  --write-efi-boot-entries \
  --flake 'github:aahsnr-configs/nix-dots#aevora' \
  --disk primary /dev/disk/by-id/nvme-Corsair_MP400_20428274000129552382_1 \
  --disk secondary /dev/disk/by-id/nvme-INTEL_SSDPEKNU512GZ_BTKA120508QF512A_1 \
  --option extra-substituters "$EXTRA_SUBS" \
  --option extra-trusted-public-keys "$EXTRA_KEYS" \
  --system-config "{\"users\":{\"users\":{\"ahsan\":{\"initialHashedPassword\":\"${PASS_HASH:?Run mkpasswd first}\"}}}}"
```

#### Install `zephyrus` (single NVMe)

Replace `<YOUR_ZEPHYRUS_NVME_ID>` with the real whole-disk ID from Step 1 (this overrides the safety placeholder in `hosts/zephyrus/disko.nix`; update that file in your clone later if you plan to run standalone `disko` without `--disk`):

```bash
sudo nix --extra-experimental-features "nix-command flakes" \
  run 'github:nix-community/disko/latest#disko-install' -- \
  --write-efi-boot-entries \
  --flake 'github:aahsnr-configs/nix-dots#zephyrus' \
  --disk primary /dev/disk/by-id/nvme-<YOUR_ZEPHYRUS_NVME_ID> \
  --option extra-substituters "$EXTRA_SUBS" \
  --option extra-trusted-public-keys "$EXTRA_KEYS" \
  --system-config "{\"users\":{\"users\":{\"ahsan\":{\"initialHashedPassword\":\"${PASS_HASH:?Run mkpasswd first}\"}}}}"
```

When the command prints `disko-install succeeded`, reboot and unplug the USB drive:

```bash
sudo reboot
```

> **Low-RAM live ISO tip (`<16 GiB` RAM or VM):** `disko-install` builds the closure in live-ISO RAM before formatting the disk. If you hit an OOM or full `/nix/store`, use the 2-step `disko` + `nixos-install --flake` procedure in [`docs/INSTALL_RUNBOOK.md`](docs/INSTALL_RUNBOOK.md) so packages write directly to the NVMe `@nix` subvolume.

## Day-to-Day Rebuilds & Checks

After booting into the installed system with the repo cloned locally (if you used Phase 1 `--system-config`, configure Phase 2 `agenix` or a declarative password/SSH key first so the new generation does not lock you out on reboot):

```bash
# Apply changes for this machine
sudo nixos-rebuild switch --flake .#aevora    # or .#zephyrus

# Run fast local evaluation & contract checks
nix flake check --no-build --no-write-lock-file
```

See [`docs/Instructions.md`](docs/Instructions.md) for secrets setup (`agenix`), PIA VPN configuration, sandboxing, and maintenance commands.
