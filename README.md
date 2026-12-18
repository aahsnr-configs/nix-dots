# nix-dots

Personal NixOS + Home Manager flake (`x86_64-linux`, user `ahsan`) for **`aevora`** (desktop) and **`zephyrus`** (laptop).

## Stack at a glance

- **Desktop:** Hyprland (`hy3`, `pyprland`) + Noctalia Shell v5 (top horizontal bar with `control-center`, left auto-hiding dock, host-aware bento lockscreen, bundled NixOS `catppuccin-mocha` wallpaper, `JetBrainsMono Nerd Font`, always-on warm Night Light, `location.auto_locate` + Celsius weather, backdrop, hot corners, official plugins) + Noctalia Greeter + Luciole, themed with Stylix (`Flamingo Haze` Base24).
- **Kernel & storage:** `nix-cachyos-kernel` LTO (`x86_64-v3`), Disko LUKS2 + LVM (`vg0`, 16 GiB swap) + Btrfs + ephemeral 4 GiB `tmpfs` `/` (`preservation`), Snapper, `beesd`.
- **Security:** Enforce-only AppArmor (`<abi/5.0>`), NixPak GUI sandboxes, Bubblewrap CLI wrappers, `auditd`, hardened `nftables` + DoT, ClamAV, `agenix` secrets (Phase 2).
- **Editors, AI & virtualization:** Emacs (`emacs-igc-pgtk` with `emacs-jupyter` on cached `zeromq`), Nixvim, VS Code, CTAN-locked TeX Live, Antigravity + OpenCode + SHA-pinned agent skills, QEMU/KVM + rootless Podman/Distrobox (VirtualBox disabled by default for cache hygiene).

## Hosts

| Host | Machine | Storage (Disko) | Host-specific setup |
| :--- | :--- | :--- | :--- |
| `aevora` | Intel 13th-gen + RTX 2080 Ti desktop | Dual NVMe -> LUKS2 -> LVM `vg0` (16 GiB swap + Btrfs) + `tmpfs` `/` | `HDMI-A-5` 4K@60 `2.0x`, `tuned-ppd`, strict DoT + egress DNS guard, gaming stack (`scx`, LACT, OpenRGB), `max-jobs = 2`, `cores = 4` |
| `zephyrus` | ASUS ROG Zephyrus G14 GA401 (AMD + RTX 3050 Ti) | Single NVMe -> LUKS2 -> LVM `vg0` (16 GiB swap + Btrfs) + `tmpfs` `/` | `eDP-1` `2560x1440` `auto` scale, `power-profiles-daemon`, Optimus iGPU-first DRM rules, roaming Wi-Fi/DNS, AC-gated `beesd` & `nixos-upgrade`, gaming stack (`scx`, LACT/OpenRGB off), `max-jobs = 1`, `cores = 4` |

## Repository layout

- [`flake.nix`](flake.nix) / [`flake.lock`](flake.lock): Flake inputs, binary caches, NixOS hosts, 25 pure checks, dev shell, and helper apps.
- [`hosts/`](hosts/): Per-host configs, Disko layouts, hardware configs, and `preservation` rules (`aevora`, `zephyrus`).
- [`modules/system/`](modules/system/): Shared NixOS modules (kernel, storage, networking, security, virtualization, gaming, `agenix`, greeter import).
- [`modules/home/`](modules/home/): Shared Home Manager modules (`hypr`, `noctalia`, `emacs`, `nvim`, `vscode`, `texlive`, `antigravity`, `opencode`, `skills`, `nixpak`, `bwrap`, `git`, `scripts`).
- [`pkgs/`](pkgs/) & [`overlays/`](overlays/): Upstream-pinned overrides (`brave`, `brave-origin`, `vscode`) and updater.
- [`nix/`](nix/) & [`tests/`](tests/): Host builder (`nix/lib/mkHost.nix`), pure contract/artifact checks (`nix/checks/`), closure cache audit (`nix/cache/`), and eval tests.
- [`secrets.nix`](secrets.nix): Recipient public-key template for `agenix`.
- [`docs/Instructions.md`](docs/Instructions.md) & [`docs/INSTALL_RUNBOOK.md`](docs/INSTALL_RUNBOOK.md): Full operations handbook and VirtualBox/bare-metal runbook.

## Installing from a NixOS Live ISO (GUI or TUI)

### Before you start

- Boot a **NixOS 25.11+** Live ISO (Graphical or Minimal) in **UEFI mode** with **Secure Boot disabled**.
- Have Ethernet or Wi-Fi ready; back up target NVMe drive(s) because Disko wipes them completely.

### Step 1: Boot the Live ISO, connect, and open a root shell

- **Graphical ISO:** Close Calamares, connect to the network, and open a terminal.
- **Minimal ISO:** Connect Ethernet (DHCP) or Wi-Fi via `nmtui`.

Verify UEFI and network, then open a root shell for Steps 2–6:

```bash
[ -d /sys/firmware/efi/efivars ] && echo "UEFI OK" || echo "ERROR: reboot in UEFI mode"
ping -c 1 cache.nixos.org
sudo -i
```

*(If a shared IP/CGNAT hits a GitHub `403` rate limit on the Live ISO, log in once via `nix-shell -p gh --run 'gh auth login -h github.com -p https -w'` and run `export NIX_CONFIG="access-tokens = github.com=$(nix-shell -p gh --run 'gh auth token')"`.)*

### Step 2: Clone the repo and verify NVMe disk ID(s)

```bash
git clone https://github.com/aahsnr-configs/nix-dots.git /tmp/nix-dots
cd /tmp/nix-dots
ls -1 /dev/disk/by-id/nvme-*_1
```

Confirm the printed `/dev/disk/by-id/nvme-..._1` path(s) match [`hosts/aevora/disko.nix`](hosts/aevora/disko.nix) (`primary` + `secondary`) or [`hosts/zephyrus/disko.nix`](hosts/zephyrus/disko.nix) (`primary`), and edit only if a drive was replaced.

### Step 3: Partition, encrypt, format, and mount with Disko

Run **only** your host's command (enter the **same passphrase** for both NVMe drives on `aevora` for single-prompt unlock):

- **`aevora`:**
  ```bash
  nix --extra-experimental-features "nix-command flakes" run --no-write-lock-file .#disko -- \
    --mode destroy,format,mount ./hosts/aevora/disko.nix
  ```
- **`zephyrus`:**
  ```bash
  nix --extra-experimental-features "nix-command flakes" run --no-write-lock-file .#disko -- \
    --mode destroy,format,mount ./hosts/zephyrus/disko.nix
  ```

### Step 4: Set `ahsan`'s temporary Phase-1 login password

Because `/` is ephemeral `tmpfs` and the repo ships with `nixDots.secrets.enable = false`, save a salted yescrypt hash on `/persist`:

```bash
install -d -m 0700 /mnt/persist/passwords
mkpasswd -m yescrypt > /mnt/persist/passwords/ahsan
chmod 600 /mnt/persist/passwords/ahsan
test -s /mnt/persist/passwords/ahsan && echo "Password hash saved"
```

Add this line right before the final `}` of `/tmp/nix-dots/hosts/<host>/configuration.nix`:

```nix
  users.users.ahsan.hashedPasswordFile = "/persist/passwords/ahsan";
```

*(If reinstalling from a repo with existing committed `secrets/*.age` and `nixDots.secrets.enable = true`, skip Step 4 and see [Reinstalling with existing `agenix` secrets](#reinstalling-with-existing-agenix-secrets).)*

### Step 5: Install NixOS

Run **only** your host's command (`TMPDIR=/mnt/tmp` avoids filling the 4 GiB `tmpfs` `/mnt`; the `--option` flags enable all binary caches with `cache.numtide.com?priority=50` demoted below `cache.nixos.org` and bounded `max-jobs`/`cores`):

- **`aevora`:**
  ```bash
  rm -f /root/.cache/nix/binary-cache-v*.sqlite*
  chmod 1777 /mnt/tmp
  TMPDIR=/mnt/tmp nixos-install --root /mnt --no-root-passwd --no-channel-copy --no-write-lock-file \
    --flake /tmp/nix-dots#aevora \
    --option accept-flake-config true \
    --option max-jobs 2 \
    --option cores 4 \
    --option narinfo-cache-positive-ttl 3600 \
    --option extra-substituters "https://install.determinate.systems https://nix-community.cachix.org https://nixpkgs-unfree.cachix.org https://cache.numtide.com?priority=50 https://cache.lantian.pub/lantian https://hyprland.cachix.org https://noctalia.cachix.org" \
    --option extra-trusted-public-keys "cache.flakehub.com-3:hJuILl5sVK4iKm86JzgdXW12Y2Hwd5G07qKtHTOcDCM= nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs= nixpkgs-unfree.cachix.org-1:hqvoInulhbV4nJ9yJOEr+4wxhDV4xq2d1DK7S6Nj6rs= niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g= lantian:WVGO7vsRMSEN+h7Lp7kv6SAmrkEXgUGbbXm7jMDjBuQ= hyprland.cachix.org-1:a7pgxzMz7+chwVL3/pzj6jIBMioiJM7ypFP8PwtkuGc= noctalia.cachix.org-1:pCOR47nnMEo5thcxNDtzWpOxNFQsBRglJzxWPp3dkU4="
  ```
- **`zephyrus`:**
  ```bash
  rm -f /root/.cache/nix/binary-cache-v*.sqlite*
  chmod 1777 /mnt/tmp
  TMPDIR=/mnt/tmp nixos-install --root /mnt --no-root-passwd --no-channel-copy --no-write-lock-file \
    --flake /tmp/nix-dots#zephyrus \
    --option accept-flake-config true \
    --option max-jobs 1 \
    --option cores 4 \
    --option narinfo-cache-positive-ttl 3600 \
    --option extra-substituters "https://install.determinate.systems https://nix-community.cachix.org https://nixpkgs-unfree.cachix.org https://cache.numtide.com?priority=50 https://cache.lantian.pub/lantian https://hyprland.cachix.org https://noctalia.cachix.org" \
    --option extra-trusted-public-keys "cache.flakehub.com-3:hJuILl5sVK4iKm86JzgdXW12Y2Hwd5G07qKtHTOcDCM= nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs= nixpkgs-unfree.cachix.org-1:hqvoInulhbV4nJ9yJOEr+4wxhDV4xq2d1DK7S6Nj6rs= niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g= lantian:WVGO7vsRMSEN+h7Lp7kv6SAmrkEXgUGbbXm7jMDjBuQ= hyprland.cachix.org-1:a7pgxzMz7+chwVL3/pzj6jIBMioiJM7ypFP8PwtkuGc= noctalia.cachix.org-1:pCOR47nnMEo5thcxNDtzWpOxNFQsBRglJzxWPp3dkU4="
  ```

### Step 6: Copy the flake, unmount, and reboot

```bash
install -d -m 0700 -o 1000 -g 100 /mnt/home/ahsan
cp -a /tmp/nix-dots /mnt/home/ahsan/nix-dots
chown -R 1000:100 /mnt/home/ahsan/nix-dots
umount -R /mnt
reboot
```

Remove the USB drive, unlock LUKS2, and sign in at the Noctalia greeter as `ahsan`.

## After first boot

### Automated setup & `agenix` switchover (`post-install-setup`)

Run [`post-install-setup`](modules/home/scripts/bash/post-install-setup) (preinstalled on `PATH`) before the nightly `04:00` `nixos-upgrade` timer runs:

```bash
post-install-setup --dry-run                       # preview all steps without changing anything
post-install-setup                                 # interactive setup (or pass --import-keys /path/to/keys)
```

What it handles automatically (1st-host setup and 2nd-host `age` rekeying):
1. Moves `~/nix-dots` → `~/Git/configs/nix-dots` (leaving a `~/nix-dots` symlink) so `aahsnr-configs` Git rules apply automatically.
2. Creates/reuses `~/.ssh/id_ed25519_agenix_admin`, reads `/persist/etc/ssh/ssh_host_ed25519_key.pub`, and updates [`secrets.nix`](secrets.nix).
3. Imports or generates the 5 GitHub Ed25519 SSH keys (`configs`, `personal`, `work`, `common`, `halcyon`), populates `publicKey` in [`modules/home/git/default.nix`](modules/home/git/default.nix), and backs up plaintext keys to `~/ssh-key-backup/`.
4. Encrypts the 6 required secrets (`ahsan-password` + 5 SSH keys) and prompts for all 7 optional `agenix` secrets (`gemini-api-key`, `nix-access-tokens`, `atuin-key`, `pia-credentials`, `antigravity-oauth-token`, `antigravity-adc`, `antigravity-plugin-secrets`; skip with `--skip-optional-secrets`).
5. Replaces the temporary `hashedPasswordFile` in `hosts/<host>/configuration.nix` with `nixDots.secrets.enable = true` (plus enabled optional toggles), configures `zephyrus` `/etc/asusd/asusd.ron` (if present) and `libvirt`'s `default` NAT network.
6. Verifies zero plaintext secrets are staged, runs `nixos-rebuild switch --sudo --accept-flake-config`, confirms `/run/agenix/ahsan-password` and `~/.ssh/id_ed25519_aahsnr_*` symlinks before deleting `/persist/passwords`, and commits + pushes (`git push -u origin HEAD`) to `aahsnr-configs/nix-dots` (use `--no-push` to push manually).

*(If using your own fork instead of `aahsnr-configs/nix-dots`, point `system.autoUpgrade.flake` in [`modules/system/nix/default.nix`](modules/system/nix/default.nix) at your fork or set `system.autoUpgrade.enable = false`.)*

### Day-to-day rebuilds, checks & maintenance

```bash
cd ~/Git/configs/nix-dots
nixos-rebuild switch --sudo --accept-flake-config --flake .#aevora   # or .#zephyrus
nix flake check --no-build --no-write-lock-file
nix build --no-link --no-write-lock-file .#checks.x86_64-linux.shell-scripts
nix run .#closure-audit -- --host zephyrus
nix run .#update-upstream-packages -- --status
nix run .#update-texlive-packages -- --check
```

*(If a garbage-collected binary cache returns a stale `.nar.zst` 404, clear local `.narinfo` caches with `rm -f ~/.cache/nix/binary-cache-v*.sqlite* && sudo rm -f /root/.cache/nix/binary-cache-v*.sqlite*` and retry.)*

## Reinstalling with existing `agenix` secrets

Only if your repo already has `nixDots.secrets.enable = true` and committed `secrets/*.age` files, and you have a backup of `/persist/etc/ssh/ssh_host_ed25519_key`:

1. Complete **Steps 1–3** above and **skip Step 4**.
2. Restore your backed-up host key onto `/mnt/persist`:
   ```bash
   install -d -m 0755 /mnt/persist/etc/ssh
   install -m 0600 -o root -g root /path/to/ssh_host_ed25519_key /mnt/persist/etc/ssh/ssh_host_ed25519_key
   ssh-keygen -y -f /mnt/persist/etc/ssh/ssh_host_ed25519_key > /mnt/persist/etc/ssh/ssh_host_ed25519_key.pub
   chmod 644 /mnt/persist/etc/ssh/ssh_host_ed25519_key.pub
   ```
3. Continue with **Steps 5–6**. `agenix` decrypts `secrets/ahsan-password.age` automatically on boot.
