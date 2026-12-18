# nix-dots

Personal NixOS and Home Manager flake (`x86_64-linux`) for two machines: **`aevora`** (desktop) and **`zephyrus`** (laptop). Both hosts share a Hyprland + Noctalia Wayland desktop styled with Stylix, the CachyOS LTO kernel, LUKS2 + LVM + Btrfs storage with an ephemeral `tmpfs` root (`preservation`), AppArmor + NixPak + Bubblewrap sandboxing, Emacs (`emacs-igc-pgtk`), Nixvim, VS Code, TeX Live, QEMU/KVM, Podman, and optional `agenix` secrets.

## Hosts

| Host | Machine | Storage (Disko) | Host-specific setup |
| :--- | :--- | :--- | :--- |
| `aevora` | Intel 13th-gen + RTX 2080 Ti desktop | Dual NVMe -> LUKS2 -> LVM `vg0` (16 GiB swap + Btrfs) + `tmpfs` `/` | `tuned-ppd`, strict DNS-over-TLS + egress DNS guard, gaming stack with `scx`, LACT, and OpenRGB |
| `zephyrus` | ASUS ROG Zephyrus G14 GA401 (AMD + RTX 3050 Ti) | Single NVMe -> LUKS2 -> LVM `vg0` (16 GiB swap + Btrfs) + `tmpfs` `/` | `power-profiles-daemon`, Optimus iGPU-first DRM rules, roaming Wi-Fi/DNS posture, AC-gated `beesd` & `nixos-upgrade`, gaming stack with `scx` (LACT/OpenRGB off) |

## Repository layout

- [`flake.nix`](flake.nix) / [`flake.lock`](flake.lock): Flake inputs, NixOS hosts, pure Nix checks, dev shell, and package updater apps.
- [`hosts/`](hosts/): Per-host configurations, Disko layouts, hardware configs, and host-specific persistence (`aevora` and `zephyrus`).
- [`modules/system/`](modules/system/): Shared NixOS modules (kernel/boot, storage/preservation, networking, security, virtualization, gaming, `agenix`).
- [`modules/home/`](modules/home/): Shared Home Manager modules for user `ahsan` (Hyprland, Noctalia, Emacs, Nixvim, sandboxing, shell, scripts).
- [`pkgs/`](pkgs/) & [`overlays/`](overlays/): Upstream-pinned custom package overrides and updater script.
- [`nix/`](nix/) & [`tests/`](tests/): Host builder (`nix/lib/mkHost.nix`), pure Nix checks (`nix/checks/`), cache audit apps, and eval tests.
- [`secrets.nix`](secrets.nix): Recipient public-key rules template for `agenix`.

## Installing from a NixOS Live ISO (GUI or TUI)

### Before you start

- Download a **NixOS 25.11 or newer** Live ISO (Graphical GUI or Minimal TUI) and boot it in **UEFI mode** with **Secure Boot disabled**.
- Have wired Ethernet or Wi-Fi credentials ready.
- Back up anything on the target NVMe drive(s). Disko wipes the entire drive(s) and does not preserve existing partitions.

### Step 1: Boot the Live ISO, connect to the internet, and open a root shell

- **Graphical (GUI) ISO:** Close the Calamares installer window (do not use it), connect to Ethernet or Wi-Fi from the desktop network menu, then open a terminal.
- **Minimal (TUI) ISO:** You are logged in automatically as `nixos`. Ethernet connects via DHCP; for Wi-Fi, run `nmtui`, select **Activate a connection**, and connect.

Verify UEFI boot mode and internet access:

```bash
[ -d /sys/firmware/efi/efivars ] && echo "UEFI OK" || echo "ERROR: reboot in UEFI mode"
ping -c 1 cache.nixos.org
```

Do not continue if the first command prints `ERROR: reboot in UEFI mode` or if `ping` fails.

Once both checks succeed, open a root shell and stay in it for Steps 2 through 6:

```bash
sudo -i
```

*(Because [`flake.lock`](flake.lock) pins all inputs and Step 3 uses `.#disko`, normal installs download public archive tarballs without calling `api.github.com`. If a shared IP/CGNAT still hits a GitHub `403` rate limit on the Live ISO, which does not preinstall `gh`, fetch `gh` from `cache.nixos.org` via the bundled channel and log in with a one-time browser code on another device: `nix-shell -p gh --run 'gh auth login -h github.com -p https -w'` followed by `export NIX_CONFIG="access-tokens = github.com=$(nix-shell -p gh --run 'gh auth token')"`.)*

### Step 2: Clone the repo and check your NVMe disk ID(s)

```bash
git clone https://github.com/aahsnr-configs/nix-dots.git /tmp/nix-dots
cd /tmp/nix-dots
ls -1 /dev/disk/by-id/nvme-*_1
```

This prints one canonical `/dev/disk/by-id/nvme-<MODEL>_<SERIAL>_1` path per installed NVMe SSD (`_1` is NVMe namespace 1, filtering out partitions, obsolete duplicates without `_1`, and `nvme-eui.*` / `nvme-nvme.*` aliases). Run `lsblk -No NAME,SIZE,MODEL` if you want to cross-check drive size and model.

- **`aevora` (dual NVMe):** Confirm that `primary` and `secondary` in [`hosts/aevora/disko.nix`](hosts/aevora/disko.nix) match your two `/dev/disk/by-id/nvme-..._1` paths. Edit `hosts/aevora/disko.nix` only if you replaced a drive.
- **`zephyrus` (single NVMe):** Confirm that `primary` in [`hosts/zephyrus/disko.nix`](hosts/zephyrus/disko.nix) matches your `/dev/disk/by-id/nvme-..._1` path. Edit `hosts/zephyrus/disko.nix` only if you replaced the drive.

### Step 3: Partition, encrypt, format, and mount the disk(s)

Run **only** the command for the host you are installing. This wipes the target NVMe drive(s), creates GPT + 2 GiB EFI (`/boot`) + LUKS2 + LVM (`vg0`) + 16 GiB swap + Btrfs subvolumes (`@home`, `@nix`, `@persist`, `@log`, `@tmp`, snapshots), and mounts everything under `/mnt`.

- **`aevora`:**
  ```bash
  nix --extra-experimental-features "nix-command flakes" run --no-write-lock-file .#disko -- \
    --mode destroy,format,mount ./hosts/aevora/disko.nix
  ```
  Disko asks you to confirm wiping the drives, then prompts for a LUKS2 passphrase and confirmation for each NVMe. Enter the **same passphrase** for both drives so `systemd-cryptsetup` unlocks both with a single prompt at boot.

- **`zephyrus`:**
  ```bash
  nix --extra-experimental-features "nix-command flakes" run --no-write-lock-file .#disko -- \
    --mode destroy,format,mount ./hosts/zephyrus/disko.nix
  ```
  Disko asks you to confirm wiping the drive, then prompts for the LUKS2 passphrase and confirmation.

### Step 4: Set `ahsan`'s login password

Both hosts mount `/` on `tmpfs` (reset on every reboot), so `passwd` does not survive a reboot, and this repo ships with `nixDots.secrets.enable = false`. Save a salted password hash on the encrypted `/persist` volume and point the host config at it:

```bash
install -d -m 0700 /mnt/persist/passwords
mkpasswd -m yescrypt > /mnt/persist/passwords/ahsan
chmod 600 /mnt/persist/passwords/ahsan
test -s /mnt/persist/passwords/ahsan && echo "Password hash saved"
```

`mkpasswd` prompts only once with no confirmation (and `root` is locked with the `systemd-boot` editor disabled), so type carefully and confirm that the last command prints `Password hash saved`. Next, open your host's configuration file:

- **`aevora`:** `nano /tmp/nix-dots/hosts/aevora/configuration.nix`
- **`zephyrus`:** `nano /tmp/nix-dots/hosts/zephyrus/configuration.nix`

Add this single line right before the final `}`, then save and exit:

```nix
  users.users.ahsan.hashedPasswordFile = "/persist/passwords/ahsan";
```

*(If you are reinstalling from a repository that already has `nixDots.secrets.enable = true` and committed `secrets/*.age` files, skip Step 4 and follow [Reinstalling with existing `agenix` secrets](#reinstalling-with-existing-agenix-secrets) before Step 5.)*

### Step 5: Install NixOS

Run **only** the block for your host. Setting `TMPDIR=/mnt/tmp` keeps temporary build files on the NVMe `@tmp` subvolume instead of the 4 GiB `tmpfs` `/mnt`, `rm -f /root/.cache/nix/binary-cache-v*.sqlite*` clears any stale Live ISO `.narinfo` cache if retrying, `--no-channel-copy` skips copying legacy channels, and `--option` enables this flake's binary caches (with `cache.numtide.com?priority=50` demoted below `cache.nixos.org` and `narinfo-cache-positive-ttl = 3600`) plus `max-jobs`/`cores` caps so the CachyOS kernel, Hyprland, Noctalia, and Emacs download pre-built. (Ignore Nix's `Git tree '/tmp/nix-dots' is dirty` warning; Nix includes your tracked-file edits automatically.)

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

### Step 6: Copy the flake to `/home/ahsan`, unmount, and reboot

```bash
install -d -m 0700 -o 1000 -g 100 /mnt/home/ahsan
cp -a /tmp/nix-dots /mnt/home/ahsan/nix-dots
chown -R 1000:100 /mnt/home/ahsan/nix-dots
umount -R /mnt
reboot
```

Remove the USB drive when the machine restarts. Unlock LUKS2 with the passphrase from Step 3, then sign in at the Noctalia greeter as `ahsan` with the password from Step 4.

## After first boot

### Keep nightly `nixos-upgrade` from dropping your password

[`modules/system/nix/default.nix`](modules/system/nix/default.nix) schedules a nightly `04:00` `nixos-rebuild boot` against `github:aahsnr-configs/nix-dots`. Before that timer runs, pick one:

- **If pushing directly to `github:aahsnr-configs/nix-dots`:** Commit and push your Step 4 `hashedPasswordFile` line (it only stores a path, not your password hash) and any `hosts/zephyrus/disko.nix` edit, or switch to `agenix` below and push.
- **If using your own fork:** Point `system.autoUpgrade.flake` in [`modules/system/nix/default.nix`](modules/system/nix/default.nix) at your fork, commit and push your changes there, then rebuild (`nixos-rebuild switch --sudo --flake .#<host>`).
- **To disable automatic upgrades:** Set `system.autoUpgrade.enable = false;` in [`modules/system/nix/default.nix`](modules/system/nix/default.nix) and rebuild (`nixos-rebuild switch --sudo --flake .#<host>`).

### Day-to-day rebuilds and checks

```bash
cd ~/nix-dots
nixos-rebuild switch --sudo --accept-flake-config --flake .#aevora   # or .#zephyrus
nix flake check --no-build --no-write-lock-file
```

*(Pass `--accept-flake-config` whenever `flake.nix`'s binary caches change so Nix picks up the updated `nixConfig` before `/etc/nix/nix.conf` is rewritten. If a garbage-collected cache ever returns a stale `.nar.zst` 404, clear the local `.narinfo` cache with `rm -f ~/.cache/nix/binary-cache-v*.sqlite* && sudo rm -f /root/.cache/nix/binary-cache-v*.sqlite*` before retrying.)*

### Optional: Switch to `agenix` secrets

First boot generates the host SSH keypair at `/persist/etc/ssh/ssh_host_ed25519_key{,.pub}`. Once booted, you can move `ahsan`'s password and your GitHub SSH keys into `agenix`:

1. Read the host public key (`cat /persist/etc/ssh/ssh_host_ed25519_key.pub`) and replace the `REPLACE_WITH_*` placeholders in [`secrets.nix`](secrets.nix) with your admin recovery SSH public key and your host public key(s). *(If you have only installed one host so far, remove the uninstalled host from `allSystems` in `secrets.nix` until you install it and rekey with `agenix -r -i /path/to/admin_key`, or `sudo agenix -r -i /persist/etc/ssh/ssh_host_ed25519_key`, since `agenix -r` only checks `~/.ssh/id_rsa` and `~/.ssh/id_ed25519` by default.)*
2. From `~/nix-dots`, create the six encrypted files required when `nixDots.secrets.enable = true` (defined in [`modules/system/secrets/default.nix`](modules/system/secrets/default.nix)) and stage them in Git:
   ```bash
   cd ~/nix-dots
   PASS_HASH="$(mkpasswd -m yescrypt)"
   test -n "$PASS_HASH" && printf '%s\n' "$PASS_HASH" | agenix -e secrets/ahsan-password.age
   unset PASS_HASH
   agenix -e secrets/ssh-key-configs.age
   agenix -e secrets/ssh-key-personal.age
   agenix -e secrets/ssh-key-work.age
   agenix -e secrets/ssh-key-common.age
   agenix -e secrets/ssh-key-halcyon.age
   git add secrets.nix secrets/
   ```
   *(Pass `EDITOR=nano` before `agenix -e` if you prefer `nano`, or pipe an existing private key via `agenix -e secrets/ssh-key-<account>.age < /path/to/key`. Back up any existing plaintext keys at `~/.ssh/id_ed25519_aahsnr_*` before Step 4, as `systemd-tmpfiles` `L+` rules replace them with symlinks to `/run/agenix/`.)*
3. In `hosts/<host>/configuration.nix`, remove the temporary `users.users.ahsan.hashedPasswordFile = "/persist/passwords/ahsan";` line and add:
   ```nix
   nixDots.secrets.enable = true;
   ```
4. Rebuild, confirm `agenix` decrypted your password, and delete the temporary password hash file:
   ```bash
   nixos-rebuild switch --sudo --flake ~/nix-dots#aevora   # or #zephyrus
   sudo test -s /run/agenix/ahsan-password && sudo rm -rf /persist/passwords
   ```
   *(Optional: to avoid GitHub `403` rate limits when running `nix flake update` later, either save `access-tokens = github.com=<PAT>` in `/persist/etc/nix/access-tokens.conf` with `root:wheel` `0640` or enable `nixDots.secrets.nixAccessTokens.enable = true` with `secrets/nix-access-tokens.age` in [`modules/system/secrets/default.nix`](modules/system/secrets/default.nix).)*

## Reinstalling with existing `agenix` secrets

Follow this **only** if your repository already has `nixDots.secrets.enable = true` and committed `secrets/*.age` files, and you have a backup of the host's `/persist/etc/ssh/ssh_host_ed25519_key` private key:

1. Complete **Steps 1 through 3** above (clone your own repository URL in Step 2 if you maintain a fork).
2. **Skip Step 4** and restore your backed-up host SSH private key onto `/mnt/persist` instead:
   ```bash
   install -d -m 0755 /mnt/persist/etc/ssh
   install -m 0600 -o root -g root /path/to/ssh_host_ed25519_key /mnt/persist/etc/ssh/ssh_host_ed25519_key
   ssh-keygen -y -f /mnt/persist/etc/ssh/ssh_host_ed25519_key > /mnt/persist/etc/ssh/ssh_host_ed25519_key.pub
   chmod 644 /mnt/persist/etc/ssh/ssh_host_ed25519_key.pub
   ```
   *(Replace `/path/to/ssh_host_ed25519_key` with the path to your backed-up key on your USB stick or recovery media.)*
3. Continue with **Step 5** and **Step 6**. On boot, `agenix` reads `/persist/etc/ssh/ssh_host_ed25519_key` (`nixDots.secrets.usePersistHostKey = true`) and decrypts `secrets/ahsan-password.age` automatically.
