# NixOS `aevora` Install & VirtualBox Testing Runbook

This runbook covers:
1. How the dual-NVMe LUKS2 passphrase works (creation & single-prompt boot unlock).
2. Direct one-line installation of `aevora` from a NixOS live ISO using flakes and `disko-install` (bypassing Calamares so Disko manages the disks).
3. End-to-end testing in VirtualBox with two virtual disks.

---

## 1. LUKS2 Passphrase Lifecycle

- **When you create the passphrase:** During the live-ISO `disko-install` (or `disko`) step. Because `hosts/aevora/disko.nix` sets `askPassword = true` on both `cryptlvm` (primary NVMe) and `cryptlvm2` (secondary NVMe), Disko prompts you interactively to create and confirm the passphrase for each drive:
  1. `Enter password for /dev/disk/by-partlabel/disk-primary-cryptlvm:`
  2. `Enter password for /dev/disk/by-partlabel/disk-secondary-cryptlvm2:`
  - **Use the exact same passphrase for both drives.**
- **Every normal boot (including the 1st boot):** You only enter your passphrase **once**. NixOS 26.11 uses `systemd-initrd` (`systemd-cryptsetup`) by default, which caches the passphrase in the Linux kernel keyring and automatically reuses it to unlock `cryptlvm2` immediately after `cryptlvm`.

---

## 2. Bare-Metal Live-ISO Install (`aevora`)

> **Caution:** This permanently wipes both NVMe drives listed in `ssd-identifiers.txt` (`nvme-Corsair_MP400_20428274000129552382_1` and `nvme-INTEL_SSDPEKNU512GZ_BTKA120508QF512A_1`).

1. Boot the **NixOS Minimal ISO** (if using the Graphical ISO, close Calamares immediately and open a terminal — never run the GUI installer).
2. Verify both NVMe drives are visible:
   ```bash
   ls -la /dev/disk/by-id/nvme-*
   ```
3. Run the **single-line direct install** from GitHub (enables flakes inline, accepts `nix-cachyos-kernel`'s binary cache, partitions & encrypts both NVMe drives via Disko, installs your `aevora` flake closure, and writes the `systemd-boot` EFI entry):
   ```bash
   sudo nix --extra-experimental-features "nix-command flakes" \
     --option accept-flake-config true \
     run 'github:nix-community/disko/latest#disko-install' -- \
     --write-efi-boot-entries \
     --flake 'github:aahsnr-configs/nix-dots#aevora' \
     --disk primary /dev/disk/by-id/nvme-Corsair_MP400_20428274000129552382_1 \
     --disk secondary /dev/disk/by-id/nvme-INTEL_SSDPEKNU512GZ_BTKA120508QF512A_1
   ```
   Enter the **same passphrase** when prompted for `primary` and `secondary`.
4. **Bootstrap host SSH key & password before rebooting:**
   - **If `nixDots.secrets.enable = true` (Phase 2):** Pre-seed the host's `/mnt/persist/etc/ssh/ssh_host_ed25519_key` (matching the public key in `secrets.nix`) before rebooting so `agenix` decrypts `ahsan-password.age` on first boot (no manual `passwd` needed because `users.mutableUsers = false`).
   - **If `nixDots.secrets.enable = false` (Phase 1 / first-ever boot before encrypting secrets):** Because `/` is `tmpfs`, `/etc/shadow` is not persisted across reboots until `ahsan-password.age` is enabled. For an initial Phase 1 test boot in VirtualBox, either set `nixDots.secrets.enable = true` with a test `ahsan-password.age` first, or temporarily set `users.users.ahsan.initialPassword` for the VM test only (never commit real passwords).

### Alternative 2-Step Install (Inspect `/mnt` Before Installing)

```bash
# Step A: Partition, encrypt, format, and mount under /mnt
sudo nix --extra-experimental-features "nix-command flakes" \
  run 'github:nix-community/disko/latest' -- \
  --mode destroy,format,mount \
  --flake 'github:aahsnr-configs/nix-dots#aevora'

# Step B: Install flake and reboot
# IMPORTANT: Do NOT use `nixos-enter --root /mnt -c 'passwd ahsan'` on aevora!
# Because `/` is an ephemeral tmpfs, `/etc/shadow` created during install vanishes on reboot.
# Instead, before rebooting, either:
#   - Option A (Recommended): Enable Phase 2 (`nixDots.secrets.enable = true` with `secrets/ahsan-password.age`)
#     and pre-seed `/mnt/persist/etc/ssh/ssh_host_ed25519_key`, OR
#   - Option B (Boot #1 / VM test before Phase 2): Temporarily set `users.users.ahsan.initialHashedPassword`
#     (generated with `mkpasswd -m yescrypt`, or `initialPassword` for throwaway VMs only) before installing.
sudo nixos-install --no-root-passwd \
  --flake 'github:aahsnr-configs/nix-dots#aevora' \
  --option accept-flake-config true \
  && sudo reboot
```

---

## 3. VirtualBox Testing Runbook

### Step 1: Create the VM
- **Type:** Linux → Other Linux (64-bit)
- **System → Motherboard:**
  - **Base Memory:** `8192 MB` minimum (`12288 MB` recommended so evaluating/unpacking NixOS + Home Manager closures does not OOM)
  - **Extended Features:** Enable **EFI (special OSes only)** *(required for GPT + `systemd-boot`)*
- **System → Processor:** `4`+ CPUs
- **Display:** `VMSVGA`, `128 MB` Video Memory
- **Storage:**
  - Optical Drive: Attach the **NixOS Minimal ISO** (`nixos-minimal-*-x86_64-linux.iso`)
  - SATA Controller: Attach **two** dynamically allocated VDI disks:
    - Disk 1 (`primary` → `/dev/sda`): `45 GiB`
    - Disk 2 (`secondary` → `/dev/sdb`): `25 GiB`
- **Network:** NAT (default)

### Step 2: Boot the Live ISO & Run the One-Line Install with `--disk` Overrides
Check disk names with `lsblk -o NAME,SIZE,MODEL,TYPE` (`sda` and `sdb`), then run:

```bash
sudo nix --extra-experimental-features "nix-command flakes" \
  --option accept-flake-config true \
  run 'github:nix-community/disko/latest#disko-install' -- \
  --write-efi-boot-entries \
  --flake 'github:aahsnr-configs/nix-dots#aevora' \
  --disk primary /dev/sda \
  --disk secondary /dev/sdb
```

Enter the same test passphrase when prompted for `sda` and `sdb`.

### Step 3: Ensure `ahsan` Has a Login Password & Power Off

> **Important (Ephemeral `/` on `aevora`):** Because `/` is `tmpfs`, running `nixos-enter --root /mnt -c 'passwd ahsan'` writes to ephemeral `/etc/shadow`, which **disappears on reboot** and locks you out. Before powering off:
> - **Option A (Phase 2 secrets enabled):** Mount disks with `--mode mount` and copy your matching host private key to `/mnt/persist/etc/ssh/ssh_host_ed25519_key` (`chmod 600`) so `agenix` decrypts `secrets/ahsan-password.age` on boot.
> - **Option B (Phase 1 / throwaway VM test):** Before running Step 2, temporarily set `users.users.ahsan.initialHashedPassword` (via `mkpasswd -m yescrypt`) or `users.users.ahsan.initialPassword = "test";` in a local uncommitted override, and install from that local flake path.

Once ready, power off the VM:

```bash
sudo poweroff
```

In VirtualBox **Settings → Storage**, remove the NixOS ISO from the optical drive, then start the VM.

### Step 4: Post-Boot Verification Checklist

> **Note on GUI in VirtualBox:** Because `aevora` configures the bare-metal NVIDIA driver (`services.xserver.videoDrivers = ["nvidia"]`) and VirtualBox has no physical NVIDIA GPU, Hyprland will not launch inside VirtualBox. Switch to a TTY (`Right Ctrl + F2` or `Alt+F2`) and log in as `ahsan`.

Run these checks inside the booted VM (and again after bare-metal install):

```bash
# 1. Confirm CachyOS LTO x86_64-v3 kernel
uname -r

# 2. Confirm dual LUKS2 -> LVM vg0 -> 16G swap + Btrfs root
lsblk -f

# 3. Confirm tmpfs root (/) and all 7 Btrfs subvolumes are mounted
findmnt /
findmnt -t btrfs

# 4. Confirm ZRAM (priority 100) + NVMe swap LV (priority 10) and swappiness
swapon --show
sysctl vm.swappiness vm.page-cluster

# 5. Confirm Snapper configs (persist + home), beesd, and No-CoW (+C) attributes
sudo snapper list-configs
systemctl status beesd@root.service
lsattr -d /var/lib/libvirt/images /var/lib/containers /home/ahsan/.local/share/containers

# 6. Confirm preservation & agenix (when nixDots.secrets.enable = true)
ls -la /persist/etc/ssh /run/agenix
```

On bare metal (`aevora` with physical NVIDIA GPU), also verify:
```bash
nvidia-smi
cat /sys/module/nvidia_drm/parameters/modeset
vainfo
vulkaninfo --summary
```
