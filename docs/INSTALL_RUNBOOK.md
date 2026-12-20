# NixOS `aevora` & `zephyrus` Install & VirtualBox Testing Runbook

This runbook covers:
1. How the LUKS2 passphrase works (creation & single-prompt boot unlock on dual-NVMe `aevora` and single-NVMe `zephyrus`).
2. Direct installation of `aevora` (dual-NVMe) and `zephyrus` (single-NVMe) from a NixOS live ISO using flakes and `disko-install` (bypassing Calamares so Disko manages the disks).
3. End-to-end testing in VirtualBox with two virtual disks.

---

## 1. LUKS2 Passphrase Lifecycle

- **When you create the passphrase:** During the live-ISO `disko-install` (or `disko`) step. On `aevora`, `hosts/aevora/disko.nix` sets `askPassword = true` on both `cryptlvm` (primary NVMe) and `cryptlvm2` (secondary NVMe), so Disko prompts you interactively to create and confirm the passphrase for each drive:
  1. `Enter password for /dev/disk/by-partlabel/disk-primary-cryptlvm:`
  2. `Enter password for /dev/disk/by-partlabel/disk-secondary-cryptlvm2:`
  - **Use the exact same passphrase for both drives.** (On single-NVMe `zephyrus`, Disko prompts once for `cryptlvm`.)
- **Every normal boot (including the 1st boot):** You only enter your passphrase **once**. NixOS 27.05 uses `systemd-initrd` (`systemd-cryptsetup`) by default, which caches the passphrase in the Linux kernel keyring and automatically reuses it to unlock `cryptlvm2` immediately after `cryptlvm`.

---

## 2. Bare-Metal Live-ISO Install (`aevora`)

> **Caution:** This permanently wipes both NVMe drives declared in [`hosts/aevora/disko.nix`](../hosts/aevora/disko.nix) (`nvme-Corsair_MP400_20428274000129552382_1` and `nvme-INTEL_SSDPEKNU512GZ_BTKA120508QF512A_1`).

1. Boot the **NixOS Minimal ISO** (if using the Graphical ISO, close Calamares immediately and open a terminal — never run the GUI installer).
2. **Prepare login credentials BEFORE running `disko-install` (required for ephemeral `tmpfs` `/`):**
   Both `aevora` and `zephyrus` run an ephemeral `tmpfs` `/` (via `preservation.nix`, without persisting `/etc/shadow`; Phase 2 also sets `users.mutableUsers = false`), so `nixos-enter --root /mnt -c 'passwd ahsan'` writes to ephemeral `/etc/shadow` and will **not** survive reboot. If neither `ahsan` nor `root` has a declarative password or SSH authorized key while `nixDots.secrets.enable = false`, `modules/system/users/default.nix` emits an evaluation warning about Phase-1 lockout risk. Choose one path **before** Step 4:
   - **Option A — Phase 2 (`nixDots.secrets.enable = true`, Recommended):** Ensure `secrets/ahsan-password.age` is encrypted for your host SSH key, and after Step 4 pre-seed `/mnt/persist/etc/ssh/ssh_host_ed25519_key` (`chmod 600`) before rebooting so `agenix` decrypts `ahsan-password.age` on first boot.
   - **Option B — Phase 1 (first boot before encrypting secrets):** Clone the repo locally on the live ISO, temporarily set `users.users.ahsan.initialHashedPassword` (generated via `mkpasswd -m yescrypt`) or `users.users.ahsan.openssh.authorizedKeys.keys` in an uncommitted local override (never commit real passwords), and pass that local flake path to `disko-install` in Step 4.
3. Verify both NVMe drives are visible:
   ```bash
   ls -la /dev/disk/by-id/nvme-*
   ```
4. Run the **single-line direct install** from GitHub (or your local Phase-1 flake path from Step 2; enables flakes inline, accepts `nix-cachyos-kernel`'s binary cache, partitions & encrypts both NVMe drives via Disko, installs your `aevora` flake closure, and writes the `systemd-boot` EFI entry):
   ```bash
   sudo nix --extra-experimental-features "nix-command flakes" \
     --option extra-substituters "https://install.determinate.systems https://nix-community.cachix.org https://nixpkgs-unfree.cachix.org https://cache.numtide.com?priority=50 https://cache.lantian.pub/lantian https://hyprland.cachix.org https://noctalia.cachix.org" \
     --option extra-trusted-public-keys "cache.flakehub.com-3:hJuILl5sVK4iKm86JzgdXW12Y2Hwd5G07qKtHTOcDCM= nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs= nixpkgs-unfree.cachix.org-1:hqvoInulhbV4nJ9yJOEr+4wxhDV4xq2d1DK7S6Nj6rs= niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g= lantian:WVGO7vsRMSEN+h7Lp7kv6SAmrkEXgUGbbXm7jMDjBuQ= hyprland.cachix.org-1:a7pgxzMz7+chwVL3/pzj6jIBMioiJM7ypFP8PwtkuGc= noctalia.cachix.org-1:pCOR47nnMEo5thcxNDtzWpOxNFQsBRglJzxWPp3dkU4=" \
     run 'github:nix-community/disko/latest#disko-install' -- \
     --write-efi-boot-entries \
     --flake 'github:aahsnr-configs/nix-dots#aevora' \
     --disk primary /dev/disk/by-id/nvme-Corsair_MP400_20428274000129552382_1 \
     --disk secondary /dev/disk/by-id/nvme-INTEL_SSDPEKNU512GZ_BTKA120508QF512A_1
   ```
   Enter the **same passphrase** when prompted for `primary` and `secondary`.
5. **If using Phase 2 (`nixDots.secrets.enable = true`):** Mount the disks with `--mode mount` and copy your matching host private key to `/mnt/persist/etc/ssh/ssh_host_ed25519_key` (`chmod 600`) before rebooting.

### Bare-Metal Live-ISO Install (`zephyrus`)

> **Caution:** This permanently wipes the NVMe drive declared in [`hosts/zephyrus/disko.nix`](../hosts/zephyrus/disko.nix) (`nvme-WD_Blue_SN570_500GB_SSD_23184F801615_1`). Confirm with `ls -1 /dev/disk/by-id/nvme-*_1` and complete Step 2 above (Phase-1 credentials or Phase-2 `agenix` host key) before running `disko-install`:

```bash
sudo nix --extra-experimental-features "nix-command flakes" \
  --option extra-substituters "https://install.determinate.systems https://nix-community.cachix.org https://nixpkgs-unfree.cachix.org https://cache.numtide.com?priority=50 https://cache.lantian.pub/lantian https://hyprland.cachix.org https://noctalia.cachix.org" \
  --option extra-trusted-public-keys "cache.flakehub.com-3:hJuILl5sVK4iKm86JzgdXW12Y2Hwd5G07qKtHTOcDCM= nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs= nixpkgs-unfree.cachix.org-1:hqvoInulhbV4nJ9yJOEr+4wxhDV4xq2d1DK7S6Nj6rs= niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g= lantian:WVGO7vsRMSEN+h7Lp7kv6SAmrkEXgUGbbXm7jMDjBuQ= hyprland.cachix.org-1:a7pgxzMz7+chwVL3/pzj6jIBMioiJM7ypFP8PwtkuGc= noctalia.cachix.org-1:pCOR47nnMEo5thcxNDtzWpOxNFQsBRglJzxWPp3dkU4=" \
  run 'github:nix-community/disko/latest#disko-install' -- \
  --write-efi-boot-entries \
  --flake '/path/to/nix-dots#zephyrus' \
  --disk primary /dev/disk/by-id/nvme-WD_Blue_SN570_500GB_SSD_23184F801615_1
```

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
  --option extra-substituters "https://install.determinate.systems https://nix-community.cachix.org https://nixpkgs-unfree.cachix.org https://cache.numtide.com?priority=50 https://cache.lantian.pub/lantian https://hyprland.cachix.org https://noctalia.cachix.org" \
  --option extra-trusted-public-keys "cache.flakehub.com-3:hJuILl5sVK4iKm86JzgdXW12Y2Hwd5G07qKtHTOcDCM= nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs= nixpkgs-unfree.cachix.org-1:hqvoInulhbV4nJ9yJOEr+4wxhDV4xq2d1DK7S6Nj6rs= niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g= lantian:WVGO7vsRMSEN+h7Lp7kv6SAmrkEXgUGbbXm7jMDjBuQ= hyprland.cachix.org-1:a7pgxzMz7+chwVL3/pzj6jIBMioiJM7ypFP8PwtkuGc= noctalia.cachix.org-1:pCOR47nnMEo5thcxNDtzWpOxNFQsBRglJzxWPp3dkU4=" \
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

### Step 2: Configure Login Credentials Before Installing

> **Important (Ephemeral `/` on `aevora` & `zephyrus`):** Because `/` is ephemeral `tmpfs` without persisting `/etc/shadow` (and Phase 2 sets `users.mutableUsers = false`), running `nixos-enter --root /mnt -c 'passwd ahsan'` writes to ephemeral `/etc/shadow`, which **disappears on reboot** and locks you out. Before running `disko-install` in Step 3:
> - **Option A (Phase 1 / throwaway VM test):** Clone or copy `nix-dots` onto the live ISO (e.g. `/tmp/nix-dots`), temporarily set `users.users.ahsan.initialHashedPassword` (via `mkpasswd -m yescrypt`) or `users.users.ahsan.initialPassword = "vmtest";` in a local uncommitted override, and pass `/tmp/nix-dots#aevora` to `disko-install`.
> - **Option B (Phase 2 secrets enabled):** Ensure `nixDots.secrets.enable = true` with `secrets/ahsan-password.age`, then after Step 3 mount the disks with `--mode mount` and copy your matching host private key to `/mnt/persist/etc/ssh/ssh_host_ed25519_key` (`chmod 600`) so `agenix` decrypts `secrets/ahsan-password.age` on boot.

### Step 3: Boot the Live ISO & Run `disko-install` with `--disk` Overrides
Check disk names with `lsblk -o NAME,SIZE,MODEL,TYPE` (`sda` and `sdb`), then run (substituting `/tmp/nix-dots#aevora` for Option A above):

```bash
sudo nix --extra-experimental-features "nix-command flakes" \
  --option extra-substituters "https://install.determinate.systems https://nix-community.cachix.org https://nixpkgs-unfree.cachix.org https://cache.numtide.com?priority=50 https://cache.lantian.pub/lantian https://hyprland.cachix.org https://noctalia.cachix.org" \
  --option extra-trusted-public-keys "cache.flakehub.com-3:hJuILl5sVK4iKm86JzgdXW12Y2Hwd5G07qKtHTOcDCM= nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs= nixpkgs-unfree.cachix.org-1:hqvoInulhbV4nJ9yJOEr+4wxhDV4xq2d1DK7S6Nj6rs= niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g= lantian:WVGO7vsRMSEN+h7Lp7kv6SAmrkEXgUGbbXm7jMDjBuQ= hyprland.cachix.org-1:a7pgxzMz7+chwVL3/pzj6jIBMioiJM7ypFP8PwtkuGc= noctalia.cachix.org-1:pCOR47nnMEo5thcxNDtzWpOxNFQsBRglJzxWPp3dkU4=" \
  run 'github:nix-community/disko/latest#disko-install' -- \
  --write-efi-boot-entries \
  --flake '/tmp/nix-dots#aevora' \
  --disk primary /dev/sda \
  --disk secondary /dev/sdb
```

Enter the same test passphrase when prompted for `sda` and `sdb`.

### Step 4: Pre-Seed Host Key (Phase 2 Only) & Power Off

If you chose Option B (Phase 2), copy `/mnt/persist/etc/ssh/ssh_host_ed25519_key` (`chmod 600`) now. Once ready, power off the VM:

```bash
sudo poweroff
```

In VirtualBox **Settings → Storage**, remove the NixOS ISO from the optical drive, then start the VM.

### Step 5: Post-Boot Verification Checklist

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
