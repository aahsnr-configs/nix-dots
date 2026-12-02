# Disk & Storage Setup Specification

---

## 1. Hardware & Partition Topology (2 NVMe SSDs)

### Observed Physical Drives

| Device         | Capacity   | Role                                   |
| :------------- | :--------- | :------------------------------------- |
| `/dev/nvme0n1` | ~931.5 GiB | Primary boot + encrypted storage drive |
| `/dev/nvme1n1` | ~476.9 GiB | Secondary encrypted storage drive      |

### Partition Layout

In the `arch_setup.md` architecture (Limine + Dracut), kernels, initramfs images, and bootable snapshot entries live directly on the **EFI System Partition (ESP)** mounted at `/boot`, eliminating the need for a separate `ext4` `/boot` partition.

#### Primary Drive (`/dev/nvme0n1`)

| Partition        | Size                   | Type             | Filesystem / Role                                                     | Mount Point                  |
| :--------------- | :--------------------- | :--------------- | :-------------------------------------------------------------------- | :--------------------------- |
| `/dev/nvme0n1p1` | **2 GiB**              | EFI System (ESP) | FAT32 (`vfat`) — sized for multiple kernels + Limine snapshot entries | `/boot`                      |
| `/dev/nvme0n1p2` | Remaining (~929.5 GiB) | Linux LVM / LUKS | LUKS2 encrypted container                                             | Unlocked -> LVM / Btrfs pool |

> **Note on current system vs. `arch_setup.md`:** The current system has a 600 MiB ESP (`/boot/efi`) + 2 GiB `ext4` `/boot` + ~928.9 GiB LUKS2 (`nvme0n1p3`). For the `arch_setup.md` Limine + Dracut layout, consolidate `/boot` and the ESP into a single **2 GiB FAT32 ESP** at `/boot`.

#### Secondary Drive (`/dev/nvme1n1`)

| Partition        | Size              | Type             | Filesystem / Role         | Mount Point                  |
| :--------------- | :---------------- | :--------------- | :------------------------ | :--------------------------- |
| `/dev/nvme1n1p1` | 100% (~476.9 GiB) | Linux LVM / LUKS | LUKS2 encrypted container | Unlocked -> LVM / Btrfs pool |

---

## 2. Encryption Layer (LUKS2)

Both NVMe data partitions are encrypted independently with **LUKS2**:

- **Cipher:** `aes-xts-plain64`
- **Hash:** `sha512`
- **Randomness:** `--use-random`
- **TRIM / Discard:** Enabled at both the crypttab layer (`luks,discard` in `/etc/crypttab`) and the initramfs/kernel layer (`rd.luks.allow-discards`).
- **Unlocking at Boot:**
  - Each encrypted partition has its own entry in `/etc/crypttab` (e.g., `cryptlvm` for `nvme0n1p2` and `cryptlvm2` for `nvme1n1p1`, keyed by partition LUKS UUID) and corresponding `rd.luks.uuid=<UUID>` / `rd.luks.name=<UUID>=<mapper>` kernel parameters.
  - Using the same passphrase (or unlocking the secondary drive via a keyfile stored inside the encrypted root) allows seamless unlocking of both drives during boot.

---

## 3. Pooling 2 NVMe SSDs: Volume Management & Swap

There are two ways to combine the two unlocked LUKS2 containers into a ~1.4 TiB storage pool:

1. **LVM Spanning Both LUKS Containers (`arch_setup.md` model):**
   - Both unlocked LUKS devices (`/dev/mapper/cryptlvm` and `/dev/mapper/cryptlvm2`) are initialized as LVM Physical Volumes (PVs) and added to a single Volume Group (`vg0`).
   - **Logical Volumes in `vg0`:**
     - `swap` (**24 GiB**): Dedicated swap LV supporting hibernation (`resume=UUID=<SWAP_UUID>`).
     - `root` (**100%FREE**, ~1.38 TiB): Btrfs filesystem spanning the remaining pooled space across both SSDs.
2. **Direct Multi-Device Btrfs Pool (observed on current system):**
   - Both unlocked LUKS devices (`dm-1` on `nvme0n1` and `dm-0` on `nvme1n1`) are added directly as devices to a single ~1.4 TiB Btrfs filesystem without LVM.
   - Swap is provided via ZRAM (8 GiB) and/or a swapfile (`/var/swap/swapfile`).
   - _Tradeoff:_ Simpler and enables Btrfs-native per-device RAID1 metadata mirroring across the two physical SSDs, whereas LVM `vg0` is required if you want a dedicated `swap` logical volume for straightforward partition-based hibernation as configured in `arch_setup.md`. (Note: You can also keep LVM `vg0` for `swap` + `root` or use multi-device Btrfs if you use a swapfile/ZRAM.)

---

## 4. Btrfs Filesystem & Subvolume Layout

### Filesystem Options & Multi-Device Profiles

- **Mount Options:** `noatime,compress=zstd:3,space_cache=v2,discard=async`
- **Multi-Device Profiles (when using 2 NVMe SSDs directly in Btrfs):**
  - **Data:** `single` (pools full ~1.4 TiB capacity across both drives)
  - **Metadata & System:** `raid1` (mirrors metadata across both physical SSDs for resilience)
- **Default Subvolume:** `@` is set as the Btrfs default subvolume (required for clean snapshot rollbacks).

### Subvolume Structure

The subvolume layout isolates the root OS (`@`) so that Snapper snapshots capture only system files while excluding user data, caches, logs, and temporary files:

| Subvolume        | Mount Point             | Purpose / Exclusion Reason                    |
| :--------------- | :---------------------- | :-------------------------------------------- |
| `@`              | `/`                     | Root filesystem (snapshot target)             |
| `@home`          | `/home`                 | User home directories                         |
| `@opt`           | `/opt`                  | Optional/third-party software                 |
| `@tmp`           | `/tmp`                  | Temporary files                               |
| `@root`          | `/root`                 | Root user home directory                      |
| `@srv`           | `/srv`                  | Service data                                  |
| `@nix`           | `/nix`                  | Nix store (if used)                           |
| `@usr@local`     | `/usr/local`            | Locally installed software                    |
| `@var`           | `/var`                  | Variable system data                          |
| `@var@cache`     | `/var/cache`            | Application caches                            |
| `@pkg`           | `/var/cache/pacman/pkg` | Pacman package cache                          |
| `@var@crash`     | `/var/crash`            | Crash dumps                                   |
| `@var@tmp`       | `/var/tmp`              | Persistent temporary files                    |
| `@var@spool`     | `/var/spool`            | Spool files                                   |
| `@var@log`       | `/var/log`              | System logs                                   |
| `@var@log@audit` | `/var/log/audit`        | Audit logs                                    |
| `@snapshots`     | `/.snapshots`           | Snapper snapshot storage (`750`, `root:root`) |

### Copy-on-Write (CoW) Exclusions

To avoid fragmentation and write amplification, the `+C` (No-CoW) attribute must be applied to **empty** directories before any files are written:

- **Required:** `/var/log`, `/var/cache`, `/var/tmp`
- **Optional (if used):** `/var/lib/libvirt/images` (VMs), `/var/lib/mysql`, `/var/lib/postgres` (databases)

---

## 5. Bootloader & Initramfs Configuration

### Dracut (`/etc/dracut.conf.d/custom.conf`)

- **Mode:** `hostonly="yes"`, `hostonly_cmdline="yes"`, `use_fstab="yes"`
- **Compression:** `zstd`
- **Required Modules:** `crypt`, `dm`, `lvm`, `rootfs-block`, `resume` (plus `btrfs-snapshot-overlay` provided by `limine-dracut-support` for bootable snapshots)
- **Forced Drivers:** `btrfs`
- **Omitted Modules:** `network`, `cifs`, `nfs`, `nbd`, `brltty`

### Limine (`/etc/default/limine`)

- **UEFI Deployment:** `BOOTX64.EFI` installed on the ESP at `/boot/EFI/BOOT/BOOTX64.EFI` and `/boot/EFI/arch-limine/BOOTX64.EFI`, registered via `efibootmgr` as `"Arch Linux (Limine)"`.
- **ESP Path:** `ESP_PATH="/boot"`
- **Kernel Command Line Parameters:**
  - `quiet loglevel=3 rw`
  - `rootflags=subvol=/@`
  - `rd.luks.uuid=<LUKS_UUID>` and `rd.luks.name=<LUKS_UUID>=cryptlvm` (for each encrypted NVMe partition)
  - `rd.luks.allow-discards`
  - `rd.lvm.lv=vg0/root` and `rd.lvm.lv=vg0/swap` (if using LVM)
  - `root=UUID=<ROOT_UUID>`
  - `resume=UUID=<SWAP_UUID>` (for hibernation)
- **Boot Order:** `BOOT_ORDER="*, *lts, *fallback, Snapshots"`
- **Enrollment Hooks:** `COMMANDS_BEFORE_SAVE="limine-reset-enroll"`, `COMMANDS_AFTER_SAVE="limine-enroll-config"`
- **Management Tool:** `limine-dracut` (from `limine-dracut-support`) generates initramfs images and updates `/boot/limine.conf`.

---

## 6. Snapshot & Maintenance Architecture

### Snapper (`/etc/snapper/configs/root`)

- **Target:** `SUBVOLUME="/"` (`FSTYPE="btrfs"`), using the pre-created `@snapshots` subvolume mounted at `/.snapshots`.
- **Space Limits:** `SPACE_LIMIT="0.5"`, `FREE_LIMIT="0.2"`
- **Number Cleanup:** Enabled (`NUMBER_MIN_AGE="1800"`, `NUMBER_LIMIT="10"`, `NUMBER_LIMIT_IMPORTANT="10"`)
- **Timeline Cleanup:** Enabled (`TIMELINE_MIN_AGE="1800"`, `HOURLY="5"`, `DAILY="7"`, `WEEKLY="0"`, `MONTHLY="10"`, `YEARLY="0"`)
- **Automation:** `snap-pac` creates automatic pre/post snapshots around `pacman` transactions; `snapper-timeline.timer` and `snapper-cleanup.timer` are enabled.

### Limine-Snapper Integration (`/etc/default/limine-snapper-sync`)

- **Target OS:** `TARGET_OS_NAME="Arch Linux"`
- **ESP Protection:** `MAX_SNAPSHOT_ENTRIES=8`, `LIMIT_USAGE_PERCENT=80`, `ESP_PATH="/boot"`
- **Subvolume Paths:** `ROOT_SUBVOLUME_PATH="/@"`, `ROOT_SNAPSHOTS_PATH="/@snapshots"`
- **Restore Mode:** `ENABLE_RSYNC_ASK=no` (uses Btrfs one-click restore via `limine-snapper-restore`)
- **Service:** `limine-snapper-sync.service` enabled to keep `/boot/limine.conf` synchronized with Snapper snapshots.

### SSD Maintenance

- **Periodic TRIM:** `fstrim.timer` enabled alongside `discard=async` and `rd.luks.allow-discards`.
