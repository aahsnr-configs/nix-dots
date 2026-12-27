# Assisted-by: Antigravity:gemini-4-neon (2026-12-08)
# Shared Btrfs storage maintenance, snapshots, deduplication, and No-CoW tuning
# for Disko + ephemeral-root hosts (`aevora` and `zephyrus`).
# Plain-English summary:
# - Trims the SSD automatically and runs a monthly Btrfs health check (scrub).
# - Deduplicates identical data blocks in the background (beesd) to save NVMe space
#   and disables `nix.settings.auto-optimise-store` because `beesd` handles `/nix`.
# - Takes hourly/daily/weekly/monthly snapshots of /home and /persist via Snapper.
# - Turns off Btrfs Copy-on-Write (+C) ONLY for big VM images and container storage
#   (where random writes fragment fast), while keeping compression & checksums on logs/caches.
{...}: let
  snapperTimeline = {
    FSTYPE = "btrfs";
    TIMELINE_CREATE = true;
    TIMELINE_CLEANUP = true;
    TIMELINE_LIMIT_HOURLY = 5;
    TIMELINE_LIMIT_DAILY = 7;
    TIMELINE_LIMIT_WEEKLY = 4;
    TIMELINE_LIMIT_MONTHLY = 3;
    TIMELINE_LIMIT_QUARTERLY = 0;
    TIMELINE_LIMIT_YEARLY = 0;
  };
in {
  # Note: systemd-initrd is always enabled on NixOS 26.11+ (scripted initrd was removed),
  # caching the LUKS passphrase in the kernel keyring so LUKS volumes unlock with a single
  # passphrase prompt at boot.

  # Ensure /persist (preservation) and /var/log mount early during boot.
  fileSystems = {
    "/persist".neededForBoot = true;
    "/var/log".neededForBoot = true;
  };

  # Btrfs bees handles block-level deduplication across /nix on Disko Btrfs hosts.
  nix.settings.auto-optimise-store = false;

  # Cap dirty writeback bursts on shared Btrfs/LUKS2 pools (kernel defaults of 10%/20% =
  # 3.2–6.4 GiB on 32 GiB RAM cause multi-second writeback stalls during bulk /nix/store unpacks).
  boot.kernel.sysctl = {
    "vm.dirty_background_bytes" = 67108864; # 64 MiB
    "vm.dirty_bytes" = 268435456; # 256 MiB
  };

  services = {
    # Periodic NVMe TRIM alongside Btrfs discard=async and LUKS allowDiscards.
    fstrim.enable = true;

    # Monthly Btrfs data/metadata checksum scrub across the vg0/root pool.
    btrfs.autoScrub = {
      enable = true;
      interval = "monthly";
      fileSystems = ["/persist"];
    };

    # Background block-level Btrfs deduplication across all subvolumes of vg0/root.
    # Target /persist (Btrfs) because / is tmpfs; NixOS's bees module adds RequiresMountsFor automatically.
    beesd.filesystems.root = {
      spec = "/persist";
      hashTableSizeMB = 512;
      verbosity = "crit";
      extraOptions = [
        "--loadavg-target"
        "4.0"
        "--thread-min"
        "0"
      ];
    };

    # Timeline-only Snapper snapshots for persistent Btrfs subvolumes (/ is ephemeral tmpfs;
    # /nix is a separate subvolume and NixOS generations handle OS rollbacks).
    snapper = {
      snapshotInterval = "hourly";
      cleanupInterval = "daily";
      configs = {
        persist = snapperTimeline // {SUBVOLUME = "/persist";};
        home = snapperTimeline // {SUBVOLUME = "/home";};
      };
    };
  };

  # Restrict snapshot folder permissions, isolate VM/container storage as nested Btrfs
  # subvolumes (excluded from parent Snapper snapshots), and disable CoW (+C) only on
  # VM disk images and container overlays. Keep CoW/zstd/checksums intact on /var/log,
  # /var/cache, and /var/tmp so log compression and beesd dedup continue working.
  systemd.tmpfiles.rules = [
    "z /persist/.snapshots 0750 root root -"
    "z /home/.snapshots 0750 root root -"
    "v /var/lib/libvirt/images 0755 root root -"
    "h /var/lib/libvirt/images - - - - +C"
    "v /var/lib/containers/storage 0755 root root -"
    "h /var/lib/containers/storage - - - - +C"
    "d /home/ahsan/.local 0755 ahsan users -"
    "d /home/ahsan/.local/share 0755 ahsan users -"
    "v /home/ahsan/.local/share/containers 0755 ahsan users -"
    "h /home/ahsan/.local/share/containers - - - - +C"
    "D! /var/tmp 1777 root root -"
  ];
}
