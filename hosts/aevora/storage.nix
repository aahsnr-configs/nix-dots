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
  # caching the LUKS passphrase in the kernel keyring so both cryptlvm and cryptlvm2
  # unlock with a single passphrase prompt at boot.

  # Ensure /persist (for future Impermanence) and /var/log mount early during boot.
  fileSystems."/persist".neededForBoot = true;
  fileSystems."/var/log".neededForBoot = true;

  # Periodic NVMe TRIM alongside Btrfs discard=async and LUKS allowDiscards.
  services.fstrim.enable = true;

  # Monthly Btrfs data/metadata checksum scrub.
  services.btrfs.autoScrub = {
    enable = true;
    interval = "monthly";
    fileSystems = ["/"];
  };

  # Background block-level Btrfs deduplication across all subvolumes of vg0/root.
  # Bare mountpoint spec causes NixOS's bees module to add RequiresMountsFor=/ automatically.
  services.beesd.filesystems.root = {
    spec = "/";
    hashTableSizeMB = 512;
    verbosity = "crit";
    extraOptions = [
      "--loadavg-target"
      "4.0"
      "--thread-min"
      "0"
    ];
  };

  # Timeline-only Snapper snapshots (NixOS generations handle OS rollbacks).
  # /nix is a separate subvolume and is automatically excluded from root snapshots.
  services.snapper = {
    snapshotInterval = "hourly";
    cleanupInterval = "daily";
    configs = {
      root = snapperTimeline // {SUBVOLUME = "/";};
      home = snapperTimeline // {SUBVOLUME = "/home";};
    };
  };

  # Enforce restrictive snapshot permissions, subvolume isolation, and No-CoW (+C) on high-churn / VM / container directories.
  systemd.tmpfiles.rules = [
    "z /.snapshots 0750 root root -"
    "z /home/.snapshots 0750 root root -"
    "d /var/lib/libvirt/images 0755 root root -"
    "h /var/lib/libvirt/images - - - - +C"
    "v /var/lib/containers 0755 root root -"
    "h /var/lib/containers - - - - +C"
    "d /home/ahsan/.local 0755 ahsan users -"
    "d /home/ahsan/.local/share 0755 ahsan users -"
    "v /home/ahsan/.local/share/containers 0755 ahsan users -"
    "h /home/ahsan/.local/share/containers - - - - +C"
    "h /var/log - - - - +C"
    "h /var/cache - - - - +C"
    "h /var/tmp - - - - +C"
  ];
}
