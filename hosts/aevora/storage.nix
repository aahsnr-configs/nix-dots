# Storage maintenance, Btrfs snapshots, deduplication, and No-CoW tuning for `aevora`.
# Shared Btrfs/Snapper/beesd/No-CoW policy lives in `modules/system/storage/btrfs.nix`.
{...}: {
  imports = [
    ../../modules/system/storage/btrfs.nix
  ];
}
