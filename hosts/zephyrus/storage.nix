# Assisted-by: Antigravity:gemini-4-neon (2026-12-08)
# Storage maintenance, Btrfs snapshots, deduplication, and No-CoW tuning for `zephyrus`.
# Shared Btrfs/Snapper/beesd/No-CoW policy lives in `modules/system/storage/btrfs.nix`.
{...}: {
  imports = [
    ../../modules/system/storage/btrfs.nix
  ];

  # Avoid background Btrfs block-deduplication draining battery on laptop.
  systemd.services."beesd@root".unitConfig.ConditionACPower = true;
}
