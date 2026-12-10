# Assisted-by: Antigravity:gemini-4-neon (2026-12-08)
# Ephemeral root (/) persistence for `zephyrus` via `modules/system/storage/preservation.nix`.
{...}: {
  imports = [
    ../../modules/system/storage/preservation.nix
  ];

  # Host-specific daemon state for ASUS ROG control (`asusd`) and `power-profiles-daemon`.
  preservation.preserveAt."/persist".directories = [
    "/etc/asusd"
    "/var/lib/power-profiles-daemon"
  ];
}
