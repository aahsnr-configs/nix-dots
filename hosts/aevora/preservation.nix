# Ephemeral root (/) persistence for `aevora` via `modules/system/storage/preservation.nix`.
# Appends `aevora`-only daemon state directories (`tuned`, `lact`, `OpenRGB`).
{...}: {
  imports = [
    ../../modules/system/storage/preservation.nix
  ];

  preservation.preserveAt."/persist".directories = [
    "/var/lib/tuned"
    "/etc/lact"
    "/var/lib/OpenRGB"
  ];
}
