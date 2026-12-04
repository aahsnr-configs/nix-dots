# Kernel subsystem index: combines bootloader/kernel selection, power tuning, and security hardening.
{
  imports = [
    ./bootloader.nix
    ./power.nix
    ./hardening.nix
  ];
}
