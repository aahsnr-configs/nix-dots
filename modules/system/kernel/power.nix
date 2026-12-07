# Shared base power management.
# Host-specific power daemons live in `hosts/<host>/configuration.nix`:
# - `aevora`: `services.tuned` (`tuned-ppd`)
# - `zephyrus`: `services.power-profiles-daemon` (avoids `asusd` + `tuned-ppd` conflict `asusctl#724`)
{...}: {
  powerManagement.enable = true;
}
