{...}: {
  powerManagement.enable = true;

  # Use TuneD with its power-profiles-daemon compatibility layer (tuned-ppd).
  # This replaces power-profiles-daemon and automatically disables TLP on laptop hosts.
  services.tuned = {
    enable = true;
    ppdSupport = true;
  };
}
