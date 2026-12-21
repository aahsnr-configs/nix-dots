# Host-specific NixOS configuration for `aevora` (desktop).
# Shared across `aevora`, `aevora-usb`, and synthetic `aevora-*` verification variants.
{...}: {
  # Intel 13th gen (Raptor Lake) + RTX 2080 Ti (Turing) desktop optimizations.
  services = {
    thermald.enable = true;
    # Use TuneD with its power-profiles-daemon compatibility layer (tuned-ppd) on desktop.
    tuned = {
      enable = true;
      ppdSupport = true;
      ppdSettings.main.battery_detection = false;
    };
    # Enforce strict authenticated DNS-over-TLS on the stationary desktop host.
    resolved.settings.Resolve.DNSOverTLS = "true";
  };

  nixDots.firewall.egressDnsGuard.enable = true;

  boot = {
    extraModprobeConfig = ''
      options kvm_intel nested=1
    '';
    initrd.kernelModules = [
      "nvidia"
      "nvidia_modeset"
      "nvidia_uvm"
      "nvidia_drm"
    ];
    loader.systemd-boot.configurationLimit = 30;
  };

  # Bazzite-inspired desktop gaming stack (`aevora` desktop enables LACT + OpenRGB).
  nixDots.gaming = {
    enable = true;
    scx.enable = true;
    lact.enable = true;
    inputRemapper.enable = true;
    peripherals.openRgb = true;
  };

  nixDots.secrets = {
    enable = true;
    nixAccessTokens.enable = true;
    piaCredentials.enable = true;
    consensusApiKey.enable = true;
  };
}
