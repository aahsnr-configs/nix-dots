# Host-specific NixOS configuration for `zephyrus` (ASUS ROG Zephyrus G14 GA401, AMD + RTX 3050 Ti).
{...}: {
  boot = {
    extraModprobeConfig = ''
      options kvm_amd nested=1
    '';
    loader.systemd-boot.configurationLimit = 30;
  };

  hardware.nvidia.powerManagement.finegrained = true;
  # Optional s2idle knob if live testing shows high sleep drain or resume issues on RTX 3050:
  # hardware.nvidia.moduleParams.nvidia.NVreg_EnableS0ixPowerManagement = 1;

  networking.networkmanager = {
    # Per-SSID stable randomized Wi-Fi MAC prevents cross-network tracking
    # while keeping per-network DHCP leases and captive portals working.
    wifi.macAddress = "stable";
    settings.connection = {
      "ipv4.dhcp-send-hostname" = 0;
      "ipv6.dhcp-send-hostname" = 0;
    };
  };

  # Tailscale is not enabled in this flake; close inbound SSH (:47) across all
  # network interfaces on the roaming laptop (also avoiding RFC 6598 CGNAT
  # 100.64.0.0/10 exposure on public Wi-Fi/hotspots) while keeping sshd bound to
  # loopback for `/persist/etc/ssh/ssh_host_ed25519_key` generation and unit audits.
  nixDots.firewall.ssh.enable = false;

  # Export AQ_DRM_DEVICES in the session environment so Aquamarine reads it before
  # DRM backend initialization (matches `hl.env` in `modules/home/hypr/env.nix`).
  environment.sessionVariables.AQ_DRM_DEVICES = "/dev/dri/amd-igpu:/dev/dri/nvidia-dgpu";

  services = {
    # Clear global `~.` routing domain on roaming laptop so hotel/airport captive
    # portals resolve DHCP link DNS cleanly (PIA VPN `dns-search=~.;` still takes
    # precedence while connected; off-VPN queries run in parallel to DHCP + DoT).
    resolved.settings.Resolve.Domains = [];

    openssh.listenAddresses = [
      {
        addr = "127.0.0.1";
        port = 47;
      }
    ];

    # Use `power-profiles-daemon` on ASUS ROG hardware instead of `tuned-ppd` (`aevora`).
    # Note: OpenGamingCollective `asusctl` 6.5.0 also writes platform_profile/EPP directly;
    # after first boot capture `/etc/asusd/asusd.ron` and set `change_platform_profile_on_ac`,
    # `change_platform_profile_on_battery`, and `platform_profile_linked_epp` to `false`.
    power-profiles-daemon.enable = true;

    # Stable colon-free DRM card symlinks (excluding connector nodes like card0-eDP-1)
    # so Hyprland pins the AMD iGPU first (preserves NVIDIA D3cold RTD3 and avoids
    # aquamarine#474 lid re-enable crashes).
    udev.extraRules = ''
      SUBSYSTEM=="drm", KERNEL=="card[0-9]*", KERNEL!="card*-*", ENV{DEVTYPE}=="drm_minor", SUBSYSTEMS=="pci", ATTRS{vendor}=="0x1002", SYMLINK+="dri/amd-igpu"
      SUBSYSTEM=="drm", KERNEL=="card[0-9]*", KERNEL!="card*-*", ENV{DEVTYPE}=="drm_minor", SUBSYSTEMS=="pci", ATTRS{vendor}=="0x10de", SYMLINK+="dri/nvidia-dgpu"
    '';
  };

  # Bazzite-inspired gaming stack tuned for Optimus laptop (`zephyrus`).
  # Keep LACT disabled so `lactd` does not hold the RTX 3050 Ti awake in D0 (LACT#828).
  nixDots.gaming = {
    enable = true;
    scx.enable = true;
    lact.enable = false;
    inputRemapper.enable = true;
    peripherals.openRgb = false;
  };

  # Keep laptop thermals and battery bounded if any local Nix build runs.
  nix.settings = {
    max-jobs = 1;
    cores = 4;
  };

  # Never trigger heavy nightly nixos-rebuild catch-up builds on battery power.
  # Note: with Persistent=true, a run skipped on battery does not retry later that day on AC.
  systemd.services.nixos-upgrade.unitConfig.ConditionACPower = true;
}
