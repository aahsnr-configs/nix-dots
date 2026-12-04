{pkgs, ...}: {
  services = {
    printing = {
      enable = true;
      drivers = [pkgs.hplipWithPlugin];
      # Keep cups-browsed disabled (UDP 631 RCE surface): `browsing = false` only
      # updates cupsd.conf, while `browsed.enable = false` actually stops cups-browsed.service
      # when Avahi is enabled. USB (ipp-usb), hp-setup, and Avahi still discover printers.
      browsing = false;
      browsed.enable = false;
      defaultShared = false;
    };

    # Enables automatic Wi-Fi / IPP Everywhere / HP network printer discovery.
    avahi = {
      enable = true;
      nssmdns4 = true;
      openFirewall = true;
    };

    # Enables IPP-over-USB for modern driverless USB All-in-One HP printers.
    ipp-usb.enable = true;
  };

  # HP All-in-One scanning support via HPLIP and AirScan (eSCL/WSD) SANE backends.
  hardware.sane = {
    enable = true;
    extraBackends = [
      pkgs.hplipWithPlugin
      pkgs.sane-airscan
    ];
  };

  programs.system-config-printer.enable = true;

  # Include HP CLI/GUI tools (hp-setup, hp-check, hp-toolbox) for printer setup.
  environment.systemPackages = [pkgs.hplipWithPlugin];

  # Harden CUPS daemon without breaking HPLIP USB devices or /etc/cups printer config writes.
  systemd.services.cups.serviceConfig = {
    ProtectHome = true;
    ProtectSystem = "full";
    ReadWritePaths = ["/etc/cups"];
    ProtectKernelTunables = true;
    ProtectKernelModules = true;
    ProtectKernelLogs = true;
    ProtectControlGroups = true;
    RestrictRealtime = true;
    LockPersonality = true;
    SystemCallArchitectures = "native";
  };
}
