{pkgs, ...}: {
  services = {
    printing = {
      enable = true;
      drivers = [pkgs.hplipWithPlugin];
      browsing = true;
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
