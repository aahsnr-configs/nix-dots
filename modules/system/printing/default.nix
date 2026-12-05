{
  config,
  lib,
  pkgs,
  ...
}: let
  mdnsDenyRules =
    lib.concatMapStrings (iface: ''
      iifname "${iface}" udp dport 5353 drop comment "no host mDNS from ${iface}"
    '')
    config.nixDots.firewall.ssh.denyInterfaces;
in {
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
    # Firewall port UDP 5353 is scoped to private/link-local LAN CIDRs below instead of globally.
    avahi = {
      enable = true;
      nssmdns4 = true;
      openFirewall = false;
      settings = {
        server = {
          # Avahi 0.8 matches interface names literally (no globs); point-to-point links stay ignored.
          deny-interfaces = [
            "wgpia0"
            "tun0"
            "virbr0"
            "podman0"
            "proton0"
          ];
          allow-point-to-point = false;
        };
        publish = {
          # Note: services.ipp-usb.enable sets disable-publishing = false,
          # disable-user-service-publishing = false, and publish-addresses = true
          # (without mkDefault) so CUPS and sane-airscan discover USB IPP-over-USB printers.
          # Keep workstation/HINFO/domain advertisements off.
          publish-hinfo = false;
          publish-workstation = false;
          publish-domain = false;
        };
      };
    };

    # Enables IPP-over-USB for modern driverless USB All-in-One HP printers.
    ipp-usb.enable = true;
  };

  networking.firewall.extraInputRules = ''
    ${mdnsDenyRules}ip saddr { 10.0.0.0/8, 172.16.0.0/12, 192.168.0.0/16, 169.254.0.0/16 } udp dport 5353 accept comment "LAN mDNS IPv4"
    ip6 saddr { fc00::/7, fe80::/10 } udp dport 5353 accept comment "LAN mDNS IPv6"
  '';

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
