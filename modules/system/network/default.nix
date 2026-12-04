# Networking, nftables firewall, opportunistic encrypted DNS (systemd-resolved),
# and NTS-authenticated time synchronization (chrony).
{...}: {
  networking = {
    networkmanager = {
      enable = true;
      #wifi.powersave = false;
    };

    nftables.enable = true;

    firewall = {
      enable = true;
      backend = "nftables";
      allowPing = false;
      logReversePathDrops = true;
      checkReversePath = "loose";
      autoLoadConntrackHelpers = false;
      connectionTrackingModules = [];
    };
  };

  services = {
    # Opportunistic DoT/DNSSEC keeps captive portals, local router domains, and
    # ProtonVPN DNS working seamlessly; mDNS is delegated cleanly to Avahi (.local printers).
    resolved = {
      enable = true;
      settings.Resolve = {
        DNSOverTLS = "opportunistic";
        DNSSEC = "allow-downgrade";
        LLMNR = "false";
        MulticastDNS = "false";
      };
    };

    # Cryptographically authenticated NTP (Network Time Security); upstream chrony.nix
    # disables systemd-timesyncd automatically and installs the NM online/offline hook.
    chrony = {
      enable = true;
      enableNTS = true;
      servers = [
        "time.cloudflare.com"
        "nts.netnod.se"
        "ptbtime1.ptb.de"
        "ptbtime2.ptb.de"
      ];
      extraConfig = ''
        minsources 2
      '';
    };
  };

  # Avoid delaying boot waiting for network connectivity.
  systemd.services.NetworkManager-wait-online.enable = false;
}
