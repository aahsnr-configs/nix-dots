# Networking, hardened nftables firewall (via ./firewall.nix), SNI-authenticated
# DNS-over-TLS (systemd-resolved), and NTS-authenticated time synchronization (chrony).
{
  lib,
  pkgs,
  ...
}: let
  # Quad9 primary + Cloudflare secondary (IPv4 + IPv6) with explicit TLS SNI hostnames
  # so strict `DNSOverTLS = "true"` authenticates upstream server certificates.
  dotNameservers = [
    "9.9.9.9#dns.quad9.net"
    "149.112.112.112#dns.quad9.net"
    "2620:fe::fe#dns.quad9.net"
    "2620:fe::9#dns.quad9.net"
    "1.1.1.1#cloudflare-dns.com"
    "1.0.0.1#cloudflare-dns.com"
    "2606:4700:4700::1111#cloudflare-dns.com"
    "2606:4700:4700::1001#cloudflare-dns.com"
  ];

  vpnDnsDispatcher = pkgs.writeShellApplication {
    name = "vpn-dns-fanout";
    runtimeInputs = with pkgs; [
      coreutils
      gawk
      gnugrep
      iproute2
      systemd
      util-linux
    ];
    text = builtins.readFile ./vpn-dns-fanout-dispatcher.sh;
  };
in {
  imports = [
    ./firewall.nix
    ./vpn-pia.nix
  ];

  networking = {
    nameservers = dotNameservers;

    networkmanager = {
      enable = true;
      #wifi.powersave = false;

      # Clear global `Domains=~.` via /run drop-in while a commercial VPN tunnel is up so
      # systemd-resolved does not fan queries out to both global DoT and VPN DNS in parallel.
      dispatcherScripts = [
        {
          source = "${vpnDnsDispatcher}/bin/vpn-dns-fanout";
          type = "basic";
        }
      ];

      settings = {
        # Global connection defaults (NetworkManager.conf(5)): prefer RFC 4941/8981 temporary
        # IPv6 addresses and keep per-link mDNS/LLMNR disabled (with systemd-resolved, NM
        # otherwise defaults connection.llmnr to 2/yes). Avahi handles LAN `.local` discovery.
        connection = {
          "ipv6.ip6-privacy" = 2;
          "connection.mdns" = 0;
          "connection.llmnr" = 0;
        };

        # Exempt encrypted VPN tunnels (e.g., ProtonVPN 10.2.0.1:53 over WireGuard/tun)
        # from per-link DoT so strict global `DNSOverTLS = "true"` does not break VPN DNS.
        "connection-vpn-dot" = {
          "match-device" = "type:wireguard;type:tun;interface-name:proton*;interface-name:pvpn*";
          "connection.dns-over-tls" = 0;
        };
      };
    };
  };

  services = {
    # Shared default keeps captive portals working on mobile laptops (`zephyrus`),
    # while `aevora` enforces strict `DNSOverTLS = "true"` + egress `:53`/`:853` leak guard.
    # Local DNSSEC is disabled in favor of upstream validation by Quad9/Cloudflare over
    # SNI-authenticated DoT: `allow-downgrade` is trivially downgradeable, and
    # systemd-resolved lacks RFC 5011 automated root KSK rollover and breaks VPN/portal DNS.
    # mDNS is delegated cleanly to Avahi (`.local` printers).
    resolved = {
      enable = true;
      settings.Resolve = {
        DNSOverTLS = lib.mkDefault "opportunistic";
        DNSSEC = "false";
        Domains = lib.mkDefault ["~."];
        FallbackDNS = dotNameservers;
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
