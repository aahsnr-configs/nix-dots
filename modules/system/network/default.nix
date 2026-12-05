# Networking, hardened nftables firewall (via ./firewall.nix), SNI-authenticated
# DNS-over-TLS (systemd-resolved), and NTS-authenticated time synchronization (chrony).
{lib, ...}: let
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

      # Exempt encrypted VPN tunnels (e.g., ProtonVPN 10.2.0.1:53 over WireGuard/tun)
      # from per-link DoT so strict global `DNSOverTLS = "true"` does not break VPN DNS.
      settings."connection-vpn-dot" = {
        "match-device" = "type:wireguard;type:tun;interface-name:proton*;interface-name:pvpn*";
        "connection.dns-over-tls" = 0;
      };
    };
  };

  services = {
    # Shared default keeps captive portals working on mobile laptops (`zephyrus`),
    # while `aevora` enforces strict `DNSOverTLS = "true"` + egress `:53` leak guard.
    # mDNS is delegated cleanly to Avahi (`.local` printers).
    resolved = {
      enable = true;
      settings.Resolve = {
        DNSOverTLS = lib.mkDefault "opportunistic";
        DNSSEC = "allow-downgrade";
        Domains = ["~."];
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
