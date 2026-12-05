# Hardened, usable nftables firewall policy for nix-dots.
# Plain-English summary:
# - Default-drop inbound & forwarding (`filterForward = true`), stealth drop (`rejectPackets = false`),
#   loose reverse-path filtering (WireGuard/ProtonVPN compatible), and zero conntrack helper auto-loading.
# - Replaces NixOS's global unthrottled SSH rule with CIDR-scoped, kernel-native per-IP rate limiting
#   (closes global IPv6 exposure while preserving home LAN, Tailscale, and VirtualBox/QEMU VM access).
# - Logs refused incoming TCP SYN attempts at a bounded rate (prevents journald log floods).
# - Optional outbound plaintext-DNS (:53) guard pairs with strict `DNSOverTLS = "true"` to prevent
#   apps from bypassing `systemd-resolved` while keeping `lo`, `virbr0`, and VPN tunnels working.
# - Provides one-line declarative toggles for common LAN services (all OFF by default).
{
  config,
  lib,
  ...
}: let
  cfg = config.nixDots.firewall;
  sshPorts = config.services.openssh.ports;
  sshPortExpr = "{ ${lib.concatMapStringsSep ", " toString sshPorts} }";
  lanCidrsV4 = "{ 10.0.0.0/8, 172.16.0.0/12, 192.168.0.0/16, 100.64.0.0/10 }";
  lanCidrsV6 = "{ fc00::/7, fe80::/10 }";
  stripSni = s: lib.head (lib.splitString "#" s);
  dotIps = map stripSni config.networking.nameservers;
  dotIpsV4 = builtins.filter (ip: !(lib.hasInfix ":" ip)) dotIps;
  dotIpsV6 = builtins.filter (ip: lib.hasInfix ":" ip) dotIps;

  sshDenyRules =
    lib.concatMapStrings (iface: ''
      iifname "${iface}" tcp dport ${sshPortExpr} drop comment "no host SSH from ${iface} guests/containers"
    '')
    cfg.ssh.denyInterfaces;

  sshV4Rule =
    if cfg.ssh.restrictToPrivateCidrs
    then
      lib.optionalString (cfg.ssh.allowedCidrsV4 != []) ''
        ip saddr { ${lib.concatStringsSep ", " cfg.ssh.allowedCidrsV4} } tcp dport ${sshPortExpr} ct state new update @ssh_ratelimit_v4 { ip saddr limit rate ${cfg.ssh.rateLimit} } accept comment "rate-limited LAN/VPN SSHv4"
      ''
    else ''
      meta nfproto ipv4 tcp dport ${sshPortExpr} ct state new update @ssh_ratelimit_v4 { ip saddr limit rate ${cfg.ssh.rateLimit} } accept comment "rate-limited SSHv4"
    '';

  sshV6Rule =
    if cfg.ssh.restrictToPrivateCidrs
    then
      lib.optionalString (cfg.ssh.allowedCidrsV6 != []) ''
        ip6 saddr { ${lib.concatStringsSep ", " cfg.ssh.allowedCidrsV6} } tcp dport ${sshPortExpr} ct state new update @ssh_ratelimit_v6 { ip6 saddr limit rate ${cfg.ssh.rateLimit} } accept comment "rate-limited LAN/VPN SSHv6"
      ''
    else ''
      meta nfproto ipv6 tcp dport ${sshPortExpr} ct state new update @ssh_ratelimit_v6 { ip6 saddr limit rate ${cfg.ssh.rateLimit} } accept comment "rate-limited SSHv6"
    '';

  lanServiceDenyRules = protoPort: label:
    lib.concatMapStrings (iface: ''
      iifname "${iface}" ${protoPort} drop comment "no host ${label} from ${iface}"
    '')
    cfg.ssh.denyInterfaces;
in {
  options.nixDots.firewall = {
    allowPing = lib.mkOption {
      type = lib.types.bool;
      default = false;
      description = "Whether to respond to incoming ICMPv4 echo requests.";
    };

    ssh = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = config.services.openssh.enable;
        defaultText = lib.literalExpression "config.services.openssh.enable";
        description = "Manage incoming OpenSSH firewall access with kernel-native per-IP rate limiting.";
      };

      restrictToPrivateCidrs = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Restrict incoming SSH connections to private LAN, Tailscale/CGNAT, and IPv6 ULA/link-local CIDRs (blocks global public IPv4/IPv6 exposure).";
      };

      allowedCidrsV4 = lib.mkOption {
        type = lib.types.listOf lib.types.str;
        default = [
          "10.0.0.0/8"
          "172.16.0.0/12"
          "192.168.0.0/16"
          "100.64.0.0/10"
        ];
        description = "IPv4 source CIDRs allowed to reach SSH when restrictToPrivateCidrs is enabled.";
      };

      allowedCidrsV6 = lib.mkOption {
        type = lib.types.listOf lib.types.str;
        default = [
          "fc00::/7"
          "fe80::/10"
        ];
        description = "IPv6 source CIDRs allowed to reach SSH when restrictToPrivateCidrs is enabled.";
      };

      rateLimit = lib.mkOption {
        type = lib.types.str;
        default = "4/minute burst 6 packets";
        description = "Per-source-IP nftables rate limit for new incoming SSH connections.";
      };

      denyInterfaces = lib.mkOption {
        type = lib.types.listOf lib.types.str;
        default = [
          "virbr0"
          "virbr[1-9]*"
          "podman*"
          "wgpia*"
          "tun*"
          "proton*"
          "pvpn*"
        ];
        description = "Input interfaces whose guests, containers, or commercial VPN peers can never reach host SSH or LAN-scoped services (their RFC1918/CGNAT addresses would otherwise match allowedCidrsV4). Tailscale (`tailscale*`) remains allowed.";
      };
    };

    egressDnsGuard = {
      enable = lib.mkEnableOption "reject direct outbound plaintext TCP/UDP port 53, unpinned DoT (tcp/853), and off-tunnel DoQ (udp/853) leaks on physical interfaces (requires strict DNSOverTLS = \"true\")";

      allowedInterfaces = lib.mkOption {
        type = lib.types.listOf lib.types.str;
        default = [
          "lo"
          "virbr0"
          "proton*"
          "pvpn*"
          "wg*"
          "tun*"
          "tailscale*"
        ];
        description = "Output interfaces exempted from the outbound port-53 plaintext DNS block (loopback stub, libvirt NAT, and encrypted VPN tunnels).";
      };
    };

    logDroppedSyn = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Log refused incoming TCP SYN packets at a bounded rate to prevent journald log floods.";
      };

      rateLimit = lib.mkOption {
        type = lib.types.str;
        default = "5/minute burst 10 packets";
        description = "nftables rate limit applied to refused incoming TCP SYN log entries.";
      };
    };

    services = {
      kdeConnect.enable = lib.mkEnableOption "LAN-scoped firewall ports for KDE Connect / GSConnect (TCP/UDP 1714-1764)";
      syncthing.enable = lib.mkEnableOption "firewall ports for Syncthing sync & local discovery (TCP/UDP 22000, UDP 21027)";
      localSend.enable = lib.mkEnableOption "LAN-scoped firewall ports for LocalSend (TCP/UDP 53317)";
    };
  };

  config = {
    assertions = [
      {
        assertion = !(cfg.ssh.enable && cfg.ssh.restrictToPrivateCidrs) || (cfg.ssh.allowedCidrsV4 != [] || cfg.ssh.allowedCidrsV6 != []);
        message = "nixDots.firewall.ssh.restrictToPrivateCidrs requires at least one CIDR in allowedCidrsV4 or allowedCidrsV6.";
      }
      {
        assertion = !cfg.egressDnsGuard.enable || (config.services.resolved.enable && config.services.resolved.settings.Resolve.DNSOverTLS == "true");
        message = "nixDots.firewall.egressDnsGuard.enable requires services.resolved with strict DNSOverTLS = \"true\".";
      }
    ];

    networking = {
      nftables = {
        enable = true;

        tables = {
          # Table-level dynamic rate-limit sets for SSH (placed before chains in NixOS's `inet nixos-fw` table).
          "nixos-fw".content = lib.mkIf (cfg.ssh.enable && sshPorts != []) (lib.mkBefore ''
            set ssh_ratelimit_v4 {
              type ipv4_addr
              size 65535
              flags dynamic, timeout
              timeout 1m
            }
            set ssh_ratelimit_v6 {
              type ipv6_addr
              size 65535
              flags dynamic, timeout
              timeout 1m
            }
          '');

          # Optional egress DNS leak guard (covers host output AND forwarded VM/container traffic):
          # blocks off-tunnel plaintext :53, unpinned DoT (tcp/853), and off-tunnel DoQ (udp/853).
          "nixdots-egress" = lib.mkIf cfg.egressDnsGuard.enable {
            family = "inet";
            content = ''
              chain output {
                type filter hook output priority filter; policy accept;
                meta l4proto { tcp, udp } th dport 53 jump output-dns-guard
                meta l4proto { tcp, udp } th dport 853 jump output-dot-guard
              }

              chain forward {
                type filter hook forward priority filter + 5; policy accept;
                meta l4proto { tcp, udp } th dport 53 jump output-dns-guard
                meta l4proto { tcp, udp } th dport 853 jump output-dot-guard
              }

              chain output-dns-guard {
                ${lib.concatMapStringsSep "\n  " (iface: ''oifname "${iface}" accept'') cfg.egressDnsGuard.allowedInterfaces}
                limit rate 5/minute burst 10 packets log level info prefix "nixos-fw dns-leak-block: "
                meta l4proto tcp reject with tcp reset
                reject with icmpx type admin-prohibited
              }

              chain output-dot-guard {
                ${lib.concatMapStringsSep "\n  " (iface: ''oifname "${iface}" accept'') cfg.egressDnsGuard.allowedInterfaces}
                ${lib.optionalString (dotIpsV4 != []) ''ip daddr { ${lib.concatStringsSep ", " dotIpsV4} } tcp dport 853 accept comment "pinned DoT IPv4"''}
                ${lib.optionalString (dotIpsV6 != []) ''ip6 daddr { ${lib.concatStringsSep ", " dotIpsV6} } tcp dport 853 accept comment "pinned DoT IPv6"''}
                limit rate 5/minute burst 10 packets log level info prefix "nixos-fw dot-leak-block: "
                meta l4proto tcp reject with tcp reset
                reject with icmpx type admin-prohibited
              }
            '';
          };
        };
      };

      firewall = {
        enable = true;
        backend = "nftables";
        inherit (cfg) allowPing;
        rejectPackets = false;
        filterForward = true;
        # Unthrottled NixOS built-in rpfilter & connection logging stay off; bounded rules run below.
        logReversePathDrops = false;
        logRefusedConnections = false;
        extraReversePathFilterRules = lib.mkAfter ''
          limit rate ${cfg.logDroppedSyn.rateLimit} log level info prefix "rpfilter drop: "
        '';
        checkReversePath = "loose";
        autoLoadConntrackHelpers = false;
        connectionTrackingModules = [];

        allowedTCPPorts = lib.mkIf cfg.services.syncthing.enable [22000];
        allowedUDPPorts = lib.mkIf cfg.services.syncthing.enable [
          21027
          22000
        ];

        extraInputRules = lib.mkMerge [
          (lib.mkBefore ''
            # Drop stateless non-SYN new TCP probes. NixOS-generated per-port accepts are
            # emitted earlier in `input-allow`, so this only guards the extra rules below it.
            tcp flags & (fin|syn|rst|ack) != syn ct state new drop comment "drop non-SYN new TCP"
          '')

          (lib.mkIf (cfg.ssh.enable && sshPorts != []) ''
            ${sshDenyRules}${sshV4Rule}${sshV6Rule}
          '')

          (lib.mkIf cfg.services.kdeConnect.enable ''
            ${lanServiceDenyRules "meta l4proto { tcp, udp } th dport 1714-1764" "KDE Connect"}ip saddr ${lanCidrsV4} meta l4proto { tcp, udp } th dport 1714-1764 accept comment "LAN KDE Connect IPv4"
            ip6 saddr ${lanCidrsV6} meta l4proto { tcp, udp } th dport 1714-1764 accept comment "LAN KDE Connect IPv6"
          '')

          (lib.mkIf cfg.services.localSend.enable ''
            ${lanServiceDenyRules "meta l4proto { tcp, udp } th dport 53317" "LocalSend"}ip saddr ${lanCidrsV4} meta l4proto { tcp, udp } th dport 53317 accept comment "LAN LocalSend IPv4"
            ip6 saddr ${lanCidrsV6} meta l4proto { tcp, udp } th dport 53317 accept comment "LAN LocalSend IPv6"
          '')

          # Keep rate-limited SYN drop logging last so it only fires after all allow rules fail to match.
          (lib.mkIf cfg.logDroppedSyn.enable (lib.mkAfter ''
            tcp flags & (fin|syn|rst|ack) == syn limit rate ${cfg.logDroppedSyn.rateLimit} log level info prefix "nixos-fw drop: "
          ''))
        ];
      };
    };
  };
}
