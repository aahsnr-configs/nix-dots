# Private Internet Access (PIA) VPN through NetworkManager: WireGuard (default) + OpenVPN (fallback).
# Plain-English summary:
# - NetworkManager is only the client; PIA's servers are the endpoints (needs a PIA subscription).
# - PIA WireGuard has no static configs, so `pia-refresh` logs in to PIA's API, registers a fresh key,
#   and writes runtime NetworkManager profiles into /run (RAM only, mode 0600, never in the Nix store).
# - OpenVPN profiles use PIA's official CA (pinned by hash) and the same credentials.
# - `pia-connect` connects WireGuard first and falls back to OpenVPN; nm-applet lists every region.
# - Every profile switches off per-link DNS-over-TLS (PIA's DNS is plaintext inside the tunnel);
#   global strict DoT is untouched, and `wg*`/`tun*` are already exempt from the egress :53 guard.
# - Optional killswitch (off by default) blocks all non-tunnel egress except LAN/DHCP/PIA endpoints.
{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.nixDots.vpn.pia;

  # PIA's official CA (identical to the one inside openvpn-strong.zip); pinned to an immutable commit + SHA256.
  piaCa = pkgs.fetchurl {
    url = "https://raw.githubusercontent.com/pia-foss/manual-connections/fc2dd73a1ccfb5458c56a005b4592476d12f4875/ca.rsa.4096.crt";
    sha256 = "32e9b1d1433ea97614f2a14c6e358e3f57c0570cc9f6b2ee812699ba696c66ab";
  };

  piaConfig = pkgs.writeText "pia-config.json" (builtins.toJSON {
    inherit (cfg) defaultRegion defaultProtocol regions;
    ca = "${piaCa}";
  });

  runtimeEnv = {PIA_CONFIG = "${piaConfig}";};

  refreshPkg = pkgs.writeShellApplication {
    name = "pia-refresh";
    runtimeInputs =
      (with pkgs; [
        coreutils
        curl
        gawk
        gnugrep
        iproute2
        jq
        networkmanager
        util-linux
        wireguard-tools
      ])
      ++ lib.optional cfg.killSwitch.enable pkgs.nftables;
    inherit runtimeEnv;
    text = builtins.readFile ./pia-refresh.sh;
  };

  connectPkg = pkgs.writeShellApplication {
    name = "pia-connect";
    runtimeInputs = with pkgs; [
      coreutils
      gnugrep
      jq
      libnotify
      networkmanager
      systemd
    ];
    inherit runtimeEnv;
    text = builtins.readFile ./pia-connect.sh;
  };

  disconnectPkg = pkgs.writeShellApplication {
    name = "pia-disconnect";
    runtimeInputs = with pkgs; [
      coreutils
      gnugrep
      libnotify
      networkmanager
    ];
    text = builtins.readFile ./pia-disconnect.sh;
  };

  desktopItems = [
    (pkgs.makeDesktopItem {
      name = "pia-connect";
      desktopName = "PIA VPN: Connect";
      comment = "Connect Private Internet Access (WireGuard, OpenVPN fallback)";
      exec = "${connectPkg}/bin/pia-connect";
      icon = "network-vpn";
      categories = ["Network"];
      terminal = false;
    })
    (pkgs.makeDesktopItem {
      name = "pia-disconnect";
      desktopName = "PIA VPN: Disconnect";
      comment = "Disconnect Private Internet Access";
      exec = "${disconnectPkg}/bin/pia-disconnect";
      icon = "network-vpn-disconnected";
      categories = ["Network"];
      terminal = false;
    })
  ];

  tunnelIfaces = cfg.killSwitch.tunnelInterfaces;
  quote = s: "\"${s}\"";
  stripSni = s: lib.head (lib.splitString "#" s);
  dotIps = map stripSni config.networking.nameservers;
  dotIpsV4 = builtins.filter (ip: !(lib.hasInfix ":" ip)) dotIps;
  dotIpsV6 = builtins.filter (ip: lib.hasInfix ":" ip) dotIps;
  allowedUnitsJs = builtins.toJSON (map (k: "pia-refresh@${k}.service") (["all"] ++ builtins.attrNames cfg.regions));
in {
  options.nixDots.vpn.pia = {
    enable = lib.mkEnableOption "Private Internet Access via NetworkManager (WireGuard default + OpenVPN fallback)";

    user = lib.mkOption {
      type = lib.types.str;
      default = "ahsan";
      description = "Local user allowed (via polkit) to start `pia-refresh@*.service` without a password.";
    };

    regions = lib.mkOption {
      type = lib.types.attrsOf (lib.types.submodule {
        options = {
          name = lib.mkOption {
            type = lib.types.str;
            description = "Display name used in connection names (`PIA WG <name>`, `PIA OVPN <name>`).";
          };
          wgId = lib.mkOption {
            type = lib.types.str;
            description = "PIA server-list region id used for WireGuard (e.g. `sg`).";
          };
          ovpnRemote = lib.mkOption {
            type = lib.types.str;
            description = "PIA OpenVPN hostname for the region (from openvpn-strong.zip).";
          };
        };
      });
      default = {
        singapore = {
          name = "Singapore";
          wgId = "sg";
          ovpnRemote = "sg.privacy.network";
        };
        japan = {
          name = "Japan";
          wgId = "japan";
          ovpnRemote = "japan.privacy.network";
        };
        india = {
          name = "India";
          wgId = "in";
          ovpnRemote = "in.privacy.network";
        };
        hongkong = {
          name = "Hong Kong";
          wgId = "hk";
          ovpnRemote = "hk.privacy.network";
        };
      };
      description = "PIA regions offered as NetworkManager profiles.";
    };

    defaultRegion = lib.mkOption {
      type = lib.types.str;
      default = "singapore";
      description = "Region key used by `pia-connect` when none is given.";
    };

    defaultProtocol = lib.mkOption {
      type = lib.types.enum ["wireguard" "openvpn"];
      default = "wireguard";
      description = "Protocol used first by `pia-connect` (OpenVPN is the automatic fallback).";
    };

    autoConnect = {
      enable = lib.mkEnableOption "automatically run `pia-connect` on graphical login via a systemd user service";

      region = lib.mkOption {
        type = lib.types.str;
        default = cfg.defaultRegion;
        defaultText = lib.literalExpression "config.nixDots.vpn.pia.defaultRegion";
        description = "PIA region key passed to `pia-connect` by the auto-connect user service.";
      };

      protocol = lib.mkOption {
        type = lib.types.enum ["wireguard" "openvpn"];
        default = cfg.defaultProtocol;
        defaultText = lib.literalExpression "config.nixDots.vpn.pia.defaultProtocol";
        description = "PIA protocol passed to `pia-connect` by the auto-connect user service.";
      };
    };

    credentialsFile = lib.mkOption {
      type = lib.types.str;
      default =
        if config.nixDots.secrets.enable && config.nixDots.secrets.piaCredentials.enable
        then config.age.secrets.pia-credentials.path
        else "/etc/nixdots/pia.env";
      defaultText = lib.literalExpression ''"/run/agenix/pia-credentials" when agenix is enabled, else "/etc/nixdots/pia.env"'';
      description = ''
        Root-only file with `PIA_USER=` and `PIA_PASS=` lines (never in git or the Nix store).
        Create with: `sudo install -d -m700 /etc/nixdots && sudo install -m600 /dev/stdin /etc/nixdots/pia.env`.
      '';
    };

    refreshInterval = lib.mkOption {
      type = lib.types.str;
      default = "12h";
      description = "How often `pia-refresh@all.service` re-registers WireGuard keys (PIA's login token lasts 24h).";
    };

    refreshGid = lib.mkOption {
      type = lib.types.ints.positive;
      default = 612;
      description = "Static system GID assigned to `pia-refresh` so the nftables killswitch matches `meta skgid` reliably at early boot and across restarts without depending on transient cgroupv2 inodes.";
    };

    killSwitch = {
      enable = lib.mkEnableOption "nftables killswitch (reject all non-tunnel egress except LAN, DHCP and PIA endpoints)";

      tunnelInterfaces = lib.mkOption {
        type = lib.types.listOf lib.types.str;
        default = ["wg*" "tun*"];
        description = "Output interfaces treated as VPN tunnels by the killswitch.";
      };

      allowDoT = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Allow DoT (tcp/853) to pinned resolvers off-tunnel so pia-refresh and OpenVPN can resolve PIA hostnames while the VPN is down (required when killSwitch.enable = true).";
      };
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = cfg.regions ? ${cfg.defaultRegion};
        message = "nixDots.vpn.pia.defaultRegion must be a key of nixDots.vpn.pia.regions.";
      }
      {
        assertion = !cfg.autoConnect.enable || (cfg.regions ? ${cfg.autoConnect.region});
        message = "nixDots.vpn.pia.autoConnect.region must be a key of nixDots.vpn.pia.regions.";
      }
      {
        assertion = config.networking.networkmanager.enable;
        message = "nixDots.vpn.pia requires networking.networkmanager.enable.";
      }
      {
        assertion = !(cfg.killSwitch.enable && !cfg.killSwitch.allowDoT);
        message = "nixDots.vpn.pia: killSwitch.allowDoT = false deadlocks pia-refresh DNS resolution while the VPN tunnel is down because curl resolves via systemd-resolved over pinned DoT (tcp/853). Keep killSwitch.allowDoT = true.";
      }
    ];

    networking.networkmanager.plugins = [pkgs.networkmanager-openvpn];

    environment.systemPackages = [refreshPkg connectPkg disconnectPkg] ++ desktopItems;

    users.groups.pia-refresh.gid = cfg.refreshGid;

    systemd = {
      tmpfiles.rules = [
        "d /run/NetworkManager/system-connections 0700 root root -"
      ];

      services."pia-refresh@" = {
        description = "Refresh PIA NetworkManager profiles (%i)";
        wants = ["network-online.target"];
        after = ["network-online.target" "NetworkManager.service"];
        unitConfig.ConditionPathExists = cfg.credentialsFile;
        serviceConfig = {
          Type = "oneshot";
          Group = "pia-refresh";
          LoadCredential = "pia:${cfg.credentialsFile}";
          ExecStart = "${refreshPkg}/bin/pia-refresh -- %i";
          UMask = "0077";
          PrivateTmp = true;
          PrivateDevices = true;
          ProtectSystem = "strict";
          ProtectHome = true;
          ReadWritePaths = ["-/run/NetworkManager/system-connections"];
          ProtectKernelTunables = true;
          ProtectKernelModules = true;
          ProtectKernelLogs = true;
          ProtectControlGroups = true;
          ProtectClock = true;
          ProtectHostname = true;
          NoNewPrivileges = true;
          CapabilityBoundingSet =
            ["CAP_CHOWN" "CAP_DAC_OVERRIDE" "CAP_FOWNER"]
            ++ lib.optional cfg.killSwitch.enable "CAP_NET_ADMIN";
          RestrictAddressFamilies =
            ["AF_UNIX" "AF_INET" "AF_INET6"]
            ++ lib.optional cfg.killSwitch.enable "AF_NETLINK";
          RestrictNamespaces = true;
          RestrictRealtime = true;
          RestrictSUIDSGID = true;
          LockPersonality = true;
          MemoryDenyWriteExecute = true;
          SystemCallArchitectures = "native";
        };
      };

      timers.pia-refresh = {
        description = "Periodically refresh PIA WireGuard keys and profiles";
        wantedBy = ["timers.target"];
        timerConfig = {
          OnBootSec = "1min";
          OnUnitActiveSec = cfg.refreshInterval;
          Unit = "pia-refresh@all.service";
        };
      };

      # Auto-connect PIA after graphical login (ensuring an active local session for the
      # `pia-refresh@` polkit rule and Wayland/Noctalia availability for notifications).
      user.services.pia-autoconnect = lib.mkIf cfg.autoConnect.enable {
        description = "Auto-connect PIA VPN (${cfg.autoConnect.region}, ${cfg.autoConnect.protocol}) on graphical login";
        after = [
          "graphical-session.target"
          "noctalia.service"
        ];
        wantedBy = ["graphical-session.target"];
        restartIfChanged = false;
        unitConfig = {
          ConditionUser = cfg.user;
          StartLimitIntervalSec = "15min";
          StartLimitBurst = 4;
        };
        serviceConfig = {
          Type = "oneshot";
          RemainAfterExit = true;
          TimeoutStartSec = "180s";
          ExecStartPre = "${pkgs.networkmanager}/bin/nm-online -q -t 60";
          ExecStart = "${connectPkg}/bin/pia-connect ${cfg.autoConnect.region} ${cfg.autoConnect.protocol}";
          Restart = "on-failure";
          RestartSec = "15s";
          RestartSteps = 3;
          RestartMaxDelaySec = "2m";
        };
      };
    };

    # Let only the configured local user start exact region instances (or `all`) of pia-refresh@.
    security.polkit.extraConfig = ''
      polkit.addRule(function(action, subject) {
        var allowedUnits = ${allowedUnitsJs};
        if (action.id == "org.freedesktop.systemd1.manage-units" &&
            action.lookup("verb") == "start" &&
            allowedUnits.indexOf(action.lookup("unit")) !== -1 &&
            subject.user == "${cfg.user}" && subject.local && subject.active) {
          return polkit.Result.YES;
        }
      });
    '';

    networking.nftables.tables."nixdots-vpn-killswitch" = lib.mkIf cfg.killSwitch.enable {
      family = "inet";
      content = ''
        # Populated atomically at runtime by `pia-refresh` from PIA's serverlist (`wg` + `ovpnudp` IPs).
        set pia_endpoints_v4 {
          type ipv4_addr
          size 4096
        }

        chain output {
          type filter hook output priority filter + 10; policy accept;
          oifname "lo" accept
          ${lib.concatMapStringsSep "\n  " (i: "oifname ${quote i} accept") tunnelIfaces}
          ip daddr { 10.0.0.242, 10.0.0.243 } reject with icmpx type admin-prohibited comment "block PIA internal DNS off-tunnel"
          meta l4proto { udp, tcp } th dport 53 reject with icmpx type admin-prohibited comment "block off-tunnel plaintext DNS (including LAN DHCP)"
          ip daddr { 10.0.0.0/8, 172.16.0.0/12, 192.168.0.0/16, 169.254.0.0/16, 224.0.0.0/4, 255.255.255.255 } accept
          ip6 daddr { fc00::/7, fe80::/10, ff00::/8 } accept
          udp dport { 67, 68, 546, 547 } accept
          ip daddr @pia_endpoints_v4 udp dport { 1197, 1337 } accept comment "PIA OpenVPN/WireGuard endpoints (populated by pia-refresh)"
          meta skgid ${toString cfg.refreshGid} tcp dport { 443, 1337 } accept comment "pia-refresh login + key registration"
          ${lib.optionalString (cfg.killSwitch.allowDoT && dotIpsV4 != []) ''ip daddr { ${lib.concatStringsSep ", " dotIpsV4} } tcp dport 853 accept comment "DoT IPv4 (pinned resolvers only)"''}
          ${lib.optionalString (cfg.killSwitch.allowDoT && dotIpsV6 != []) ''ip6 daddr { ${lib.concatStringsSep ", " dotIpsV6} } tcp dport 853 accept comment "DoT IPv6 (pinned resolvers only)"''}
          limit rate 5/minute burst 10 packets log level info prefix "nixos-fw vpn-killswitch: "
          meta l4proto tcp reject with tcp reset
          reject with icmpx type admin-prohibited
        }

        chain forward {
          type filter hook forward priority filter + 10; policy accept;
          ${lib.concatMapStringsSep "\n  " (i: "oifname ${quote i} accept") tunnelIfaces}
          ${lib.concatMapStringsSep "\n  " (i: "iifname ${quote i} accept") tunnelIfaces}
          ip daddr { 10.0.0.242, 10.0.0.243 } drop comment "block PIA internal DNS off-tunnel"
          meta l4proto { udp, tcp } th dport 53 drop comment "block forwarded off-tunnel plaintext DNS"
          ip daddr { 10.0.0.0/8, 172.16.0.0/12, 192.168.0.0/16, 169.254.0.0/16 } accept
          ip6 daddr { fc00::/7, fe80::/10 } accept
          limit rate 5/minute burst 10 packets log level info prefix "nixos-fw vpn-killswitch-fwd: "
          drop
        }
      '';
    };
  };
}
