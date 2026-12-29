# Focused local test suite for nix-dots security hardening & auditd subsystem.
# Evaluates kernel hardening, auditd rules/ordering/assertions, network/DNS/NTS,
# firmware, printing, auth, systemd sandboxing, and recovery specialisation without
# building full host toplevel derivations.
#
# Usage:
#   nix eval --impure --file tests/security-hardening.nix evalChecks
{
  flake ? builtins.getFlake (toString ../.),
  ...
}: let
  inherit (flake.inputs) nixpkgs;
  inherit (nixpkgs) lib;
  system = "x86_64-linux";
  pkgs = import nixpkgs {
    inherit system;
    config.allowUnfree = true;
  };

  evalSystem = extraModules:
    import "${nixpkgs}/nixos/lib/eval-config.nix" {
      inherit system;
      specialArgs = {
        inherit (flake) inputs;
        self = flake;
      };
      modules =
        [
          ../modules/system/kernel/hardening.nix
          ../modules/system/security
          ../modules/system/network
          ../modules/system/openssh
          ../modules/system/printing
          ../modules/system/portal
          ../modules/system/secrets
          ({lib, ...}: {
            nixpkgs.pkgs = pkgs;
            system.stateVersion = "27.05";
            services = {
              ratbagd.enable = true;
              flatpak.enable = true;
              dbus = {
                enable = true;
                implementation = "broker";
              };
            };
            users.users.ahsan = {
              isNormalUser = lib.mkDefault true;
              extraGroups = ["wheel"];
            };
            boot.loader.grub.enable = lib.mkDefault false;
            fileSystems."/" = {
              device = lib.mkDefault "nodev";
              fsType = lib.mkDefault "ext4";
            };
          })
        ]
        ++ extraModules;
    };

  failedAssertionsOf = eval:
    map (a: a.message) (builtins.filter (a: !a.assertion) eval.config.assertions);

  hasElem = needle: list: builtins.elem needle list;
  anyInfix = needle: list: lib.any (s: lib.hasInfix needle s) list;

  defaultEval = evalSystem [];
  defaultCfg = defaultEval.config;
  defaultRules = defaultCfg.security.audit.rules;
  recoveryCfg = defaultCfg.specialisation.no-apparmor.configuration;

  tunedAuditEval = evalSystem [
    {
      nixDots.audit = {
        immutable = true;
        excludeSystemServices = true;
        logAccessDenials = true;
      };
      nixDots.secrets = {
        enable = true;
        usePersistHostKey = true;
      };
    }
  ];
  tunedCfg = tunedAuditEval.config;

  whitespaceWatchViolation = evalSystem [
    {
      nixDots.audit.extraCredentialFiles = ["/etc/bad path"];
    }
  ];

  relativeWatchViolation = evalSystem [
    {
      nixDots.audit.extraCredentialDirs = ["relative/dir"];
    }
  ];

  strictDotEval = evalSystem [
    {
      services.resolved.settings.Resolve.DNSOverTLS = "true";
      nixDots.firewall.egressDnsGuard.enable = true;
    }
  ];
  strictDotCfg = strictDotEval.config;

  egressGuardWithoutStrictDot = evalSystem [
    {
      nixDots.firewall.egressDnsGuard.enable = true;
    }
  ];

  piaEval = evalSystem [{nixDots.vpn.pia.enable = true;}];
  piaCfg = piaEval.config;
  piaKillSwitchEval = evalSystem [
    {
      nixDots.vpn.pia = {
        enable = true;
        killSwitch.enable = true;
      };
    }
  ];
  piaKillSwitchCfg = piaKillSwitchEval.config;
  piaBadRegion = evalSystem [
    {
      nixDots.vpn.pia = {
        enable = true;
        defaultRegion = "mars";
      };
    }
  ];
  piaAutoConnectEval = evalSystem [
    {
      nixDots.vpn.pia = {
        enable = true;
        autoConnect = {
          enable = true;
          region = "singapore";
          protocol = "wireguard";
        };
      };
    }
  ];
  piaAutoConnectCfg = piaAutoConnectEval.config;
  piaBadAutoConnectRegion = evalSystem [
    {
      nixDots.vpn.pia = {
        enable = true;
        autoConnect = {
          enable = true;
          region = "mars";
        };
      };
    }
  ];
  piaAgenixEval = evalSystem [
    {
      nixDots.secrets = {
        enable = true;
        piaCredentials.enable = true;
      };
      nixDots.vpn.pia.enable = true;
      age.secrets = {
        ahsan-password.file = lib.mkForce (pkgs.writeText "stub-ahsan.age" "x");
        pia-credentials.file = lib.mkForce (pkgs.writeText "stub-pia.age" "x");
      };
    }
  ];

  evalChecks =
    # 1. Default security stack evaluates with zero failed assertions.
    assert failedAssertionsOf defaultEval == [];
    # 2. Kernel hardening active and desktop/hibernation/USB-safe.
    assert defaultCfg.boot.kernel.sysctl."kernel.kptr_restrict" == 2;
    assert defaultCfg.boot.kernel.sysctl."kernel.dmesg_restrict" == 1;
    assert defaultCfg.boot.kernel.sysctl."kernel.yama.ptrace_scope" == 1;
    assert defaultCfg.boot.kernel.sysctl."kernel.unprivileged_bpf_disabled" == 2;
    assert defaultCfg.boot.kernel.sysctl."net.core.bpf_jit_harden" == 1;
    assert defaultCfg.boot.kernel.sysctl."kernel.kexec_load_disabled" == 1;
    assert defaultCfg.boot.kernel.sysctl."fs.protected_hardlinks" == 1;
    assert defaultCfg.boot.kernel.sysctl."fs.suid_dumpable" == 0;
    assert !(defaultCfg.boot.kernel.sysctl ? "kernel.ftrace_enabled");
    assert defaultCfg.security.protectKernelImage == false;
    assert hasElem "page_alloc.shuffle=1" defaultCfg.boot.kernelParams;
    assert hasElem "slab_nomerge" defaultCfg.boot.kernelParams;
    assert hasElem "vsyscall=none" defaultCfg.boot.kernelParams;
    assert !(hasElem "ntfs" defaultCfg.boot.blacklistedKernelModules);
    assert hasElem "esp4" defaultCfg.boot.blacklistedKernelModules;
    assert hasElem "rxrpc" defaultCfg.boot.blacklistedKernelModules;
    assert hasElem "dccp" defaultCfg.boot.blacklistedKernelModules;
    assert hasElem "sctp" defaultCfg.boot.blacklistedKernelModules;
    assert hasElem "rds" defaultCfg.boot.blacklistedKernelModules;
    assert hasElem "tipc" defaultCfg.boot.blacklistedKernelModules;
    assert hasElem "appletalk" defaultCfg.boot.blacklistedKernelModules;
    assert hasElem "atm" defaultCfg.boot.blacklistedKernelModules;
    assert defaultCfg.boot.kernel.sysctl."net.ipv4.conf.default.accept_source_route" == 0;
    assert defaultCfg.boot.kernel.sysctl."net.ipv6.conf.default.accept_source_route" == 0;
    assert toString defaultCfg.boot.kernel.sysctl."net.ipv6.conf.all.use_tempaddr" == "2";
    assert toString defaultCfg.boot.kernel.sysctl."net.ipv6.conf.default.use_tempaddr" == "2";
    # 3. Zero-payload coredumps, sudo, OpenSSH, fwupd, cups-browsed off.
    assert defaultCfg.systemd.coredump.enable == true;
    assert defaultCfg.systemd.coredump.settings.Coredump.Storage == "none";
    assert defaultCfg.systemd.coredump.settings.Coredump.ProcessSizeMax == 0;
    assert defaultCfg.systemd.settings.Manager.DefaultLimitCORE == "0";
    assert defaultCfg.systemd.user.settings.Manager.DefaultLimitCORE == "0";
    assert defaultCfg.security.sudo.execWheelOnly == true;
    assert defaultCfg.services.fwupd.enable == true;
    assert defaultCfg.services.printing.browsing == false;
    assert defaultCfg.services.printing.browsed.enable == false;
    assert defaultCfg.services.avahi.openFirewall == false;
    assert hasElem "wgpia0" defaultCfg.services.avahi.settings.server.deny-interfaces;
    assert hasElem "virbr0" defaultCfg.services.avahi.settings.server.deny-interfaces;
    assert hasElem "podman0" defaultCfg.services.avahi.settings.server.deny-interfaces;
    assert lib.hasInfix "LAN mDNS IPv4" defaultCfg.networking.firewall.extraInputRules;
    assert lib.hasInfix "iifname \"virbr*\" udp dport 5353 drop" defaultCfg.networking.firewall.extraInputRules;
    assert defaultCfg.xdg.portal.config.common."org.freedesktop.impl.portal.Secret" == "gnome-keyring";
    assert defaultCfg.services.openssh.openFirewall == false;
    assert defaultCfg.services.openssh.settings.AuthenticationMethods == "publickey";
    assert defaultCfg.services.openssh.settings.DisableForwarding == true;
    assert lib.hasInfix "authfail:15s" defaultCfg.services.openssh.settings.PerSourcePenalties;
    assert lib.hasInfix "invaliduser:30s" defaultCfg.services.openssh.settings.PerSourcePenalties;
    assert defaultCfg.services.openssh.settings.PermitTunnel == false;
    assert defaultCfg.services.openssh.settings.LoginGraceTime == 30;
    assert defaultCfg.services.openssh.settings.UseDns == false;
    # 4. Network, hardened nftables, systemd-resolved DoT, chrony NTS, systemd sandboxing.
    assert defaultCfg.networking.nftables.enable == true;
    assert defaultCfg.networking.firewall.backend == "nftables";
    assert defaultCfg.networking.firewall.autoLoadConntrackHelpers == false;
    assert defaultCfg.networking.firewall.filterForward == true;
    assert defaultCfg.networking.firewall.rejectPackets == false;
    assert defaultCfg.networking.firewall.logRefusedConnections == false;
    assert defaultCfg.networking.firewall.logReversePathDrops == false;
    assert lib.hasInfix "rpfilter drop:" defaultCfg.networking.firewall.extraReversePathFilterRules;
    assert lib.hasInfix "size 65535" defaultCfg.networking.nftables.tables."nixos-fw".content;
    assert lib.hasInfix "update @ssh_ratelimit_v4" defaultCfg.networking.firewall.extraInputRules;
    assert lib.hasInfix "ssh_ratelimit_v4" defaultCfg.networking.firewall.extraInputRules;
    assert lib.hasInfix "drop non-SYN new TCP" defaultCfg.networking.firewall.extraInputRules;
    assert lib.hasInfix "nixos-fw drop:" defaultCfg.networking.firewall.extraInputRules;
    assert defaultCfg.networking.nameservers != [];
    assert builtins.all (lib.hasInfix "#") defaultCfg.networking.nameservers;
    assert defaultCfg.networking.networkmanager.settings.connection."ipv6.ip6-privacy" == 2;
    assert defaultCfg.networking.networkmanager.settings.connection."connection.mdns" == 0;
    assert defaultCfg.networking.networkmanager.settings.connection."connection.llmnr" == 0;
    assert defaultCfg.networking.networkmanager.dispatcherScripts != [];
    assert defaultCfg.networking.networkmanager.settings."connection-vpn-dot"."connection.dns-over-tls" == 0;
    assert defaultCfg.services.resolved.enable == true;
    assert defaultCfg.services.resolved.settings.Resolve.DNSOverTLS == "opportunistic";
    assert defaultCfg.services.resolved.settings.Resolve.DNSSEC == "false";
    assert defaultCfg.services.resolved.settings.Resolve.Domains == ["~."];
    assert defaultCfg.services.resolved.settings.Resolve.FallbackDNS == defaultCfg.networking.nameservers;
    assert defaultCfg.services.resolved.settings.Resolve.MulticastDNS == "false";
    assert failedAssertionsOf strictDotEval == [];
    assert strictDotCfg.services.resolved.settings.Resolve.DNSOverTLS == "true";
    assert strictDotCfg.networking.nftables.tables ? "nixdots-egress";
    assert lib.hasInfix "output-dns-guard" strictDotCfg.networking.nftables.tables."nixdots-egress".content;
    assert lib.hasInfix "output-dot-guard" strictDotCfg.networking.nftables.tables."nixdots-egress".content;
    assert lib.hasInfix "dot-leak-block:" strictDotCfg.networking.nftables.tables."nixdots-egress".content;
    assert lib.hasInfix "9.9.9.9" strictDotCfg.networking.nftables.tables."nixdots-egress".content;
    assert lib.hasInfix "hook forward" strictDotCfg.networking.nftables.tables."nixdots-egress".content;
    assert failedAssertionsOf egressGuardWithoutStrictDot != [];
    # 4b. SSH is never reachable from libvirt/Podman guests or commercial VPN tunnels; Podman bridges can forward.
    assert lib.hasInfix "iifname \"virbr*\" tcp dport" defaultCfg.networking.firewall.extraInputRules;
    assert lib.hasInfix "iifname \"podman*\" tcp dport" defaultCfg.networking.firewall.extraInputRules;
    assert lib.hasInfix "iifname \"wgpia*\" tcp dport" defaultCfg.networking.firewall.extraInputRules;
    assert lib.hasInfix "iifname \"tun*\" tcp dport" defaultCfg.networking.firewall.extraInputRules;
    assert defaultCfg.services.openssh.settings.ClientAliveInterval == 300;
    # 4c. PIA VPN via NetworkManager: off unless enabled; WireGuard default; sandboxed refresh; killswitch opt-in.
    assert defaultCfg.nixDots.vpn.pia.enable == false;
    assert !(defaultCfg.systemd.services ? "pia-refresh@");
    assert failedAssertionsOf piaEval == [];
    assert piaCfg.nixDots.vpn.pia.defaultProtocol == "wireguard";
    assert piaCfg.nixDots.vpn.pia.defaultRegion == "singapore";
    assert builtins.attrNames piaCfg.nixDots.vpn.pia.regions == ["hongkong" "india" "japan" "singapore"];
    assert piaCfg.nixDots.vpn.pia.credentialsFile == "/etc/nixdots/pia.env";
    assert !(lib.hasPrefix "/nix/store" piaCfg.nixDots.vpn.pia.credentialsFile);
    assert lib.any (p: lib.hasPrefix "NetworkManager-openvpn" (p.name or "")) piaCfg.networking.networkmanager.plugins;
    assert piaCfg.systemd.services."pia-refresh@".serviceConfig.ProtectSystem == "strict";
    assert piaCfg.systemd.services."pia-refresh@".serviceConfig.NoNewPrivileges == true;
    assert piaCfg.systemd.services."pia-refresh@".serviceConfig.LoadCredential == "pia:/etc/nixdots/pia.env";
    assert piaCfg.systemd.services."pia-refresh@".unitConfig.ConditionPathExists == "/etc/nixdots/pia.env";
    assert piaCfg.systemd.timers.pia-refresh.timerConfig.Unit == "pia-refresh@all.service";
    assert lib.hasInfix "pia-refresh@" piaCfg.security.polkit.extraConfig;
    assert piaCfg.systemd.services."pia-refresh@".serviceConfig.Group == "pia-refresh";
    assert !(hasElem "AF_NETLINK" piaCfg.systemd.services."pia-refresh@".serviceConfig.RestrictAddressFamilies);
    assert !(hasElem "CAP_NET_ADMIN" piaCfg.systemd.services."pia-refresh@".serviceConfig.CapabilityBoundingSet);
    assert piaCfg.users.groups.pia-refresh.gid == 612;
    assert !(piaCfg.networking.nftables.tables ? "nixdots-vpn-killswitch");
    assert failedAssertionsOf piaKillSwitchEval == [];
    assert hasElem "AF_NETLINK" piaKillSwitchCfg.systemd.services."pia-refresh@".serviceConfig.RestrictAddressFamilies;
    assert hasElem "CAP_NET_ADMIN" piaKillSwitchCfg.systemd.services."pia-refresh@".serviceConfig.CapabilityBoundingSet;
    assert piaKillSwitchCfg.networking.nftables.tables ? "nixdots-vpn-killswitch";
    assert lib.hasInfix "set pia_endpoints_v4" piaKillSwitchCfg.networking.nftables.tables."nixdots-vpn-killswitch".content;
    assert lib.hasInfix "ip daddr @pia_endpoints_v4 udp dport { 1197, 1337 } accept" piaKillSwitchCfg.networking.nftables.tables."nixdots-vpn-killswitch".content;
    assert lib.hasInfix "meta skgid 612" piaKillSwitchCfg.networking.nftables.tables."nixdots-vpn-killswitch".content;
    assert lib.hasInfix "chain forward" piaKillSwitchCfg.networking.nftables.tables."nixdots-vpn-killswitch".content;
    assert lib.hasInfix "10.0.0.242, 10.0.0.243" piaKillSwitchCfg.networking.nftables.tables."nixdots-vpn-killswitch".content;
    assert lib.hasInfix "9.9.9.9" piaKillSwitchCfg.networking.nftables.tables."nixdots-vpn-killswitch".content;
    assert failedAssertionsOf piaBadRegion != [];
    assert !(piaCfg.systemd.user.services ? pia-autoconnect);
    assert failedAssertionsOf piaAutoConnectEval == [];
    assert piaAutoConnectCfg.systemd.user.services ? pia-autoconnect;
    assert piaAutoConnectCfg.systemd.user.services.pia-autoconnect.unitConfig.ConditionUser == "ahsan";
    assert builtins.elem "graphical-session.target" piaAutoConnectCfg.systemd.user.services.pia-autoconnect.wantedBy;
    assert lib.hasInfix "nm-online" piaAutoConnectCfg.systemd.user.services.pia-autoconnect.serviceConfig.ExecStartPre;
    assert lib.hasSuffix "/bin/pia-connect singapore wireguard" piaAutoConnectCfg.systemd.user.services.pia-autoconnect.serviceConfig.ExecStart;
    assert piaAutoConnectCfg.systemd.user.services.pia-autoconnect.serviceConfig.RemainAfterExit == true;
    assert failedAssertionsOf piaBadAutoConnectRegion != [];
    assert failedAssertionsOf piaAgenixEval == [];
    assert piaAgenixEval.config.nixDots.vpn.pia.credentialsFile == piaAgenixEval.config.age.secrets.pia-credentials.path;
    assert piaAgenixEval.config.age.secrets.pia-credentials.owner == "root";
    assert defaultCfg.services.chrony.enable == true;
    assert defaultCfg.services.chrony.enableNTS == true;
    assert defaultCfg.services.timesyncd.enable == false;
    assert defaultCfg.systemd.services.ratbagd.serviceConfig.ProtectSystem == "strict";
    assert defaultCfg.systemd.services.flatpak-repo.serviceConfig.ProtectHome == true;
    assert defaultCfg.systemd.services.jitterentropy.serviceConfig.ProtectSystem == "strict";
    # 5. Comprehensive auditd subsystem: Boot #1 safe paths, bounds, ordering, exact syscalls.
    assert defaultCfg.security.auditd.enable == true;
    assert defaultCfg.security.audit.enable == true;
    assert defaultCfg.security.audit.backlogLimit == 8192;
    assert defaultCfg.security.audit.failureMode == "printk";
    assert defaultCfg.security.auditd.settings.space_left == "10%";
    assert defaultCfg.security.auditd.settings.admin_space_left == "5%";
    assert defaultCfg.security.auditd.settings.admin_space_left_action == "SUSPEND";
    assert defaultCfg.security.auditd.settings.disk_full_action == "SUSPEND";
    assert defaultCfg.security.auditd.settings.max_log_file == 32;
    assert defaultCfg.security.auditd.settings.num_logs == 8;
    assert hasElem "d /var/log/audit 0700 root root -" defaultCfg.systemd.tmpfiles.rules;
    assert hasElem "local-fs.target" defaultCfg.systemd.services.audit-rules-nixos.after;
    assert hasElem "systemd-tmpfiles-setup.service" defaultCfg.systemd.services.audit-rules-nixos.after;
    assert !(anyInfix "/etc/gshadow" defaultRules);
    assert anyInfix "arch=b32 -S kexec_load" defaultRules;
    assert !(anyInfix "kexec_file_load" (builtins.filter (lib.hasInfix "arch=b32") defaultRules));
    assert anyInfix "arch=b64 -S kexec_load,kexec_file_load" defaultRules;
    assert anyInfix "open_tree" defaultRules;
    assert anyInfix "clock_settime" defaultRules;
    assert anyInfix "-F euid=0" (builtins.filter (lib.hasInfix "mount-ops") defaultRules);
    assert anyInfix "/etc/apparmor.d" defaultRules;
    assert !(anyInfix "/run/agenix" defaultRules);
    assert !(anyInfix "never,exit -F auid=unset" defaultRules);
    assert !(anyInfix "access-denied" defaultRules);
    # 6. Tuned auditd + Phase 2 secrets options wire cleanly.
    assert failedAssertionsOf tunedAuditEval == [];
    assert tunedCfg.security.audit.enable == "lock";
    assert hasElem "-a never,exit -F auid=unset" tunedCfg.security.audit.rules;
    assert anyInfix "-F dir=/run/agenix.d -F perm=wa" tunedCfg.security.audit.rules;
    assert anyInfix "/persist/etc/ssh/ssh_host_ed25519_key" tunedCfg.security.audit.rules;
    assert anyInfix "access-denied" tunedCfg.security.audit.rules;
    assert hasElem "/persist" tunedCfg.systemd.services.audit-rules-nixos.unitConfig.RequiresMountsFor;
    # 7. Recovery specialisation disables BOTH AppArmor and auditd cleanly.
    assert recoveryCfg.security.apparmor.enable == false;
    assert recoveryCfg.nixDots.apparmor.enable == false;
    assert recoveryCfg.nixDots.audit.enable == false;
    assert recoveryCfg.security.audit.enable == false;
    assert recoveryCfg.security.auditd.enable == false;
    assert hasElem "apparmor=0" recoveryCfg.boot.kernelParams;
    assert hasElem "audit=0" recoveryCfg.boot.kernelParams;
    # 8. Negative audit path invariant assertions reject bad paths.
    assert failedAssertionsOf whitespaceWatchViolation != [];
    assert failedAssertionsOf relativeWatchViolation != []; true;
in {
  inherit evalChecks;
}
