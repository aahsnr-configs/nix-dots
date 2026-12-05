# Focused local test suite for nix-dots security hardening & auditd subsystem.
# Evaluates kernel hardening, auditd rules/ordering/assertions, network/DNS/NTS,
# firmware, printing, auth, systemd sandboxing, and recovery specialisation without
# building full host toplevel derivations.
#
# Usage:
#   nix eval --impure --file tests/security-hardening.nix evalChecks
{flake ? builtins.getFlake (toString ../.), ...}: let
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
            system.stateVersion = "26.11";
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
    assert defaultCfg.xdg.portal.config.common."org.freedesktop.impl.portal.Secret" == "gnome-keyring";
    assert defaultCfg.services.openssh.settings.PermitTunnel == false;
    assert defaultCfg.services.openssh.settings.LoginGraceTime == 30;
    assert defaultCfg.services.openssh.settings.UseDns == false;
    # 4. Network, nftables, systemd-resolved, chrony NTS, systemd sandboxing.
    assert defaultCfg.networking.nftables.enable == true;
    assert defaultCfg.networking.firewall.backend == "nftables";
    assert defaultCfg.networking.firewall.autoLoadConntrackHelpers == false;
    assert defaultCfg.services.resolved.enable == true;
    assert defaultCfg.services.resolved.settings.Resolve.DNSOverTLS == "opportunistic";
    assert defaultCfg.services.resolved.settings.Resolve.MulticastDNS == "false";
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
    assert !(anyInfix "arch=b32 -S kexec_load" defaultRules);
    assert !(anyInfix "kexec_file_load" (builtins.filter (lib.hasInfix "arch=b32") defaultRules));
    assert anyInfix "arch=b64 -S kexec_load,kexec_file_load" defaultRules;
    assert anyInfix "-F euid=0" (builtins.filter (lib.hasInfix "mount-ops") defaultRules);
    assert anyInfix "/etc/apparmor.d" defaultRules;
    assert !(anyInfix "/run/agenix" defaultRules);
    assert !(anyInfix "never,task" defaultRules);
    assert !(anyInfix "access-denied" defaultRules);
    # 6. Tuned auditd + Phase 2 secrets options wire cleanly.
    assert failedAssertionsOf tunedAuditEval == [];
    assert tunedCfg.security.audit.enable == "lock";
    assert hasElem "-a never,task -F auid=unset" tunedCfg.security.audit.rules;
    assert anyInfix "-F dir=/run/agenix -F perm=wa" tunedCfg.security.audit.rules;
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
