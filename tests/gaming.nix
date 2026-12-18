# Focused local test suite for nix-dots Bazzite-inspired gaming stack.
# Verifies default-off behavior, aevora gaming profile, controller/ntsync/I/O rules,
# scx-loader compatibility with security hardening, and zero unintended firewall openings.
#
# Usage:
#   nix eval --impure --file tests/gaming.nix evalChecks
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
          ../modules/system/users
          ../modules/system/gaming
          ({lib, ...}: {
            nixpkgs.pkgs = pkgs;
            system.stateVersion = "27.05";
            boot.kernelPackages = pkgs.linuxPackages_latest;
            services = {
              ratbagd.enable = true;
              flatpak.enable = true;
              dbus = {
                enable = true;
                implementation = "broker";
              };
            };
            xdg.portal.enable = true;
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

  disabledEval = evalSystem [];
  disabledCfg = disabledEval.config;

  aevoraLikeEval = evalSystem [
    {
      nixDots.gaming = {
        enable = true;
        scx.enable = true;
        lact.enable = true;
        inputRemapper.enable = true;
        peripherals.openRgb = true;
      };
    }
  ];
  cfg = aevoraLikeEval.config;
  compatNames = map (p: p.pname or p.name or "") cfg.programs.steam.extraCompatPackages;
  ntsyncPkg = lib.findFirst (p: (p.name or "") == "70-ntsync.rules") null cfg.services.udev.packages;

  zephyrusLikeEval = evalSystem [
    {
      nixDots.gaming = {
        enable = true;
        scx.enable = true;
        lact.enable = false;
        inputRemapper.enable = true;
        peripherals.openRgb = false;
      };
    }
  ];
  zephyrusCfg = zephyrusLikeEval.config;
  zephyrusNtsyncPkg = lib.findFirst (p: (p.name or "") == "70-ntsync.rules") null zephyrusCfg.services.udev.packages;

  evalChecks =
    # 1. Disabled by default (opt-in per host via nixDots.gaming.enable).
    assert failedAssertionsOf disabledEval == [];
    assert disabledCfg.programs.steam.enable == false;
    assert disabledCfg.programs.gamescope.enable == false;
    assert disabledCfg.programs.gamemode.enable == false;
    assert disabledCfg.services.scx-loader.enable == false;
    assert disabledCfg.services.lact.enable == false;
    assert disabledCfg.services.input-remapper.enable == false;
    assert disabledCfg.services.hardware.openrgb.enable == false;
    # 2. Enabled aevora-like gaming stack evaluates with zero failed assertions.
    assert failedAssertionsOf aevoraLikeEval == [];
    # 3. Steam, Proton-GE + Proton-CachyOS, Gamescope, GameMode.
    assert cfg.programs.steam.enable == true;
    assert cfg.programs.steam.extest.enable == true;
    assert cfg.programs.steam.protontricks.enable == true;
    assert cfg.programs.steam.gamescopeSession.enable == false;
    assert lib.any (lib.hasInfix "proton-ge") compatNames;
    assert lib.any (lib.hasInfix "proton-cachyos") compatNames;
    assert cfg.programs.gamescope.enable == true;
    assert cfg.programs.gamescope.enableWsi == false;
    assert cfg.programs.gamescope.capSysNice == false;
    assert cfg.programs.gamemode.enable == true;
    assert cfg.programs.gamemode.enableRenice == true;
    # 4. Kernel ntsync (70-ntsync.rules before 73-seat-late), Kyber/BFQ I/O rules, controllers.
    assert hasElem "ntsync" cfg.boot.kernelModules;
    assert ntsyncPkg != null;
    assert lib.hasInfix ''KERNEL=="ntsync", MODE="0660", TAG+="uaccess"'' (ntsyncPkg.text or ntsyncPkg.drvAttrs.text or "");
    assert !(lib.hasInfix ''KERNEL=="ntsync"'' cfg.services.udev.extraRules);
    assert lib.hasInfix ''ATTR{queue/scheduler}="kyber"'' cfg.services.udev.extraRules;
    assert lib.hasInfix ''ATTR{queue/scheduler}="bfq"'' cfg.services.udev.extraRules;
    assert cfg.hardware.xone.enable == true;
    assert cfg.hardware.xpadneo.enable == true;
    assert hasElem "gamemode" cfg.users.users.ahsan.extraGroups;
    assert !(hasElem "input" cfg.users.users.ahsan.extraGroups);
    # 5. Selected opt-in services active and compatible with security hardening.
    assert cfg.services.scx-loader.enable == true;
    assert cfg.services.scx-loader.config.default_sched == "scx_lavd";
    assert cfg.services.lact.enable == true;
    assert cfg.services.input-remapper.enable == true;
    assert cfg.services.hardware.openrgb.enable == true;
    assert lib.hasInfix "--server-host 127.0.0.1" cfg.systemd.services.openrgb.serviceConfig.ExecStart;
    assert cfg.services.sunshine.enable == false;
    # 6. Firewall & BPF security invariants stay intact.
    assert cfg.programs.steam.remotePlay.openFirewall == false;
    assert cfg.programs.steam.localNetworkGameTransfers.openFirewall == false;
    assert cfg.programs.steam.dedicatedServer.openFirewall == false;
    assert cfg.boot.kernel.sysctl."kernel.unprivileged_bpf_disabled" == 2;
    assert cfg.boot.kernel.sysctl."net.core.bpf_jit_harden" == 1;
    assert cfg.security.auditd.enable == true;
    # 7. Laptop (zephyrus-like) gaming profile disables desktop-only LACT/OpenRGB cleanly.
    assert failedAssertionsOf zephyrusLikeEval == [];
    assert zephyrusCfg.programs.steam.enable == true;
    assert zephyrusCfg.services.scx-loader.enable == true;
    assert zephyrusCfg.services.input-remapper.enable == true;
    assert zephyrusCfg.services.lact.enable == false;
    assert zephyrusCfg.services.hardware.openrgb.enable == false;
    assert zephyrusNtsyncPkg != null; true;
in {
  inherit evalChecks;
}
