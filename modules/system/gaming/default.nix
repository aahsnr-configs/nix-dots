# Bazzite-inspired desktop gaming stack for nix-dots.
# Disabled by default globally; enable per-host via nixDots.gaming.enable = true.
# Security posture preserved:
# - All firewall-opening gaming options (Remote Play, LAN transfers, Dedicated Server, Sunshine)
#   stay OFF unless explicitly opted in.
# - ntsync uses 0660 + uaccess (never world-readable/writable); ahsan is NOT added to `input`.
# - gamescope capSysNice stays false (avoids NixOS Wayland nested-Steam setcap break);
#   gamemode + rtkit handle scheduling priority.
# - services.scx-loader runs as root with CAP_BPF, working cleanly with
#   kernel.unprivileged_bpf_disabled = 2, net.core.bpf_jit_harden = 1 (unprivileged-only),
#   auditd's auid>=1000 BPF filter, and AppArmor abi/5.0 D-Bus mediation.
{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.nixDots.gaming;
in {
  options.nixDots.gaming = {
    enable = lib.mkEnableOption "Bazzite-inspired desktop gaming stack";

    steam = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Enable Steam with Wayland Steam Input (extest), Protontricks, and Proton-GE + Proton-CachyOS.";
      };

      gamescopeSession = lib.mkEnableOption "selectable Steam Big Picture Gamescope login session";

      remotePlay = lib.mkEnableOption "open nftables firewall ports for Steam Remote Play";

      localNetworkGameTransfers = lib.mkEnableOption "open nftables firewall ports for Steam LAN game transfers";

      dedicatedServer = lib.mkEnableOption "open nftables firewall ports for Steam dedicated servers";
    };

    scx = {
      enable = lib.mkEnableOption "sched_ext userspace scheduler via services.scx-loader";

      scheduler = lib.mkOption {
        type = lib.types.nullOr (lib.types.enum [
          "scx_lavd"
          "scx_bpfland"
          "scx_rusty"
          "scx_cosmos"
        ]);
        default = "scx_lavd";
        description = "Default sched_ext scheduler started by scx_loader (null keeps kernel BORE until started via scxctl).";
      };
    };

    lact.enable = lib.mkEnableOption "LACT GPU monitoring, fan curve, and power/OC daemon";

    inputRemapper.enable = lib.mkEnableOption "Input Remapper service for controller/mouse/keyboard remapping";

    sunshine.enable = lib.mkEnableOption "Sunshine game streaming server (opens firewall ports)";

    controllers = {
      xone = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Enable xone driver for Xbox One / Series USB and wireless dongle controllers.";
      };

      xpadneo = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Enable xpadneo driver for Xbox Bluetooth controllers.";
      };
    };

    peripherals = {
      openRgb = lib.mkEnableOption "OpenRGB SDK server and i2c motherboard drivers (localhost-only)";
      openTabletDriver = lib.mkEnableOption "OpenTabletDriver daemon and udev rules";
      openRazer = lib.mkEnableOption "OpenRazer drivers";
      wooting = lib.mkEnableOption "Wooting keyboard udev rules";
      steeringWheels = lib.mkEnableOption "Steering wheel configuration (oversteer)";
    };
  };

  config = lib.mkIf cfg.enable {
    # Windows NT synchronization primitive (ntsync) for Proton/Wine.
    boot.kernelModules = ["ntsync"];

    # uaccess-scoped ntsync rule must run before 73-seat-late.rules (services.udev.extraRules
    # lands in 99-local.rules, which is too late for systemd-logind ACL assignment).
    services.udev = {
      packages = [
        (pkgs.writeTextDir "etc/udev/rules.d/70-ntsync.rules" ''
          KERNEL=="ntsync", MODE="0660", TAG+="uaccess"
        '')
      ];
      # Bazzite I/O scheduler rules (kyber for SATA SSDs, bfq for HDDs; NVMe stays none).
      extraRules = ''
        ACTION=="add|change", KERNEL=="sd[a-z]", ATTR{queue/rotational}=="0", ATTR{queue/scheduler}="kyber"
        ACTION=="add|change", KERNEL=="sd[a-z]", ATTR{queue/rotational}=="1", ATTR{queue/scheduler}="bfq"
      '';
    };

    programs = {
      steam = lib.mkIf cfg.steam.enable {
        enable = true;
        extest.enable = true;
        protontricks.enable = true;
        gamescopeSession.enable = cfg.steam.gamescopeSession;
        remotePlay.openFirewall = cfg.steam.remotePlay;
        localNetworkGameTransfers.openFirewall = cfg.steam.localNetworkGameTransfers;
        dedicatedServer.openFirewall = cfg.steam.dedicatedServer;
        extraCompatPackages = [
          pkgs.proton-ge-bin
          pkgs.proton-cachyos-bin
        ];
        extraPackages = [
          pkgs.mangohud
          pkgs.vkbasalt
          pkgs.obs-studio-plugins.obs-vkcapture
          pkgs.pkgsi686Linux.mangohud
          pkgs.pkgsi686Linux.vkbasalt
          pkgs.pkgsi686Linux.obs-studio-plugins.obs-vkcapture
        ];
      };

      gamescope = {
        enable = true;
        # Disabled to avoid uncached i686-linux gamescope-wsi builds; 64-bit gamescope hits cache.nixos.org.
        enableWsi = false;
        # Keep false on NixOS Wayland to avoid nested Steam setcap failures; gamemode + rtkit handle priority.
        capSysNice = false;
      };

      gamemode = {
        enable = true;
        enableRenice = true;
        settings = {
          general = {
            renice = 10;
            softrealtime = "auto";
            inhibit_screensaver = 1;
          };
          custom = {
            start = "${pkgs.libnotify}/bin/notify-send 'GameMode' 'Optimizations activated'";
            end = "${pkgs.libnotify}/bin/notify-send 'GameMode' 'Optimizations deactivated'";
          };
        };
      };
    };

    # Allow ahsan to use GameMode renice/realtime without granting broad `input` group access.
    users.users.ahsan.extraGroups = ["gamemode"];

    # Controller drivers & optional peripheral hardware modules.
    hardware = {
      xone.enable = cfg.controllers.xone;
      xpadneo.enable = cfg.controllers.xpadneo;
      opentabletdriver.enable = cfg.peripherals.openTabletDriver;
      openrazer.enable = cfg.peripherals.openRazer;
      wooting.enable = cfg.peripherals.wooting;
    };

    # System daemons (all explicitly gated behind nixDots.gaming.* options).
    services = {
      scx-loader = lib.mkIf cfg.scx.enable {
        enable = true;
        config = lib.optionalAttrs (cfg.scx.scheduler != null) {
          default_sched = cfg.scx.scheduler;
        };
      };

      lact.enable = cfg.lact.enable;
      input-remapper.enable = cfg.inputRemapper.enable;

      hardware.openrgb.enable = cfg.peripherals.openRgb;

      sunshine = lib.mkIf cfg.sunshine.enable {
        enable = true;
        autoStart = false;
        capSysAdmin = true;
        openFirewall = true;
      };
    };

    # Pin OpenRGB's SDK server strictly to 127.0.0.1 so LAN devices cannot control your RGB LEDs.
    systemd.services.openrgb = lib.mkIf cfg.peripherals.openRgb {
      serviceConfig.ExecStart = lib.mkForce (lib.escapeShellArgs [
        (lib.getExe config.services.hardware.openrgb.package)
        "--server"
        "--server-host"
        "127.0.0.1"
        "--server-port"
        (toString config.services.hardware.openrgb.server.port)
      ]);
    };

    environment.systemPackages =
      [
        pkgs.obs-studio-plugins.obs-vkcapture
      ]
      ++ lib.optionals cfg.peripherals.steeringWheels [pkgs.oversteer];
  };
}
