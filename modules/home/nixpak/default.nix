# Home Manager entrypoint for NixPak-sandboxed GUI applications (Bubblewrap + xdg-dbus-proxy + pasta).
# Plain-English summary:
# - Sandboxes 12 high-risk GUI apps (Brave, Brave Origin, Obsidian online/offline, Zoom, Ferdium,
#   TickTick, AppFlowy, ONLYOFFICE, Blender, mpv, imv, Transmission) so a compromised app cannot
#   read ~/.ssh, /run/agenix, browser profiles, or your other dotfiles.
# - Toggle individual allowances cleanly via `nixDots.sandbox.*` options below.
{
  config,
  inputs,
  lib,
  pkgs,
  osConfig ? null,
  ...
}: let
  cfg = config.nixDots.sandbox;
  isHybridOptimus =
    osConfig
    != null
    && (osConfig.hardware.nvidia.prime.offload.enable or false);
  cursorPkg = config.stylix.cursor.package or pkgs.bibata-cursors;
  cursorName = config.stylix.cursor.name or "Bibata-Modern-Ice";
  cursorSize = toString (config.stylix.cursor.size or 24);
  iconPkg = config.stylix.icons.package or pkgs.papirus-icon-theme;
  xdphPkg = inputs.hyprland.packages.${pkgs.stdenv.hostPlatform.system}.xdg-desktop-portal-hyprland;

  rawMkNixPak = inputs.nixpak.lib.nixpak {
    inherit lib pkgs;
  };

  mkNixPak = args:
    rawMkNixPak (
      args
      // {
        config = {
          imports = [
            args.config
            {
              nixDots = {
                hybridOptimus = isHybridOptimus;
                cursor = {
                  package = cursorPkg;
                  name = cursorName;
                  size = cursorSize;
                };
                icons.package = iconPkg;
              };
            }
          ];
        };
      }
    );

  browsers = import ./apps/browsers.nix {
    inherit pkgs mkNixPak;
    braveHostLoopback = cfg.brave.hostLoopback;
  };

  obsidian = import ./apps/obsidian.nix {
    inherit pkgs mkNixPak;
    inherit (cfg.obsidian) allowDirs;
  };

  zoom = import ./apps/zoom.nix {
    inherit lib pkgs mkNixPak xdphPkg;
  };

  electron = import ./apps/electron.nix {
    inherit pkgs mkNixPak;
  };

  productivity = import ./apps/productivity.nix {
    inherit lib pkgs mkNixPak;
    onlyofficeNetwork = cfg.onlyoffice.network;
  };

  media = import ./apps/media.nix {
    inherit lib pkgs mkNixPak;
  };
in {
  options.nixDots.sandbox = {
    enable = lib.mkEnableOption "NixPak GUI application sandboxing" // {default = true;};

    brave.hostLoopback = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Allow Brave to reach host 127.0.0.1 dev servers (Brave Origin always uses pasta isolation).";
    };

    onlyoffice.network = lib.mkOption {
      type = lib.types.bool;
      default = false;
      description = "Allow ONLYOFFICE Desktop Editors pasta-isolated outbound network access (false keeps it fully offline).";
    };

    obsidian.allowDirs = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = ["Documents" "Notes" "Obsidian" "Pictures" "Downloads"];
      description = "Explicit opt-in non-dot top-level directories under $HOME bind-mounted into Obsidian's sandbox.";
    };

    packages.brave = lib.mkOption {
      type = lib.types.package;
      readOnly = true;
      internal = true;
      default =
        if cfg.enable
        then browsers.brave
        else pkgs.brave;
      description = "Resolved Brave package (NixPak-sandboxed when `nixDots.sandbox.enable = true`).";
    };
  };

  config = {
    programs = {
      mpv.package =
        if cfg.enable
        then media.mpv
        else media.mpvWithScripts;
      imv.package =
        if cfg.enable
        then media.imv
        else pkgs.imv;
    };

    home.packages =
      if cfg.enable
      then [
        browsers.brave
        browsers.brave-origin
        obsidian.obsidian
        obsidian.obsidian-offline
        zoom
        electron.ferdium
        electron.ticktick
        productivity.appflowy
        productivity.onlyoffice-desktopeditors
        media.blender
        media.transmission
      ]
      else [
        pkgs.brave
        pkgs.brave-origin
        pkgs.obsidian
        (pkgs.zoom-us.override {
          targetPkgs = p: [
            p.xdg-desktop-portal
            xdphPkg
          ];
        })
        pkgs.ferdium
        pkgs.ticktick
        pkgs.appflowy
        pkgs.onlyoffice-desktopeditors
        pkgs.blender
        pkgs.transmission_4-gtk
      ];
  };
}
