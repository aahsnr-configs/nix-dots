# System-wide theming via Stylix (switchable wallpaper-derived Base24 palettes,
# uniform JetBrainsMono Nerd Font, Papirus-Dark icons, and Bibata-Modern-Ice cursors).
{
  config,
  lib,
  pkgs,
  ...
}: let
  palettes = import ./palettes.nix;
  themeNames = builtins.attrNames palettes;
  cfg = config.nixDots.theme;
  otherThemes = builtins.filter (name: name != cfg.active) themeNames;

  # Bundle native Hyprcursor assets (`hyprcursors/` + `manifest.hl`) alongside
  # `pkgs.bibata-cursors`'s XCursor files so Hyprland, GTK, Qt, XWayland, and
  # sandboxed apps all render crisp Bibata cursors from one Stylix package.
  bibataUnified =
    pkgs.runCommandLocal "bibata-cursors-unified-${pkgs.bibata-cursors.version}" {
      nativeBuildInputs = [
        pkgs.hyprcursor
        pkgs.xcur2png
      ];
    } ''
      cp -r ${pkgs.bibata-cursors} "$out"
      chmod -R u+w "$out"
      work="$(mktemp -d)"
      mkdir -p "$work/extracted" "$work/compiled"
      hyprcursor-util --extract "$out/share/icons/Bibata-Modern-Ice" --output "$work/extracted"
      sed -i 's/^name = .*/name = Bibata-Modern-Ice/' "$work/extracted/extracted_Bibata-Modern-Ice/manifest.hl"
      hyprcursor-util --create "$work/extracted/extracted_Bibata-Modern-Ice" --output "$work/compiled"
      cp -r "$work/compiled/theme_Bibata-Modern-Ice/hyprcursors" "$out/share/icons/Bibata-Modern-Ice/"
      cp "$work/compiled/theme_Bibata-Modern-Ice/manifest.hl" "$out/share/icons/Bibata-Modern-Ice/"
    '';
in {
  options.nixDots.theme = {
    active = lib.mkOption {
      type = lib.types.enum themeNames;
      default = "velvet-chrome";
      description = "Active Stylix Base24 color palette derived from wallpaper.jpeg.";
    };

    specialisations =
      lib.mkEnableOption "NixOS theme specialisations for instant runtime and boot switching"
      // {
        default = true;
      };
  };

  config = lib.mkMerge [
    {
      stylix = {
        enable = true;
        autoEnable = true;
        # Temporary while locked stylix lags the nixpkgs/home-manager 27.05 release bump (Dec 2026).
        enableReleaseChecks = false;
        polarity = "dark";
        image = ../../home/noctalia/wallpaper.jpeg;
        base16Scheme = palettes.${cfg.active};

        # Keep our custom Plymouth boot splash (square_hud in kernel/bootloader.nix)
        # instead of letting Stylix override boot.plymouth.theme with "stylix".
        targets.plymouth.enable = false;
        # Disable NixOS gtksourceview overlay (forces local rebuilds of gtksourceview4/5,
        # bazaar, pods, virt-manager, and input-remapper). Home Manager's gtksourceview
        # target still deploys stylix.xml under ~/.local/share/gtksourceview-*/styles/.
        targets.gtksourceview.enable = false;

        cursor = {
          package = bibataUnified;
          name = "Bibata-Modern-Ice";
          size = 24;
        };

        icons = {
          enable = true;
          package = pkgs.papirus-icon-theme;
          dark = "Papirus-Dark";
          light = "Papirus-Light";
        };

        fonts = {
          monospace = {
            package = pkgs.nerd-fonts.jetbrains-mono;
            name = "JetBrainsMono Nerd Font";
          };
          sansSerif = config.stylix.fonts.monospace;
          serif = config.stylix.fonts.monospace;
          emoji = {
            package = pkgs.noto-fonts-color-emoji;
            name = "Noto Color Emoji";
          };
          sizes = {
            applications = 13;
            terminal = 13;
            desktop = 11;
            popups = 11;
          };
        };

        opacity = {
          terminal = 0.95;
        };
      };

      # Expose active theme and valid palette list alongside /etc/stylix/palette.* for `theme-switch`.
      environment.etc = {
        "stylix/active-theme".text = "${cfg.active}\n";
        "stylix/themes".text = "${lib.concatStringsSep "\n" themeNames}\n";
      };

      # Expose unified Bibata cursor (XCursor + Hyprcursor) and Papirus icons under
      # /run/current-system/sw/share/icons for Flatpak, Greeter, and XWayland apps.
      environment.systemPackages = [
        bibataUnified
        pkgs.papirus-icon-theme
      ];
    }

    # Build lightweight theme specialisations for instant runtime & boot-menu switching
    # (guarded by !config.isSpecialisation to avoid nesting inside no-apparmor or other themes).
    (lib.mkIf (cfg.specialisations && !config.isSpecialisation) {
      specialisation = lib.genAttrs otherThemes (name: {
        inheritParentConfig = true;
        configuration = {
          nixDots.theme.active = lib.mkForce name;
        };
      });
    })
  ];
}
