# System-wide theming via Stylix (wallpaper-derived Base24 palettes,
# uniform JetBrainsMono Nerd Font, Papirus-Dark icons, and Bibata-Modern-Ice cursors).
{
  config,
  inputs,
  lib,
  pkgs,
  ...
}: let
  palettes = import ./palettes.nix;
  themeNames = builtins.attrNames palettes;
  cfg = config.nixDots.theme;
  # Use Hyprland's pinned hyprcursor (same store path cached on hyprland.cachix.org)
  # so compiled `.hlc` cursors stay ABI-matched with the pinned Hyprland release.
  hyprcursorPkg =
    (inputs.hyprland.inputs.nixpkgs.legacyPackages.${pkgs.stdenv.hostPlatform.system}.extend
      inputs.hyprland.overlays.hyprland-packages).hyprcursor;

  # Bundle native Hyprcursor assets (`hyprcursors/` + `manifest.hl`) alongside
  # `pkgs.bibata-cursors`'s XCursor files so Hyprland, GTK, Qt, XWayland, and
  # sandboxed apps all render crisp Bibata cursors from one Stylix package.
  bibataUnified =
    pkgs.runCommandLocal "bibata-cursors-unified-${pkgs.bibata-cursors.version}" {
      nativeBuildInputs = [
        hyprcursorPkg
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
  };

  config = {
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

    # Expose unified Bibata cursor (XCursor + Hyprcursor) and Papirus icons under
    # /run/current-system/sw/share/icons for Flatpak, Greeter, and XWayland apps.
    environment.systemPackages = [
      bibataUnified
      pkgs.papirus-icon-theme
    ];
  };
}
