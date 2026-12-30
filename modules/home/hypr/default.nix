{
  config,
  lib,
  pkgs,
  ...
}: let
  colors = config.lib.stylix.colors;
  c = colors.withHashtag;
  borderRgb = "${colors.base03-rgb-r}, ${colors.base03-rgb-g}, ${colors.base03-rgb-b}";
  cursorName = config.stylix.cursor.name;
  cursorSize = toString config.stylix.cursor.size;
in {
  imports = [
    ./autostart.nix
    ./binds.nix
    ./env.nix
    ./monitor.nix
    ./plugins.nix
    ./pyprland.nix
    ./rules.nix
    ./settings.nix
    ./hyprswhkd.nix
    ./unified-dispatch.nix
    ./workspaces.nix
  ];

  home.packages = [
    pkgs.pyprland
    pkgs.runapp
  ];

  gtk = {
    enable = true;
    # Align GTK/Pango system font (10.5 pt = 14.0 px at 96 DPI) with Noctalia's
    # bar/dock/launcher body size so Noctalia Settings and Luciole render at 1.0x
    # while keeping integer stylix.fonts.sizes.applications = 11 for Qt/MangoHud.
    font.size = lib.mkForce 10.5;
    gtk3.extraConfig.gtk-application-prefer-dark-theme = true;
    gtk4.extraConfig.gtk-application-prefer-dark-theme = true;
  };

  dconf.settings."org/gnome/desktop/interface".font-name =
    lib.mkForce "${config.stylix.fonts.sansSerif.name} 10.5";

  qt.enable = true;

  home.pointerCursor.hyprcursor.enable = true;

  stylix.targets = {
    qt.standardDialogs = "xdgdesktopportal";

    # Separate GTK3/GTK4 surface elevation tiers and add crisp translucent borders using base03.
    gtk.extraCss = ''
      @define-color sidebar_bg_color ${c.base10};
      @define-color secondary_sidebar_bg_color ${c.base10};
      @define-color dialog_bg_color ${c.base02};
      @define-color popover_bg_color ${c.base02};
      @define-color headerbar_border_color rgba(${borderRgb}, 0.65);
      @define-color headerbar_shade_color rgba(0, 0, 0, 0.35);
      @define-color card_shade_color rgba(0, 0, 0, 0.32);
      @define-color popover_shade_color rgba(0, 0, 0, 0.40);
      @define-color shade_color rgba(0, 0, 0, 0.32);

      headerbar {
        border-bottom: 1px solid rgba(${borderRgb}, 0.65);
      }
      .card, popover > contents, menu {
        border: 1px solid rgba(${borderRgb}, 0.55);
      }
      separator {
        background-color: rgba(${borderRgb}, 0.55);
      }
    '';

    # Active border: primary theme accent (base0D); locked border: secondary accent (base0E).
    # Disable Stylix's hyprpaper auto-enable because Noctalia Shell manages desktop wallpapers.
    hyprland = {
      hyprpaper.enable = false;
      colors.override = {
        base0C = config.lib.stylix.colors.base0E;
      };
    };
  };

  # Theme Hyprtoolkit dialogs (hyprland-share-picker, hyprland-file-picker, ANR)
  # from the active Stylix palette, font, and Papirus-Dark icon theme.
  xdg.configFile."hypr/hyprtoolkit.conf".text = ''
    background = 0xFF${colors.base00}
    base = 0xFF${colors.base01}
    alternate_base = 0xFF${colors.base02}
    text = 0xFF${colors.base05}
    bright_text = 0xFF${colors.base07}
    accent = 0xFF${colors.base0D}
    accent_secondary = 0xFF${colors.base0E}
    icon_theme = ${config.stylix.icons.dark}
    font_family = ${config.stylix.fonts.sansSerif.name}
    font_family_monospace = ${config.stylix.fonts.monospace.name}
    font_size = ${toString config.stylix.fonts.sizes.popups}
    rounding_large = 10
    rounding_small = 6
  '';

  # Extend Stylix's Flatpak global override so Flatpak apps also inherit system
  # Fontconfig, GTK3/4 CSS, Papirus-Dark icons, and Bibata cursors.
  xdg.dataFile."flatpak/overrides/global".text = lib.mkForce ''
    [Context]
    filesystems=${config.home.homeDirectory}/.themes/${config.gtk.theme.name}:ro;/run/current-system/sw/share/icons:ro;/etc/fonts:ro;xdg-config/gtk-3.0:ro;xdg-config/gtk-4.0:ro

    [Environment]
    GTK_THEME=${config.gtk.theme.name}
    XCURSOR_PATH=/run/current-system/sw/share/icons
    XCURSOR_THEME=${cursorName}
    XCURSOR_SIZE=${cursorSize}
    HYPRCURSOR_THEME=${cursorName}
    HYPRCURSOR_SIZE=${cursorSize}
  '';

  wayland.windowManager.hyprland = {
    enable = true;
    configType = "lua";
    # The NixOS module installs the compositor and its matching portal.
    package = null;
    portalPackage = null;
    systemd.enable = true;

    importantPrefixes = [
      "env"
      "monitor"
      "config"
      "curve"
      "animation"
      "gesture"
      "workspace_rule"
      "window_rule"
      "layer_rule"
      "on"
      "define_submap"
      "bind"
    ];
  };
}
