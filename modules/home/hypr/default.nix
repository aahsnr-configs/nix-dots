{
  config,
  inputs,
  pkgs,
  ...
}: {
  imports = [
    ./autostart.nix
    ./binds.nix
    ./env.nix
    ./leftscroll.nix
    ./monitor.nix
    ./plugins.nix
    ./pyprland.nix
    ./rules.nix
    ./settings.nix
    ./unified-dispatch.nix
    ./workspaces.nix
  ];

  home.packages = [
    pkgs.nautilus
    inputs.pyprland.packages.${pkgs.stdenv.hostPlatform.system}.pyprland
  ];

  gtk = {
    enable = true;
    iconTheme = {
      name = "Papirus-Dark";
      package = pkgs.papirus-icon-theme;
    };
  };

  qt.enable = true;

  # Distinctive Flamingo Haze borders: Flamingo Pink active (base0D), Lavender Haze locked (base0E)
  stylix.targets.hyprland.colors.override = {
    base0C = config.lib.stylix.colors.base0E;
  };

  wayland.windowManager.hyprland = {
    enable = true;
    configType = "lua";
    # The NixOS module installs the compositor and its matching portal.
    package = null;
    portalPackage = null;
    systemd.enable = true;

    importantPrefixes = [
      "layout.register"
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
