{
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
    ./noctalia.nix
    ./plugins.nix
    ./pyprland.nix
    ./rules.nix
    ./settings.nix
    ./unified-dispatch.nix
    ./workspaces.nix
  ];

  home.packages = [
    pkgs.nautilus
    pkgs.noctalia
    inputs.pyprland.packages.${pkgs.stdenv.hostPlatform.system}.pyprland
    pkgs.libsForQt5.qt5ct
    pkgs.thunar
  ];

  gtk = {
    enable = true;
    iconTheme = {
      name = "Papirus";
      package = pkgs.papirus-icon-theme;
    };
    font = {
      name = "JetBrainsMono Nerd Font";
      size = 13;
      package = pkgs.nerd-fonts.jetbrains-mono;
    };
    theme = {
      name = "adw-gtk3-dark";
      package = pkgs.adw-gtk3;
    };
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
