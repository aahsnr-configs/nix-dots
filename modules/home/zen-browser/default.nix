# Zen Browser (Firefox-based browser) configured via the beta flake module, themed by Stylix,
# and enabled for native Wayland chrome transparency so Hyprland blurs the sidebar and toolbars
# while keeping web content and videos 100% opaque.
{
  config,
  inputs,
  lib,
  ...
}: let
  colors = config.lib.stylix.colors;
  bg00 = "${colors.base00-rgb-r}, ${colors.base00-rgb-g}, ${colors.base00-rgb-b}";
  bg01 = "${colors.base01-rgb-r}, ${colors.base01-rgb-g}, ${colors.base01-rgb-b}";
in {
  imports = [
    inputs.zen-browser.homeModules.beta
  ];

  programs.zen-browser = {
    enable = true;
    profiles.default = {
      settings = {
        "zen.widget.linux.transparency" = true;
        "widget.transparent-windows" = true;
        "browser.tabs.allow_transparent_browser" = false;
      };
      # Append translucent Stylix surface overrides after Stylix's generated userChrome.css
      # so Hyprland blurs Zen's chrome (sidebar/toolbars) at frosted-glass 0.78 opacity
      # matching Noctalia and Luciole without washing out webpage content.
      userChrome = lib.mkAfter ''
        :root {
          --lwt-sidebar-background-color: rgba(${bg00}, 0.78) !important;
          --toolbar-bgcolor: rgba(${bg01}, 0.78) !important;
          --zen-themed-toolbar-bg: rgba(${bg00}, 0.78) !important;
          --zen-main-browser-background: rgba(${bg00}, 0.78) !important;
          --zen-main-browser-background-toolbar: rgba(${bg00}, 0.78) !important;
          --toolbox-bgcolor-inactive: rgba(${bg01}, 0.72) !important;
          --zen-themed-toolbar-bg-transparent: rgba(${bg01}, 0.72) !important;
        }

        #main-window,
        #sidebar-box,
        .sidebar-placesTree,
        #zen-workspaces-button,
        #zen-toolbar-background,
        #zen-browser-background {
          background-color: rgba(${bg00}, 0.78) !important;
          --zen-main-browser-background: rgba(${bg00}, 0.78) !important;
          --zen-main-browser-background-toolbar: rgba(${bg00}, 0.78) !important;
        }
      '';
    };
  };

  stylix.targets.zen-browser = {
    enable = true;
    profileNames = ["default"];
  };
}
