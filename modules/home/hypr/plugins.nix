{
  config,
  lib,
  inputs,
  pkgs,
  ...
}: let
  system = pkgs.stdenv.hostPlatform.system;
  inherit (import ./vars.nix {inherit lib;}) inline lua bind mainMod;
  pluginSettings = {
    hy3 = {
      tabs = {
        height = 22;
        padding = 6;
        render_text = false;
        from_top = false;
        radius = 6;
        border_width = 2;
        text_font = config.stylix.fonts.sansSerif.name;
        text_height = 8;
        text_padding = 3;
      };
      autotile = {
        enable = true;
        trigger_width = 600;
        trigger_height = 200;
        workspaces = "all";
      };
      group_inset = 10;
      node_collapse_policy = 2;
      tab_first_window = false;
    };
    scrolloverview = {
      gesture_distance = 300;
      scale = 0.5;
      workspace_gap = 100;
      layout = "vertical";
      wallpaper = 2;
      blur = true;
      shadow = {
        enabled = true;
        range = 50;
      };
    };
    hyprscroller = {
      column_default_width = 0.4;
      focus_wrap = true;
    };
    hyprtrails = {
      enabled = true;
      trail_length = 8;
      trail_opacity = 0.6;
      trail_color = "0xff${config.lib.stylix.colors.base0D}";
      trail_blend = "add";
    };
  };
  applyPluginSettings = name: settings: ''
    if hl.plugin.${name} ~= nil then
      hl.config(${lua {plugin.${name} = settings;}})
    end
  '';
in {
  wayland.windowManager.hyprland = {
    plugins = [
      inputs.hy3.packages.${system}.hy3
      inputs.hyprland-scroll-overview.packages.${system}.scrolloverview
    ];
    settings = {
      # Home Manager loads the plugins before evaluating Lua locals.
      _plugin_settings._var = inline "(function() ${lib.concatStrings (lib.mapAttrsToList applyPluginSettings pluginSettings)} end)()";
      bind = [
        (bind "${mainMod} + Tab" (inline ''function() if hl.plugin.scrolloverview ~= nil then hl.plugin.scrolloverview.overview("toggle all") end end''))
      ];
    };
  };
}
