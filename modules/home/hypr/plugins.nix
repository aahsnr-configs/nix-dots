{
  config,
  lib,
  inputs,
  pkgs,
  ...
}: let
  system = pkgs.stdenv.hostPlatform.system;
  inherit (import ./vars.nix {inherit lib;}) inline lua; # bind mainMod (used by scrolloverview)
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
    # scrolloverview = {
    #   gesture_distance = 300;
    #   scale = 0.5;
    #   workspace_gap = 100;
    #   layout = "vertical";
    #   wallpaper = 2;
    #   blur = true;
    #   shadow = {
    #     enabled = true;
    #     range = 50;
    #   };
    # };
  };
  applyPluginSettings = name: settings: ''
    if hl.plugin.${name} ~= nil then
      hl.config(${lua {plugin.${name} = settings;}})
    end
  '';
  hy3Pkg = inputs.hy3.packages.${system}.hy3.overrideAttrs (old: {
    # Hyprland 0.57 removed hyprlang; upstream outfoxxed/hy3@70191f5 drops this unused include.
    # Idempotent once flake.lock updates hy3 past 70191f5.
    postPatch =
      (old.postPatch or "")
      + ''
        if [ -f src/globals.hpp ]; then
          sed -i '/#include <hyprlang\.hpp>/d' src/globals.hpp
        fi
      '';
  });
  # scrolloverviewPkg = inputs.hyprland-scroll-overview.packages.${system}.scrolloverview.overrideAttrs (old: {
  #   # Hyprland 0.57 removed hyprlang and changed rounding() to Math::SCornerRadii (upstream PR #103).
  #   # Conditionally applied so weekly flake updates stay clean once PR #103 merges.
  #   postPatch =
  #     (old.postPatch or "")
  #     + ''
  #       if grep -q 'Hyprlang::' Config.hpp 2>/dev/null; then
  #         patch -p1 < ${./patches/scrolloverview-hyprland-0.57.patch}
  #       fi
  #     '';
  # });
in {
  wayland.windowManager.hyprland = {
    plugins = [
      hy3Pkg
      # scrolloverviewPkg
    ];
    settings = {
      # Home Manager loads the plugins before evaluating Lua locals.
      _plugin_settings._var = inline "(function() ${lib.concatStrings (lib.mapAttrsToList applyPluginSettings pluginSettings)} end)()";
      # bind = [
      #   (bind "${mainMod} + Tab" (inline ''function() if hl.plugin.scrolloverview ~= nil then hl.plugin.scrolloverview.overview("toggle all") end end''))
      # ];
    };
  };
}
