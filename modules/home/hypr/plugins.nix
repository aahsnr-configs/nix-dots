{
  config,
  lib,
  inputs,
  pkgs,
  ...
}: let
  system = pkgs.stdenv.hostPlatform.system;
  colors = config.lib.stylix.colors;
  inherit (import ./vars.nix {inherit lib;}) inline lua;
  pluginSettings = {
    papyrus = {
      default_width = 0.43;
      default_height = 1.0;
      widths = "0.333,0.43,0.5,0.667,0.8,1.0";
      heights = "0.333,0.5,0.667,0.8,1.0";
      center_horizontal_if_fits = false;
      center_vertical_if_fits = false;
      maximize_if_single = false;
      align_reset_auto = true;
      cycle_size_wrap = true;
      wrap_focus = false;
      vertical_scroll_step = 0.25;
      vertical_scroll_speed = 0.85;
      notifications = true;
      padding = 0.04;
      exit_on_click = true;
      anim_speed = 13.2;
      anim_duration_ms = 185;
      show_indicators = true;
      jump_labels_keys = "asdfghjklqwertyuiopzxcvbnm";
      jump_font = config.stylix.fonts.sansSerif.name;
      jump_bg_color = "rgba(${colors.base00}ee)";
      jump_fg_color = "rgb(${colors.base07})";
      jump_border_color = "rgb(${colors.base0D})";
      indicator_color = "rgba(${colors.base0D}ee)";
      selection_color = "rgb(${colors.base0E})";
      trailmark_color = "rgb(${colors.base0B})";

      # Integrated hy3 tree, tab bar & autotiling settings
      node_collapse_policy = 2;
      group_inset = 10;
      tab_first_window = false;
      tabs = {
        height = 22;
        width_ratio = 0.37;
        center_bar = true;
        nested_width_decay = 0.82;
        padding = 6;
        padding_horizontal = -1;
        padding_outer = true;
        radius = 6;
        border_width = 2;
        render_text = false;
        text_center = true;
        text_font = config.stylix.fonts.sansSerif.name;
        text_height = 8;
        text_padding = 3;
        opacity = 1.0;
        colors = {
          active = "rgba(${colors.base0D}55)";
          active_border = "rgba(${colors.base0D}ee)";
          active_text = "rgb(${colors.base07})";
          active_alt_monitor = "rgba(${colors.base03}55)";
          active_alt_monitor_border = "rgba(${colors.base04}dd)";
          active_alt_monitor_text = "rgb(${colors.base05})";
          focused = "rgba(${colors.base02}88)";
          focused_border = "rgba(${colors.base04}cc)";
          focused_text = "rgb(${colors.base06})";
          inactive = "rgba(${colors.base01}66)";
          inactive_border = "rgba(${colors.base03}aa)";
          inactive_text = "rgb(${colors.base05})";
          urgent = "rgba(${colors.base08}66)";
          urgent_border = "rgba(${colors.base08}ee)";
          urgent_text = "rgb(${colors.base07})";
          locked = "rgba(${colors.base0A}55)";
          locked_border = "rgba(${colors.base0A}ee)";
          locked_text = "rgb(${colors.base07})";
          consecutive_accents = "${colors.base0E},${colors.base0C},${colors.base0B},${colors.base0A},${colors.base09},${colors.base0F}";
        };
      };
      autotile = {
        enable = true;
        ephemeral_groups = true;
        trigger_width = 600;
        trigger_height = 200;
        workspaces = "all";
        scrolling_root = false;
      };
      leftscroll = {
        default_width = 0.4;
        min_width = 0.1;
        max_width = 1.0;
        width_step = 0.05;
        widths = "0.333,0.5,0.667,1.0";
        wrap_focus = false;
        fallback_gaps = 4;
      };
    };
    hyprswhkd = {
      enabled = true;
      config_path = "${config.xdg.configHome}/hyprswhkd/hyprswhkdrc";
      timeout = 3;
      abort_keysym = "Escape";
      mapping_count = -1;
      # Lockscreen media/brightness keys live natively in `binds.nix` (`locked = true`).
      locked_keysyms = "";
      hyprctl_fast_path = true;
      scroll_event_delay_ms = 120;
      notifications = true;
    };
  };
  applyPluginSettings = name: settings: ''
    if hl.plugin.${name} ~= nil then
      hl.config(${lua {plugin.${name} = settings;}})
    end
  '';
  hyprlandPkgs = inputs.hyprland.inputs.nixpkgs.legacyPackages.${system};
  papyrusPkg = hyprlandPkgs.callPackage ./papyrus {
    hyprland = inputs.hyprland.packages.${system}.hyprland;
  };
  hyprswhkdPkg = hyprlandPkgs.callPackage ./hyprswhkd {
    hyprland = inputs.hyprland.packages.${system}.hyprland;
  };
in {
  wayland.windowManager.hyprland = {
    # Load `papyrus` BEFORE `hyprswhkd` so Papyrus modal overlays (jump labels, workspace grid, tab bars)
    # cancel targeted events before hyprswhkd matching runs.
    plugins = [
      papyrusPkg
      hyprswhkdPkg
    ];
    settings = {
      # Home Manager loads the plugins before evaluating Lua locals.
      _plugin_settings._var = inline "(function() ${lib.concatStrings (lib.mapAttrsToList applyPluginSettings pluginSettings)} end)()";
    };
  };
}
