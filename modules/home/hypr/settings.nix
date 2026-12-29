# Hyprland visual look, animations, keyboard/mouse input, and tiling layout defaults.
# Plain-English summary:
# - Remaps Caps Lock to Ctrl (`ctrl:nocaps`), sets snappy key repeat (`260ms` / `40/s`) and flat mouse acceleration,
#   enables VRR for fullscreen games/video (`vrr = 3`) and auto game direct scanout (`direct_scanout = 2`),
#   and uses `papyrus` by default (with `papyrus-tree`, `leftscroll`, `master`, and `monocle` available per workspace).
{
  config,
  lib,
  osConfig ? null,
  ...
}: let
  colors = config.lib.stylix.colors;
  isZephyrus = osConfig != null && (osConfig.networking.hostName or "") == "zephyrus";
  inherit (import ./vars.nix {inherit lib;}) inline;
in {
  wayland.windowManager.hyprland.settings = {
    config = {
      general = {
        gaps_in = 4;
        gaps_out = 7;
        border_size = 3;
        # Match Pyprland scratchpads (which set `group deny`) to normal active/inactive borders.
        "col.nogroup_border_active" = "rgb(${colors.base0D})";
        "col.nogroup_border" = "rgb(${colors.base03})";
        layout = "papyrus";
        resize_on_border = true;
        snap.enabled = true;
      };
      decoration = {
        rounding = 8;
        rounding_power = 3;
        active_opacity = 1.0;
        inactive_opacity = 1.0;
        fullscreen_opacity = 1;
        dim_inactive = false;
        shadow = {
          enabled = true;
          range = 4;
          render_power = 3;
        };
        blur = {
          enabled = true;
          size = 7;
          passes = 3;
          new_optimizations = true;
          ignore_opacity = true;
          xray = false;
          special = false;
          vibrancy = 0.2;
          popups = false;
        };
      };
      animations.enabled = true;
      input = {
        kb_layout = "us";
        kb_options = "ctrl:nocaps";
        repeat_delay = 260;
        repeat_rate = 40;
        follow_mouse = 1;
        accel_profile = "flat";
        numlock_by_default = true;
        touchpad.natural_scroll = true;
      };
      binds.scroll_event_delay = 120;
      gestures = {
        workspace_swipe_create_new = true;
        workspace_swipe_forever = false;
      };
      master.new_status = "master";
      render =
        {
          direct_scanout = 2;
          async_commit = true;
        }
        // lib.optionalAttrs isZephyrus {
          new_render_scheduling = true;
        };
      misc = {
        vrr = 3;
        animate_manual_resizes = false;
        animate_mouse_windowdragging = false;
        disable_hyprland_logo = true;
        disable_splash_rendering = true;
        force_default_wallpaper = 0;
        font_family = config.stylix.fonts.sansSerif.name;
        middle_click_paste = false;
        focus_on_activate = true;
        session_lock_xray = false;
        allow_session_lock_restore = true;
        key_press_enables_dpms = true;
        mouse_move_enables_dpms = true;
        enable_swallow = true;
        swallow_regex = "^(Alacritty|kitty|com\\.mitchellh\\.ghostty)$";
        swallow_exception_regex = "^(wev|dragon.*|Picture-in-Picture|.* Properties|Open .*|Save .*|Select .*)$";
      };
      xwayland.force_zero_scaling = true;
      debug = {
        disable_logs = false;
        enable_stdout_logs = false;
      };
    };

    curve = [
      {
        _args = [
          "snappy"
          {
            type = "bezier";
            points = [[0.12 0.96] [0.22 1.0]];
          }
        ];
      }
      {
        _args = [
          "snappyPop"
          {
            type = "bezier";
            points = [[0.08 0.92] [0.18 1.0]];
          }
        ];
      }
      {
        _args = [
          "snappyOut"
          {
            type = "bezier";
            points = [[0.2 0.85] [0.35 1.0]];
          }
        ];
      }
      {
        _args = [
          "linear"
          {
            type = "bezier";
            points = [[0 0] [1 1]];
          }
        ];
      }
    ];

    animation = [
      {
        leaf = "windows";
        enabled = true;
        speed = 2.7;
        bezier = "snappyPop";
        style = "popin 85%";
      }
      {
        leaf = "windowsIn";
        enabled = true;
        speed = 2.55;
        bezier = "snappyPop";
        style = "popin 85%";
      }
      {
        leaf = "windowsOut";
        enabled = true;
        speed = 1.95;
        bezier = "snappyOut";
        style = "popin 90%";
      }
      {
        leaf = "windowsMove";
        enabled = true;
        speed = 2.55;
        bezier = "snappy";
        style = "slide";
      }
      {
        leaf = "layers";
        enabled = true;
        speed = 2.1;
        bezier = "snappyPop";
        style = "popin 92%";
      }
      {
        leaf = "layersIn";
        enabled = true;
        speed = 2.1;
        bezier = "snappyPop";
        style = "popin 92%";
      }
      {
        leaf = "layersOut";
        enabled = true;
        speed = 1.65;
        bezier = "snappyOut";
        style = "fade";
      }
      {
        leaf = "fade";
        enabled = true;
        speed = 2.25;
        bezier = "snappy";
      }
      {
        leaf = "fadeLayers";
        enabled = true;
        speed = 1.95;
        bezier = "snappy";
      }
      {
        leaf = "fadeSwitch";
        enabled = true;
        speed = 1.8;
        bezier = "snappy";
      }
      {
        leaf = "border";
        enabled = true;
        speed = 1.5;
        bezier = "linear";
      }
      {
        leaf = "borderangle";
        enabled = false;
      }
      {
        leaf = "workspaces";
        enabled = true;
        speed = 3.15;
        bezier = "snappy";
        style = "slidevert";
      }
      {
        leaf = "specialWorkspace";
        enabled = true;
        speed = 2.7;
        bezier = "snappy";
        style = "slidefadevert -20%";
      }
    ];

    gesture = [
      {
        fingers = 3;
        direction = "vertical";
        action = "workspace";
      }
      {
        fingers = 3;
        direction = "left";
        action = inline ''function() unified_dispatch.dispatch("focus", "r") end'';
      }
      {
        fingers = 3;
        direction = "right";
        action = inline ''function() unified_dispatch.dispatch("focus", "l") end'';
      }
    ];
  };
}
