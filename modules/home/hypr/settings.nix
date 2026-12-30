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
        workspace_swipe_create_new = false;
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

    # 24 distinct, smooth cubic ease-out Bezier curves (zero overshoot, cohesive envelope)
    # paired with a uniform 1.85 ds (185 ms) animation cadence across every enabled node
    # in Hyprland's AnimationTree (~35 ms faster than the previous ~222 ms baseline, matched
    # by Papyrus `anim_duration_ms = 185`, Pyprland `hide_delay = 0.19`, Noctalia `speed = 1.08`,
    # and Luciole `animNormal = 185`).
    curve = [
      {
        _args = [
          "globalDefault"
          {
            type = "bezier";
            points = [[0.18 0.90] [0.28 1.0]];
          }
        ];
      }
      {
        _args = [
          "winOpen"
          {
            type = "bezier";
            points = [[0.12 0.94] [0.20 1.0]];
          }
        ];
      }
      {
        _args = [
          "winClose"
          {
            type = "bezier";
            points = [[0.22 0.86] [0.34 1.0]];
          }
        ];
      }
      {
        _args = [
          "winMove"
          {
            type = "bezier";
            points = [[0.14 0.93] [0.22 1.0]];
          }
        ];
      }
      {
        _args = [
          "wsIn"
          {
            type = "bezier";
            points = [[0.15 0.92] [0.24 1.0]];
          }
        ];
      }
      {
        _args = [
          "wsOut"
          {
            type = "bezier";
            points = [[0.19 0.89] [0.29 1.0]];
          }
        ];
      }
      {
        _args = [
          "specialIn"
          {
            type = "bezier";
            points = [[0.16 0.91] [0.26 1.0]];
          }
        ];
      }
      {
        _args = [
          "specialOut"
          {
            type = "bezier";
            points = [[0.21 0.87] [0.33 1.0]];
          }
        ];
      }
      {
        _args = [
          "layerIn"
          {
            type = "bezier";
            points = [[0.13 0.92] [0.23 1.0]];
          }
        ];
      }
      {
        _args = [
          "layerOut"
          {
            type = "bezier";
            points = [[0.24 0.85] [0.36 1.0]];
          }
        ];
      }
      {
        _args = [
          "fadeIn"
          {
            type = "bezier";
            points = [[0.17 0.90] [0.27 1.0]];
          }
        ];
      }
      {
        _args = [
          "fadeOut"
          {
            type = "bezier";
            points = [[0.23 0.86] [0.35 1.0]];
          }
        ];
      }
      {
        _args = [
          "fadeSwitch"
          {
            type = "bezier";
            points = [[0.18 0.89] [0.28 1.0]];
          }
        ];
      }
      {
        _args = [
          "fadeShadow"
          {
            type = "bezier";
            points = [[0.25 0.85] [0.37 1.0]];
          }
        ];
      }
      {
        _args = [
          "fadeGlow"
          {
            type = "bezier";
            points = [[0.24 0.86] [0.36 1.0]];
          }
        ];
      }
      {
        _args = [
          "fadeDim"
          {
            type = "bezier";
            points = [[0.26 0.84] [0.38 1.0]];
          }
        ];
      }
      {
        _args = [
          "fadeLayerIn"
          {
            type = "bezier";
            points = [[0.16 0.90] [0.26 1.0]];
          }
        ];
      }
      {
        _args = [
          "fadeLayerOut"
          {
            type = "bezier";
            points = [[0.23 0.85] [0.35 1.0]];
          }
        ];
      }
      {
        _args = [
          "fadePopupIn"
          {
            type = "bezier";
            points = [[0.14 0.91] [0.24 1.0]];
          }
        ];
      }
      {
        _args = [
          "fadePopupOut"
          {
            type = "bezier";
            points = [[0.21 0.86] [0.33 1.0]];
          }
        ];
      }
      {
        _args = [
          "fadeDpms"
          {
            type = "bezier";
            points = [[0.27 0.83] [0.39 1.0]];
          }
        ];
      }
      {
        _args = [
          "borderGlide"
          {
            type = "bezier";
            points = [[0.25 0.84] [0.37 1.0]];
          }
        ];
      }
      {
        _args = [
          "zoomGlide"
          {
            type = "bezier";
            points = [[0.15 0.93] [0.25 1.0]];
          }
        ];
      }
      {
        _args = [
          "monitorFade"
          {
            type = "bezier";
            points = [[0.22 0.87] [0.34 1.0]];
          }
        ];
      }
    ];

    animation = [
      {
        leaf = "global";
        enabled = true;
        speed = 1.85;
        bezier = "globalDefault";
      }
      {
        leaf = "windows";
        enabled = true;
        speed = 1.85;
        bezier = "winOpen";
        style = "popin 85%";
      }
      {
        leaf = "windowsIn";
        enabled = true;
        speed = 1.85;
        bezier = "winOpen";
        style = "popin 85%";
      }
      {
        leaf = "windowsOut";
        enabled = true;
        speed = 1.85;
        bezier = "winClose";
        style = "popin 90%";
      }
      {
        leaf = "windowsMove";
        enabled = true;
        speed = 1.85;
        bezier = "winMove";
        style = "slide";
      }
      {
        leaf = "layers";
        enabled = true;
        speed = 1.85;
        bezier = "layerIn";
        style = "popin 92%";
      }
      {
        leaf = "layersIn";
        enabled = true;
        speed = 1.85;
        bezier = "layerIn";
        style = "popin 92%";
      }
      {
        leaf = "layersOut";
        enabled = true;
        speed = 1.85;
        bezier = "layerOut";
        style = "fade";
      }
      {
        leaf = "fade";
        enabled = true;
        speed = 1.85;
        bezier = "fadeIn";
      }
      {
        leaf = "fadeIn";
        enabled = true;
        speed = 1.85;
        bezier = "fadeIn";
      }
      {
        leaf = "fadeOut";
        enabled = true;
        speed = 1.85;
        bezier = "fadeOut";
      }
      {
        leaf = "fadeSwitch";
        enabled = true;
        speed = 1.85;
        bezier = "fadeSwitch";
      }
      {
        leaf = "fadeShadow";
        enabled = true;
        speed = 1.85;
        bezier = "fadeShadow";
      }
      {
        leaf = "fadeGlow";
        enabled = true;
        speed = 1.85;
        bezier = "fadeGlow";
      }
      {
        leaf = "fadeDim";
        enabled = true;
        speed = 1.85;
        bezier = "fadeDim";
      }
      {
        leaf = "fadeLayers";
        enabled = true;
        speed = 1.85;
        bezier = "fadeLayerIn";
      }
      {
        leaf = "fadeLayersIn";
        enabled = true;
        speed = 1.85;
        bezier = "fadeLayerIn";
      }
      {
        leaf = "fadeLayersOut";
        enabled = true;
        speed = 1.85;
        bezier = "fadeLayerOut";
      }
      {
        leaf = "fadePopups";
        enabled = true;
        speed = 1.85;
        bezier = "fadePopupIn";
      }
      {
        leaf = "fadePopupsIn";
        enabled = true;
        speed = 1.85;
        bezier = "fadePopupIn";
      }
      {
        leaf = "fadePopupsOut";
        enabled = true;
        speed = 1.85;
        bezier = "fadePopupOut";
      }
      {
        leaf = "fadeDpms";
        enabled = true;
        speed = 1.85;
        bezier = "fadeDpms";
      }
      {
        leaf = "border";
        enabled = true;
        speed = 1.85;
        bezier = "borderGlide";
      }
      {
        leaf = "borderangle";
        enabled = false;
      }
      {
        leaf = "shadowangle";
        enabled = false;
      }
      {
        leaf = "glowangle";
        enabled = false;
      }
      {
        leaf = "workspaces";
        enabled = true;
        speed = 1.85;
        bezier = "wsIn";
        style = "slidevert";
      }
      {
        leaf = "workspacesIn";
        enabled = true;
        speed = 1.85;
        bezier = "wsIn";
        style = "slidevert";
      }
      {
        leaf = "workspacesOut";
        enabled = true;
        speed = 1.85;
        bezier = "wsOut";
        style = "slidevert";
      }
      {
        leaf = "specialWorkspace";
        enabled = true;
        speed = 1.85;
        bezier = "specialIn";
        style = "slidefadevert -20%";
      }
      {
        leaf = "specialWorkspaceIn";
        enabled = true;
        speed = 1.85;
        bezier = "specialIn";
        style = "slidefadevert -20%";
      }
      {
        leaf = "specialWorkspaceOut";
        enabled = true;
        speed = 1.85;
        bezier = "specialOut";
        style = "slidefadevert -20%";
      }
      {
        leaf = "zoomFactor";
        enabled = true;
        speed = 1.85;
        bezier = "zoomGlide";
      }
      {
        leaf = "monitorAdded";
        enabled = true;
        speed = 1.85;
        bezier = "monitorFade";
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
