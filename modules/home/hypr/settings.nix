# Hyprland visual look, animations, keyboard/mouse input, and tiling layout defaults.
# Plain-English summary:
# - Remaps Caps Lock to Ctrl (`ctrl:nocaps`), sets flat mouse acceleration, enables VRR for fullscreen (`vrr = 2`),
#   and uses `lua:leftscroll` scrolling columns by default (with hy3/master/monocle per workspace).
{config, ...}: let
  colors = config.lib.stylix.colors;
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
        layout = "lua:leftscroll";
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
          size = 8;
          passes = 4;
          new_optimizations = true;
          ignore_opacity = true;
          xray = false;
          special = true;
          vibrancy = 0.2;
          popups = true;
        };
      };
      animations.enabled = true;
      input = {
        kb_layout = "us";
        kb_options = "ctrl:nocaps";
        follow_mouse = 1;
        accel_profile = "flat";
        numlock_by_default = true;
        touchpad.natural_scroll = true;
      };
      gestures = {
        workspace_swipe_create_new = true;
        workspace_swipe_forever = false;
      };
      dwindle = {
        preserve_split = true;
        smart_split = true;
        smart_resizing = true;
      };
      master.new_status = "master";
      scrolling = {
        column_width = 0.40;
        follow_min_visible = 0.33;
        fullscreen_on_one_column = false;
        focus_fit_method = 1;
        direction = "right";
      };
      misc = {
        vrr = 2;
        disable_hyprland_logo = true;
        force_default_wallpaper = 0;
        middle_click_paste = false;
        focus_on_activate = true;
        session_lock_xray = true;
        enable_swallow = true;
        swallow_regex = "^(Alacritty|kitty|com\\.mitchellh\\.ghostty)$";
      };
      xwayland.force_zero_scaling = true;
      debug = {
        disable_logs = false;
        enable_stdout_logs = true;
      };
    };

    curve = [
      {
        _args = [
          "wind"
          {
            type = "bezier";
            points = [[0.05 0.9] [0.1 1.05]];
          }
        ];
      }
      {
        _args = [
          "winIn"
          {
            type = "bezier";
            points = [[0.1 1.1] [0.1 1.1]];
          }
        ];
      }
      {
        _args = [
          "winOut"
          {
            type = "bezier";
            points = [[0.3 (-0.3)] [0 1]];
          }
        ];
      }
      {
        _args = [
          "liner"
          {
            type = "bezier";
            points = [[1 1] [1 1]];
          }
        ];
      }
    ];

    animation = [
      {
        leaf = "windows";
        enabled = true;
        speed = 2.5;
        bezier = "wind";
        style = "popin";
      }
      {
        leaf = "windowsIn";
        enabled = true;
        speed = 2.5;
        bezier = "winIn";
        style = "popin";
      }
      {
        leaf = "windowsOut";
        enabled = true;
        speed = 2;
        bezier = "winOut";
        style = "popin";
      }
      {
        leaf = "windowsMove";
        enabled = true;
        speed = 2.5;
        bezier = "wind";
        style = "slide";
      }
      {
        leaf = "border";
        enabled = true;
        speed = 1;
        bezier = "liner";
      }
      {
        leaf = "borderangle";
        enabled = true;
        speed = 20;
        bezier = "liner";
        style = "once";
      }
      {
        leaf = "fade";
        enabled = true;
        speed = 2.5;
        bezier = "default";
      }
      {
        leaf = "workspaces";
        enabled = true;
        speed = 3;
        bezier = "wind";
        style = "slidevert";
      }
    ];

    gesture = [
      {
        fingers = 3;
        direction = "horizontal";
        action = "workspace";
      }
    ];
  };
}
