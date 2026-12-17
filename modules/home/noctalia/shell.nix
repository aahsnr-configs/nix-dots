# Noctalia desktop shell configuration (bar, dock, widgets, idle lock, notifications, launcher).
# Plain-English summary:
# - Manages the left vertical panel, right auto-hiding dock, desktop clock/weather widgets,
#   screen lock / idle suspend timers, nightlight, and Polkit authentication dialog.
# - Runs via a systemd user service (`systemd.enable = true`) so it restarts automatically if it crashes.
# - Keeps Noctalia's config-file templating limited to Luciole so it never overwrites Home Manager symlinks.
{
  inputs,
  lib,
  pkgs,
  osConfig ? null,
  ...
}: let
  gamingEnabled = osConfig != null && (osConfig.nixDots.gaming.enable or false);
  isLaptop =
    osConfig
    != null
    && (
      (osConfig.networking.hostName or "")
      == "zephyrus"
      || (osConfig.hardware.nvidia.prime.offload.enable or false)
    );
  lockscreenOutput =
    if isLaptop
    then "eDP-1"
    else "HDMI-A-5";
  loginBoxId = "lockscreen-login-box@${lockscreenOutput}";
  lockscreenCardBg = {
    background = true;
    background_color = "surface_container";
    background_opacity = 0.88;
    background_radius = 12;
    background_padding = 10;
  };
  mkLockscreenWidget = {
    type,
    cx,
    cy,
    box_width,
    box_height,
    settings,
  }: {
    inherit type cx cy box_width box_height settings;
    output = lockscreenOutput;
    placement_width = 1920.0;
    placement_height = 1080.0;
    rotation = 0.0;
    flip_x = false;
    flip_y = false;
  };
  mkLockscreenSysmon = cy: stat: stat2:
    mkLockscreenWidget {
      type = "sysmon";
      cx = 524.0;
      inherit cy;
      box_width = 224.0;
      box_height = 144.0;
      settings =
        lockscreenCardBg
        // {
          display = "graph";
          inherit stat stat2;
          color = "primary";
          color2 = "secondary";
          show_label = true;
        };
    };
in {
  imports = [
    inputs.noctalia.homeModules.default
  ];

  # Stylix (stylix.autoEnable = true) natively manages Noctalia's "stylix"
  # custom palette, theme.source/mode/custom_palette, dock.background_opacity,
  # and shell.font_family.
  programs.noctalia = {
    enable = true;
    checkConfig = true;
    systemd.enable = true;
    extraPackages = [
      pkgs.libnotify
    ];

    settings = {
      accessibility = {
        ui_scale =
          if isLaptop
          then 1.0
          else 1.15;
      };

      audio = {
        enable_overdrive = true;
        enable_sounds = true;
      };

      # Left vertical bar matching the target layout.
      bar = {
        order = ["default"];
        default = {
          position = "left";
          enabled = true;
          capsule = true;
          margin_ends = 0;
          margin_edge = 0;
          background_opacity = 0.88;
          start = [
            "launcher"
            "workspaces"
            "tray"
          ];
          center = [
            "clock"
            "date"
          ];
          end =
            [
              "bongocat"
              "audio_visualizer"
              "media"
              "weather"
              "notifications"
              "volume"
            ]
            ++ lib.optionals isLaptop [
              "battery"
            ]
            ++ [
              "session"
            ];
        };
      };

      widget = {
        workspaces = {
          style = "minimal";
          show_labels = false;
          hide_when_empty = false;
          active_pill_size = 2.2;
          inactive_pill_size = 1.0;
          focused_color = "primary";
          occupied_color = "secondary";
          empty_color = "surface_container";
        };

        clock = {
          type = "clock";
          vertical_format = "{:%H\n%M}";
          tooltip_format = "{:%A, %B %d, %Y}";
        };

        date = {
          type = "clock";
          show_glyph = false;
          vertical_format = "{:%d\n%m}";
          tooltip_format = "{:%A, %B %d, %Y}";
        };

        bongocat = {
          type = "noctalia/bongocat:cat";
          audio_spectrum = true;
        };

        audio_visualizer = {
          type = "audio_visualizer";
          width = 64;
          bands = 20;
          centered = true;
          show_when_idle = true;
          color_1 = "primary";
          color_2 = "secondary";
        };

        media = {
          type = "media";
          album_art_only = true;
          circular_album_art = true;
        };

        weather = {
          type = "weather";
          show_condition = false;
          show_temperature = true;
        };

        volume = {
          type = "volume";
          peek = true;
        };
      };

      control_center = {
        sidebar = "full";
      };

      # On-desktop widgets matching the target layout (scaled via placement dimensions).
      desktop_widgets = {
        enabled = true;
        schema_version = 2;
        widget_order = [
          "weather_top_left"
          "clock_bottom_right"
          "media_bottom_right"
        ];
        grid = {
          cell_size = 16;
          major_interval = 4;
          visible = true;
        };
        widget = {
          weather_top_left = {
            type = "weather";
            output = "FALLBACK";
            cx = 190.0;
            cy = 110.0;
            placement_width = 1920.0;
            placement_height = 1080.0;
            box_width = 0.0;
            box_height = 0.0;
            rotation = 0.0;
            flip_x = false;
            flip_y = false;
            settings = {
              background = false;
              shadow = true;
              show_forecast = false;
            };
          };

          clock_bottom_right = {
            type = "clock";
            output = "FALLBACK";
            cx = 1640.0;
            cy = 940.0;
            placement_width = 1920.0;
            placement_height = 1080.0;
            box_width = 0.0;
            box_height = 0.0;
            rotation = 0.0;
            flip_x = false;
            flip_y = false;
            settings = {
              clock_style = "digital";
              format = "{:%H:%M}\n{:%A, %d %B}";
              background = false;
              shadow = true;
              center_text = true;
            };
          };

          media_bottom_right = {
            type = "media_player";
            output = "FALLBACK";
            cx = 1835.0;
            cy = 955.0;
            placement_width = 1920.0;
            placement_height = 1080.0;
            box_width = 0.0;
            box_height = 0.0;
            rotation = 0.0;
            flip_x = false;
            flip_y = false;
            settings = {
              background = true;
              background_opacity = 0.7;
              background_radius = 32.0;
              hide_when_no_media = false;
            };
          };
        };
      };

      # Floating vertical dock on the right edge matching the target layout.
      dock = {
        enabled = true;
        position = "right";
        icon_size = 40;
        layer = "overlay";
        smart_auto_hide = true;
        margin_edge = 12;
        radius = 16;
        launcher_position = "end";
        launcher_icon = "grid-dots";
        pinned =
          [
            "brave"
            "kitty"
            "dev.noctalia.luciole"
          ]
          ++ lib.optionals gamingEnabled [
            "steam"
          ];
      };

      # Idle timeouts: lock screen after 10 min (600s), lock + suspend after 30 min (1800s).
      idle = {
        behavior_order = [
          "lock"
          "screen-off"
          "lock-and-suspend"
        ];
        behavior = {
          lock = {
            action = "lock";
            enabled = true;
            resume_command = "notify-send 'Back from Idle'";
            timeout = 600.0;
          };
          lock-and-suspend = {
            action = "lock_and_suspend";
            enabled = true;
            resume_command = "notify-send 'Back from Idle'";
            timeout = 1800.0;
          };
          screen-off = {
            action = "screen_off";
            enabled = isLaptop;
            timeout = 660.0;
          };
        };
      };

      lockscreen = {
        blur_intensity = 0.65;
        tint_intensity = 0.25;
        tint_color = "surface";
      };

      lockscreen_widgets = {
        enabled = true;
        schema_version = 2;
        widget_order = [
          "lockscreen_sysmon_cpu"
          "lockscreen_sysmon_gpu"
          "lockscreen_sysmon_mem"
          "lockscreen_clock"
          "lockscreen_audio_wave"
          loginBoxId
          "lockscreen_calendar"
        ];
        grid = {
          cell_size = 16;
          major_interval = 4;
          visible = true;
        };
        widget = {
          lockscreen_sysmon_cpu = mkLockscreenSysmon 380.0 "cpu_usage" "cpu_temp";
          lockscreen_sysmon_gpu = mkLockscreenSysmon 540.0 "gpu_usage" "gpu_temp";
          lockscreen_sysmon_mem = mkLockscreenSysmon 700.0 "ram_pct" "swap_pct";

          lockscreen_clock = mkLockscreenWidget {
            type = "clock";
            cx = 868.0;
            cy = 497.0;
            box_width = 400.0;
            box_height = 378.0;
            settings =
              lockscreenCardBg
              // {
                clock_style = "digital";
                format = "{:%H:%M}";
                center_text = true;
                color = "on_surface";
                background_padding = 20;
              };
          };

          lockscreen_audio_wave = mkLockscreenWidget {
            type = "audio_visualizer";
            cx = 868.0;
            cy = 644.0;
            box_width = 400.0;
            box_height = 84.0;
            settings = {
              show_wave = true;
              mirrored = true;
              show_when_idle = true;
              color_1 = "primary";
              color_2 = "secondary";
              background = false;
            };
          };

          ${loginBoxId} = {
            output = lockscreenOutput;
            box_height = 70.0;
            box_width = 400.0;
            cx = 868.0;
            cy = 737.0;
            placement_height = 1080.0;
            placement_width = 1920.0;
            rotation = 0.0;
            type = "login_box";
            settings = {
              background_color = "surface_container";
              background_opacity = 0.88;
              background_radius =
                if isLaptop
                then 12
                else 14;
              center_password_text = true;
              input_opacity = 0.85;
              input_radius = 8;
              layout = "compact";
              show_caps_lock = true;
              show_keyboard_layout = false;
              show_login_button = false;
              show_password_reveal = false;
              show_unlock_hint = false;
            };
          };

          lockscreen_calendar = mkLockscreenWidget {
            type = "calendar";
            cx = 1304.0;
            cy = 540.0;
            box_width = 408.0;
            box_height = 464.0;
            settings =
              lockscreenCardBg
              // {
                show_events = false;
                show_week_numbers = false;
                show_events_location = false;
              };
          };
        };
      };

      nightlight = {
        enabled = true;
        force = true;
        temperature_day = 4200;
        temperature_night = 4100;
      };

      osd = {
        position = "bottom_center";
        position_vertical = "bottom_center";
      };

      # Pin official plugins via flake.lock while retaining the community git source.
      plugins = {
        enabled = [
          "noctalia/bongocat"
          "noctalia/notes"
        ];
        source = [
          {
            name = "official";
            kind = "path";
            location = "${inputs.noctalia-plugins}";
            enabled = true;
          }
          {
            name = "community";
            kind = "git";
            location = "https://github.com/noctalia-dev/community-plugins";
            enabled = true;
          }
        ];
      };

      shell = {
        date_format = "%A, %B %d, %Y";
        polkit_agent = true;
        animation.speed = 0.8;
        launcher.app_grid = true;
        screen_corners = {
          enabled = true;
          size = 24;
        };
        greeter_sync = {
          auto_sync = true;
        };
        panel = {
          polkit_position = "bottom_center";
          session_position = "center";
        };
        session.actions = [
          {
            action = "lock";
            countdown_seconds = 0.0;
            enabled = true;
            glyph = "brand-mailgun";
            shortcut = "1";
            variant = "primary";
          }
          {
            action = "logout";
            countdown_seconds = 0.0;
            enabled = true;
            shortcut = "2";
            variant = "default";
          }
          {
            action = "lock_and_suspend";
            countdown_seconds = 0.0;
            enabled = true;
            shortcut = "3";
            variant = "ghost";
          }
          {
            action = "reboot";
            countdown_seconds = 0.0;
            enabled = true;
            shortcut = "4";
            variant = "ghost";
          }
          {
            action = "shutdown";
            countdown_seconds = 0.0;
            enabled = true;
            shortcut = "5";
            variant = "ghost";
          }
        ];
      };

      theme = {
        # Restrict Noctalia's file templating to Luciole only; Stylix + Home Manager
        # already manage GTK, Qt, Kitty, Hyprland, btop, cava, yazi, bat, tmux, etc.
        # Allowing Noctalia to rewrite those files clobbers read-only HM symlinks.
        templates = {
          enable_builtin_templates = true;
          builtin_ids = [
            "luciole"
          ];
          enable_community_templates = false;
          community_ids = [];
        };
      };

      wallpaper = {
        directory = "/home/ahsan/Pictures/Wallpapers";
        fill_mode = "crop";
        default.path = "/home/ahsan/Pictures/Wallpapers/astronaut.png";
      };
    };
  };
}
