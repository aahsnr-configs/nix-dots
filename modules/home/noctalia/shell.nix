# Noctalia desktop shell configuration (bar, dock, widgets, idle lock, notifications, launcher).
# Plain-English summary:
# - Manages the top horizontal panel, bottom auto-hiding dock (with launcher button), desktop
#   clock/weather widgets, host-aware bento lockscreen, idle timers, nightlight, hot corners,
#   backdrop, and Polkit agent.
# - Runs via a systemd user service (`systemd.enable = true`) with `launch_apps_as_systemd_services = true`
#   so Noctalia auto-restarts on crash/reload while apps launched from its dock/launcher survive in `app.slice`.
# - Keeps Noctalia's config-file templating limited to Luciole so it never overwrites Home Manager symlinks.
{
  config,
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
    else "HDMI-A-1";
  loginBoxId = "lockscreen-login-box@${lockscreenOutput}";

  # Noctalia's PlacementMapper scales cx/cy proportionally when actual logical
  # output size differs from placement_width/placement_height, WITHOUT scaling
  # box_width/box_height. Desktop (`aevora`) runs at 1920x1080 logical (4K@2x);
  # `zephyrus` (14" 1440p @ scale=auto) lands at >=1280x720 logical, so sizing
  # the laptop canvas for 1280x720 guarantees zero overlap at every auto scale.
  lockLayout =
    if isLaptop
    then {
      pw = 1280.0;
      ph = 720.0;
      sysmonCx = 298.0;
      sysmonW = 180.0;
      sysmonH = 116.0;
      sysmonCpuCy = 230.0;
      sysmonGpuCy = 360.0;
      sysmonMemCy = 490.0;
      centerCx = 562.0;
      centerW = 320.0;
      clockCy = 318.0;
      clockH = 292.0;
      waveCy = 432.0;
      waveH = 64.0;
      loginCy = 513.0;
      calCx = 904.0;
      calCy = 360.0;
      calW = 336.0;
      calH = 376.0;
    }
    else {
      pw = 1920.0;
      ph = 1080.0;
      sysmonCx = 524.0;
      sysmonW = 224.0;
      sysmonH = 144.0;
      sysmonCpuCy = 380.0;
      sysmonGpuCy = 540.0;
      sysmonMemCy = 700.0;
      centerCx = 868.0;
      centerW = 400.0;
      clockCy = 497.0;
      clockH = 378.0;
      waveCy = 644.0;
      waveH = 84.0;
      loginCy = 737.0;
      calCx = 1304.0;
      calCy = 540.0;
      calW = 408.0;
      calH = 464.0;
    };

  desktopLayout =
    if isLaptop
    then {
      pw = 1280.0;
      ph = 720.0;
      weatherCx = 150.0;
      weatherCy = 96.0;
      clockCx = 960.0;
      clockCy = 605.0;
      mediaCx = 1190.0;
      mediaCy = 615.0;
    }
    else {
      pw = 1920.0;
      ph = 1080.0;
      weatherCx = 190.0;
      weatherCy = 110.0;
      clockCx = 1640.0;
      clockCy = 940.0;
      mediaCx = 1835.0;
      mediaCy = 955.0;
    };

  noctaliaFont = config.stylix.fonts.sansSerif.name;
  wallpaperDir = "${config.home.homeDirectory}/Pictures/Wallpapers";
  localPlugins = pkgs.callPackage ./plugins/keybinds {};

  # Patch `umedbazarov/crashes/service.luau` to fix an upstream infinite-notification loop:
  # 1. Baseline `seenUsec` on first run (`seenUsec == 0`) without firing notifications for
  #    historical coredumps (matching the upstream comment).
  # 2. Replace regex `gmatch`/`match` in the 30-row poll loop with O(N) `string.split`,
  #    persist `seenUsec` before notifying, and cap notifications to 3 per poll so the
  #    callback never trips Noctalia's 25 ms Luau CPU budget before `saveSeen()` runs.
  patchCrashesScript = pkgs.writeText "patch-noctalia-crashes.py" ''
    import sys

    path = sys.argv[1]
    src = open(path, encoding="utf-8").read()
    old = "\n".join([
        "        local list = {}",
        "        local newestUsec = seenUsec",
        r'        for line in (result.stdout or ""):gmatch("[^\n]+") do',
        r'            local timeUsec, pid, sig, core, exe = line:match("^(%d+)\t(%d+)\t(%d+)\t([^\t]*)\t([^\t]*)$")',
        "            if timeUsec ~= nil then",
        "                timeUsec = tonumber(timeUsec)",
        '                local name = exe:match("([^/]+)$") or "unknown"',
        '                if name == "" or name == "-" or name == "." or name == ".." then',
        '                    name = "unknown"',
        "                end",
        "                local entry = {",
        "                    pid = pid,",
        "                    timeUsec = timeUsec,",
        '                    timeLabel = os.date("%d.%m %H:%M", math.floor(timeUsec / 1000000)),',
        '                    sigName = SIG_NAMES[tonumber(sig)] or ("signal " .. sig),',
        "                    exe = exe,",
        "                    name = name,",
        '                    core = core == "present",',
        "                    muted = mutes[name] == true,",
        "                }",
        "                -- Newest first for the panel.",
        "                table.insert(list, 1, entry)",
        "                if timeUsec > seenUsec and mutes[name] ~= true then",
        "                    notifyNew(entry)",
        "                end",
        "                if timeUsec > newestUsec then",
        "                    newestUsec = timeUsec",
        "                end",
        "            end",
        "        end",
        "",
        "        crashes = list",
        "        if newestUsec > seenUsec then",
        "            seenUsec = newestUsec",
        "            saveSeen()",
        "        end",
    ])
    assert old in src, "expected upstream crashes poll loop not found in service.luau"
    new = "\n".join([
        "        local list = {}",
        "        local toNotify = {}",
        "        local hadBaseline = seenUsec > 0",
        "        local newestUsec = seenUsec",
        r'        for _, line in ipairs(string.split(result.stdout or "", "\n")) do',
        '            if line ~= "" then',
        r'                local parts = string.split(line, "\t")',
        "                local timeUsec = tonumber(parts[1])",
        "                local pid = parts[2]",
        "                local sig = parts[3]",
        '                local core = parts[4] or ""',
        '                local exe = parts[5] or ""',
        "                if timeUsec ~= nil and pid ~= nil and sig ~= nil then",
        '                    local exeParts = string.split(exe, "/")',
        '                    local name = exeParts[#exeParts] or "unknown"',
        '                    if name == "" or name == "-" or name == "." or name == ".." then',
        '                        name = "unknown"',
        "                    end",
        "                    local entry = {",
        "                        pid = pid,",
        "                        timeUsec = timeUsec,",
        '                        timeLabel = os.date("%d.%m %H:%M", math.floor(timeUsec / 1000000)),',
        '                        sigName = SIG_NAMES[tonumber(sig)] or ("signal " .. sig),',
        "                        exe = exe,",
        "                        name = name,",
        '                        core = core == "present",',
        "                        muted = mutes[name] == true,",
        "                    }",
        "                    -- Newest first for the panel.",
        "                    table.insert(list, 1, entry)",
        "                    if hadBaseline and timeUsec > seenUsec and mutes[name] ~= true then",
        "                        table.insert(toNotify, entry)",
        "                    end",
        "                    if timeUsec > newestUsec then",
        "                        newestUsec = timeUsec",
        "                    end",
        "                end",
        "            end",
        "        end",
        "",
        "        crashes = list",
        "        if newestUsec > seenUsec then",
        "            seenUsec = newestUsec",
        "            saveSeen()",
        "        end",
        "        local sent = 0",
        "        for i = #toNotify, 1, -1 do",
        "            if sent >= 3 then",
        "                break",
        "            end",
        "            notifyNew(toNotify[i])",
        "            sent += 1",
        "        end",
    ])
    open(path, "w", encoding="utf-8").write(src.replace(old, new, 1))
  '';

  communityPlugins =
    pkgs.runCommandLocal "noctalia-community-plugins-patched" {
      nativeBuildInputs = [pkgs.python3];
    } ''
      cp -a ${inputs.noctalia-community-plugins} "$out"
      chmod -R u+w "$out/crashes"
      python3 ${patchCrashesScript} "$out/crashes/service.luau"
    '';

  # Provide python3 with dbus-python, PyGObject, and GLib/Gio GI typelibs
  # exclusively on Noctalia's PATH for the `amancode22/global-menu` daemon.
  globalMenuPython = let
    pyEnv = pkgs.python3.withPackages (ps: [
      ps.dbus-python
      ps.pygobject3
    ]);
  in
    pkgs.writeShellScriptBin "python3" ''
      export GI_TYPELIB_PATH="${lib.makeSearchPath "lib/girepository-1.0" [pkgs.glib.out pkgs.gobject-introspection.out]}''${GI_TYPELIB_PATH:+:$GI_TYPELIB_PATH}"
      exec ${pyEnv}/bin/python3 "$@"
    '';

  # Route `nicomaure/agy` (which hardcodes `alacritty --class ... -T ... --working-directory ... -e agy`)
  # into the user's Stylix-themed Kitty terminal without installing an extra terminal emulator.
  alacrittyKittyShim = pkgs.writeShellApplication {
    name = "alacritty";
    runtimeInputs = [pkgs.kitty];
    text = ''
      args=()
      while [ "$#" -gt 0 ]; do
        case "$1" in
          --class)
            if [ "$#" -ge 2 ]; then
              args+=(--class "$2")
              shift 2
            else
              shift
            fi
            ;;
          --class=*)
            args+=(--class "''${1#--class=}")
            shift
            ;;
          -T|--title)
            if [ "$#" -ge 2 ]; then
              args+=(--title "$2")
              shift 2
            else
              shift
            fi
            ;;
          --title=*)
            args+=(--title "''${1#--title=}")
            shift
            ;;
          --working-directory)
            if [ "$#" -ge 2 ]; then
              args+=(--directory "$2")
              shift 2
            else
              shift
            fi
            ;;
          --working-directory=*)
            args+=(--directory "''${1#--working-directory=}")
            shift
            ;;
          -e)
            shift
            args+=("$@")
            break
            ;;
          *)
            args+=("$1")
            shift
            ;;
        esac
      done
      exec kitty "''${args[@]}"
    '';
  };

  pinnedApps =
    [
      "brave"
      "kitty"
      "dev.noctalia.luciole"
    ]
    ++ lib.optionals gamingEnabled [
      "steam"
    ];

  lockscreenCardBg = {
    background = true;
    background_color = "surface_container";
    background_opacity = 0.72;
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
    placement_width = lockLayout.pw;
    placement_height = lockLayout.ph;
    rotation = 0.0;
    flip_x = false;
    flip_y = false;
  };
  mkLockscreenSysmon = cy: stat: stat2:
    mkLockscreenWidget {
      type = "sysmon";
      cx = lockLayout.sysmonCx;
      inherit cy;
      box_width = lockLayout.sysmonW;
      box_height = lockLayout.sysmonH;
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
  # custom palette, theme.source/mode/custom_palette, wallpaper.default.path,
  # dock/notification/osd background_opacity, and shell.font_family.
  # We intentionally mkForce dock/notification/osd opacities below so Hyprland
  # frosted blur stays visible while bar capsules keep higher contrast.
  programs.noctalia = {
    enable = true;
    checkConfig = true;
    systemd.enable = true;
    extraPackages = [
      globalMenuPython
      alacrittyKittyShim
      pkgs.libnotify
      pkgs.ddcutil
      pkgs.gpu-screen-recorder
      pkgs.slurp
      pkgs.bitwarden-cli
      pkgs.iproute2
      pkgs.libcanberra-gtk3
      pkgs.pulseaudio
      pkgs.wtype
      pkgs.fzf
      pkgs.fd
      pkgs.ncdu
      pkgs.ripgrep
      pkgs.jq
      pkgs.nix-search-tv
      pkgs.smartmontools
      pkgs.gh
      pkgs.sqlite
      pkgs.zenity
      pkgs.xdg-utils
      pkgs.procps
      pkgs.util-linux
      pkgs.glib.bin
      pkgs.tailscale
      pkgs.syncthing
      pkgs.topgrade
    ];

    settings = {
      accessibility = {
        ui_scale = 1.0;
        font_scale = 1.0;
        high_contrast = false;
      };

      audio = {
        enable_overdrive = true;
        enable_sounds = true;
        enable_volume_sounds = true;
        enable_notification_sounds = true;
        enable_power_sounds = true;
        enable_screenshot_sounds = true;
        sound_volume = 0.5;
        sound_theme = "freedesktop";
        spectrum_frame_rate = 60;
      };

      backdrop = {
        enabled = true;
        blur_intensity = 0.75;
        tint_intensity = 0.3;
      };

      # Top horizontal bar with workspaces, active window, QoL widgets, and control-center shortcut.
      bar = {
        order = ["default"];
        default = {
          position = "top";
          enabled = true;
          layer = "top";
          thickness = 36;
          capsule = true;
          radius = 12;
          margin_ends = 0;
          margin_edge = 0;
          padding = 10;
          widget_spacing = 6;
          font_family = noctaliaFont;
          background_opacity = 0.72;
          border_width = 1.0;
          capsule_fill = "surface_container";
          capsule_opacity = 0.92;
          capsule_border = "outline_variant";
          capsule_border_width = 1.0;
          compositor_blur = true;
          shadow = true;
          reserve_space = true;
          hover_highlight = true;
          show_tooltip = true;
          start = [
            "workspaces"
            "global_menu"
            "tray"
          ];
          center = [
            "clock"
            "date"
            "weather"
          ];
          end =
            lib.optionals (!isLaptop) [
              "bongocat"
              "audio_visualizer"
            ]
            ++ [
              "media"
              "system_monitor"
            ]
            ++ lib.optionals (!isLaptop) [
              "file_search"
              "agy"
              "calculator"
              "nix_monitor"
            ]
            ++ [
              "topgrade_wrapper"
              "eyecare"
              "vpn_manager"
              "printers"
              "clipboard"
              "privacy"
              "network"
              "notifications"
              "volume"
            ]
            ++ lib.optionals isLaptop [
              "battery"
            ]
            ++ [
              "control-center"
              "session"
            ];
        };
      };

      battery = {
        warning_threshold = 20;
      };

      bluetooth = {
        connect_when_enabled = true;
        connection_notifications = true;
      };

      brightness = {
        enable_ddcutil = true;
        minimum_brightness = 0.05;
        monitor =
          if isLaptop
          then {
            "eDP-1".backend = "backlight";
          }
          else {
            "HDMI-A-1".backend = "ddcutil";
          };
      };

      calendar = {
        enabled = true;
        dedupe_events = false;
        refresh_minutes = 15;
        event_date_format = "%b %d, %Y";
        event_time_format = "%I:%M %p";
        reminders = {
          enabled = true;
          use_event_reminders = true;
          default_lead_minutes = 10;
          all_day_digest_time = "09:00";
        };
      };

      widget = {
        workspaces = {
          style = "regular";
          show_labels = true;
          label_source = "name";
          max_label_chars = 1;
          hide_when_empty = false;
          active_pill_size = 1.6;
          inactive_pill_size = 1.0;
          focused_color = "primary";
          occupied_color = "secondary";
          empty_color = "surface_container";
        };

        global_menu = {
          type = "amancode22/global-menu:menubar";
          max_menus =
            if isLaptop
            then 4
            else 8;
          bar_max_width =
            if isLaptop
            then 240
            else 440;
        };

        tray = {
          drawer = true;
        };

        clipboard = {
          type = "clipboard";
          glyph = "clipboard-list";
        };

        privacy = {
          type = "privacy";
          hide_inactive = true;
          icon_spacing = 4;
        };

        system_monitor = {
          type = "tmelik/system-monitor:summary";
          show_cpu_usage = true;
          show_cpu_temperature = !isLaptop;
          show_gpu_usage =
            if isLaptop
            then "off"
            else "auto";
          show_gpu_temperature = "off";
          show_gpu_vram = "off";
          show_ram = true;
          show_swap = false;
          show_disk = false;
          show_download = false;
          show_upload = false;
          highlight_values = true;
          activity_color = "primary";
          critical_color = "error";
          hide_unavailable = true;
          show_separators = true;
          show_tooltip = true;
          show_cpu_details_in_tooltip = true;
          show_top_processes = true;
        };

        file_search = {
          type = "nightwatch75/file-search:file-search";
          glyph = "search";
        };

        agy = {
          type = "nicomaure/agy:bar";
        };

        calculator = {
          type = "yuuto/calculator:bar";
          show_bar_value = false;
        };

        nix_monitor = {
          type = "avivbintangaringga/nix-monitor:nix-monitor";
          show_text = false;
          show_glyph = true;
          colorize_glyph = true;
          up_to_date_color = "tertiary";
          checking_color = "secondary";
          update_available_color = "error";
          unknown_color = "on_surface";
        };

        topgrade_wrapper = {
          type = "nightwatch75/topgrade-wrapper:topgrade-wrapper";
          glyph = "package";
          show_count = true;
        };

        eyecare = {
          type = "apex077/eyecare:eyecare-widget";
        };

        vpn_manager = {
          type = "andrewdems/vpn-manager:bar";
        };

        printers = {
          type = "andrewdems/printers:printer";
        };

        # Pre-configured bar widgets for the remaining approved bar-capable plugins,
        # ready to pin from Noctalia Settings without manual configuration.
        containers = {
          type = "davinci13/containers:bar";
          hide_when_empty = true;
        };

        default_apps = {
          type = "thaer99ob/default-apps:current";
        };

        drive_health = {
          type = "gustav0ar/drive-health:summary";
        };

        git_companion = {
          type = "tphilippot/git_companion:widget";
        };

        syncthing = {
          type = "rylos/syncthing:bar";
          show_pending = true;
          icon_color = "on_surface";
        };

        tailscale = {
          type = "davemhammer/tailscale:status";
          show_counts = true;
          hide_when_healthy = false;
        };

        todoist = {
          type = "turja-roy/todoist:widget";
        };

        todoist_manager = {
          type = "snowballons/todoist-manager:button";
        };

        vscode = {
          type = "3dprogramin/vscode:button";
          show_label = false;
        };

        clock = {
          type = "clock";
          format = "{:%I:%M %p}";
          vertical_format = "{:%I\n%M\n%p}";
          tooltip_format = "{:%b %d, %Y}";
        };

        date = {
          type = "clock";
          show_glyph = false;
          format = "{:%b %d, %Y}";
          vertical_format = "{:%b\n%d}";
          tooltip_format = "{:%A, %b %d, %Y}";
        };

        bongocat = {
          type = "noctalia/bongocat:cat";
          audio_spectrum = true;
        };

        audio_visualizer = {
          type = "audio_visualizer";
          width = 56;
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

        notifications = {
          hide_when_no_unread = false;
        };

        network = {
          vpn_status = "replace";
          show_label = !isLaptop;
          show_vpn_label = false;
        };

        battery = {
          show_label = true;
        };

        volume = {
          type = "volume";
          peek = true;
        };
      };

      control_center = {
        sidebar = "full";
        show_shortcut_labels = true;
        show_session_button = true;
        show_avatar_border = true;
        media.show_visualizer = true;
        calendar = {
          show_events_card = true;
          show_week_numbers = false;
          show_events_location = false;
          hide_past_events = false;
        };
        shortcuts = [
          {type = "wifi";}
          {type = "bluetooth";}
          {type = "nightlight";}
          {type = "notification";}
          {type = "caffeine";}
          {type = "power_profile";}
        ];
      };

      # On-desktop widgets scaled to host-specific logical canvas dimensions.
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
            cx = desktopLayout.weatherCx;
            cy = desktopLayout.weatherCy;
            placement_width = desktopLayout.pw;
            placement_height = desktopLayout.ph;
            box_width = 0.0;
            box_height = 0.0;
            rotation = 0.0;
            flip_x = false;
            flip_y = false;
            settings = {
              background = false;
              font_family = noctaliaFont;
              shadow = true;
              show_forecast = false;
            };
          };

          clock_bottom_right = {
            type = "clock";
            output = "FALLBACK";
            cx = desktopLayout.clockCx;
            cy = desktopLayout.clockCy;
            placement_width = desktopLayout.pw;
            placement_height = desktopLayout.ph;
            box_width = 0.0;
            box_height = 0.0;
            rotation = 0.0;
            flip_x = false;
            flip_y = false;
            settings = {
              clock_style = "digital";
              format = "{:%I:%M %p}\n{:%b %d, %Y}";
              font_family = noctaliaFont;
              background = false;
              shadow = true;
              center_text = true;
            };
          };

          media_bottom_right = {
            type = "media_player";
            output = "FALLBACK";
            cx = desktopLayout.mediaCx;
            cy = desktopLayout.mediaCy;
            placement_width = desktopLayout.pw;
            placement_height = desktopLayout.ph;
            box_width = 0.0;
            box_height = 0.0;
            rotation = 0.0;
            flip_x = false;
            flip_y = false;
            settings = {
              background = true;
              background_opacity = 0.65;
              background_radius = 32.0;
              font_family = noctaliaFont;
              hide_when_no_media = false;
            };
          };
        };
      };

      # Floating horizontal dock on the bottom edge with the application launcher button.
      dock = {
        enabled = true;
        position = "bottom";
        icon_size = 40;
        layer = "overlay";
        background_opacity = lib.mkForce 0.72;
        border_width = 1.0;
        compositor_blur = true;
        shadow = true;
        show_running = true;
        smart_auto_hide = true;
        reserve_space = false;
        magnification = true;
        show_instance_count = true;
        margin_edge = 12;
        radius = 16;
        launcher_position = "start";
        launcher_icon = "grid-dots";
        pinned = pinnedApps;
      };

      hooks = lib.optionalAttrs isLaptop {
        battery_percentage_changed = ''[ "''${NOCTALIA_BATTERY_STATE:-}" = "discharging" ] && [ "''${NOCTALIA_BATTERY_PERCENT:-100}" -eq 15 -o "''${NOCTALIA_BATTERY_PERCENT:-100}" -eq 10 -o "''${NOCTALIA_BATTERY_PERCENT:-100}" -eq 5 ] && notify-send -u critical 'Battery Low' "Battery at ''${NOCTALIA_BATTERY_PERCENT}%" || true'';
      };

      hot_corners = {
        enabled = true;
        delay_ms = 250;
        top_left.action = "launcher";
        top_right.action = "control_center";
        bottom_left.action = "none";
        bottom_right.action = "window_switcher";
      };

      # Idle timeouts: lock screen after 10 min (600s), lock + suspend after 30 min (1800s).
      idle = {
        pre_action_fade_seconds = 2.0;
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
            locked_timeout = 60.0;
          };
        };
      };

      location = {
        auto_locate = true;
      };

      lockscreen = {
        enabled = true;
        lock_before_suspend = true;
        dnd = true;
        grace_period_seconds = 0;
        fingerprint = false;
        blurred_desktop = false;
        transition = ["fade"];
        transition_duration = 500;
        edge_smoothness = 0.3;
        blur_intensity = 0.80;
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
          lockscreen_sysmon_cpu = mkLockscreenSysmon lockLayout.sysmonCpuCy "cpu_usage" "cpu_temp";
          lockscreen_sysmon_gpu = mkLockscreenSysmon lockLayout.sysmonGpuCy "gpu_usage" "gpu_temp";
          lockscreen_sysmon_mem = mkLockscreenSysmon lockLayout.sysmonMemCy "ram_pct" "swap_pct";

          lockscreen_clock = mkLockscreenWidget {
            type = "clock";
            cx = lockLayout.centerCx;
            cy = lockLayout.clockCy;
            box_width = lockLayout.centerW;
            box_height = lockLayout.clockH;
            settings =
              lockscreenCardBg
              // {
                clock_style = "digital";
                format = "{:%I:%M %p}";
                font_family = noctaliaFont;
                center_text = true;
                color = "on_surface";
                background_padding = 20;
              };
          };

          lockscreen_audio_wave = mkLockscreenWidget {
            type = "audio_visualizer";
            cx = lockLayout.centerCx;
            cy = lockLayout.waveCy;
            box_width = lockLayout.centerW;
            box_height = lockLayout.waveH;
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
            box_width = lockLayout.centerW;
            cx = lockLayout.centerCx;
            cy = lockLayout.loginCy;
            placement_height = lockLayout.ph;
            placement_width = lockLayout.pw;
            rotation = 0.0;
            type = "login_box";
            settings = {
              background_color = "surface_container";
              background_opacity = 0.72;
              background_radius =
                if isLaptop
                then 12
                else 14;
              center_password_text = true;
              input_opacity = 0.72;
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
            cx = lockLayout.calCx;
            cy = lockLayout.calCy;
            box_width = lockLayout.calW;
            box_height = lockLayout.calH;
            settings =
              lockscreenCardBg
              // {
                font_family = noctaliaFont;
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

      notification = {
        enable_daemon = true;
        position = "top_right";
        layer = "overlay";
        background_opacity = lib.mkForce 0.76;
        show_app_name = true;
        show_actions = true;
        show_progress_bar = true;
        group_by_app = true;
        keep_dismissed_in_history = true;
        history_retention_hours = 24;
        max_visible = 5;
        border = true;
        border_color = "outline_variant";
        border_width = 1;
        follow_focused_output = true;
        offset_x = 16;
        offset_y = 12;
      };

      osd = {
        enabled = true;
        position = "top_center";
        position_vertical = "top_center";
        orientation = "horizontal";
        background_opacity = lib.mkForce 0.76;
        hide_delay_ms = 1400;
        border = true;
        border_color = "outline_variant";
        border_width = 1;
        follow_focused_output = true;
        offset_x = 16;
        offset_y = 12;
        kinds = {
          volume = true;
          volume_output = true;
          volume_input = true;
          brightness = true;
          wifi = true;
          bluetooth = true;
          power_profile = true;
          caffeine = true;
          nightlight = true;
          dnd = true;
          lock_keys = true;
          keyboard_layout = true;
          media = true;
          media_volume = true;
          privacy = true;
          keyboard_backlight = isLaptop;
          custom = true;
        };
      };

      # Pin official and community plugins via flake.lock, and bundle local custom plugins from the store.
      plugins = {
        auto_update = "none";
        enabled = [
          "noctalia/bongocat"
          "noctalia/notes"
          "noctalia/screen_recorder"
          "noctalia/timer"
          "noctalia/bitwarden"
          "nixdots/keybinds"
          "nicomaure/agy"
          "yuuto/calculator"
          "davinci13/containers"
          "umedbazarov/crashes"
          "thaer99ob/default-apps"
          "yocraft/desktop-launcher"
          "gustav0ar/drive-health"
          "apex077/eyecare"
          "nightwatch75/file-search"
          "tphilippot/git_companion"
          "anddevel/home-drawer"
          "amancode22/global-menu"
          "avivbintangaringga/nix-monitor"
          "knyrps/nix-search"
          "andrewdems/printers"
          "snowballons/todoist-manager"
          "rylos/syncthing"
          "tmelik/system-monitor"
          "davemhammer/tailscale"
          "turja-roy/todoist"
          "nightwatch75/topgrade-wrapper"
          "andrewdems/vpn-manager"
          "3dprogramin/vscode"
          "yocraft/web-launcher"
          "notfinaldev/web-search"
        ];
        source = [
          {
            name = "official";
            kind = "path";
            location = "${inputs.noctalia-plugins}";
            enabled = true;
          }
          {
            name = "local";
            kind = "path";
            location = "${localPlugins}";
            enabled = true;
          }
          {
            name = "community";
            kind = "path";
            location = "${communityPlugins}";
            enabled = true;
          }
        ];
      };

      plugin_settings = {
        "nicomaure/agy" = {
          show_label = false;
          project_dir = "~/Git";
        };
        "nightwatch75/file-search" = {
          content_editor = "nvim";
        };
        "amancode22/global-menu" = {
          show_app_name = true;
          shortcut_menus = true;
          fallback_menus = true;
          highlight_color = "primary";
          highlight_style = "tint";
        };
        "avivbintangaringga/nix-monitor" = {
          branch = "nixos-unstable";
        };
        "andrewdems/printers" = {
          show_when_idle = false;
        };
        "nightwatch75/topgrade-wrapper" = {
          terminal = "kitty";
        };
      };

      shell = {
        time_format = "{:%I:%M %p}";
        date_format = "%b %d, %Y";
        telemetry_enabled = false;
        setup_wizard_enabled = false;
        # Launch launcher/dock/taskbar apps as transient systemd user services under app.slice
        # (native Noctalia systemd-run, not runapp) so restarting noctalia.service never kills open apps.
        launch_apps_as_systemd_services = true;
        settings_show_advanced = true;
        settings_window_translucent = true;
        show_location = true;
        circular_avatar = true;
        polkit_agent = true;
        clipboard_enabled = true;
        clipboard_history_max_entries = 100;
        clipboard_keep_from_closed_apps = false;
        clipboard_auto_paste = "auto";
        animation = {
          enabled = true;
          speed = 1.08;
        };
        launcher = {
          layout = "full";
          default_view = "recent";
          app_grid = true;
          track_usage = true;
          sort_by_usage = true;
          provider_prefix = "/";
          auto_paste = "auto";
          pinned = pinnedApps;
          providers = {
            calculator = {
              prefix = "calc";
              global = true;
            };
            emoji = {
              prefix = "emo";
            };
            session = {
              prefix = "session";
              global = false;
            };
            wallpaper = {
              prefix = "wall";
            };
            windows = {
              prefix = "win";
            };
            # Disambiguate web-launcher and web-search (both default to /web).
            "yocraft/web-launcher:web-launcher" = {
              prefix = "links";
            };
            "notfinaldev/web-search:search" = {
              prefix = "web";
            };
          };
        };
        window_switcher = {
          style = "carousel";
          mru = true;
          show_caption = true;
          show_count = true;
          show_app_icon = true;
          show_all_outputs = true;
          current_workspace_only = false;
        };
        screenshot = {
          save_to_file = true;
          copy_to_clipboard = true;
          delete_clears_clipboard = true;
          freeze_screen = true;
          show_region_dimensions = true;
          annotate = true;
          directory = "/home/ahsan/Pictures/Screenshots";
          format = "png";
        };
        screen_corners = {
          enabled = true;
          size = 24;
        };
        greeter_sync = {
          auto_sync = true;
        };
        panel = {
          transparency_mode = "glass";
          borders = true;
          border_color = "outline_variant";
          border_width = 1.0;
          shadow = true;
          launcher_placement = "floating";
          clipboard_placement = "floating";
          control_center_placement = "attached";
          wallpaper_placement = "attached";
          session_placement = "floating";
          polkit_position = "top_center";
          session_position = "center";
        };
        session.actions = [
          {
            action = "lock";
            countdown_seconds = 0.0;
            enabled = true;
            glyph = "lock";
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

      storage = {
        key_source = "secret-service";
      };

      system.monitor = {
        enabled = true;
        cpu_poll_seconds = 2.0;
        gpu_poll_seconds = 5.0;
        memory_poll_seconds = 2.0;
        network_poll_seconds = 3.0;
        disk_poll_seconds = 10.0;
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
        enabled = true;
        directory = wallpaperDir;
        fill_mode = "crop";
        transition = ["fade"];
        transition_duration = 800;
        edge_smoothness = 0.3;
        transition_on_startup = false;
        sync_transitions = true;
      };

      weather = {
        enabled = true;
        refresh_minutes = 30;
        unit = "celsius";
        effects = true;
      };
    };
  };
}
