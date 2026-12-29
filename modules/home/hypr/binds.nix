# Hyprland keyboard shortcuts, mouse bindings, media keys, and one-shot chord submaps.
# Plain-English summary:
# - Uses Super (mainMod) for window navigation, screenshots, scratchpads, and app submaps.
# - Each submap uses `"reset"` so pressing one key runs the action and immediately returns
#   to normal keybindings (preventing getting stuck in a submap).
{
  config,
  lib,
  pkgs,
  osConfig ? null,
  ...
}: let
  isZephyrus = osConfig != null && (osConfig.networking.hostName or "") == "zephyrus";
  inherit (import ./vars.nix {inherit lib;}) inline lua bind mainMod terminal browser guiFileManager editor ipc pypr;
  screenshot = lib.getExe (pkgs.writeShellApplication {
    name = "hypr-screenshot";
    runtimeInputs = [pkgs.grim pkgs.slurp pkgs.swappy];
    text = ''
      args=()
      if [[ "''${1:-}" == region ]]; then
        if geometry=$(slurp); then
          [[ -n "$geometry" ]] || exit 1
          args=(-g "$geometry")
        else
          status=$?
          [[ "$status" == 1 ]] && exit 0
          exit "$status"
        fi
      fi
      grim "''${args[@]}" - | swappy -f -
    '';
  });
  commandLauncher = lib.getExe (pkgs.writeShellApplication {
    name = "hypr-command-launcher";
    runtimeInputs = [config.programs.noctalia.package pkgs.bash pkgs.runapp];
    text = ''
      command=$(noctalia dmenu --prompt "Run command" </dev/null) || exit 0
      [[ -n "$command" ]] || exit 0
      exec runapp --slice=app.slice -- bash -lc "$command"
    '';
  });
  # Uses system `hyprctl` from the active Hyprland session PATH to avoid pulling Hyprland into this wrapper closure.
  fuzzyJumpHelper = lib.getExe (pkgs.writeShellApplication {
    name = "hypr-papyrus-jump";
    runtimeInputs = [config.programs.noctalia.package pkgs.jq];
    text = ''
      clients=$(hyprctl -j clients 2>/dev/null) || exit 0
      entries=$(printf '%s' "$clients" | jq -r '
        def clean: tostring | gsub("[\r\n\t]+"; " ");
        .[] | select(.mapped == true)
        | "[\(.workspace.name | clean)] \(.class | clean) — \(.title | clean)\t\(.address)"
      ')
      [[ -n "$entries" ]] || exit 0
      choice=$(printf '%s\n' "$entries" | noctalia dmenu --prompt "Jump window") || exit 0
      [[ -n "$choice" ]] || exit 0
      addr=''${choice##*$'\t'}
      [[ "$addr" =~ ^0x[0-9a-fA-F]+$ ]] || exit 0
      hyprctl eval "hl.dispatch(hl.dsp.focus({ window = \"address:$addr\" }))" >/dev/null 2>&1 || true
    '';
  });
  bindWith = key: action: options: {_args = [key action (inline (lua options))];};
  exec = command: inline "hl.dsp.exec_cmd(${lua command})";
  # Launch Hyprland-bound apps in isolated transient systemd units under built-in `app.slice`
  # (no UWSM `app-graphical.slice` needed); Noctalia dock/launcher use native Noctalia systemd launching.
  runApp = command: exec "${lib.getExe pkgs.runapp} --slice=app.slice -- ${command}";
  callback = body: inline "function() ${body} end";
  papyrusCmd = cmd: callback ''local ws = hl.get_active_special_workspace() or hl.get_active_workspace(); if ws and (ws.tiled_layout == "papyrus" or ws.tiled_layout == "papyrus-tree") then hl.dispatch(hl.dsp.layout(${lua cmd})) end'';
  papyrusScrollCmd = cmd: callback ''local ws = hl.get_active_special_workspace() or hl.get_active_workspace(); if ws and ws.tiled_layout == "papyrus" then hl.dispatch(hl.dsp.layout(${lua cmd})) end'';
  papyrusPlugin = fn: args: callback ''if hl.plugin and hl.plugin.papyrus and hl.plugin.papyrus.${fn} then hl.plugin.papyrus.${fn}(${args}) end'';
  toggleWorkspaceLayout = callback ''local sp = hl.get_active_special_workspace(); if sp then return end; local ws = hl.get_active_workspace(); if not ws or ws.id == nil or ws.special then return end; local nxt = (ws.tiled_layout == "papyrus") and "papyrus-tree" or ((ws.tiled_layout == "papyrus-tree") and "leftscroll" or "papyrus"); hl.workspace_rule({ workspace = tostring(ws.id), layout = nxt }); if hl.notification and hl.notification.create then hl.notification.create({ text = "Workspace " .. tostring(ws.id) .. " -> " .. nxt, timeout = 1500, icon = "info" }) end'';
  nav = action: direction: inline "function() unified_dispatch.dispatch(${lua action}, ${lua direction}) end";
  submap = key: name: entries: {
    bind = bind "${mainMod} + ${key}" (inline "hl.dsp.submap(${lua name})");
    definition = {
      _args = [
        name
        "reset"
        (inline "function() ${lib.concatStringsSep " " (map (entry: "hl.bind(${lua entry.key}, ${lua entry.action}, ${lua (entry.options or {})})") entries)} end")
      ];
    };
  };
  submaps = [
    (submap "P" "scratchpads" [
      {
        key = "escape";
        action = inline "hl.dsp.submap(\"reset\")";
      }
      {
        key = "T";
        action = exec "${pypr} toggle term";
      }
      {
        key = "N";
        action = exec "${pypr} toggle tuifm";
      }
      {
        key = "Y";
        action = exec "${pypr} toggle yazi";
      }
      {
        key = "catchall";
        action = inline "hl.dsp.submap(\"reset\")";
      }
    ])
    (submap "G" "guiapps" [
      {
        key = "escape";
        action = inline "hl.dsp.submap(\"reset\")";
      }
      {
        key = "B";
        action = runApp browser;
      }
      {
        key = "F";
        action = runApp guiFileManager;
      }
      {
        key = "E";
        action = runApp editor;
      }
      {
        key = "catchall";
        action = inline "hl.dsp.submap(\"reset\")";
      }
    ])
    (submap "T" "tuiapps" [
      {
        key = "escape";
        action = inline "hl.dsp.submap(\"reset\")";
      }
      {
        key = "Y";
        action = runApp "${terminal} -e yazi";
      }
      {
        key = "B";
        action = runApp "${terminal} -e btop";
      }
      {
        key = "E";
        action = runApp "${terminal} -e nvim";
      }
      {
        key = "H";
        action = runApp "${terminal} -e herdr";
      }
      {
        key = "catchall";
        action = inline "hl.dsp.submap(\"reset\")";
      }
    ])
    (submap "SHIFT + L" "noctalia_launchers" [
      {
        key = "escape";
        action = inline "hl.dsp.submap(\"reset\")";
      }
      {
        key = "V";
        action = exec "${ipc} panel-toggle clipboard";
      }
      {
        key = "W";
        action = exec "${ipc} panel-toggle launcher /win";
      }
      {
        key = "period";
        action = exec commandLauncher;
      }
      {
        key = "SHIFT + period";
        action = exec "${ipc} panel-toggle launcher /emo";
      }
      {
        key = "catchall";
        action = inline "hl.dsp.submap(\"reset\")";
      }
    ])
    (submap "N" "noctalia_core" [
      {
        key = "escape";
        action = inline "hl.dsp.submap(\"reset\")";
      }
      {
        key = "C";
        action = exec "${ipc} panel-toggle control-center";
      }
      {
        key = "comma";
        action = exec "${ipc} settings-toggle";
      }
      {
        key = "A";
        action = exec "${ipc} panel-toggle control-center calendar";
      }
      {
        key = "I";
        action = exec "${ipc} panel-toggle control-center system";
      }
      {
        key = "P";
        action = exec "${ipc} panel-toggle launcher '/pan notes'";
      }
      {
        key = "catchall";
        action = inline "hl.dsp.submap(\"reset\")";
      }
    ])
    (submap "M" "noctalia_misc" [
      {
        key = "escape";
        action = inline "hl.dsp.submap(\"reset\")";
      }
      {
        key = "I";
        action = exec "${ipc} caffeine-toggle";
      }
      {
        key = "W";
        action = exec "${ipc} wifi-toggle";
      }
      {
        key = "B";
        action = exec "${ipc} bluetooth-toggle";
      }
      {
        key = "N";
        action = exec "${ipc} nightlight-toggle";
      }
      {
        key = "P";
        action = exec "${ipc} power-cycle";
      }
      {
        key = "K";
        action = exec "noctalia msg session lock";
      }
      {
        key = "X";
        action = exec "noctalia msg session lock-and-suspend";
      }
      {
        key = "catchall";
        action = inline "hl.dsp.submap(\"reset\")";
      }
    ])
    (submap "W" "papyrus_layout" [
      {
        key = "escape";
        action = inline "hl.dsp.submap(\"reset\")";
      }
      {
        key = "V";
        action = papyrusScrollCmd "fit visible";
      }
      {
        key = "SHIFT + V";
        action = papyrusScrollCmd "fit_v visible";
      }
      {
        key = "E";
        action = papyrusCmd "fit visible equal";
      }
      {
        key = "SHIFT + E";
        action = papyrusCmd "fit_v all equal";
      }
      {
        key = "A";
        action = papyrusCmd "fit all";
      }
      {
        key = "SHIFT + A";
        action = papyrusCmd "fit_v all";
      }
      {
        key = "X";
        action = papyrusScrollCmd "fit expand";
      }
      {
        key = "SHIFT + X";
        action = papyrusScrollCmd "fit_v expand";
      }
      {
        key = "R";
        action = papyrusScrollCmd "fit restore";
      }
      {
        key = "SHIFT + R";
        action = papyrusScrollCmd "fit_v restore";
      }
      {
        key = "H";
        action = papyrusScrollCmd "align beginning";
      }
      {
        key = "C";
        action = papyrusScrollCmd "align center";
      }
      {
        key = "SHIFT + C";
        action = papyrusScrollCmd "align_v center";
      }
      {
        key = "L";
        action = papyrusScrollCmd "align end";
      }
      {
        key = "K";
        action = papyrusScrollCmd "align_v beginning";
      }
      {
        key = "J";
        action = papyrusScrollCmd "align_v end";
      }
      {
        key = "D";
        action = papyrusScrollCmd "set_mode toggle";
      }
      {
        key = "Z";
        action = papyrusPlugin "scale" ''"reset"'';
      }
      {
        key = "SHIFT + Z";
        action = papyrusPlugin "scale_content" ''"reset"'';
      }
      {
        key = "M";
        action = callback ''local ws = hl.get_active_special_workspace() or hl.get_active_workspace(); if not ws then return end; if ws.tiled_layout == "papyrus" then hl.dispatch(hl.dsp.layout("toggle_size this 1.0 1.0")) elseif ws.tiled_layout == "papyrus-tree" then hl.dispatch(hl.dsp.window.fullscreen({ mode = "maximized", action = "toggle" })) end'';
      }
      {
        key = "0";
        action = papyrusScrollCmd "align reset";
      }
      {
        key = "P";
        action = papyrusScrollCmd "pin toggle";
      }
      {
        key = "SHIFT + P";
        action = papyrusScrollCmd "pin end";
      }
      {
        key = "U";
        action = papyrusScrollCmd "pin off";
      }
      {
        key = "T";
        action = papyrusCmd "transpose";
      }
      {
        key = "I";
        action = papyrusScrollCmd "inhibit_scroll";
      }
      {
        key = "O";
        action = papyrusScrollCmd "promote";
      }
      {
        key = "S";
        action = papyrusPlugin "space" ''"save", "1"'';
      }
      {
        key = "G";
        action = papyrusPlugin "space" ''"restore", "1"'';
      }
      {
        key = "W";
        action = toggleWorkspaceLayout;
      }
      {
        key = "catchall";
        action = inline "hl.dsp.submap(\"reset\")";
      }
    ])
    (submap "B" "papyrus_bookmarks" [
      {
        key = "escape";
        action = inline "hl.dsp.submap(\"reset\")";
      }
      {
        key = "M";
        action = papyrusPlugin "trailmark" ''"toggle"'';
      }
      {
        key = "N";
        action = papyrusPlugin "trailmark" ''"next"'';
      }
      {
        key = "P";
        action = papyrusPlugin "trailmark" ''"prev"'';
      }
      {
        key = "T";
        action = papyrusPlugin "trail" ''"new"'';
      }
      {
        key = "bracketright";
        action = papyrusPlugin "trail" ''"next"'';
      }
      {
        key = "bracketleft";
        action = papyrusPlugin "trail" ''"prev"'';
      }
      {
        key = "D";
        action = papyrusPlugin "trail" ''"delete"'';
      }
      {
        key = "S";
        action = papyrusPlugin "selection" ''"toggle"'';
      }
      {
        key = "SHIFT + S";
        action = papyrusPlugin "selection" ''"workspace"'';
      }
      {
        key = "V";
        action = papyrusPlugin "selection" ''"move"'';
      }
      {
        key = "X";
        action = papyrusPlugin "selection" ''"reset"'';
      }
      {
        key = "R";
        action = papyrusPlugin "focus_ring" ''"prev"'';
      }
      {
        key = "SHIFT + R";
        action = papyrusPlugin "focus_ring" ''"next"'';
      }
      {
        key = "J";
        action = papyrusPlugin "jump" ''"trailmark"'';
      }
      {
        key = "W";
        action = papyrusPlugin "jump" ''"workspaces"'';
      }
      {
        key = "F";
        action = papyrusPlugin "jump" ''"floating"'';
      }
      {
        key = "A";
        action = exec fuzzyJumpHelper;
      }
      {
        key = "catchall";
        action = inline "hl.dsp.submap(\"reset\")";
      }
    ])
    (submap "H" "papyrus_groups" (
      [
        {
          key = "escape";
          action = inline "hl.dsp.submap(\"reset\")";
        }
        {
          key = "T";
          action = papyrusPlugin "make_group" ''"tab"'';
        }
        {
          key = "SHIFT + T";
          action = papyrusPlugin "change_group" ''"toggletab"'';
        }
        {
          key = "H";
          action = papyrusPlugin "make_group" ''"h", { toggle = true }'';
        }
        {
          key = "V";
          action = papyrusPlugin "make_group" ''"v", { toggle = true }'';
        }
        {
          key = "O";
          action = papyrusPlugin "make_group" ''"opposite", { toggle = true }'';
        }
        {
          key = "U";
          action = papyrusPlugin "change_group" ''"untab"'';
        }
        {
          key = "S";
          action = papyrusPlugin "change_group" ''"opposite"'';
        }
        {
          key = "L";
          action = papyrusPlugin "lock_tab" ''"toggle"'';
        }
        {
          key = "E";
          action = papyrusPlugin "set_ephemeral" ''"toggle"'';
        }
        {
          key = "Q";
          action = papyrusPlugin "equalize" ''"group"'';
        }
        {
          key = "SHIFT + Q";
          action = papyrusPlugin "equalize" ''"workspace"'';
        }
        {
          key = "X";
          action = papyrusPlugin "expand" ''"expand"'';
        }
        {
          key = "SHIFT + X";
          action = papyrusPlugin "expand" ''"shrink"'';
        }
        {
          key = "0";
          action = papyrusPlugin "expand" ''"base"'';
        }
        {
          key = "K";
          action = papyrusPlugin "kill_active" "";
        }
        {
          key = "F";
          action = papyrusPlugin "toggle_focus_layer" "";
        }
        {
          key = "W";
          action = papyrusPlugin "warp_cursor" "";
        }
        {
          key = "A";
          action = papyrusPlugin "change_focus" ''"top"'';
        }
        {
          key = "B";
          action = papyrusPlugin "change_focus" ''"bottom"'';
        }
        {
          key = "Tab";
          action = papyrusPlugin "change_focus" ''"tab"'';
        }
        {
          key = "SHIFT + Tab";
          action = papyrusPlugin "change_focus" ''"tabnode"'';
        }
        {
          key = "J";
          action = papyrusPlugin "jump" ''"tabs"'';
        }
      ]
      ++ (map (n: {
        key = toString n;
        action = papyrusPlugin "focus_tab" ''{ index = ${toString n} }'';
      }) (lib.range 1 9))
      ++ [
        {
          key = "catchall";
          action = inline "hl.dsp.submap(\"reset\")";
        }
      ]
    ))
  ];
in {
  wayland.windowManager.hyprland.settings.bind =
    [
      (bind "${mainMod} + D" (exec "${ipc} panel-toggle launcher"))
      (bind "${mainMod} + X" (exec "${ipc} panel-toggle session"))
      (bind "${mainMod} + Return" (runApp terminal))
      (bind "${mainMod} + Q" (inline "hl.dsp.window.close()"))
      (bind "${mainMod} + Space" (inline "hl.dsp.window.float({ action = \"toggle\" })"))
      (bind "${mainMod} + SHIFT + Space" (inline "hl.dsp.window.fullscreen({ mode = \"maximized\", action = \"toggle\" })"))
      (bind "${mainMod} + S" (inline "hl.dsp.workspace.toggle_special(\"special\")"))
      (bind "${mainMod} + SHIFT + R" (inline "hl.dsp.reload_config()"))
      (bind "ALT + Print" (exec "${screenshot} region"))
      (bind "CTRL + Print" (exec "${screenshot} fullscreen"))
      (bind "${mainMod} + SHIFT + S" (exec "${screenshot} region"))
      (bind "${mainMod} + SHIFT + Return" (exec "${pypr} toggle term"))
      (bind "${mainMod} + CTRL + B" (exec "${pypr} expose"))
      (bind "${mainMod} + Z" (exec "${pypr} zoom ++0.5"))
      (bind "${mainMod} + SHIFT + Z" (exec "${pypr} zoom"))
      (bind "${mainMod} + BackSpace" (inline "hl.dsp.window.pseudo({ action = \"toggle\" })"))
      (bind "${mainMod} + slash" (callback ''local ws = hl.get_active_special_workspace() or hl.get_active_workspace(); if ws and ws.tiled_layout == "dwindle" then hl.dispatch(hl.dsp.layout("togglesplit")) end''))
      (bind "${mainMod} + C" (callback ''local ws = hl.get_active_special_workspace() or hl.get_active_workspace(); local l = ws and ws.tiled_layout; if l == "papyrus" or l == "leftscroll" or l == "scrolling" then hl.dispatch(hl.dsp.layout("consume_or_expel")) end''))
      (bind "${mainMod} + SHIFT + C" (callback ''local ws = hl.get_active_special_workspace() or hl.get_active_workspace(); local l = ws and ws.tiled_layout; if l == "papyrus" then hl.dispatch(hl.dsp.layout("align cycle")) elseif l == "leftscroll" or l == "scrolling" then hl.dispatch(hl.dsp.layout("center")) end''))
      (bind "${mainMod} + R" (callback ''local ws = hl.get_active_special_workspace() or hl.get_active_workspace(); local l = ws and ws.tiled_layout; if l == "papyrus" then hl.dispatch(hl.dsp.layout("cycle_size h next")) elseif l == "scrolling" then hl.dispatch(hl.dsp.layout("colresize +conf")) elseif l == "leftscroll" then hl.dispatch(hl.dsp.layout("resize +conf")) end''))
      (bind "${mainMod} + ALT + R" (callback ''local ws = hl.get_active_special_workspace() or hl.get_active_workspace(); local l = ws and ws.tiled_layout; if l == "papyrus" then hl.dispatch(hl.dsp.layout("cycle_size v next")) elseif l == "scrolling" then hl.dispatch(hl.dsp.layout("colresize -conf")) elseif l == "leftscroll" then hl.dispatch(hl.dsp.layout("resize -conf")) end''))
      (bind "${mainMod} + F" (callback ''local ws = hl.get_active_special_workspace() or hl.get_active_workspace(); if ws and ws.tiled_layout == "papyrus" then hl.dispatch(hl.dsp.layout("fit active")) else hl.dispatch(hl.dsp.window.fullscreen({ mode = "maximized", action = "toggle" })) end''))
      (bind "${mainMod} + SHIFT + F" (inline "hl.dsp.window.fullscreen({ mode = \"fullscreen\", action = \"toggle\" })"))
      (bind "${mainMod} + V" (papyrusCmd "transpose"))
      (bind "${mainMod} + I" (papyrusScrollCmd "set_mode toggle"))
      (bind "${mainMod} + J" (callback ''if hl.plugin and hl.plugin.papyrus and hl.plugin.papyrus.jump then hl.plugin.papyrus.jump("windows") else hl.dispatch(hl.dsp.exec_cmd(${lua fuzzyJumpHelper})) end''))
      (bind "${mainMod} + Tab" (callback ''if not hl.get_active_special_workspace() then local ws = hl.get_active_workspace(); if ws and (ws.tiled_layout == "papyrus" or ws.tiled_layout == "papyrus-tree" or ws.tiled_layout == "leftscroll") and hl.plugin and hl.plugin.papyrus and hl.plugin.papyrus.overview then hl.plugin.papyrus.overview("toggle"); return end end; hl.dispatch(hl.dsp.exec_cmd("${pypr} expose"))''))
      (bind "${mainMod} + SHIFT + Tab" (papyrusPlugin "overview_workspaces" ''"toggle"''))
      (bind "${mainMod} + comma" (callback ''local ws = hl.get_active_special_workspace() or hl.get_active_workspace(); local l = ws and ws.tiled_layout; if l == "papyrus" then hl.dispatch(hl.dsp.layout("admit prev")) elseif l == "leftscroll" or l == "scrolling" then hl.dispatch(hl.dsp.layout("consume")) end''))
      (bind "${mainMod} + period" (callback ''local ws = hl.get_active_special_workspace() or hl.get_active_workspace(); local l = ws and ws.tiled_layout; if l == "papyrus" or l == "leftscroll" or l == "scrolling" then hl.dispatch(hl.dsp.layout("expel")) end''))
      (bind "${mainMod} + SHIFT + comma" (callback ''if hl.get_active_special_workspace() then return end; local ws = hl.get_active_workspace(); if ws and (ws.tiled_layout == "papyrus" or ws.tiled_layout == "papyrus-tree" or ws.tiled_layout == "leftscroll") and hl.plugin and hl.plugin.papyrus and hl.plugin.papyrus.scale then hl.plugin.papyrus.scale("incr", -0.05) end''))
      (bind "${mainMod} + SHIFT + period" (callback ''if hl.get_active_special_workspace() then return end; local ws = hl.get_active_workspace(); if ws and (ws.tiled_layout == "papyrus" or ws.tiled_layout == "papyrus-tree" or ws.tiled_layout == "leftscroll") and hl.plugin and hl.plugin.papyrus and hl.plugin.papyrus.scale then hl.plugin.papyrus.scale("incr", 0.05) end''))
      (bind "${mainMod} + ALT + minus" (papyrusPlugin "scale_content" ''"incr", -0.05''))
      (bind "${mainMod} + ALT + equal" (papyrusPlugin "scale_content" ''"incr", 0.05''))
      (bind "${mainMod} + ALT + 0" (papyrusPlugin "scale_content" ''"reset"''))
      (bind "${mainMod} + ALT + T" (papyrusPlugin "change_group" ''"toggletab"''))
      (bind "${mainMod} + ALT + bracketleft" (papyrusPlugin "focus_tab" ''{ direction = "l", mouse = "prioritize_hovered", wrap = true }''))
      (bind "${mainMod} + ALT + bracketright" (papyrusPlugin "focus_tab" ''{ direction = "r", mouse = "prioritize_hovered", wrap = true }''))
      (bind "${mainMod} + ALT + up" (papyrusPlugin "change_focus" ''"raise"''))
      (bind "${mainMod} + ALT + down" (papyrusPlugin "change_focus" ''"lower"''))
      (bind "${mainMod} + ALT + L" (papyrusPlugin "lock_tab" ''"toggle"''))
      (bind "${mainMod} + ALT + Q" (papyrusPlugin "kill_active" ""))
      (bind "${mainMod} + ALT + Space" (papyrusPlugin "toggle_focus_layer" ""))
      (bind "${mainMod} + ALT + left" (callback ''local ws = hl.get_active_special_workspace() or hl.get_active_workspace(); if not ws then return end; if ws.tiled_layout == "papyrus" then hl.dispatch(hl.dsp.layout("move l nomode")) elseif ws.tiled_layout == "papyrus-tree" then hl.dispatch(hl.dsp.layout("move l once")) end''))
      (bind "${mainMod} + ALT + right" (callback ''local ws = hl.get_active_special_workspace() or hl.get_active_workspace(); if not ws then return end; if ws.tiled_layout == "papyrus" then hl.dispatch(hl.dsp.layout("move r nomode")) elseif ws.tiled_layout == "papyrus-tree" then hl.dispatch(hl.dsp.layout("move r once")) end''))
      (bind "${mainMod} + left" (nav "focus" "l"))
      (bind "${mainMod} + right" (nav "focus" "r"))
      (bind "${mainMod} + up" (nav "focus" "u"))
      (bind "${mainMod} + down" (nav "focus" "d"))
      (bind "${mainMod} + SHIFT + left" (nav "movewin" "l"))
      (bind "${mainMod} + SHIFT + right" (nav "movewin" "r"))
      (bind "${mainMod} + SHIFT + up" (nav "movewin" "u"))
      (bind "${mainMod} + SHIFT + down" (nav "movewin" "d"))
      (bindWith "${mainMod} + CTRL + left" (nav "resize" "l") {repeating = true;})
      (bindWith "${mainMod} + CTRL + right" (nav "resize" "r") {repeating = true;})
      (bindWith "${mainMod} + CTRL + up" (nav "resize" "u") {repeating = true;})
      (bindWith "${mainMod} + CTRL + down" (nav "resize" "d") {repeating = true;})
      (bind "${mainMod} + mouse_down" (inline "hl.dsp.focus({ workspace = \"e+1\" })"))
      (bind "${mainMod} + mouse_up" (inline "hl.dsp.focus({ workspace = \"e-1\" })"))
      (bind "${mainMod} + SHIFT + mouse_down" (callback ''if hl.get_active_special_workspace() then return end; local ws = hl.get_active_workspace(); if ws and (ws.tiled_layout == "papyrus" or ws.tiled_layout == "papyrus-tree") and hl.plugin and hl.plugin.papyrus and hl.plugin.papyrus.scale then hl.plugin.papyrus.scale("incr", -0.05) end''))
      (bind "${mainMod} + SHIFT + mouse_up" (callback ''if hl.get_active_special_workspace() then return end; local ws = hl.get_active_workspace(); if ws and (ws.tiled_layout == "papyrus" or ws.tiled_layout == "papyrus-tree") and hl.plugin and hl.plugin.papyrus and hl.plugin.papyrus.scale then hl.plugin.papyrus.scale("incr", 0.05) end''))
      (bindWith "${mainMod} + mouse:272" (inline "hl.dsp.window.drag()") {mouse = true;})
      (bindWith "${mainMod} + mouse:273" (inline "hl.dsp.window.resize()") {mouse = true;})
      (bind "${mainMod} + minus" (inline "hl.dsp.window.move({ workspace = \"special:minimized\", follow = false })"))
      (bind "${mainMod} + equal" (inline "hl.dsp.workspace.toggle_special(\"minimized\")"))
      (bind "${mainMod} + ALT + S" (inline "hl.dsp.window.move({ workspace = \"special:special\", follow = false })"))
      (bindWith "XF86AudioRaiseVolume" (exec "${ipc} volume-up") {
        repeating = true;
        locked = true;
      })
      (bindWith "XF86AudioLowerVolume" (exec "${ipc} volume-down") {
        repeating = true;
        locked = true;
      })
      (bindWith "XF86AudioMute" (exec "${ipc} volume-mute") {locked = true;})
      (bindWith "XF86AudioMicMute" (exec "${ipc} mic-mute") {locked = true;})
      (bindWith "XF86MonBrightnessUp" (exec "${ipc} brightness-up") {
        repeating = true;
        locked = true;
      })
      (bindWith "XF86MonBrightnessDown" (exec "${ipc} brightness-down") {
        repeating = true;
        locked = true;
      })
    ]
    ++ lib.optionals isZephyrus [
      # Only disable the laptop screen when closing the lid if an external monitor is attached.
      (bindWith "switch:on:Lid Switch" (callback ''if #hl.get_monitors() > 1 then hl.monitor({output = "eDP-1", disabled = true}) end'') {locked = true;})
      (bindWith "switch:off:Lid Switch" (callback ''hl.monitor({output = "eDP-1", mode = "2560x1440", position = "0x0", scale = "auto", disabled = false})'') {locked = true;})
    ]
    ++ map (submap: submap.bind) submaps;

  wayland.windowManager.hyprland.settings.define_submap = map (submap: submap.definition) submaps;
}
