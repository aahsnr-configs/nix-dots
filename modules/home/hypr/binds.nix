# Hyprland keyboard shortcuts, mouse bindings, media keys, and one-shot chord submaps.
# Plain-English summary:
# - Uses Super (mainMod) for window navigation, screenshots, scratchpads, and app submaps.
# - Each submap uses `"reset"` so pressing one key runs the action and immediately returns
#   to normal keybindings (preventing getting stuck in a submap).
{
  config,
  lib,
  pkgs,
  ...
}: let
  inherit (import ./vars.nix {inherit lib;}) inline lua bind mainMod terminal browser guiFileManager editor ipc pypr;
  screenshot = lib.getExe (pkgs.writeShellApplication {
    name = "hypr-screenshot";
    runtimeInputs = [pkgs.grim pkgs.slurp pkgs.swappy];
    text = ''
      args=()
      if [[ "$1" == region ]]; then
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
    runtimeInputs = [config.programs.noctalia.package pkgs.bash];
    text = ''
      command=$(noctalia dmenu --prompt "Run command" </dev/null) || exit 0
      [[ -n "$command" ]] || exit 0
      exec bash -lc "$command"
    '';
  });
  bindWith = key: action: options: {_args = [key action (inline (lua options))];};
  exec = command: inline "hl.dsp.exec_cmd(${lua command})";
  callback = body: inline "function() ${body} end";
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
        action = exec browser;
      }
      {
        key = "F";
        action = exec guiFileManager;
      }
      {
        key = "E";
        action = exec editor;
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
        action = exec "${terminal} -e yazi";
      }
      {
        key = "B";
        action = exec "${terminal} -e btop";
      }
      {
        key = "E";
        action = exec "${terminal} -e nvim";
      }
      {
        key = "H";
        action = exec "${terminal} -e herdr";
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
        action = callback ''hl.dispatch(hl.dsp.exec_cmd("noctalia msg session lock")); hl.dispatch(hl.dsp.submap("reset"))'';
      }
      {
        key = "X";
        action = callback ''hl.dispatch(hl.dsp.exec_cmd("noctalia msg session lock-and-suspend")); hl.dispatch(hl.dsp.submap("reset"))'';
      }
      {
        key = "catchall";
        action = inline "hl.dsp.submap(\"reset\")";
      }
    ])
  ];
in {
  wayland.windowManager.hyprland.settings.bind =
    [
      (bind "${mainMod} + D" (exec "${ipc} panel-toggle launcher"))
      (bind "${mainMod} + X" (exec "${ipc} panel-toggle session"))
      (bind "${mainMod} + Return" (exec terminal))
      (bind "${mainMod} + Q" (inline "hl.dsp.window.close()"))
      (bind "${mainMod} + Space" (inline "hl.dsp.window.float({ action = \"toggle\" })"))
      (bind "${mainMod} + SHIFT + Space" (inline "hl.dsp.window.fullscreen({ mode = \"maximized\", action = \"toggle\" })"))
      (bind "${mainMod} + S" (inline "hl.dsp.workspace.toggle_special(\"\")"))
      (bind "${mainMod} + SHIFT + R" (exec "hyprctl reload"))
      (bind "ALT + Print" (exec "${screenshot} region"))
      (bind "CTRL + Print" (exec "${screenshot} fullscreen"))
      (bind "${mainMod} + SHIFT + S" (exec "${screenshot} region"))
      (bind "${mainMod} + SHIFT + Return" (exec "${pypr} toggle term"))
      (bind "${mainMod} + CTRL + B" (exec "${pypr} expose"))
      (bind "${mainMod} + Z" (exec "${pypr} zoom ++0.5"))
      (bind "${mainMod} + SHIFT + Z" (exec "${pypr} zoom"))
      (bind "${mainMod} + BackSpace" (inline "hl.dsp.window.pseudo({ action = \"toggle\" })"))
      (bind "${mainMod} + slash" (callback ''local ws = hl.get_active_special_workspace() or hl.get_active_workspace(); if ws and ws.tiled_layout == "dwindle" then hl.dispatch(hl.dsp.layout("togglesplit")) end''))
      (bind "${mainMod} + C" (inline "hl.dsp.layout(\"consume_or_expel\")"))
      (bind "${mainMod} + SHIFT + C" (inline "hl.dsp.layout(\"center\")"))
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
      (bindWith "${mainMod} + mouse:272" (inline "hl.dsp.window.drag()") {mouse = true;})
      (bindWith "${mainMod} + mouse:273" (inline "hl.dsp.window.resize()") {mouse = true;})
      (bind "${mainMod} + minus" (inline "hl.dsp.window.move({ workspace = \"special:minimized\" })"))
      (bind "${mainMod} + equal" (inline "hl.dsp.workspace.toggle_special(\"minimized\")"))
      (bind "${mainMod} + ALT + S" (inline "hl.dsp.window.move({ workspace = \"special:special\" })"))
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
      # Only disable the laptop screen when closing the lid if an external monitor is attached.
      (bindWith "switch:on:Lid Switch" (callback ''if #hl.get_monitors() > 1 then hl.monitor({output = "eDP-1", disabled = true}) end'') {locked = true;})
      (bindWith "switch:off:Lid Switch" (callback ''hl.monitor({output = "eDP-1", mode = "2560x1440", position = "0x0", scale = "auto", disabled = false})'') {locked = true;})
    ]
    ++ map (submap: submap.bind) submaps;

  wayland.windowManager.hyprland.settings.define_submap = map (submap: submap.definition) submaps;
}
