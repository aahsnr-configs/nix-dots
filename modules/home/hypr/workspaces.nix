# Hyprland workspace layout assignments (1-3 papyrus, 4-6 papyrus-tree, 7-8 master, 9 monocle, 10 leftscroll) and navigation bindings.
# Plain-English summary:
# - `Super+1..9` and `Super+0` (WS 10) jump to a workspace; `Super+Shift+1..9/0` move the focused window there.
# - `Super+[` / `Super+]` and `Ctrl+Alt+Up/Down` step through occupied workspaces (opening a fresh empty one at the end).
{lib, ...}: let
  inherit (import ./vars.nix {inherit lib;}) inline lua bind mainMod;
  workspaceNavigation = inline ''
    (function()
      local function target(dir)
        if dir < 0 then return "e-1" end
        local active = hl.get_active_workspace()
        if not active or not active.id then return "e+1" end
        local last = active.id
        for _, ws in ipairs(hl.get_workspaces()) do
          if ws.id and not ws.special and ws.id > last then last = ws.id end
        end
        return last == active.id and active.windows > 0 and "empty" or "e+1"
      end
      return {
        go = function(dir) return function() hl.dispatch(hl.dsp.focus({ workspace = target(dir) })) end end,
        send = function(dir) return function() hl.dispatch(hl.dsp.window.move({ workspace = target(dir) })) end end,
      }
    end)()
  '';
  workspaceLayouts = {
    "1" = "papyrus";
    "2" = "papyrus";
    "3" = "papyrus";
    "4" = "papyrus-tree";
    "5" = "papyrus-tree";
    "6" = "papyrus-tree";
    "7" = "master";
    "8" = "master";
    "9" = "monocle";
    "10" = "lua:leftscroll";
  };
  workspaceBindings =
    (lib.concatMap
      (n: [
        (bind "${mainMod} + ${toString n}" (inline "hl.dsp.focus({ workspace = ${lua (toString n)} })"))
        (bind "${mainMod} + SHIFT + ${toString n}" (inline "hl.dsp.window.move({ workspace = ${lua (toString n)} })"))
      ])
      (lib.range 1 9))
    ++ [
      (bind "${mainMod} + 0" (inline ''hl.dsp.focus({ workspace = "10" })''))
      (bind "${mainMod} + SHIFT + 0" (inline ''hl.dsp.window.move({ workspace = "10" })''))
    ];
in {
  wayland.windowManager.hyprland.settings = {
    workspace_rule =
      (lib.mapAttrsToList (workspace: layout: {
          inherit workspace layout;
        })
        workspaceLayouts)
      ++ [
        {
          workspace = "special:exposed";
          gaps_out = 60;
          gaps_in = 30;
          border_size = 5;
          no_border = false;
          no_shadow = true;
        }
      ];

    workspace_navigation._var = workspaceNavigation;
    bind =
      workspaceBindings
      ++ [
        (bind "CTRL + ALT + up" (inline "workspace_navigation.go(-1)"))
        (bind "CTRL + ALT + down" (inline "workspace_navigation.go(1)"))
        (bind "${mainMod} + Prior" (inline "workspace_navigation.go(-1)"))
        (bind "${mainMod} + Next" (inline "workspace_navigation.go(1)"))
        (bind "${mainMod} + bracketleft" (inline "workspace_navigation.go(-1)"))
        (bind "${mainMod} + bracketright" (inline "workspace_navigation.go(1)"))
        (bind "CTRL + ALT + SHIFT + up" (inline "workspace_navigation.send(-1)"))
        (bind "CTRL + ALT + SHIFT + down" (inline "workspace_navigation.send(1)"))
        (bind "${mainMod} + SHIFT + Prior" (inline "workspace_navigation.send(-1)"))
        (bind "${mainMod} + SHIFT + Next" (inline "workspace_navigation.send(1)"))
      ];
  };
}
