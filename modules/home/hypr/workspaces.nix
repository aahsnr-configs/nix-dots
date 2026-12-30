# Hyprland persistent workspace definitions (6 workspaces, all defaulting to `papyrus` with abstract icons)
# and workspace navigation bindings.
# Plain-English summary:
# - `Super+1..6` jump to a persistent workspace; `Super+Shift+1..6` move the focused window there.
# - `Super+[` / `Super+]` and `Ctrl+Alt+Up/Down` cycle smoothly across the 6 persistent workspaces.
{lib, ...}: let
  inherit (import ./vars.nix {inherit lib;}) inline lua bind mainMod workspaceLayouts workspaceIcons;
  workspaceIds = lib.range 1 6;
  workspaceNavigation = inline ''
    (function()
      local MAX_WS = 6
      local function target(dir)
        local active = hl.get_active_workspace()
        if not active or not active.id or active.special then
          return dir < 0 and "1" or "2"
        end
        local next_id = active.id + (dir < 0 and -1 or 1)
        if next_id < 1 then next_id = MAX_WS end
        if next_id > MAX_WS then next_id = 1 end
        return tostring(next_id)
      end
      return {
        go = function(dir) return function() hl.dispatch(hl.dsp.focus({ workspace = target(dir) })) end end,
        send = function(dir) return function() hl.dispatch(hl.dsp.window.move({ workspace = target(dir) })) end end,
      }
    end)()
  '';
  workspaceBindings =
    lib.concatMap
    (n: [
      (bind "${mainMod} + ${toString n}" (inline "hl.dsp.focus({ workspace = ${lua (toString n)} })"))
      (bind "${mainMod} + SHIFT + ${toString n}" (inline "hl.dsp.window.move({ workspace = ${lua (toString n)} })"))
    ])
    workspaceIds;
in {
  wayland.windowManager.hyprland.settings = {
    workspace_rule =
      (map (n: let
          id = toString n;
        in {
          workspace = id;
          layout = workspaceLayouts.${id};
          persistent = true;
          default_name = "${id}:${workspaceIcons.${id}}";
        })
        workspaceIds)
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
        (bind "${mainMod} + SHIFT + bracketleft" (inline "workspace_navigation.send(-1)"))
        (bind "${mainMod} + SHIFT + bracketright" (inline "workspace_navigation.send(1)"))
      ];
  };
}
