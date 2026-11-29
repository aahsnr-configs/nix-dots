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
  workspaceBindings =
    lib.concatMap
    (n: [
      (bind "${mainMod} + ${toString n}" (inline "hl.dsp.focus({ workspace = ${lua (toString n)} })"))
      (bind "${mainMod} + SHIFT + ${toString n}" (inline "hl.dsp.window.move({ workspace = ${lua (toString n)} })"))
    ])
    (lib.range 1 9);
in {
  wayland.windowManager.hyprland.settings = {
    workspace_rule = [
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
