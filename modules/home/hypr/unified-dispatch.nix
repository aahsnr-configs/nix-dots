# Unified Hyprland window focus/move/resize helper across all workspace layouts.
# Plain-English summary:
# - All 6 persistent workspaces (1-6) default to `papyrus` (sourced from `vars.nix` so workspace rules
#   and dispatch logic never drift), while still dispatching cleanly if toggled to `papyrus-tree`,
#   `leftscroll`, `master`, or `monocle`.
# - Exposes `unified_dispatch.active_layout()` and `unified_dispatch.dispatch(action, direction)`.
{lib, ...}: let
  inherit (import ./vars.nix {inherit lib;}) inline lua workspaceLayouts;
  luaLayoutEntries = lib.concatStringsSep ", " (
    lib.mapAttrsToList (id: layout: "[${id}] = ${lua layout}") workspaceLayouts
  );
  unifiedDispatch = inline ''
    (function()
      local layouts = { ${luaLayoutEntries} }
      local function active_layout(ws)
        ws = ws or hl.get_active_special_workspace() or hl.get_active_workspace()
        if not ws then return "papyrus" end
        local layout = ws.tiled_layout
        if layout == "papyrus" or layout == "papyrus-tree" or layout == "leftscroll"
          or layout == "master" or layout == "monocle" or layout == "dwindle" then
          return layout
        end
        return layouts[ws.id] or "papyrus"
      end
      local api = {
        active_layout = active_layout,
        dispatch = function(action, direction)
          if direction ~= "l" and direction ~= "r" and direction ~= "u" and direction ~= "d" then
            print(string.format("Error: direction must be l, r, u, or d (got: %s)", tostring(direction)))
            return
          end
          local layout = active_layout()
          if action == "focus" then
            if layout == "leftscroll" or layout == "papyrus" or layout == "papyrus-tree" then
              hl.dispatch(hl.dsp.layout("focus " .. direction))
            elseif layout == "master" or layout == "monocle" then
              hl.dispatch(hl.dsp.layout((direction == "r" or direction == "d") and "cyclenext" or "cycleprev"))
            else
              hl.dispatch(hl.dsp.focus({ direction = direction }))
            end
          elseif action == "movewin" then
            if layout == "papyrus" or layout == "papyrus-tree" then
              hl.dispatch(hl.dsp.layout("move " .. direction))
            elseif layout == "leftscroll" then
              local op = (direction == "l" or direction == "r") and "movecol " or "movewin "
              hl.dispatch(hl.dsp.layout(op .. direction))
            elseif layout == "master" then
              hl.dispatch(hl.dsp.layout((direction == "r" or direction == "d") and "rollnext" or "rollprev"))
            elseif layout == "monocle" then
              hl.dispatch(hl.dsp.layout((direction == "r" or direction == "d") and "cyclenext" or "cycleprev"))
            else
              hl.dispatch(hl.dsp.window.move({ direction = direction }))
            end
          elseif action == "resize" then
            if layout == "papyrus" or layout == "papyrus-tree" then
              hl.dispatch(hl.dsp.layout("resize_dir " .. direction .. " 0.05"))
            elseif layout == "leftscroll" then
              if direction == "l" or direction == "r" then
                local delta = direction == "l" and "-0.05" or "+0.05"
                hl.dispatch(hl.dsp.layout("resize " .. delta))
              else
                local y = direction == "u" and -60 or 60
                hl.dispatch(hl.dsp.window.resize({ x = 0, y = y, relative = true }))
              end
            else
              local x = direction == "l" and -60 or (direction == "r" and 60 or 0)
              local y = direction == "u" and -60 or (direction == "d" and 60 or 0)
              hl.dispatch(hl.dsp.window.resize({ x = x, y = y, relative = true }))
            end
          else
            print(string.format("Error: unknown action '%s'", tostring(action)))
          end
        end,
      }
      _G.unified_dispatch = api
      return api
    end)()
  '';
in {
  wayland.windowManager.hyprland.settings = {
    unified_dispatch._var = unifiedDispatch;
  };
}
