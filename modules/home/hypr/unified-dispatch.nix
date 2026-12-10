# Unified Hyprland window focus/move/resize helper across all workspace layouts.
# Plain-English summary:
# - Workspaces 1-3 use scrolling, 4-6 use hy3 tabs/trees, 7-8 use master, 9 uses monocle.
# - This Lua helper makes the same Super+Arrow keys work naturally in every layout.
{lib, ...}: let
  inline = lib.generators.mkLuaInline;
  unifiedDispatch = inline ''
    (function()
      local layouts = {
        [1] = "lua:leftscroll", [2] = "lua:leftscroll", [3] = "lua:leftscroll",
        [4] = "hy3", [5] = "hy3", [6] = "hy3",
        [7] = "master", [8] = "master", [9] = "monocle",
      }
      local function active_layout()
        local ws = hl.get_active_special_workspace() or hl.get_active_workspace()
        if not ws then return "lua:leftscroll" end
        local layout = ws.tiled_layout
        if layout == "scrolling" or layout == "lua:leftscroll" or layout == "dwindle"
          or layout == "master" or layout == "monocle" or layout == "hy3" then
          return layout
        end
        return layouts[ws.id] or "lua:leftscroll"
      end
      return {dispatch = function(action, direction)
        if direction ~= "l" and direction ~= "r" and direction ~= "u" and direction ~= "d" then
          print(string.format("Error: direction must be l, r, u, or d (got: %s)", tostring(direction)))
          return
        end
        local layout = active_layout()
        if action == "focus" then
          if layout == "scrolling" or layout == "lua:leftscroll" then
            hl.dispatch(hl.dsp.layout("focus " .. direction))
          elseif layout == "hy3" and hl.plugin.hy3 ~= nil then
            hl.dispatch(hl.plugin.hy3.move_focus(direction))
          elseif layout == "master" or layout == "monocle" then
            hl.dispatch(hl.dsp.layout((direction == "r" or direction == "d") and "cyclenext" or "cycleprev"))
          else
            hl.dispatch(hl.dsp.focus({ direction = direction }))
          end
        elseif action == "movewin" then
          if layout == "scrolling" then
            if direction == "l" or direction == "r" then
              hl.dispatch(hl.dsp.layout("swapcol " .. direction))
            else
              hl.dispatch(hl.dsp.window.move({ direction = direction }))
            end
          elseif layout == "lua:leftscroll" then
            local op = (direction == "l" or direction == "r") and "movecol " or "movewin "
            hl.dispatch(hl.dsp.layout(op .. direction))
          elseif layout == "hy3" and hl.plugin.hy3 ~= nil then
            hl.dispatch(hl.plugin.hy3.move_window(direction))
          elseif layout == "master" then
            hl.dispatch(hl.dsp.layout((direction == "r" or direction == "d") and "rollnext" or "rollprev"))
          elseif layout == "monocle" then
            hl.dispatch(hl.dsp.layout((direction == "r" or direction == "d") and "cyclenext" or "cycleprev"))
          else
            hl.dispatch(hl.dsp.window.move({ direction = direction }))
          end
        elseif action == "resize" then
          if layout == "scrolling" or layout == "lua:leftscroll" then
            if direction == "l" or direction == "r" then
              local delta = direction == "l" and "-0.05" or "+0.05"
              local op = layout == "scrolling" and "colresize " or "resize "
              hl.dispatch(hl.dsp.layout(op .. delta))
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
      end}
    end)()
  '';
in {
  wayland.windowManager.hyprland.settings = {
    unified_dispatch._var = unifiedDispatch;
  };
}
