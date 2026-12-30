# Pyprland plugin config (drop-down scratchpads and fallback window expose) and systemd user service.
# Plain-English summary:
# - `Super+P` -> `T` / `L` / `Y` toggles drop-down Kitty, Luciole, or Yazi overlays that auto-hide on unfocus.
# - `Super+Ctrl+B` triggers window expose (`binds.nix`); cursor zoom uses Hyprland 0.57's native `cursor:zoom_factor` (`binds.nix`).
# - Scratchpads launch via `exec runapp --scope --slice=app.slice --` so they detach from `pyprland.service`'s
#   cgroup (surviving restarts) while preserving the exact spawned PID for Pyprland's `process_tracking`.
{
  lib,
  pkgs,
  ...
}: let
  inherit (import ./vars.nix {inherit lib;}) inline;
  runappBin = lib.getExe pkgs.runapp;
  runappScope = cmd: "exec ${runappBin} --scope --slice=app.slice -- ${cmd}";
  config = {
    pyprland.plugins = [
      "expose"
      "scratchpads"
    ];

    expose.include_special = false;

    scratchpads = {
      term = {
        command = runappScope "kitty --class kitty-dropterm";
        class = "kitty-dropterm";
        size = "70% 70%";
        margin = 50;
        animation = "fromTop";
        hide_delay = 0.19;
        unfocus = "hide";
        hysteresis = 0.08;
        smart_focus = false;
      };
      tuifm = {
        command = runappScope "luciole";
        # Omit `class` and track by spawned PID (`process_tracking = true`, default) with `lazy = true`
        # so Pyprland does not inject a global `dev.noctalia.luciole` windowrule hijacking regular windows.
        lazy = true;
        size = "65% 65%";
        margin = 50;
        animation = "fromBottom";
        hide_delay = 0.19;
        unfocus = "hide";
        hysteresis = 0.08;
        smart_focus = false;
      };
      yazi = {
        command = runappScope "kitty --class pypr-yazi -e yazi";
        class = "pypr-yazi";
        size = "80% 80%";
        margin = 50;
        animation = "fromBottom";
        hide_delay = 0.19;
        unfocus = "hide";
        hysteresis = 0.08;
        smart_focus = false;
      };
    };
  };
  # Thin CLI wrapper around `pypr toggle` (actual focus preservation runs deterministically
  # inside Hyprland's Lua event loop via `pypr_focus_guard` below, avoiding the shell-vs-unfocus
  # race where pre-focusing triggered `unfocus = "hide"` and `follow_mouse = 1` stole focus
  # during Pyprland's 190 ms slide-out transition).
  pyprToggle = pkgs.writeShellApplication {
    name = "pypr-toggle";
    runtimeInputs = [
      pkgs.pyprland
    ];
    text = ''
      name="''${1:-}"
      if [[ -z "$name" ]]; then
        echo "Usage: pypr-toggle <scratchpad>" >&2
        exit 2
      fi
      exec pypr toggle "$name"
    '';
  };
  cleanupStaleSock = pkgs.writeShellApplication {
    name = "pypr-cleanup-stale-sock";
    runtimeInputs = [pkgs.coreutils];
    text = ''
      his="''${HYPRLAND_INSTANCE_SIGNATURE:-}"
      rt="''${XDG_RUNTIME_DIR:-}"
      if [[ -n "$his" && -n "$rt" ]]; then
        rm -f "$rt/hypr/$his/.pyprland.sock"
      fi
    '';
  };
in {
  home.packages = [pyprToggle];

  xdg.configFile."pypr/config.toml".source = (pkgs.formats.toml {}).generate "pypr-config.toml" config;

  # Compositor-native scratchpad focus guardian (Hyprland Lua).
  # Preserves the exact pre-scratchpad regular window across `pypr-toggle`, `unfocus = "hide"`,
  # lazy `tuifm` first launch (`Scratch.initialize()`), cross-workspace pinned hides, and `hyprctl reload`.
  # Runs synchronously inside `window.move_to_workspace` BEFORE Hyprland's `Actions::moveToWorkspace`
  # off-screen `OLDMIDDLE` / `POLDWS->getFirstWindow()` fallback fires, avoiding wrong-window flashes,
  # Papyrus tape whip-pans, and solo left-leaning empty-desktop pointer drops.
  wayland.windowManager.hyprland.settings.pypr_focus_guard._var = inline ''
    (function()
      -- Exact Hyprland Desktop::eFocusReason bitmask values (src/desktop/state/FocusState.hpp).
      local FFM = 1
      local KEYBIND = 2
      local DISPATCH_FOCUS = 4
      local CLICK_MIN = 16
      local CLICK_MAX = 112
      local WORKSPACE_CHANGE = 2048
      local UNMAP_TILING = 8192
      local UNMAP_FLOATING = 16384
      local UNMAP_GROUPED = 32768

      local scratch_classes = {
        ["kitty-dropterm"] = true,
        ["pypr-yazi"] = true,
      }
      local scratch_addrs = {}
      -- Per-workspace 2-slot regular-window MRU: mru[ws_id] = { current = addr, previous = addr }.
      local mru = {}
      -- Active on-screen scratchpad sessions keyed by scratchpad window address:
      -- { ws_id = number, return_to = addr|nil, explicit_target = addr|nil, focused_once = bool, win = HL.Window }
      local active_sessions = {}
      -- Re-entrancy guard so our own hl.dsp.focus() dispatch never cancels the settle guard.
      local in_guard_dispatch = false
      -- Generation-tracked post-hide settle guard so stale timers self-cancel cleanly.
      local settle = { target = nil, ws_id = nil, gen = 0 }

      local function is_scratch(w)
        if w == nil then return false end
        if scratch_classes[w.class or ""] then return true end
        if w.address ~= nil and scratch_addrs[w.address] then return true end
        local ws = w.workspace
        if ws ~= nil and type(ws.name) == "string" and ws.name:match("^special:scratch_") ~= nil then
          return true
        end
        return false
      end

      local function is_click_reason(r)
        return r ~= nil and r >= CLICK_MIN and r <= CLICK_MAX
      end

      local function is_spurious_reason(r)
        return r == FFM or r == UNMAP_TILING or r == UNMAP_FLOATING or r == UNMAP_GROUPED
      end

      local function mru_push(ws_id, addr)
        if ws_id == nil or addr == nil then return end
        local slot = mru[ws_id]
        if slot == nil then
          mru[ws_id] = { current = addr, previous = nil }
        elseif slot.current ~= addr then
          slot.previous = slot.current
          slot.current = addr
        end
      end

      local function mru_remove(addr)
        if addr == nil then return end
        for ws_id, slot in pairs(mru) do
          if slot.current == addr then
            slot.current = slot.previous
            slot.previous = nil
          elseif slot.previous == addr then
            slot.previous = nil
          end
          if slot.current == nil and slot.previous == nil then
            mru[ws_id] = nil
          end
        end
      end

      local function cancel_settle()
        settle.target = nil
        settle.ws_id = nil
        settle.gen = settle.gen + 1
      end

      local function any_active_session()
        return next(active_sessions) ~= nil
      end

      local function is_win_offscreen(w)
        if w == nil then return false end
        local ok_at, at = pcall(function() return w.at end)
        local ok_sz, sz = pcall(function() return w.size end)
        local ok_mon, mon = pcall(function() return w.monitor end)
        if not (ok_at and ok_sz and ok_mon) or type(at) ~= "table" or type(sz) ~= "table" or mon == nil then
          return false
        end
        local mx = mon.x or 0
        local my = mon.y or 0
        -- Use logical monitor dimensions (mon.mode.width/height) matching w.at / w.size on HiDPI displays.
        local mw, mh = 0, 0
        local ok_mode, mode = pcall(function() return mon.mode end)
        if ok_mode and type(mode) == "table" and (mode.width or 0) > 0 and (mode.height or 0) > 0 then
          mw = mode.width
          mh = mode.height
        else
          local scale = tonumber(mon.scale) or 1.0
          if scale <= 0 then scale = 1.0 end
          mw = (mon.width or 0) / scale
          mh = (mon.height or 0) / scale
        end
        if mw <= 0 or mh <= 0 then return false end
        local wx, wy = at.x or 0, at.y or 0
        local ww, wh = sz.x or 0, sz.y or 0
        return (wx + ww <= mx) or (wx >= mx + mw) or (wy + wh <= my) or (wy >= my + mh)
      end

      local function any_session_offscreen()
        for _, sess in pairs(active_sessions) do
          if is_win_offscreen(sess.win) then
            return true
          end
        end
        return false
      end

      local function window_alive_on_ws(addr, ws_id)
        if addr == nil or ws_id == nil or hl.get_windows == nil then return false end
        local ok, wins = pcall(hl.get_windows)
        if not ok or type(wins) ~= "table" then return false end
        for i = 1, #wins do
          local win = wins[i]
          if win ~= nil and win.address == addr and win.workspace ~= nil and win.workspace.id == ws_id then
            return true
          end
        end
        return false
      end

      local function best_regular_on_ws(ws_id, exclude_addr)
        if ws_id == nil then return nil end
        local slot = mru[ws_id]
        if slot ~= nil then
          if slot.current ~= nil and slot.current ~= exclude_addr and not scratch_addrs[slot.current] and window_alive_on_ws(slot.current, ws_id) then
            return slot.current
          end
          if slot.previous ~= nil and slot.previous ~= exclude_addr and not scratch_addrs[slot.previous] and window_alive_on_ws(slot.previous, ws_id) then
            return slot.previous
          end
        end
        if hl.get_windows == nil then return nil end
        local ok, wins = pcall(hl.get_windows)
        if not ok or type(wins) ~= "table" then return nil end
        local best_addr = nil
        local best_hist = math.huge
        for i = 1, #wins do
          local win = wins[i]
          if win ~= nil and win.address ~= nil and win.address ~= exclude_addr and not is_scratch(win) then
            local wws = win.workspace
            if wws ~= nil and not wws.special and wws.id == ws_id then
              local hid = tonumber(win.focus_history_id)
              if hid ~= nil and hid >= 0 and hid < best_hist then
                best_hist = hid
                best_addr = win.address
              elseif best_addr == nil then
                best_addr = win.address
              end
            end
          end
        end
        return best_addr
      end

      local function seed_from_current_windows()
        if hl.get_windows == nil then return end
        local ok, wins = pcall(hl.get_windows)
        if not ok or type(wins) ~= "table" then return end
        local by_ws = {}
        for i = 1, #wins do
          local win = wins[i]
          if win ~= nil and win.address ~= nil then
            if is_scratch(win) then
              scratch_addrs[win.address] = true
            else
              local wws = win.workspace
              if wws ~= nil and not wws.special and wws.id ~= nil then
                by_ws[wws.id] = by_ws[wws.id] or {}
                table.insert(by_ws[wws.id], {
                  addr = win.address,
                  hid = tonumber(win.focus_history_id) or 999999,
                })
              end
            end
          end
        end
        for ws_id, list in pairs(by_ws) do
          table.sort(list, function(a, b) return a.hid < b.hid end)
          mru[ws_id] = {
            current = list[1] and list[1].addr or nil,
            previous = list[2] and list[2].addr or nil,
          }
        end
      end

      local function dispatch_focus_guarded(ws_id, target_addr)
        if target_addr == nil or ws_id == nil then return false end
        local cur_ws = hl.get_active_workspace()
        if cur_ws == nil or cur_ws.special or cur_ws.id ~= ws_id then return false end
        if not window_alive_on_ws(target_addr, ws_id) then return false end
        local cur_win = hl.get_active_window()
        if cur_win ~= nil and cur_win.address == target_addr then return true end
        in_guard_dispatch = true
        pcall(function()
          hl.dispatch(hl.dsp.focus({ window = "address:" .. tostring(target_addr) }))
        end)
        in_guard_dispatch = false
        return true
      end

      seed_from_current_windows()

      hl.on("window.active", function(w, reason)
        if w == nil or w.address == nil then return end
        if in_guard_dispatch then return end

        local ws = w.workspace
        if is_scratch(w) then
          scratch_addrs[w.address] = true
          cancel_settle()
          local sess = active_sessions[w.address]
          if sess ~= nil then
            sess.focused_once = true
            sess.win = w
          elseif ws ~= nil and not ws.special and ws.id ~= nil then
            active_sessions[w.address] = {
              ws_id = ws.id,
              return_to = best_regular_on_ws(ws.id, w.address),
              explicit_target = nil,
              focused_once = true,
              win = w,
            }
          end
          return
        end

        if ws == nil or ws.special or ws.id == nil then return end

        -- Post-hide settle window: reject stray FFM/unmap bounces, immediately yield to real user input.
        if settle.target ~= nil then
          if ws.id == settle.ws_id and is_spurious_reason(reason) then
            if w.address ~= settle.target then
              dispatch_focus_guarded(settle.ws_id, settle.target)
            end
            return
          end
          cancel_settle()
          mru_push(ws.id, w.address)
          return
        end

        if any_active_session() then
          -- Workspace switches while a scratchpad is open still update the destination workspace's MRU.
          if reason == WORKSPACE_CHANGE then
            mru_push(ws.id, w.address)
            return
          end
          -- Intentional click or keybind onto a regular window overrides return_to so unfocus="hide" respects it.
          if is_click_reason(reason) or reason == KEYBIND or reason == DISPATCH_FOCUS then
            for _, sess in pairs(active_sessions) do
              if sess.ws_id == ws.id then
                sess.explicit_target = w.address
              end
            end
            mru_push(ws.id, w.address)
            return
          end
          -- Bare FFM while scratchpad is stationary on-screen (user hovered out triggering unfocus="hide"):
          -- honor the hovered window only if the scratchpad was already focused and is not mid-slide off-screen.
          if reason == FFM and not any_session_offscreen() then
            local any_focused_once = false
            for _, sess in pairs(active_sessions) do
              if sess.focused_once then any_focused_once = true end
            end
            if any_focused_once then
              for _, sess in pairs(active_sessions) do
                if sess.ws_id == ws.id then
                  sess.explicit_target = w.address
                end
              end
              mru_push(ws.id, w.address)
            end
          end
          return
        end

        mru_push(ws.id, w.address)
      end)

      hl.on("window.move_to_workspace", function(w, ws)
        if w == nil or w.address == nil or ws == nil then return end
        local ws_name = ws.name or ""

        -- Scratchpad arriving onto a regular workspace (SHOW): snapshot pre-scratchpad regular focus
        -- BEFORE Pyprland's `alterzorder top` (`simulateMouseMovement`) or `focuswindow` runs.
        if not ws.special and ws.id ~= nil and is_scratch(w) then
          scratch_addrs[w.address] = true
          cancel_settle()
          local return_to = nil
          local cur_win = hl.get_active_window()
          if cur_win ~= nil and cur_win.address ~= nil and cur_win.address ~= w.address and not is_scratch(cur_win) then
            local cws = cur_win.workspace
            if cws ~= nil and not cws.special and cws.id == ws.id then
              return_to = cur_win.address
              mru_push(ws.id, cur_win.address)
            end
          end
          if return_to == nil then
            return_to = best_regular_on_ws(ws.id, w.address)
          end
          active_sessions[w.address] = {
            ws_id = ws.id,
            return_to = return_to,
            explicit_target = nil,
            focused_once = false,
            win = w,
          }
          return
        end

        -- Scratchpad moving into `special:scratch_*` (either first-launch init or real HIDE).
        if ws_name:match("^special:scratch_") ~= nil then
          local was_known = scratch_addrs[w.address] == true
          scratch_addrs[w.address] = true
          local sess = active_sessions[w.address]
          active_sessions[w.address] = nil

          -- Lazy `tuifm` first-launch `Scratch.initialize()` move before `run_show`:
          -- revert `w.address` out of MRU and pre-empt `getFirstWindow()`, without arming post-hide timers.
          if not was_known and sess == nil then
            mru_remove(w.address)
            local cur_ws = hl.get_active_workspace()
            if cur_ws ~= nil and not cur_ws.special and cur_ws.id ~= nil then
              local prev_addr = best_regular_on_ws(cur_ws.id, w.address)
              if prev_addr ~= nil then
                dispatch_focus_guarded(cur_ws.id, prev_addr)
              end
            end
            return
          end

          -- Real HIDE: runs synchronously inside `Actions::moveToWorkspace` BEFORE line 414's fallback check.
          local cur_ws = hl.get_active_workspace()
          if cur_ws == nil or cur_ws.special or cur_ws.id == nil then return end

          local target_addr = nil
          if sess ~= nil and sess.ws_id == cur_ws.id then
            target_addr = sess.explicit_target or sess.return_to
            if target_addr == w.address or not window_alive_on_ws(target_addr, cur_ws.id) then
              target_addr = nil
            end
          end
          if target_addr == nil then
            target_addr = best_regular_on_ws(cur_ws.id, w.address)
          end

          if target_addr ~= nil and target_addr ~= w.address then
            settle.target = target_addr
            settle.ws_id = cur_ws.id
            settle.gen = settle.gen + 1
            local my_gen = settle.gen
            local target_ws = cur_ws.id

            dispatch_focus_guarded(target_ws, target_addr)
            if hl.timer ~= nil then
              hl.timer(function()
                if settle.gen == my_gen and settle.target == target_addr then
                  dispatch_focus_guarded(target_ws, target_addr)
                end
              end, { timeout = 45, type = "oneshot" })
              hl.timer(function()
                if settle.gen == my_gen and settle.target == target_addr then
                  dispatch_focus_guarded(target_ws, target_addr)
                  cancel_settle()
                end
              end, { timeout = 120, type = "oneshot" })
            else
              cancel_settle()
            end
          end
        end
      end)

      hl.on("window.close", function(w)
        if w == nil or w.address == nil then return end
        scratch_addrs[w.address] = nil
        active_sessions[w.address] = nil
        mru_remove(w.address)
        if settle.target == w.address then
          cancel_settle()
        end
      end)
    end)()
  '';

  systemd.user.services.pyprland = {
    Unit = {
      Description = "Pyprland Hyprland plugin daemon";
      PartOf = ["hyprland-session.target"];
      After = ["hyprland-session.target"];
      ConditionEnvironment = "HYPRLAND_INSTANCE_SIGNATURE";
    };
    Service = {
      ExecStartPre = lib.getExe cleanupStaleSock;
      ExecStart = lib.getExe' pkgs.pyprland "pypr";
      Restart = "on-failure";
      RestartSec = 2;
    };
    Install.WantedBy = ["hyprland-session.target"];
  };
}
