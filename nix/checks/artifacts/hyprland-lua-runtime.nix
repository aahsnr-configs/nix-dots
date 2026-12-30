# Pillar 2: Hyprland Lua syntax (`luac -p`) + Mock `hl.*` Lua VM Runtime Verifier.
# Executes both aevora's and zephyrus's real generated `hyprland.lua` AND every ported
# `hyprctl eval '...'` callback from `hyprswhkd/hyprswhkdrc` inside a sandboxed Lua runtime
# to catch nil-derefs, bad helper calls, broken plugin config blocks (`papyrus` + `papyrus-tree`
# + `leftscroll` + `hyprswhkd`), duplicate keybinds, and native plugin bind/dispatch wiring.
{
  inputs,
  pkgs,
  aevoraHm,
  zephyrusHm,
}: let
  system = pkgs.stdenv.hostPlatform.system;
  hyprlandPkgs = inputs.hyprland.inputs.nixpkgs.legacyPackages.${system};
  hyprswhkdCli = hyprlandPkgs.callPackage ../../../modules/home/hypr/hyprswhkd {
    hyprland = inputs.hyprland.packages.${system}.hyprland;
    buildPlugin = false;
    buildProxy = true;
  };

  # Strip store-path string context so checking `hyprland.lua` / `hyprswhkdrc` does NOT pull
  # Hyprland/Qt/Wayland GUI closures (drops closure from ~2,500 drvs to ~10).
  aevoraHyprLua = pkgs.writeText "aevora-hyprland.lua" (
    builtins.unsafeDiscardStringContext aevoraHm.xdg.configFile."hypr/hyprland.lua".text
  );
  zephyrusHyprLua = pkgs.writeText "zephyrus-hyprland.lua" (
    builtins.unsafeDiscardStringContext zephyrusHm.xdg.configFile."hypr/hyprland.lua".text
  );
  aevoraHyprswhkdrc = pkgs.writeText "aevora-hyprswhkdrc" (
    builtins.unsafeDiscardStringContext aevoraHm.xdg.configFile."hyprswhkd/hyprswhkdrc".text
  );
  zephyrusHyprswhkdrc = pkgs.writeText "zephyrus-hyprswhkdrc" (
    builtins.unsafeDiscardStringContext zephyrusHm.xdg.configFile."hyprswhkd/hyprswhkdrc".text
  );

  harness = pkgs.writeText "mock-hyprland-hl.lua" ''
    local counts = {
      binds = 0,
      submaps = 0,
      submap_binds = 0,
      configs = 0,
      envs = 0,
      monitors = 0,
      rules = 0,
      hooks = 0,
      plugins = 0,
      other = 0,
    }
    local seen_binds = {}
    local bind_callbacks = {}
    local bind_exec_cmds = {}
    local duplicate_binds = {}
    local current_submap = nil
    local registered_layouts = {}
    local layout_msgs = {}
    local focus_targets = {}
    local cursor_zoom_updates = {}
    local plugin_configs = {}
    local general_layout = nil
    local swipe_create_new = nil
    local workspace_rules = {}
    local event_handlers = {}
    local pending_timers = {}
    local on_focus_window_dispatch = nil
    local on_window_dispatch = nil
    local curves = {}
    local curve_sigs = {}
    local duplicate_curves = {}
    local animations = {}

    local allowed_hl_roots = {
      animation = true,
      bind = true,
      config = true,
      curve = true,
      define_submap = true,
      device = true,
      dispatch = true,
      dsp = true,
      env = true,
      exec_cmd = true,
      exec_once = true,
      gesture = true,
      get_active_special_workspace = true,
      get_active_window = true,
      get_active_workspace = true,
      get_config = true,
      get_monitors = true,
      get_windows = true,
      get_workspaces = true,
      layer_rule = true,
      layout = true,
      monitor = true,
      notification = true,
      on = true,
      permission = true,
      plugin = true,
      source = true,
      timer = true,
      unbind = true,
      window_rule = true,
      workspace_rule = true,
    }

    local function mkProxy(path)
      return setmetatable({}, {
        __index = function(_, k)
          return mkProxy(path .. "." .. tostring(k))
        end,
        __call = function(_, ...)
          local args = { ... }
          if path == "hl.define_submap" then
            counts.submaps = counts.submaps + 1
            local submap_name = tostring(args[1] or "")
            local cb = type(args[2]) == "function" and args[2] or args[3]
            if type(cb) ~= "function" then
              error("hl.define_submap('" .. submap_name .. "') expects a callback function")
            end
            local prev_submap = current_submap
            current_submap = submap_name
            local ok, err = pcall(cb)
            current_submap = prev_submap
            if not ok then
              error("submap '" .. submap_name .. "' callback failed: " .. tostring(err))
            end
          elseif path:match("^hl%.bind") then
            counts.binds = counts.binds + 1
            if current_submap ~= nil then
              counts.submap_binds = counts.submap_binds + 1
            end
            local key = tostring(args[1] or "")
            if key ~= "" then
              local scoped_key = (current_submap ~= nil) and (current_submap .. "::" .. key) or key
              seen_binds[scoped_key] = (seen_binds[scoped_key] or 0) + 1
              if type(args[2]) == "function" then
                bind_callbacks[scoped_key] = args[2]
              elseif type(args[2]) == "table" and type(args[2].__exec_cmd) == "string" then
                bind_exec_cmds[scoped_key] = args[2].__exec_cmd
              end
              if seen_binds[scoped_key] == 2 then
                table.insert(duplicate_binds, scoped_key)
              end
            end
          elseif path == "hl.dsp.exec_cmd" then
            counts.other = counts.other + 1
            return { __exec_cmd = tostring(args[1] or "") }
          elseif path == "hl.dsp.layout" then
            table.insert(layout_msgs, tostring(args[1] or ""))
            counts.other = counts.other + 1
          elseif path == "hl.dsp.focus" then
            if type(args[1]) == "table" and args[1].workspace ~= nil then
              table.insert(focus_targets, tostring(args[1].workspace))
            end
            counts.other = counts.other + 1
            if type(args[1]) == "table" and args[1].window ~= nil then
              return { __focus_window = tostring(args[1].window) }
            end
          elseif path == "hl.dsp.window.float" then
            counts.other = counts.other + 1
            local a = type(args[1]) == "table" and args[1] or {}
            return { __win_op = "float", action = a.action, window = a.window }
          elseif path == "hl.dsp.window.resize" then
            counts.other = counts.other + 1
            local a = type(args[1]) == "table" and args[1] or {}
            return { __win_op = "resize", x = a.x, y = a.y, relative = a.relative, window = a.window }
          elseif path == "hl.dsp.window.center" then
            counts.other = counts.other + 1
            local a = type(args[1]) == "table" and args[1] or {}
            return { __win_op = "center", window = a.window }
          elseif path == "hl.dispatch" then
            counts.other = counts.other + 1
            if type(args[1]) == "table" and args[1].__focus_window ~= nil and type(on_focus_window_dispatch) == "function" then
              on_focus_window_dispatch(args[1].__focus_window)
            elseif type(args[1]) == "table" and args[1].__win_op ~= nil and type(on_window_dispatch) == "function" then
              on_window_dispatch(args[1])
            end
          elseif path == "hl.get_windows" or path == "hl.get_workspaces" or path == "hl.get_monitors" then
            counts.other = counts.other + 1
            return {}
          elseif path == "hl.get_active_window" or path == "hl.get_active_special_workspace" then
            counts.other = counts.other + 1
            return nil
          elseif path == "hl.timer" then
            counts.other = counts.other + 1
            if type(args[1]) == "function" and type(args[2]) == "table" then
              table.insert(pending_timers, { fn = args[1], timeout = args[2].timeout, type = args[2].type })
            end
          elseif path == "hl.layout.register" then
            if type(args[1]) == "string" and type(args[2]) == "table" then
              registered_layouts[args[1]] = args[2]
            end
            counts.other = counts.other + 1
          elseif path == "hl.curve" then
            local cname = args[1]
            local cspec = args[2]
            if type(cname) == "string" and type(cspec) == "table" and type(cspec.points) == "table" then
              local p1, p2 = cspec.points[1], cspec.points[2]
              if type(p1) == "table" and type(p2) == "table" then
                curves[cname] = { p1[1], p1[2], p2[1], p2[2] }
                local sig = string.format("%.4f,%.4f,%.4f,%.4f", p1[1], p1[2], p2[1], p2[2])
                if curve_sigs[sig] ~= nil then
                  table.insert(duplicate_curves, cname .. "=" .. curve_sigs[sig] .. "(" .. sig .. ")")
                else
                  curve_sigs[sig] = cname
                end
              end
            end
            counts.other = counts.other + 1
          elseif path == "hl.animation" then
            local aspec = args[1]
            if type(aspec) == "table" and type(aspec.leaf) == "string" then
              animations[aspec.leaf] = aspec
            end
            counts.other = counts.other + 1
          elseif path == "hl.plugin.load" then
            counts.plugins = counts.plugins + 1
          elseif path == "hl.config" then
            counts.configs = counts.configs + 1
            if type(args[1]) == "table" and type(args[1].general) == "table" and type(args[1].general.layout) == "string" then
              general_layout = args[1].general.layout
            end
            if type(args[1]) == "table" and type(args[1].gestures) == "table" and args[1].gestures.workspace_swipe_create_new ~= nil then
              swipe_create_new = args[1].gestures.workspace_swipe_create_new
            end
            if type(args[1]) == "table" and type(args[1].plugin) == "table" then
              for k, v in pairs(args[1].plugin) do
                plugin_configs[k] = v
              end
            end
            if type(args[1]) == "table" and type(args[1].cursor) == "table" and args[1].cursor.zoom_factor ~= nil then
              table.insert(cursor_zoom_updates, args[1].cursor.zoom_factor)
            end
          elseif path == "hl.env" then
            counts.envs = counts.envs + 1
          elseif path == "hl.monitor" then
            counts.monitors = counts.monitors + 1
          elseif path == "hl.workspace_rule" then
            counts.rules = counts.rules + 1
            if type(args[1]) == "table" and args[1].workspace ~= nil then
              workspace_rules[tostring(args[1].workspace)] = args[1]
            end
          elseif path:match("rule$") then
            counts.rules = counts.rules + 1
          elseif path == "hl.on" then
            counts.hooks = counts.hooks + 1
            local ev = tostring(args[1] or "")
            local fn = args[2]
            if ev ~= "" and type(fn) == "function" then
              event_handlers[ev] = event_handlers[ev] or {}
              local list = event_handlers[ev]
              table.insert(list, fn)
              local sub = {}
              function sub:remove()
                for i, f in ipairs(list) do
                  if f == fn then
                    table.remove(list, i)
                    break
                  end
                end
              end
              return sub
            end
          else
            counts.other = counts.other + 1
          end
          return mkProxy(path .. "()")
        end,
      })
    end

    _G.hl = setmetatable({}, {
      __index = function(_, k)
        if not allowed_hl_roots[k] then
          error("unknown hl API key: hl." .. tostring(k))
        end
        return mkProxy("hl." .. tostring(k))
      end,
    })

    local chunk, load_err = loadfile(arg[1])
    if not chunk then
      io.stderr:write("LUA_PARSE_ERROR: " .. tostring(load_err) .. "\n")
      os.exit(1)
    end

    local ok, run_err = pcall(chunk)
    if not ok then
      io.stderr:write("LUA_RUNTIME_ERROR: " .. tostring(run_err) .. "\n")
      os.exit(1)
    end

    if counts.binds == 0 then
      io.stderr:write("HYPRLAND_LUA_ERROR: expected >0 binds registered in hyprland.lua\n")
      os.exit(1)
    end
    if counts.configs == 0 then
      io.stderr:write("HYPRLAND_LUA_ERROR: expected >0 hl.config() calls in hyprland.lua\n")
      os.exit(1)
    end
    if counts.plugins ~= 2 then
      io.stderr:write("HYPRLAND_LUA_ERROR: expected exactly 2 hl.plugin.load() calls (papyrus + hyprswhkd), got " .. tostring(counts.plugins) .. "\n")
      os.exit(1)
    end
    if type(plugin_configs["papyrus"]) ~= "table" or type(plugin_configs["papyrus"].leftscroll) ~= "table" then
      io.stderr:write("HYPRLAND_LUA_ERROR: expected unified plugin.papyrus config table with nested leftscroll block\n")
      os.exit(1)
    end
    if general_layout ~= "papyrus" then
      io.stderr:write("HYPRLAND_LUA_ERROR: expected general.layout == 'papyrus', got " .. tostring(general_layout) .. "\n")
      os.exit(1)
    end
    if swipe_create_new ~= false then
      io.stderr:write("HYPRLAND_LUA_ERROR: expected gestures.workspace_swipe_create_new == false, got " .. tostring(swipe_create_new) .. "\n")
      os.exit(1)
    end
    local numbered_ws_count = 0
    for k, wr in pairs(workspace_rules) do
      local num = tonumber(k)
      if num ~= nil then
        numbered_ws_count = numbered_ws_count + 1
        if num < 1 or num > 6 then
          io.stderr:write("HYPRLAND_LUA_ERROR: unexpected numbered workspace_rule outside 1..6: " .. tostring(k) .. "\n")
          os.exit(1)
        end
        if wr.layout ~= "papyrus" or wr.persistent ~= true then
          io.stderr:write("HYPRLAND_LUA_ERROR: expected persistent workspace_rule '" .. tostring(k) .. "' with layout == 'papyrus'\n")
          os.exit(1)
        end
      end
    end
    if numbered_ws_count ~= 6 then
      io.stderr:write("HYPRLAND_LUA_ERROR: expected exactly 6 numbered persistent papyrus workspaces, got " .. tostring(numbered_ws_count) .. "\n")
      os.exit(1)
    end
    if type(plugin_configs["papyrus"].tabs) ~= "table"
      or plugin_configs["papyrus"].tabs.width_ratio ~= 0.37
      or plugin_configs["papyrus"].tabs.center_bar ~= true
      or plugin_configs["papyrus"].tabs.nested_width_decay ~= 0.82
    then
      io.stderr:write("HYPRLAND_LUA_ERROR: expected plugin.papyrus.tabs width_ratio=0.37, center_bar=true, nested_width_decay=0.82\n")
      os.exit(1)
    end
    if plugin_configs["papyrus"].anim_duration_ms ~= 185 then
      io.stderr:write("HYPRLAND_LUA_ERROR: expected plugin.papyrus.anim_duration_ms == 185, got " .. tostring(plugin_configs["papyrus"].anim_duration_ms) .. "\n")
      os.exit(1)
    end
    if #duplicate_curves > 0 then
      io.stderr:write("HYPRLAND_LUA_ERROR: duplicate Bezier curves detected: " .. table.concat(duplicate_curves, ", ") .. "\n")
      os.exit(1)
    end
    for cname, pts in pairs(curves) do
      if pts[2] > 1.0 or pts[4] > 1.0 or pts[2] < 0.0 or pts[4] < 0.0 then
        io.stderr:write("HYPRLAND_LUA_ERROR: curve '" .. cname .. "' has overshoot/out-of-range y points\n")
        os.exit(1)
      end
    end
    if type(animations["global"]) ~= "table" or animations["global"].enabled ~= true or animations["global"].speed ~= 1.85 then
      io.stderr:write("HYPRLAND_LUA_ERROR: expected root 'global' animation enabled at speed 1.85\n")
      os.exit(1)
    end
    for leaf, aspec in pairs(animations) do
      if aspec.enabled == true then
        if aspec.speed ~= 1.85 then
          io.stderr:write("HYPRLAND_LUA_ERROR: animation leaf '" .. leaf .. "' speed must be 1.85, got " .. tostring(aspec.speed) .. "\n")
          os.exit(1)
        end
        if type(aspec.bezier) ~= "string" or curves[aspec.bezier] == nil then
          io.stderr:write("HYPRLAND_LUA_ERROR: animation leaf '" .. leaf .. "' references undeclared curve '" .. tostring(aspec.bezier) .. "'\n")
          os.exit(1)
        end
      end
    end
    if type(plugin_configs["papyrus"].tabs.colors) ~= "table" or type(plugin_configs["papyrus"].tabs.colors.consecutive_accents) ~= "string" then
      io.stderr:write("HYPRLAND_LUA_ERROR: expected plugin.papyrus.tabs.colors.consecutive_accents CSV string\n")
      os.exit(1)
    end
    if counts.hooks < 5 then
      io.stderr:write("HYPRLAND_LUA_ERROR: expected >=5 hl.on() runtime hooks (browser popup centering + pypr focus guard), got " .. tostring(counts.hooks) .. "\n")
      os.exit(1)
    end
    if type(plugin_configs["hyprswhkd"]) ~= "table" or plugin_configs["hyprswhkd"].enabled ~= true or plugin_configs["hyprswhkd"].abort_keysym ~= "Escape" then
      io.stderr:write("HYPRLAND_LUA_ERROR: expected plugin.hyprswhkd config table with enabled=true and abort_keysym='Escape'\n")
      os.exit(1)
    end
    if plugin_configs["leftscroll"] ~= nil then
      io.stderr:write("HYPRLAND_LUA_ERROR: unexpected top-level plugin.leftscroll config block (must be nested under plugin.papyrus.leftscroll)\n")
      os.exit(1)
    end

    if #duplicate_binds > 0 then
      io.stderr:write("HYPRLAND_LUA_ERROR: duplicate keybinds detected: " .. table.concat(duplicate_binds, ", ") .. "\n")
      os.exit(1)
    end

    -- Load ported `hyprswhkd/hyprswhkdrc` hotkeys (generated from `hyprswhkd --check --dump-json`)
    -- and compile every `hyprctl eval '...'` command inside the exact same Lua state (`_G.unified_dispatch` + `hl`).
    local sx_chunk, sx_err = loadfile(arg[2])
    if not sx_chunk then
      io.stderr:write("HYPRSWHKD_TABLE_ERROR: " .. tostring(sx_err) .. "\n")
      os.exit(1)
    end
    local sx_hotkeys = sx_chunk()
    local sx_count = 0
    local sx_eval_count = 0
    local sx_callbacks = {}
    local sx_cmds = {}
    for _, entry in ipairs(sx_hotkeys) do
      sx_count = sx_count + 1
      sx_cmds[entry.chain] = entry.command
      if entry.command:match("^hyprctl eval '") then
        local body = entry.command:match("^hyprctl eval '([^']*)'$")
        if not body then
          io.stderr:write("HYPRLAND_LUA_ERROR: non-fast-path hyprctl eval command on '" .. entry.chain .. "': " .. entry.command .. "\n")
          os.exit(1)
        end
        local fn, cerr = load(body, "hyprswhkd:" .. entry.chain)
        if not fn then
          io.stderr:write("HYPRLAND_LUA_ERROR: Lua syntax error in hyprswhkd bind '" .. entry.chain .. "': " .. tostring(cerr) .. "\n")
          os.exit(1)
        end
        sx_callbacks[entry.chain] = fn
        sx_eval_count = sx_eval_count + 1
      end
    end

    if counts.submaps ~= 3 then
      io.stderr:write("HYPRLAND_LUA_ERROR: expected exactly 3 Papyrus submaps in binds.nix, got " .. tostring(counts.submaps) .. "\n")
      os.exit(1)
    end
    if sx_count ~= 36 then
      io.stderr:write("HYPRLAND_LUA_ERROR: expected 36 user/launcher/chord hyprswhkd hotkeys, got " .. tostring(sx_count) .. "\n")
      os.exit(1)
    end

    -- Verify app binds use runapp (`--slice=app.slice --`), while Noctalia binds stay direct IPC.
    for _, k in ipairs({
      "super + Return",
      "super + g ; b",
      "super + g ; f",
      "super + g ; e",
      "super + t ; y",
      "super + t ; b",
      "super + t ; e",
      "super + t ; h",
    }) do
      local cmd = sx_cmds[k] or ""
      if not cmd:find("runapp --slice=app.slice -- ", 1, true) then
        io.stderr:write("HYPRLAND_LUA_ERROR: expected runapp launch for hyprswhkd bind '" .. k .. "', got: " .. cmd .. "\n")
        os.exit(1)
      end
    end
    for _, k in ipairs({
      "super + d",
      "super + x",
      "super + slash",
      "super + shift + l ; v",
      "super + shift + l ; w",
      "super + n ; c",
      "super + m ; k",
    }) do
      local cmd = sx_cmds[k] or ""
      if not cmd:find("noctalia msg", 1, true) or cmd:find("runapp", 1, true) then
        io.stderr:write("HYPRLAND_LUA_ERROR: expected direct Noctalia IPC (no runapp) for hyprswhkd bind '" .. k .. "', got: " .. cmd .. "\n")
        os.exit(1)
      end
    end
    if sx_cmds["super + slash"] ~= "noctalia msg panel-toggle nixdots/keybinds:panel" then
      io.stderr:write("HYPRLAND_LUA_ERROR: expected super + slash to toggle nixdots/keybinds:panel, got: " .. tostring(sx_cmds["super + slash"]) .. "\n")
      os.exit(1)
    end
    if not (sx_cmds["super + shift + l ; period"] or ""):find("hypr-command-launcher", 1, true) then
      io.stderr:write("HYPRLAND_LUA_ERROR: expected hypr-command-launcher on 'super + shift + l ; period'\n")
      os.exit(1)
    end
    if (sx_cmds["super + shift + Return"] or "") ~= "pypr-toggle term" or (sx_cmds["super + p ; t"] or "") ~= "pypr-toggle term" or (sx_cmds["super + p ; l"] or "") ~= "pypr-toggle tuifm" or (sx_cmds["super + ctrl + b"] or "") ~= "pypr expose" then
      io.stderr:write("HYPRLAND_LUA_ERROR: expected pypr binds in hyprswhkdrc\n")
      os.exit(1)
    end
    if (sx_cmds["super + shift + s"] or "") ~= "screenshot -r" then
      io.stderr:write("HYPRLAND_LUA_ERROR: expected screenshot bind in hyprswhkdrc\n")
      os.exit(1)
    end
    if seen_binds["SUPER + mouse:272"] ~= 1 or seen_binds["SUPER + mouse:273"] ~= 1 then
      io.stderr:write("HYPRLAND_LUA_ERROR: expected native mouse drag/resize binds on SUPER + mouse:272/273 in binds.nix\n")
      os.exit(1)
    end
    if (bind_exec_cmds["XF86AudioRaiseVolume"] or "") ~= "noctalia msg volume-up" then
      io.stderr:write("HYPRLAND_LUA_ERROR: expected native XF86AudioRaiseVolume bind in binds.nix\n")
      os.exit(1)
    end

    -- Verify no stale Lua layouts remain registered (both papyrus and leftscroll are native C++ plugins).
    if registered_layouts["leftscroll"] ~= nil then
      io.stderr:write("HYPRLAND_LUA_ERROR: unexpected lua:leftscroll layout (leftscroll must be a native C++ plugin layout only)\n")
      os.exit(1)
    end
    if registered_layouts["papyrus"] ~= nil then
      io.stderr:write("HYPRLAND_LUA_ERROR: unexpected lua:papyrus layout (papyrus must be a native C++ plugin layout only)\n")
      os.exit(1)
    end

    -- End-to-end native `papyrus` / `papyrus-tree` / `leftscroll` plugin & layoutmsg bind wiring verification
    -- across `binds.nix` + `workspaces.nix` Lua callbacks (plus any `hyprctl eval '...'` commands in `hyprswhkdrc`).
    do
      local plugin_calls = {}
      rawset(_G.hl, "plugin", {
        papyrus = {
          overview = function(op) table.insert(plugin_calls, "overview:" .. tostring(op)) end,
          overview_workspaces = function(op) table.insert(plugin_calls, "grid:" .. tostring(op)) end,
          scale = function(op, v) table.insert(plugin_calls, "scale:" .. tostring(op) .. ":" .. tostring(v)) end,
          scale_content = function(op, v) table.insert(plugin_calls, "content:" .. tostring(op) .. ":" .. tostring(v)) end,
          jump = function(mode) table.insert(plugin_calls, "jump:" .. tostring(mode)) end,
          trail = function(op) table.insert(plugin_calls, "trail:" .. tostring(op)) end,
          trailmark = function(op) table.insert(plugin_calls, "trailmark:" .. tostring(op)) end,
          selection = function(op) table.insert(plugin_calls, "selection:" .. tostring(op)) end,
          space = function(op, slot) table.insert(plugin_calls, "space:" .. tostring(op) .. ":" .. tostring(slot)) end,
          focus_ring = function(op) table.insert(plugin_calls, "ring:" .. tostring(op)) end,
          make_group = function(lay) table.insert(plugin_calls, "make_group:" .. tostring(lay)) end,
          change_group = function(op) table.insert(plugin_calls, "change_group:" .. tostring(op)) end,
          set_ephemeral = function(v) table.insert(plugin_calls, "set_ephemeral:" .. tostring(v)) end,
          change_focus = function(op) table.insert(plugin_calls, "change_focus:" .. tostring(op)) end,
          focus_tab = function(opts) table.insert(plugin_calls, "focus_tab:" .. tostring(type(opts) == "table" and (opts.direction or opts.index) or opts)) end,
          lock_tab = function(op) table.insert(plugin_calls, "lock_tab:" .. tostring(op)) end,
          equalize = function(op) table.insert(plugin_calls, "equalize:" .. tostring(op)) end,
          expand = function(op) table.insert(plugin_calls, "expand:" .. tostring(op)) end,
          kill_active = function() table.insert(plugin_calls, "kill_active") end,
          toggle_focus_layer = function() table.insert(plugin_calls, "toggle_focus_layer") end,
          warp_cursor = function() table.insert(plugin_calls, "warp_cursor") end,
        },
      })
      rawset(_G.hl, "get_active_special_workspace", function() return nil end)
      rawset(_G.hl, "get_active_workspace", function() return { id = 1, tiled_layout = "papyrus" } end)

      local required_binds = {
        "SUPER + Tab",
        "SUPER + SHIFT + Tab",
        "SUPER + I",
        "SUPER + J",
        "SUPER + SHIFT + comma",
        "SUPER + ALT + minus",
        "SUPER + ALT + left",
        "SUPER + ALT + T",
        "SUPER + ALT + bracketleft",
        "SUPER + ALT + up",
        "SUPER + ALT + L",
        "SUPER + ALT + Q",
        "SUPER + ALT + Space",
        "SUPER + left",
        "SUPER + SHIFT + left",
        "SUPER + CTRL + left",
        "papyrus_layout::M",
        "papyrus_layout::S",
        "papyrus_bookmarks::M",
        "papyrus_bookmarks::S",
        "papyrus_bookmarks::R",
        "papyrus_bookmarks::J",
        "papyrus_bookmarks::W",
        "papyrus_groups::T",
        "papyrus_groups::H",
        "papyrus_groups::Q",
        "papyrus_groups::X",
        "papyrus_groups::K",
        "papyrus_groups::1",
      }
      for _, k in ipairs(required_binds) do
        if type(bind_callbacks[k]) ~= "function" then
          io.stderr:write("HYPRLAND_LUA_ERROR: missing expected native Papyrus bind callback '" .. k .. "'\n")
          os.exit(1)
        end
        bind_callbacks[k]()
      end

      local pc = table.concat(plugin_calls, ",")
      local lm = table.concat(layout_msgs, ",")
      local want_plugin = {
        "overview:toggle",
        "grid:toggle",
        "jump:windows",
        "scale:incr:-0.05",
        "content:incr:-0.05",
        "space:save:1",
        "trailmark:toggle",
        "selection:toggle",
        "ring:prev",
        "jump:trailmark",
        "jump:workspaces",
        "change_group:toggletab",
        "focus_tab:l",
        "focus_tab:1",
        "change_focus:raise",
        "lock_tab:toggle",
        "kill_active",
        "toggle_focus_layer",
        "make_group:tab",
        "make_group:h",
        "equalize:group",
        "expand:expand",
      }
      for _, tok in ipairs(want_plugin) do
        if not pc:find(tok, 1, true) then
          io.stderr:write("HYPRLAND_LUA_ERROR: expected plugin call '" .. tok .. "' in: " .. pc .. "\n")
          os.exit(1)
        end
      end
      local want_layout = {
        "set_mode toggle",
        "move l nomode",
        "focus l",
        "move l",
        "resize_dir l 0.05",
        "toggle_size this 1.0 1.0",
      }
      for _, tok in ipairs(want_layout) do
        if not lm:find(tok, 1, true) then
          io.stderr:write("HYPRLAND_LUA_ERROR: expected layoutmsg '" .. tok .. "' in: " .. lm .. "\n")
          os.exit(1)
        end
      end

      -- Verify `papyrus-tree` workspaces (WS 4-6) independently with fresh call buffers.
      plugin_calls = {}
      layout_msgs = {}
      rawset(_G.hl, "get_active_workspace", function() return { id = 4, tiled_layout = "papyrus-tree" } end)
      bind_callbacks["SUPER + Tab"]()
      bind_callbacks["SUPER + V"]()
      bind_callbacks["SUPER + I"]()
      bind_callbacks["SUPER + ALT + left"]()
      bind_callbacks["SUPER + left"]()
      bind_callbacks["SUPER + SHIFT + left"]()
      bind_callbacks["SUPER + CTRL + left"]()
      bind_callbacks["papyrus_layout::E"]()
      bind_callbacks["papyrus_layout::A"]()
      bind_callbacks["papyrus_layout::M"]()
      bind_callbacks["papyrus_layout::W"]()

      local pc_tree = table.concat(plugin_calls, ",")
      local lm_tree = table.concat(layout_msgs, ",")
      if not pc_tree:find("overview:toggle", 1, true) then
        io.stderr:write("HYPRLAND_LUA_ERROR: expected papyrus-tree overview:toggle, got: " .. pc_tree .. "\n")
        os.exit(1)
      end
      for _, tok in ipairs({ "transpose", "move l once", "focus l", "move l", "resize_dir l 0.05" }) do
        if not lm_tree:find(tok, 1, true) then
          io.stderr:write("HYPRLAND_LUA_ERROR: expected papyrus-tree layoutmsg '" .. tok .. "' in: " .. lm_tree .. "\n")
          os.exit(1)
        end
      end
      for _, forbidden in ipairs({ "set_mode toggle", "toggle_size this 1.0 1.0", "fit visible equal", "fit all" }) do
        if lm_tree:find(forbidden, 1, true) then
          io.stderr:write("HYPRLAND_LUA_ERROR: scrolling-only layoutmsg '" .. forbidden .. "' leaked onto papyrus-tree: " .. lm_tree .. "\n")
          os.exit(1)
        end
      end

      -- Verify special workspace open blocks overview/scale plugin calls on underlying workspace.
      plugin_calls = {}
      rawset(_G.hl, "get_active_special_workspace", function() return { id = -99, special = true, tiled_layout = "papyrus" } end)
      bind_callbacks["SUPER + Tab"]()
      bind_callbacks["SUPER + SHIFT + comma"]()
      if #plugin_calls ~= 0 then
        io.stderr:write("HYPRLAND_LUA_ERROR: special workspace should block overview/scale calls, got: " .. table.concat(plugin_calls, ",") .. "\n")
        os.exit(1)
      end

      -- Verify native `leftscroll` workspace (WS 10) dispatch & GPU overview/scale wiring independently.
      plugin_calls = {}
      layout_msgs = {}
      rawset(_G.hl, "get_active_special_workspace", function() return nil end)
      rawset(_G.hl, "get_active_workspace", function() return { id = 10, tiled_layout = "leftscroll" } end)
      bind_callbacks["SUPER + left"]()
      bind_callbacks["SUPER + SHIFT + left"]()
      bind_callbacks["SUPER + SHIFT + up"]()
      bind_callbacks["SUPER + CTRL + left"]()
      bind_callbacks["SUPER + C"]()
      bind_callbacks["SUPER + SHIFT + C"]()
      bind_callbacks["SUPER + R"]()
      bind_callbacks["SUPER + ALT + R"]()
      bind_callbacks["SUPER + comma"]()
      bind_callbacks["SUPER + period"]()
      bind_callbacks["SUPER + Tab"]()
      bind_callbacks["SUPER + SHIFT + comma"]()
      bind_callbacks["SUPER + SHIFT + mouse_down"]()
      bind_callbacks["SUPER + SHIFT + mouse_up"]()
      local lm_ls = table.concat(layout_msgs, ",")
      local pc_ls = table.concat(plugin_calls, ",")
      for _, tok in ipairs({ "focus l", "movecol l", "movewin u", "resize -0.05", "consume_or_expel", "center", "resize +conf", "resize -conf", "consume", "expel" }) do
        if not lm_ls:find(tok, 1, true) then
          io.stderr:write("HYPRLAND_LUA_ERROR: expected leftscroll layoutmsg '" .. tok .. "' in: " .. lm_ls .. "\n")
          os.exit(1)
        end
      end
      for _, tok in ipairs({ "overview:toggle", "scale:incr:-0.05", "scale:incr:0.05" }) do
        if not pc_ls:find(tok, 1, true) then
          io.stderr:write("HYPRLAND_LUA_ERROR: expected leftscroll plugin call '" .. tok .. "' in: " .. pc_ls .. "\n")
          os.exit(1)
        end
      end

      -- Verify native Hyprland 0.57 cursor zoom binds (no pypr zoom) and `emptyn` forward workspace step.
      if sx_callbacks["super + slash"] ~= nil or bind_callbacks["SUPER + slash"] ~= nil then
        io.stderr:write("HYPRLAND_LUA_ERROR: dead dwindle SUPER + slash bind should be removed\n")
        os.exit(1)
      end
      if type(bind_callbacks["SUPER + SHIFT + bracketleft"]) ~= "function" or type(bind_callbacks["SUPER + SHIFT + bracketright"]) ~= "function" then
        io.stderr:write("HYPRLAND_LUA_ERROR: expected SUPER + SHIFT + bracketleft/bracketright workspace send binds\n")
        os.exit(1)
      end
      cursor_zoom_updates = {}
      rawset(_G.hl, "get_config", function() return 1.0 end)
      bind_callbacks["SUPER + Z"]()
      bind_callbacks["SUPER + SHIFT + Z"]()
      if #cursor_zoom_updates ~= 2 or cursor_zoom_updates[1] ~= 1.5 or cursor_zoom_updates[2] ~= 1.0 then
        io.stderr:write("HYPRLAND_LUA_ERROR: expected native cursor:zoom_factor updates {1.5, 1.0}\n")
        os.exit(1)
      end
      focus_targets = {}
      rawset(_G.hl, "get_active_workspace", function() return { id = 5, windows = 1, tiled_layout = "papyrus" } end)
      rawset(_G.hl, "get_workspaces", function() return { { id = 1, special = false }, { id = 5, special = false } } end)
      bind_callbacks["SUPER + bracketright"]()
      if focus_targets[1] ~= "6" then
        io.stderr:write("HYPRLAND_LUA_ERROR: expected SUPER + bracketright on WS 5 to target '6', got: " .. tostring(focus_targets[1]) .. "\n")
        os.exit(1)
      end
      focus_targets = {}
      rawset(_G.hl, "get_active_workspace", function() return { id = 6, windows = 1, tiled_layout = "papyrus" } end)
      bind_callbacks["SUPER + bracketright"]()
      if focus_targets[1] ~= "1" then
        io.stderr:write("HYPRLAND_LUA_ERROR: expected SUPER + bracketright on WS 6 to wrap to '1', got: " .. tostring(focus_targets[1]) .. "\n")
        os.exit(1)
      end

      -- Smoke-execute any compiled `hyprctl eval` callbacks in `hyprswhkdrc` to ensure zero nil-deref errors.
      rawset(_G.hl, "get_active_workspace", function() return { id = 1, windows = 1, tiled_layout = "papyrus" } end)
      for chain, fn in pairs(sx_callbacks) do
        local call_ok, call_err = pcall(fn)
        if not call_ok then
          io.stderr:write("HYPRLAND_LUA_ERROR: runtime error executing hyprswhkd eval '" .. chain .. "': " .. tostring(call_err) .. "\n")
          os.exit(1)
        end
      end

      -- End-to-end `pypr_focus_guard` event-sequence tests (reproducing exact Hyprland 5e21432 + Pyprland 3.4.6 call order).
      do
        local FFM = 1
        local KEYBIND = 2
        local DISPATCH_FOCUS = 4
        local CLICK_DOWN = 48
        local WORKSPACE_CHANGE = 2048
        local NEW_WINDOW = 65536

        local function emit(ev, ...)
          local list = event_handlers[ev]
          if not list then return end
          local snap = {}
          for i, f in ipairs(list) do snap[i] = f end
          for _, f in ipairs(snap) do f(...) end
        end

        local mon_hidpi = { x = 0, y = 0, width = 3840, height = 2160, scale = 2.0, mode = { width = 1920, height = 1080 } }
        local ws1 = { id = 1, name = "1:󰫢", special = false }
        local ws2 = { id = 2, name = "2:󰋘", special = false }
        local ws_scratch_term = { id = nil, name = "special:scratch_term", special = true }
        local ws_scratch_tuifm = { id = nil, name = "special:scratch_tuifm", special = true }

        local mock_ws = ws1
        local mock_active = nil
        local mock_wins = {}
        local focus_log = {}

        local function find_by_addr(addr)
          for _, w in ipairs(mock_wins) do
            if w.address == addr then return w end
          end
          return nil
        end

        local function set_active(w, reason)
          mock_active = w
          emit("window.active", w, reason)
        end

        rawset(_G.hl, "get_active_workspace", function() return mock_ws end)
        rawset(_G.hl, "get_active_window", function() return mock_active end)
        rawset(_G.hl, "get_windows", function() return mock_wins end)
        on_focus_window_dispatch = function(sel)
          local addr = sel:match("^address:(.+)$")
          table.insert(focus_log, addr or sel)
          local target = find_by_addr(addr)
          if target ~= nil then
            -- Reproduce Hyprland Actions::focus synchronous re-entrant window.active(target, DISPATCH_FOCUS).
            set_active(target, DISPATCH_FOCUS)
          end
        end

        local function flush_timers()
          local copy = pending_timers
          pending_timers = {}
          for _, t in ipairs(copy) do t.fn() end
        end

        local function assert_eq(got, exp, msg)
          if got ~= exp then
            io.stderr:write("HYPRLAND_LUA_ERROR: pypr_focus_guard " .. msg .. " (got=" .. tostring(got) .. ", expected=" .. tostring(exp) .. ")\n")
            os.exit(1)
          end
        end

        -- Scenario 1 & 2: Show from Window 2 with alterzorder FFM bounce onto Window 1, then toggle hide
        -- with off-screen slide FFM + post-hide stray FFM -> restores Window 2 synchronously and blocks stray FFM.
        local w1 = { address = "0x1001", class = "kitty", workspace = ws1, focus_history_id = 1, at = { x = 7, y = 40 }, size = { x = 822, y = 1000 }, monitor = mon_hidpi }
        local w2 = { address = "0x1002", class = "brave-browser", workspace = ws1, focus_history_id = 0, at = { x = 833, y = 40 }, size = { x = 822, y = 1000 }, monitor = mon_hidpi }
        local w3 = { address = "0x1003", class = "emacs", workspace = ws1, focus_history_id = 2, at = { x = 1660, y = 40 }, size = { x = 822, y = 1000 }, monitor = mon_hidpi }
        local scratch = { address = "0x9001", class = "kitty-dropterm", workspace = ws_scratch_term, focus_history_id = 9, at = { x = 288, y = 162 }, size = { x = 1344, y = 756 }, monitor = mon_hidpi }
        mock_wins = { w1, w2, w3, scratch }
        mock_ws = ws1
        set_active(w1, KEYBIND)
        set_active(w2, KEYBIND)

        -- SHOW sequence: movetoworkspacesilent ws1 -> alterzorder top (spurious FFM to w1!) -> focuswindow(scratch)
        scratch.workspace = ws1
        scratch.at = { x = 288, y = 162 }
        emit("window.move_to_workspace", scratch, ws1)
        set_active(w1, FFM) -- alterzorder simulateMouseMovement pollution before scratch focuses
        set_active(scratch, DISPATCH_FOCUS)

        -- HIDE sequence: movewindowpixel off-screen (top) -> stray FFM during 190ms slide -> movetoworkspacesilent special
        scratch.at = { x = 288, y = -1130 }
        set_active(w1, FFM) -- spurious FFM while scratchpad is mid-slide off-screen
        focus_log = {}
        pending_timers = {}
        scratch.workspace = ws_scratch_term
        emit("window.move_to_workspace", scratch, ws_scratch_term)
        -- Must synchronously focus w2 BEFORE Actions::moveToWorkspace line 414 runs!
        assert_eq(mock_active and mock_active.address, "0x1002", "hide synchronously restores Window 2")
        assert_eq(focus_log[1], "0x1002", "first dispatched focus target is Window 2")
        assert_eq(#pending_timers, 2, "settle timers survive re-entrant DISPATCH_FOCUS")
        -- Post-hide stray FFM within 120ms settle window must snap right back to w2.
        set_active(w1, FFM)
        assert_eq(mock_active and mock_active.address, "0x1002", "post-hide stray FFM snapped back to Window 2")
        flush_timers()
        assert_eq(mock_active and mock_active.address, "0x1002", "Window 2 remains focused after settle timers")

        -- Scenario 3: Intentional click onto Window 3 while scratchpad is stationary -> unfocus="hide" keeps Window 3.
        scratch.workspace = ws1
        scratch.at = { x = 288, y = 162 }
        emit("window.move_to_workspace", scratch, ws1)
        set_active(scratch, DISPATCH_FOCUS)
        set_active(w3, CLICK_DOWN)
        scratch.workspace = ws_scratch_term
        emit("window.move_to_workspace", scratch, ws_scratch_term)
        flush_timers()
        assert_eq(mock_active and mock_active.address, "0x1003", "intentional click onto Window 3 preserved on unfocus hide")

        -- Scenario 4: Lazy `tuifm` (Luciole) first launch without dedicated class (NEW_WINDOW -> Scratch.initialize() -> show -> hide).
        set_active(w2, KEYBIND)
        local tuifm = { address = "0x9002", class = "dev.noctalia.luciole", workspace = ws1, focus_history_id = 0, at = { x = 336, y = 189 }, size = { x = 1248, y = 702 }, monitor = mon_hidpi }
        table.insert(mock_wins, tuifm)
        set_active(tuifm, NEW_WINDOW)
        -- Scratch.initialize() moves tuifm to special:scratch_tuifm (must NOT arm settle timers fighting run_show).
        pending_timers = {}
        tuifm.workspace = ws_scratch_tuifm
        emit("window.move_to_workspace", tuifm, ws_scratch_tuifm)
        assert_eq(#pending_timers, 0, "tuifm initial Scratch.initialize() does not arm post-hide settle timers")
        assert_eq(mock_active and mock_active.address, "0x1002", "tuifm init pre-empts getFirstWindow back to Window 2")
        -- Now Pyprland shows tuifm on ws1, then hides it -> must restore Window 2.
        tuifm.workspace = ws1
        emit("window.move_to_workspace", tuifm, ws1)
        set_active(tuifm, DISPATCH_FOCUS)
        tuifm.at = { x = 336, y = 1130 } -- fromBottom off-screen on 1920x1080 logical (3840x2160 @ 2.0x HiDPI!)
        set_active(w1, FFM) -- slide-out FFM must be ignored (tests HiDPI mon.mode logical height!)
        tuifm.workspace = ws_scratch_tuifm
        emit("window.move_to_workspace", tuifm, ws_scratch_tuifm)
        flush_timers()
        assert_eq(mock_active and mock_active.address, "0x1002", "lazy tuifm first hide restores Window 2 (and ignores HiDPI fromBottom FFM)")

        -- Scenario 5: Workspace switch while pinned scratchpad is open -> hiding on WS 2 restores WS 2's active window.
        local w2_a = { address = "0x2001", class = "kitty", workspace = ws2, focus_history_id = 1, at = { x = 7, y = 40 }, size = { x = 822, y = 1000 }, monitor = mon_hidpi }
        local w2_b = { address = "0x2002", class = "brave-browser", workspace = ws2, focus_history_id = 0, at = { x = 833, y = 40 }, size = { x = 822, y = 1000 }, monitor = mon_hidpi }
        table.insert(mock_wins, w2_a)
        table.insert(mock_wins, w2_b)
        scratch.workspace = ws1
        scratch.at = { x = 288, y = 162 }
        emit("window.move_to_workspace", scratch, ws1)
        set_active(scratch, DISPATCH_FOCUS)
        mock_ws = ws2
        set_active(w2_b, WORKSPACE_CHANGE)
        scratch.workspace = ws_scratch_term
        emit("window.move_to_workspace", scratch, ws_scratch_term)
        flush_timers()
        assert_eq(mock_active and mock_active.address, "0x2002", "cross-workspace hide preserves WS 2 active window")

        -- Scenario 6: Solo left-leaning Window 1 -> show & hide restores Window 1 cleanly.
        mock_ws = ws1
        mock_wins = { w1, scratch }
        set_active(w1, KEYBIND)
        scratch.workspace = ws1
        scratch.at = { x = 288, y = 162 }
        emit("window.move_to_workspace", scratch, ws1)
        set_active(scratch, DISPATCH_FOCUS)
        scratch.at = { x = 288, y = -1130 }
        focus_log = {}
        scratch.workspace = ws_scratch_term
        emit("window.move_to_workspace", scratch, ws_scratch_term)
        flush_timers()
        assert_eq(mock_active and mock_active.address, "0x1001", "solo left-leaning Window 1 restored on hide")
        assert_eq(focus_log[1], "0x1001", "solo left-leaning Window 1 focused via hl.dsp.focus (warps cursor back off empty desktop)")

        -- Scenario 7: Fresh `hyprctl reload` (re-executing chunk with existing windows seeded via focus_history_id).
        local saved_counts = {}
        for ck, cv in pairs(counts) do saved_counts[ck] = cv end
        local saved_dup_binds = #duplicate_binds
        rawset(_G.hl, "plugin", nil)
        rawset(_G.hl, "get_config", nil)
        rawset(_G.hl, "get_workspaces", nil)
        rawset(_G.hl, "get_active_special_workspace", nil)
        mock_ws = ws1
        w1.focus_history_id = 2
        w2.focus_history_id = 0
        mock_wins = { w1, w2, scratch }
        mock_active = scratch
        event_handlers = {}
        pending_timers = {}
        local reload_ok, reload_err = pcall(chunk)
        for ck, cv in pairs(saved_counts) do counts[ck] = cv end
        while #duplicate_binds > saved_dup_binds do table.remove(duplicate_binds) end
        if not reload_ok then
          io.stderr:write("HYPRLAND_LUA_ERROR: reload chunk failed: " .. tostring(reload_err) .. "\n")
          os.exit(1)
        end
        scratch.workspace = ws_scratch_term
        emit("window.move_to_workspace", scratch, ws_scratch_term)
        flush_timers()
        assert_eq(mock_active and mock_active.address, "0x1002", "fresh reload seeded via focus_history_id restores Window 2")

        on_focus_window_dispatch = nil
        rawset(_G.hl, "get_windows", nil)
        rawset(_G.hl, "get_active_window", nil)
      end

      -- End-to-end `browser_popup_center` scenarios (Brave/Brave Origin, Zen, Schizofox OAuth popups + file pickers).
      do
        local mock_wins = {}
        local win_ops = {}
        local mon_1080 = { x = 0, y = 0, width = 3840, height = 2160, scale = 2.0, mode = { width = 1920, height = 1080 } }
        local mon_720 = { x = 0, y = 0, width = 2560, height = 1440, scale = 2.0, mode = { width = 1280, height = 720 } }

        local function find_by_sel(sel)
          local addr = tostring(sel or ""):match("^address:(.+)$") or tostring(sel or "")
          for _, win in ipairs(mock_wins) do
            if win.address == addr then return win end
          end
          return nil
        end

        local function emit(ev, ...)
          local list = event_handlers[ev] or {}
          local copy = {}
          for i = 1, #list do copy[i] = list[i] end
          for i = 1, #copy do copy[i](...) end
        end

        local function flush_up_to(max_ms)
          local remaining = {}
          local batch = pending_timers
          pending_timers = {}
          for _, t in ipairs(batch) do
            if max_ms == nil or (t.timeout or 0) <= max_ms then
              t.fn()
            else
              table.insert(remaining, t)
            end
          end
          for _, t in ipairs(pending_timers) do table.insert(remaining, t) end
          pending_timers = remaining
        end

        local function assert_eq(actual, expected, msg)
          if actual ~= expected then
            io.stderr:write("HYPRLAND_LUA_ERROR: browser_popup_center " .. msg .. ": expected " .. tostring(expected) .. ", got " .. tostring(actual) .. "\n")
            os.exit(1)
          end
        end

        local function count_ops(op, addr)
          local n = 0
          local sel = "address:" .. tostring(addr)
          for _, e in ipairs(win_ops) do
            if e.__win_op == op and e.window == sel then n = n + 1 end
          end
          return n
        end

        local function last_op(op, addr)
          local sel = "address:" .. tostring(addr)
          local res = nil
          for _, e in ipairs(win_ops) do
            if e.__win_op == op and e.window == sel then res = e end
          end
          return res
        end

        rawset(_G.hl, "get_windows", function() return mock_wins end)
        on_window_dispatch = function(ev)
          table.insert(win_ops, ev)
          local w = find_by_sel(ev.window)
          if w ~= nil and ev.__win_op == "float" then
            if ev.action == "set" then w.floating = true
            elseif ev.action == "unset" then w.floating = false end
          elseif w ~= nil and ev.__win_op == "resize" then
            w.size = { x = ev.x, y = ev.y }
          end
        end

        -- Scenario 1: Website file picker (`dev.noctalia.luciole-chooser`, `xdg-desktop-portal-gtk`, `"Choose Files"`).
        pending_timers = {}
        win_ops = {}
        local chooser = { address = "0x5001", class = "dev.noctalia.luciole-chooser", initial_title = "Open Files", title = "Open Files", floating = true, pinned = false, size = { x = 600, y = 800 }, monitor = mon_1080 }
        local gtk_picker = { address = "0x5002", class = "org.freedesktop.impl.portal.desktop.gtk", initial_title = "Choose Files", title = "Choose Files", floating = false, pinned = false, size = { x = 800, y = 600 }, monitor = mon_1080 }
        mock_wins = { chooser, gtk_picker }
        emit("window.open", chooser)
        emit("window.open", gtk_picker)
        flush_up_to(200)
        assert_eq(chooser.floating, true, "luciole-chooser stays floating")
        assert_eq(count_ops("center", "0x5001"), 3, "luciole-chooser centered at 0/30/120ms")
        assert_eq(count_ops("resize", "0x5001"), 0, "luciole-chooser keeps its 600x800 rule size")
        assert_eq(gtk_picker.floating, true, "gtk portal picker forced floating")
        assert_eq(count_ops("center", "0x5002"), 3, "gtk portal picker centered at 0/30/120ms")

        -- Scenario 2: Brave Google Sign-In via `Untitled - Brave` -> `accounts.google.com` on 720p laptop (height clamped to 640).
        pending_timers = {}
        win_ops = {}
        local brave_oauth = { address = "0x5010", class = "Brave-browser", initial_title = "Untitled - Brave", title = "Untitled - Brave", floating = true, pinned = false, size = { x = 1280, y = 684 }, monitor = mon_720 }
        mock_wins = { brave_oauth }
        emit("window.open", brave_oauth)
        brave_oauth.title = "https://accounts.google.com/o/oauth2/auth"
        emit("window.title", brave_oauth)
        flush_up_to(200)
        assert_eq(brave_oauth.floating, true, "Brave Google OAuth popup stays floating")
        local r_brave = last_op("resize", "0x5010")
        assert_eq(r_brave and r_brave.x, 550, "Brave OAuth popup resized width=550")
        assert_eq(r_brave and r_brave.y, 640, "Brave OAuth popup height clamped to 720-80=640 on 720p")
        assert_eq(count_ops("center", "0x5010") >= 3, true, "Brave OAuth popup centered on monitor")

        -- Scenario 3: Normal Brave Ctrl+N (`Untitled - Brave` -> `New Tab - Brave`) unfloats cleanly back to tiling.
        pending_timers = {}
        win_ops = {}
        local brave_normal = { address = "0x5011", class = "brave-origin", initial_title = "Untitled - Brave Origin", title = "Untitled - Brave Origin", floating = true, pinned = false, monitor = mon_1080 }
        mock_wins = { brave_normal }
        emit("window.open", brave_normal)
        brave_normal.title = "New Tab - Brave Origin"
        emit("window.title", brave_normal)
        assert_eq(brave_normal.floating, false, "Normal Brave Origin Ctrl+N unfloats on New Tab")

        -- Scenario 4: Zen Browser (`zen-beta`) & Schizofox (`firefox`) delayed OAuth popup float, resize 550x720, and center.
        pending_timers = {}
        win_ops = {}
        local zen_oauth = { address = "0x5020", class = "zen-beta", initial_title = "Zen Browser", title = "Zen Browser", floating = false, pinned = false, monitor = mon_1080 }
        local schizo_oauth = { address = "0x5021", class = "firefox", initial_title = "Mozilla Firefox", title = "Mozilla Firefox", floating = false, pinned = false, monitor = mon_1080 }
        mock_wins = { zen_oauth, schizo_oauth }
        emit("window.open", zen_oauth)
        emit("window.open", schizo_oauth)
        zen_oauth.title = "Sign in - Google Accounts — Zen Browser"
        emit("window.title", zen_oauth)
        schizo_oauth.title = "GitHub Login — Schizofox"
        emit("window.title", schizo_oauth)
        flush_up_to(200)
        assert_eq(zen_oauth.floating, true, "Zen delayed OAuth popup floats")
        assert_eq(last_op("resize", "0x5020").y, 720, "Zen OAuth popup resized to 550x720 on 1080p")
        assert_eq(count_ops("center", "0x5020"), 3, "Zen OAuth popup centered on monitor")
        assert_eq(schizo_oauth.floating, true, "Schizofox delayed Login popup floats")
        assert_eq(last_op("resize", "0x5021").y, 720, "Schizofox Login popup resized to 550x720 on 1080p")
        assert_eq(count_ops("center", "0x5021"), 3, "Schizofox Login popup centered on monitor")

        -- Scenario 5: Already-floating child popup centers, while Picture-in-Picture is NEVER recentered.
        pending_timers = {}
        win_ops = {}
        local child_dlg = { address = "0x5030", class = "app.zen_browser.zen", initial_title = "Authentication Required", title = "Authentication Required", floating = true, pinned = false, monitor = mon_1080 }
        local pip_win = { address = "0x5031", class = "zen-beta", initial_title = "Picture-in-Picture", title = "Picture-in-Picture", floating = true, pinned = true, monitor = mon_1080 }
        mock_wins = { child_dlg, pip_win }
        emit("window.open", child_dlg)
        emit("window.open", pip_win)
        flush_up_to(200)
        assert_eq(count_ops("center", "0x5030"), 3, "Floating browser auth dialog centered on monitor")
        assert_eq(count_ops("center", "0x5031"), 0, "Picture-in-Picture NOT recentered")

        -- Scenario 6: Normal browser window navigating to Google Sign-In AFTER 5s expiry does NOT float.
        pending_timers = {}
        win_ops = {}
        local late_tab = { address = "0x5040", class = "zen-beta", initial_title = "about:blank", title = "about:blank", floating = false, pinned = false, monitor = mon_1080 }
        mock_wins = { late_tab }
        emit("window.open", late_tab)
        flush_up_to(5000)
        late_tab.title = "Sign in - Google Accounts — Zen Browser"
        emit("window.title", late_tab)
        assert_eq(late_tab.floating, false, "Normal browser tab does not float after 5s title-watcher expiry")

        -- Scenario 7: Title-only file dialogs (without picker class) float & center at 0/30/120ms.
        pending_timers = {}
        win_ops = {}
        local title_dlg_1 = { address = "0x5050", class = "custom-app", initial_title = "Choose Files", title = "Choose Files", floating = false, pinned = false, monitor = mon_1080 }
        local title_dlg_2 = { address = "0x5051", class = "custom-app", initial_title = "Select a File", title = "Select a File", floating = false, pinned = false, monitor = mon_1080 }
        local title_dlg_3 = { address = "0x5052", class = "custom-app", initial_title = "Select Folder", title = "Select Folder", floating = false, pinned = false, monitor = mon_1080 }
        mock_wins = { title_dlg_1, title_dlg_2, title_dlg_3 }
        emit("window.open", title_dlg_1)
        emit("window.open", title_dlg_2)
        emit("window.open", title_dlg_3)
        flush_up_to(200)
        assert_eq(title_dlg_1.floating, true, "Title-only Choose Files floats")
        assert_eq(count_ops("center", "0x5050"), 3, "Title-only Choose Files centered at 0/30/120ms")
        assert_eq(title_dlg_2.floating, true, "Title-only Select a File floats")
        assert_eq(count_ops("center", "0x5051"), 3, "Title-only Select a File centered at 0/30/120ms")
        assert_eq(title_dlg_3.floating, true, "Title-only Select Folder floats")
        assert_eq(count_ops("center", "0x5052"), 3, "Title-only Select Folder centered at 0/30/120ms")

        -- Scenario 8: Transient https:// title stays armed, then floats, resizes 550x720, and centers on OAuth title.
        pending_timers = {}
        win_ops = {}
        local transient_oauth = { address = "0x5060", class = "zen-beta", initial_title = "about:blank", title = "about:blank", floating = false, pinned = false, monitor = mon_1080 }
        mock_wins = { transient_oauth }
        emit("window.open", transient_oauth)
        transient_oauth.title = "https://example.com/auth"
        emit("window.title", transient_oauth)
        assert_eq(transient_oauth.floating, false, "Transient https:// URL stays armed without premature float")
        transient_oauth.title = "Sign in - Google Accounts"
        emit("window.title", transient_oauth)
        flush_up_to(200)
        assert_eq(transient_oauth.floating, true, "Transient https:// window floats on Sign in - Google Accounts")
        assert_eq(last_op("resize", "0x5060").x, 550, "Transient https:// OAuth resized width=550")
        assert_eq(last_op("resize", "0x5060").y, 720, "Transient https:// OAuth resized height=720 on 1080p")
        assert_eq(count_ops("center", "0x5060"), 3, "Transient https:// OAuth centered at 0/30/120ms")

        -- Scenario 9: False-positive substring guard (Designing / Cataloging) unfloats cleanly.
        pending_timers = {}
        win_ops = {}
        local fp_design = { address = "0x5070", class = "Brave-browser", initial_title = "Untitled - Brave", title = "Untitled - Brave", floating = true, pinned = false, monitor = mon_1080 }
        local fp_catalog = { address = "0x5071", class = "Brave-browser", initial_title = "Untitled - Brave", title = "Untitled - Brave", floating = true, pinned = false, monitor = mon_1080 }
        mock_wins = { fp_design, fp_catalog }
        emit("window.open", fp_design)
        emit("window.open", fp_catalog)
        fp_design.title = "Designing a Logo - Brave"
        emit("window.title", fp_design)
        fp_catalog.title = "Cataloging Books - Brave"
        emit("window.title", fp_catalog)
        assert_eq(fp_design.floating, false, "Designing a Logo - Brave unfloats cleanly")
        assert_eq(fp_catalog.floating, false, "Cataloging Books - Brave unfloats cleanly")

        -- Scenario 10: Slow Untitled - Brave still on about:blank - Brave unfloats at 5000ms timeout.
        pending_timers = {}
        win_ops = {}
        local slow_brave = { address = "0x5080", class = "Brave-browser", initial_title = "Untitled - Brave", title = "Untitled - Brave", floating = true, pinned = false, monitor = mon_1080 }
        mock_wins = { slow_brave }
        emit("window.open", slow_brave)
        slow_brave.title = "about:blank - Brave"
        emit("window.title", slow_brave)
        assert_eq(slow_brave.floating, true, "Slow Brave stays floating while transient before timeout")
        flush_up_to(5000)
        assert_eq(slow_brave.floating, false, "Slow Untitled - Brave unfloats at 5000ms timeout")

        on_window_dispatch = nil
        rawset(_G.hl, "get_windows", nil)
      end

      rawset(_G.hl, "get_config", nil)
      rawset(_G.hl, "get_workspaces", nil)
      rawset(_G.hl, "plugin", nil)
      rawset(_G.hl, "get_active_special_workspace", nil)
      rawset(_G.hl, "get_active_workspace", nil)
    end

    print(string.format(
      '{"status":"HYPRLAND_LUA_RUNTIME_OK","plugins":%d,"binds":%d,"hyprswhkd_hotkeys":%d,"hyprswhkd_evals":%d,"configs":%d,"envs":%d,"monitors":%d,"rules":%d,"hooks":%d,"duplicate_binds":%d,"papyrus_wiring":"PASS"}',
      counts.plugins, counts.binds, sx_count, sx_eval_count, counts.configs, counts.envs, counts.monitors, counts.rules, counts.hooks, #duplicate_binds
    ))
  '';
in
  pkgs.runCommandLocal "check-hyprland-lua-runtime" {
    nativeBuildInputs = [hyprswhkdCli pkgs.lua pkgs.jq];
  } ''
    set -euo pipefail
    export XKB_CONFIG_ROOT="${pkgs.xkeyboard_config}/share/X11/xkb"
    luac -p "${aevoraHyprLua}"
    luac -p "${zephyrusHyprLua}"

    to_lua_table() {
      local rc="$1"
      local out_lua="$2"
      hyprswhkd --check --strict-warnings --dump-json -c "$rc" \
        | jq -r '"return {\n" + (.hotkeys | map("  { chain = " + (.chain | @json) + ", command = " + (.command | @json) + " },") | join("\n")) + "\n}"' \
        > "$out_lua"
    }

    to_lua_table "${aevoraHyprswhkdrc}" "$TMPDIR/aevora-hyprswhkd.lua"
    to_lua_table "${zephyrusHyprswhkdrc}" "$TMPDIR/zephyrus-hyprswhkd.lua"

    lua "${harness}" "${aevoraHyprLua}" "$TMPDIR/aevora-hyprswhkd.lua" | tee "$TMPDIR/aevora.json"
    lua "${harness}" "${zephyrusHyprLua}" "$TMPDIR/zephyrus-hyprswhkd.lua" | tee "$TMPDIR/zephyrus.json"
    jq -e '.status == "HYPRLAND_LUA_RUNTIME_OK" and .binds > 130 and .hyprswhkd_hotkeys == 36 and .hyprswhkd_evals == 0 and .configs > 0 and .duplicate_binds == 0 and .papyrus_wiring == "PASS"' "$TMPDIR/aevora.json" >/dev/null
    jq -e '.status == "HYPRLAND_LUA_RUNTIME_OK" and .binds > 130 and .hyprswhkd_hotkeys == 36 and .hyprswhkd_evals == 0 and .configs > 0 and .duplicate_binds == 0 and .papyrus_wiring == "PASS"' "$TMPDIR/zephyrus.json" >/dev/null
    jq -s '{aevora: .[0], zephyrus: .[1]}' "$TMPDIR/aevora.json" "$TMPDIR/zephyrus.json" > "$out"
  ''
