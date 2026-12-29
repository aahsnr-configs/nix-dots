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
          elseif path == "hl.layout.register" then
            if type(args[1]) == "string" and type(args[2]) == "table" then
              registered_layouts[args[1]] = args[2]
            end
            counts.other = counts.other + 1
          elseif path == "hl.plugin.load" then
            counts.plugins = counts.plugins + 1
          elseif path == "hl.config" then
            counts.configs = counts.configs + 1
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
          elseif path:match("rule$") then
            counts.rules = counts.rules + 1
          elseif path == "hl.on" then
            counts.hooks = counts.hooks + 1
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
    if (sx_cmds["super + shift + Return"] or "") ~= "pypr-toggle term" or (sx_cmds["super + p ; t"] or "") ~= "pypr-toggle term" or (sx_cmds["super + ctrl + b"] or "") ~= "pypr expose" then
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
      rawset(_G.hl, "get_active_workspace", function() return { id = 5, windows = 1, tiled_layout = "papyrus-tree" } end)
      rawset(_G.hl, "get_workspaces", function() return { { id = 1, special = false }, { id = 5, special = false } } end)
      bind_callbacks["SUPER + bracketright"]()
      if focus_targets[1] ~= "emptyn" then
        io.stderr:write("HYPRLAND_LUA_ERROR: expected SUPER + bracketright on last occupied WS to target 'emptyn', got: " .. tostring(focus_targets[1]) .. "\n")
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
    jq -e '.status == "HYPRLAND_LUA_RUNTIME_OK" and .binds > 140 and .hyprswhkd_hotkeys == 36 and .hyprswhkd_evals == 0 and .configs > 0 and .duplicate_binds == 0 and .papyrus_wiring == "PASS"' "$TMPDIR/aevora.json" >/dev/null
    jq -e '.status == "HYPRLAND_LUA_RUNTIME_OK" and .binds > 140 and .hyprswhkd_hotkeys == 36 and .hyprswhkd_evals == 0 and .configs > 0 and .duplicate_binds == 0 and .papyrus_wiring == "PASS"' "$TMPDIR/zephyrus.json" >/dev/null
    jq -s '{aevora: .[0], zephyrus: .[1]}' "$TMPDIR/aevora.json" "$TMPDIR/zephyrus.json" > "$out"
  ''
