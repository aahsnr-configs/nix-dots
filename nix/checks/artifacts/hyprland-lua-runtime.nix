# Pillar 2: Hyprland Lua syntax (`luac -p`) + Mock `hl.*` Lua VM Runtime Verifier.
# Executes both aevora's and zephyrus's real generated `hyprland.lua` inside a sandboxed
# Lua runtime to catch nil-derefs, bad helper calls, broken plugin config blocks (`hy3`,
# `scrolloverview`), and duplicate keybinds in <1 second.
{
  pkgs,
  aevoraHm,
  zephyrusHm,
}: let
  # Strip store-path string context so checking `hyprland.lua` does NOT pull
  # Hyprland/Qt/Wayland GUI closures (drops closure from ~2,500 drvs to ~10).
  aevoraHyprLua = pkgs.writeText "aevora-hyprland.lua" (
    builtins.unsafeDiscardStringContext aevoraHm.xdg.configFile."hypr/hyprland.lua".text
  );
  zephyrusHyprLua = pkgs.writeText "zephyrus-hyprland.lua" (
    builtins.unsafeDiscardStringContext zephyrusHm.xdg.configFile."hypr/hyprland.lua".text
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
    local duplicate_binds = {}
    local current_submap = nil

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
      on = true,
      permission = true,
      plugin = true,
      source = true,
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
              if seen_binds[scoped_key] == 2 then
                table.insert(duplicate_binds, scoped_key)
              end
            end
          elseif path == "hl.plugin.load" then
            counts.plugins = counts.plugins + 1
          elseif path == "hl.config" then
            counts.configs = counts.configs + 1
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
    if counts.plugins < 1 then
      io.stderr:write("HYPRLAND_LUA_ERROR: expected >=1 hl.plugin.load() calls (hy3)\n")
      os.exit(1)
    end

    if #duplicate_binds > 0 then
      io.stderr:write("HYPRLAND_LUA_ERROR: duplicate keybinds detected: " .. table.concat(duplicate_binds, ", ") .. "\n")
      os.exit(1)
    end

    print(string.format(
      '{"status":"HYPRLAND_LUA_RUNTIME_OK","plugins":%d,"binds":%d,"submaps":%d,"submap_binds":%d,"configs":%d,"envs":%d,"monitors":%d,"rules":%d,"hooks":%d,"duplicate_binds":%d}',
      counts.plugins, counts.binds, counts.submaps, counts.submap_binds, counts.configs, counts.envs, counts.monitors, counts.rules, counts.hooks, #duplicate_binds
    ))
  '';
in
  pkgs.runCommandLocal "check-hyprland-lua-runtime" {
    nativeBuildInputs = [pkgs.lua pkgs.jq];
  } ''
    set -euo pipefail
    luac -p "${aevoraHyprLua}"
    luac -p "${zephyrusHyprLua}"
    lua "${harness}" "${aevoraHyprLua}" | tee "$TMPDIR/aevora.json"
    lua "${harness}" "${zephyrusHyprLua}" | tee "$TMPDIR/zephyrus.json"
    jq -e '.status == "HYPRLAND_LUA_RUNTIME_OK" and .binds > 0 and .submaps > 0 and .submap_binds > 0 and .configs > 0 and .duplicate_binds == 0' "$TMPDIR/aevora.json" >/dev/null
    jq -e '.status == "HYPRLAND_LUA_RUNTIME_OK" and .binds > 0 and .submaps > 0 and .submap_binds > 0 and .configs > 0 and .duplicate_binds == 0' "$TMPDIR/zephyrus.json" >/dev/null
    jq -s '{aevora: .[0], zephyrus: .[1]}' "$TMPDIR/aevora.json" "$TMPDIR/zephyrus.json" > "$out"
  ''
