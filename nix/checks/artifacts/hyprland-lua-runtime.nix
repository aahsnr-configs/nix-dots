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

    local function mkProxy(path)
      return setmetatable({}, {
        __index = function(_, k)
          return mkProxy(path .. "." .. tostring(k))
        end,
        __call = function(_, ...)
          local args = { ... }
          if path:match("^hl%.bind") then
            counts.binds = counts.binds + 1
            local key = tostring(args[1] or "")
            if key ~= "" then
              seen_binds[key] = (seen_binds[key] or 0) + 1
              if seen_binds[key] == 2 then
                table.insert(duplicate_binds, key)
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

    _G.hl = mkProxy("hl")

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
    if counts.plugins < 2 then
      io.stderr:write("HYPRLAND_LUA_ERROR: expected >=2 hl.plugin.load() calls (hy3 + scrolloverview)\n")
      os.exit(1)
    end

    if #duplicate_binds > 0 then
      io.stderr:write("HYPRLAND_LUA_ERROR: duplicate keybinds detected: " .. table.concat(duplicate_binds, ", ") .. "\n")
      os.exit(1)
    end

    print(string.format(
      '{"status":"HYPRLAND_LUA_RUNTIME_OK","plugins":%d,"binds":%d,"configs":%d,"envs":%d,"monitors":%d,"rules":%d,"hooks":%d,"duplicate_binds":%d}',
      counts.plugins, counts.binds, counts.configs, counts.envs, counts.monitors, counts.rules, counts.hooks, #duplicate_binds
    ))
  '';
in
  pkgs.runCommandLocal "check-hyprland-lua-runtime" {
    nativeBuildInputs = [pkgs.lua pkgs.jq];
  } ''
    set -euo pipefail
    luac -p "${aevoraHyprLua}"
    luac -p "${zephyrusHyprLua}"
    lua "${harness}" "${aevoraHyprLua}" | tee "$out.aevora"
    lua "${harness}" "${zephyrusHyprLua}" | tee "$out.zephyrus"
    jq -e '.status == "HYPRLAND_LUA_RUNTIME_OK" and .binds > 0 and .configs > 0 and .duplicate_binds == 0' "$out.aevora" >/dev/null
    jq -e '.status == "HYPRLAND_LUA_RUNTIME_OK" and .binds > 0 and .configs > 0 and .duplicate_binds == 0' "$out.zephyrus" >/dev/null
    jq -s '{aevora: .[0], zephyrus: .[1]}' "$out.aevora" "$out.zephyrus" > "$out"
  ''
