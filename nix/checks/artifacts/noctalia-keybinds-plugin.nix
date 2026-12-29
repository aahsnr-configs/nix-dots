# Pillar 2: Pure validation for the custom local Noctalia v5 keybindings dashboard plugin
# (`nixdots/keybinds`). Verifies catalog/manifest TOML schema, launcher category sync,
# bijective translations, curated `bindings.json` integrity, Home Manager wiring on both
# `aevora` and `zephyrus`, and executes `panel.luau` + `launcher.luau` in a strict mock
# Noctalia v5 Lua VM checking exhaustive `noctalia.d.luau` UI props and color roles.
{
  pkgs,
  aevoraHm,
  zephyrusHm,
}: let
  localPlugins = pkgs.callPackage ../../../modules/home/noctalia/plugins/keybinds {};

  hasLocalWiring = hm: let
    plugins = hm.programs.noctalia.settings.plugins or {};
    enabled = plugins.enabled or [];
    sources = plugins.source or [];
  in
    builtins.elem "nixdots/keybinds" enabled
    && builtins.any (s: (s.name or "") == "local" && (s.kind or "") == "path" && (s.enabled or false) == true) sources;

  aevoraWired = hasLocalWiring aevoraHm;
  zephyrusWired = hasLocalWiring zephyrusHm;

  validator = pkgs.writeText "validate-noctalia-keybinds-plugin.py" ''
    import json
    import re
    import sys
    import tomllib
    from pathlib import Path

    root = Path(sys.argv[1])
    mock_lua_path = Path(sys.argv[2])
    summary_path = Path(sys.argv[3])

    catalog_path = root / "catalog.toml"
    plugin_dir = root / "keybinds"
    manifest_path = plugin_dir / "plugin.toml"
    bindings_path = plugin_dir / "bindings.json"
    en_json_path = plugin_dir / "translations" / "en.json"

    for p in (catalog_path, manifest_path, bindings_path, en_json_path):
        assert p.is_file(), f"Missing required plugin file: {p}"

    catalog = tomllib.loads(catalog_path.read_text(encoding="utf-8"))
    plugins = catalog.get("plugin", [])
    assert len(plugins) == 1 and plugins[0].get("id") == "nixdots/keybinds", catalog
    assert plugins[0].get("plugin_api") == 32, plugins[0]

    manifest = tomllib.loads(manifest_path.read_text(encoding="utf-8"))
    assert manifest.get("id") == "nixdots/keybinds", manifest
    api = manifest.get("plugin_api")
    assert isinstance(api, int) and 3 <= api <= 59, f"Unsupported plugin_api: {api}"
    assert manifest.get("version") == plugins[0].get("version"), "Version mismatch between catalog and plugin.toml"

    # Verify all declared entry scripts exist and are non-empty.
    entry_texts = {}
    for section in ("panel", "launcher_provider", "widget", "shortcut", "desktop_widget", "service", "layer"):
        for item in manifest.get(section, []):
            entry = item.get("entry")
            assert entry, f"Missing entry in {section}: {item}"
            entry_path = plugin_dir / entry
            assert entry_path.is_file() and entry_path.stat().st_size > 0, f"Invalid entry script: {entry_path}"
            entry_texts[entry] = entry_path.read_text(encoding="utf-8")

    # Verify panel declaration matches expected popup contract.
    panels = manifest.get("panel", [])
    assert len(panels) == 1 and panels[0].get("id") == "panel", panels
    assert panels[0].get("placement") == "floating" and panels[0].get("position") == "center", panels[0]
    assert panels[0].get("capture_keys") == ["Tab", "Shift+Tab"], panels[0]

    launchers = manifest.get("launcher_provider", [])
    assert len(launchers) == 1 and launchers[0].get("prefix") == "keys", launchers
    launcher_cats = launchers[0].get("category", [])

    # Verify translations JSON parses cleanly and matches every noctalia.tr(...) call bijectively.
    tr = json.loads(en_json_path.read_text(encoding="utf-8"))

    def flatten_tr(obj, prefix=""):
        out = {}
        for k, v in obj.items():
            full = f"{prefix}.{k}" if prefix else k
            if isinstance(v, dict):
                out.update(flatten_tr(v, full))
            else:
                assert isinstance(v, str) and v.strip(), f"Empty translation value for {full}"
                out[full] = v
        return out

    tr_flat = flatten_tr(tr)
    used_tr = set()
    for text in entry_texts.values():
        used_tr.update(re.findall(r'noctalia\.tr\(\s*"([^"]+)"', text))
    missing_tr = sorted(used_tr - set(tr_flat.keys()))
    unused_tr = sorted(set(tr_flat.keys()) - used_tr)
    assert not missing_tr, f"Missing translation keys in en.json: {missing_tr}"
    assert not unused_tr, f"Unused dead translation keys in en.json: {unused_tr}"

    # Verify curated bindings.json schema, uniqueness, launcher category sync, and coverage.
    data = json.loads(bindings_path.read_text(encoding="utf-8"))
    assert data.get("version") == 1, data.get("version")
    cats = data.get("categories", [])
    assert len(cats) == 9, f"Expected 9 categories, got {len(cats)}"

    expected_launcher_cats = [{"label": c.get("tab"), "glyph": c.get("icon")} for c in cats]
    assert launcher_cats == expected_launcher_cats, (
        f"plugin.toml [[launcher_provider.category]] mismatch:\n"
        f"  got:      {launcher_cats}\n"
        f"  expected: {expected_launcher_cats}"
    )

    total = 0
    seen_cats = set()
    seen_tabs = set()
    sources = {"hypr": 0, "hyprswhkd": 0}
    for cat in cats:
        cid = cat.get("id")
        tab = cat.get("tab")
        assert cid and cid not in seen_cats, f"Duplicate or empty category id: {cid}"
        assert tab and tab not in seen_tabs, f"Duplicate or empty category tab: {tab}"
        assert len(tab) <= 10, f"Category tab too wide for 10-tab single row: {tab!r}"
        seen_cats.add(cid)
        seen_tabs.add(tab)
        assert cat.get("title") and cat.get("icon"), f"Missing title/icon in {cid}"
        bindings = cat.get("bindings", [])
        assert len(bindings) > 0, f"Empty category: {cid}"
        seen_keys = set()
        for b in bindings:
            keys = b.get("keys")
            assert isinstance(keys, list) and len(keys) > 0 and all(isinstance(k, str) and k for k in keys), b
            assert isinstance(b.get("desc"), str) and b["desc"].strip(), b
            src = b.get("source")
            assert src in ("hypr", "hyprswhkd"), b
            sources[src] += 1
            sig = tuple(keys)
            assert sig not in seen_keys, f"Duplicate binding in {cid}: {sig}"
            seen_keys.add(sig)
            flags = b.get("flags", [])
            assert isinstance(flags, list) and all(f in ("repeat", "locked", "mouse", "submap", "chord") for f in flags), b
            total += 1

    assert total == 179, f"Expected 179 curated bindings, got {total}"
    assert sources["hypr"] == 143 and sources["hyprswhkd"] == 36, sources

    # Emit decoded Lua data table for the pure Lua mock Noctalia v5 host harness.
    def to_lua(val):
        if val is None:
            return "nil"
        if isinstance(val, bool):
            return "true" if val else "false"
        if isinstance(val, (int, float)):
            return str(val)
        if isinstance(val, str):
            return json.dumps(val, ensure_ascii=False)
        if isinstance(val, list):
            return "{" + ", ".join(to_lua(x) for x in val) + "}"
        if isinstance(val, dict):
            return "{" + ", ".join(f"[{json.dumps(str(k), ensure_ascii=False)}] = {to_lua(v)}" for k, v in val.items()) + "}"
        raise TypeError(type(val))

    mock_lua_path.write_text(
        "return {\n"
        f"  bindings = {to_lua(data)},\n"
        f"  tr = {to_lua(tr_flat)},\n"
        f"  launcher_categories = {to_lua([c['label'] for c in launcher_cats])},\n"
        "}\n",
        encoding="utf-8",
    )

    summary_path.write_text(
        json.dumps({"plugin": manifest["id"], "categories": len(cats), "bindings": total, "sources": sources}) + "\n",
        encoding="utf-8",
    )
  '';

  luaRuntimeHarness = pkgs.writeText "test-noctalia-keybinds-runtime.lua" ''
    local plugin_dir = assert(arg[1], "missing plugin_dir")
    local mock_data = assert(dofile(assert(arg[2], "missing mock_data.lua")))

    local function deepcopy(v)
      if type(v) ~= "table" then return v end
      local out = {}
      for k, val in pairs(v) do out[k] = deepcopy(val) end
      return out
    end

    -- Exhaustive noctalia.d.luau UI prop allowlists and Noctalia 5.8.0 non-deprecated palette roles.
    local VALID_ROLES = {
      primary = true, secondary = true, tertiary = true, error = true,
      on_primary = true, on_secondary = true, on_tertiary = true, on_error = true,
      surface = true, surface_dim = true, surface_bright = true,
      surface_container_lowest = true, surface_container_low = true,
      surface_container = true, surface_container_high = true, surface_container_highest = true,
      on_surface = true, on_surface_variant = true, outline_variant = true,
      scrim = true,
    }
    local DEPRECATED_ROLES = { outline = true, surface_variant = true }

    local function validate_color(prop_name, val)
      assert(type(val) == "string" and val ~= "", prop_name .. " must be non-empty string")
      if val:match("^#%x%x%x%x%x%x$") or val:match("^#%x%x%x%x%x%x%x%x$") then return end
      local role, alpha = val:match("^([a-z_]+)/(%d+%.?%d*)$")
      if role then
        local a = tonumber(alpha)
        assert(a and a >= 0 and a <= 1, "Invalid alpha in " .. prop_name .. ": " .. val)
      else
        role = val
      end
      assert(not DEPRECATED_ROLES[role], "Deprecated Noctalia color role in " .. prop_name .. ": " .. val)
      assert(VALID_ROLES[role], "Unknown Noctalia color role in " .. prop_name .. ": " .. val)
    end

    local function make_set(list)
      local s = {}
      for _, k in ipairs(list) do s[k] = true end
      return s
    end

    local COMMON = { "key", "width", "height", "flexGrow", "opacity", "visible" }
    local function extend(extra)
      local s = make_set(COMMON)
      for _, k in ipairs(extra) do s[k] = true end
      return s
    end

    local SCHEMA = {
      column = {
        children = true,
        props = extend({ "gap", "padding", "paddingH", "paddingV", "align", "justify", "fill", "radius", "border", "borderWidth", "minWidth", "minHeight", "onClick", "onHover", "tooltip" }),
      },
      row = {
        children = true,
        props = extend({ "gap", "padding", "paddingH", "paddingV", "align", "justify", "fill", "radius", "border", "borderWidth", "minWidth", "minHeight", "onClick", "onHover", "tooltip" }),
      },
      scroll = {
        children = true,
        props = extend({ "gap", "padding", "paddingH", "paddingV", "align", "justify", "fill", "radius", "border", "borderWidth", "stickToBottom", "scrollToBottomRev", "onScroll", "revealKey" }),
      },
      label = {
        children = false,
        props = extend({ "text", "fontSize", "color", "fontWeight", "fontFamily", "baseline", "maxWidth", "maxLines", "textAlign", "shadow" }),
      },
      glyph = {
        children = false,
        props = extend({ "name", "size", "color" }),
      },
      separator = {
        children = false,
        props = extend({ "thickness", "color", "spacing", "orientation" }),
      },
      button = {
        children = false,
        props = extend({ "text", "glyph", "fontSize", "glyphSize", "variant", "contentAlign", "controlSize", "tooltip", "enabled", "selected", "onClick", "onRightClick", "onHover" }),
      },
      input = {
        children = false,
        props = extend({ "value", "placeholder", "fontSize", "controlSize", "password", "multiline", "submitOnEnter", "frameVisible", "focus", "enabled", "onChange", "onSubmit" }),
      },
    }

    local VALID_GLYPHS = make_set({
      "close", "keyboard", "search", "search-off", "alert-triangle",
      "app-window", "arrows-move", "layout-board", "columns", "layout-columns",
      "bookmark", "folders", "rocket", "adjustments",
    })

    local function make_ui()
      local ui = {}
      for name, spec in pairs(SCHEMA) do
        ui[name] = function(props, children)
          props = props or {}
          assert(type(props) == "table", "ui." .. name .. " props must be table")
          for k, v in pairs(props) do
            assert(spec.props[k], "Unknown prop ui." .. name .. "." .. tostring(k))
            if k == "color" or k == "fill" or k == "border" then
              validate_color("ui." .. name .. "." .. k, v)
            elseif (name == "glyph" and k == "name") or (name == "button" and k == "glyph") then
              assert(VALID_GLYPHS[v], "Unverified glyph in ui." .. name .. ": " .. tostring(v))
            end
          end
          if not spec.children then
            assert(children == nil, "Leaf node ui." .. name .. " cannot take children")
          elseif children ~= nil then
            assert(type(children) == "table", "ui." .. name .. " children must be table")
          end
          return { type = name, props = props, children = children or {} }
        end
      end
      return ui
    end

    local function make_noctalia(fail_read)
      local copied, notified = {}, {}
      local raw_bindings = assert(io.open(plugin_dir .. "/bindings.json", "r")):read("*a")
      local api = {
        copied = copied,
        notified = notified,
        readFile = function(path)
          if fail_read then return nil, "simulated missing file" end
          if path == "bindings.json" then return raw_bindings, nil end
          return nil, "not found: " .. tostring(path)
        end,
        json = {
          decode = function(str)
            if str == raw_bindings then return deepcopy(mock_data.bindings), nil end
            return nil, "invalid json"
          end,
        },
        string = {
          trim = function(s) return (tostring(s or ""):gsub("^%s+", ""):gsub("%s+$", "")) end,
        },
        tr = function(key)
          local v = mock_data.tr[key]
          assert(v ~= nil, "Missing translation key at runtime: " .. tostring(key))
          return v
        end,
        getSetting = function(path)
          if path == "shell.show_close_buttons" then return true end
          return nil
        end,
        fuzzyScore = function(pat, text)
          pat = tostring(pat or ""):lower()
          text = tostring(text or ""):lower()
          if pat == "" then return 0 end
          if text:find(pat, 1, true) then return 100 end
          local pos = 1
          for i = 1, #pat do
            local ch = pat:sub(i, i)
            local found = text:find(ch, pos, true)
            if not found then return nil end
            pos = found + 1
          end
          return 10
        end,
        copyToClipboard = function(text, mime)
          assert(type(text) == "string" and text ~= "", "copyToClipboard empty text")
          assert(mime == "text/plain", "expected text/plain mime")
          table.insert(copied, text)
          return true
        end,
        notify = function(title, body)
          table.insert(notified, { title = title, body = body })
        end,
      }
      return api
    end

    local function walk(node, fn)
      if type(node) ~= "table" then return end
      fn(node)
      for _, child in ipairs(node.children or {}) do
        walk(child, fn)
      end
    end

    local function find_by_key(tree, key)
      local found = nil
      walk(tree, function(n)
        if n.props and n.props.key == key then found = n end
      end)
      return found
    end

    local function count_key_prefix(tree, prefix)
      local n = 0
      walk(tree, function(node)
        local k = node.props and node.props.key
        if type(k) == "string" and k:sub(1, #prefix) == prefix then
          n = n + 1
        end
      end)
      return n
    end

    -- ── Test 1: panel.luau full interactive lifecycle ─────────────────────────
    local env1 = setmetatable({}, { __index = _G })
    local last_tree, closed = nil, false
    env1.noctalia = make_noctalia(false)
    env1.ui = make_ui()
    env1.panel = {
      render = function(tree) last_tree = tree end,
      close = function() closed = true end,
    }
    assert(loadfile(plugin_dir .. "/panel.luau", "t", env1))()

    env1.onOpen()
    assert(last_tree ~= nil, "panel.onOpen must render")
    assert(count_key_prefix(last_tree, "card_") == 9, "expected 9 cards on open")
    assert(count_key_prefix(last_tree, "row_") == 179, "expected 179 rows on open")
    assert(count_key_prefix(last_tree, "tab_") == 10, "expected 10 category tabs")

    -- Verify row caching (same UiNode reused across re-renders)
    local row1_first = assert(find_by_key(last_tree, "row_kb_1"))
    env1.onSearchChange("")
    local row1_second = assert(find_by_key(last_tree, "row_kb_1"))
    assert(row1_first == row1_second, "static binding row UiNode should be cached across renders")

    -- Click row -> copies combo and notifies
    row1_first.props.onClick()
    assert(env1.noctalia.copied[1] == "Super + Q", "expected Super + Q copied, got " .. tostring(env1.noctalia.copied[1]))
    assert(env1.noctalia.notified[1].body == "Super + Q", "expected notification body Super + Q")

    -- Multi-word exact-first search ("papyrus fit") -> exact 11 fit bindings, zero fuzzy noise
    env1.onSearchChange("papyrus fit")
    local fit_rows = count_key_prefix(last_tree, "row_")
    assert(fit_rows == 11, "expected exact 11 matches for 'papyrus fit', got " .. tostring(fit_rows))
    assert(find_by_key(last_tree, "search_clear") ~= nil, "Clear button must appear when query non-empty")

    -- Fuzzy fallback when no exact match exists ("bkmrk" -> Bookmarks)
    env1.onSearchChange("bkmrk")
    local fuzzy_rows = count_key_prefix(last_tree, "row_")
    assert(fuzzy_rows >= 17, "expected fuzzy fallback matches for 'bkmrk', got " .. tostring(fuzzy_rows))

    -- Non-matching search -> empty state
    env1.onSearchChange("zzz_definitely_not_a_keybind")
    assert(count_key_prefix(last_tree, "row_") == 0, "expected 0 rows on non-match")

    -- Clear search restores all 179 rows
    env1.onClearSearch()
    assert(count_key_prefix(last_tree, "row_") == 179, "Clear should restore 179 rows")

    -- Tab / Shift+Tab cycling
    env1.onKey("Tab", "true")
    assert(count_key_prefix(last_tree, "card_") == 1, "Tab should select first category (wm)")
    assert(find_by_key(last_tree, "card_wm") ~= nil, "expected card_wm after first Tab")
    env1.onKey("Shift+Tab", "true")
    assert(count_key_prefix(last_tree, "card_") == 9, "Shift+Tab should cycle back to all")

    -- Auto-reset empty category when switching source filter to hyprswhkd while on wm tab
    find_by_key(last_tree, "tab_wm").props.onClick()
    assert(count_key_prefix(last_tree, "card_") == 1, "selected wm tab")
    find_by_key(last_tree, "src_hyprswhkd").props.onClick()
    assert(count_key_prefix(last_tree, "row_") == 36, "switching to hyprswhkd from wm must auto-reset category and show all 36 bindings")

    -- Context-aware onOpen
    env1.onOpen("papyrus")
    assert(count_key_prefix(last_tree, "card_") == 1 and find_by_key(last_tree, "card_papyrus") ~= nil, "onOpen('papyrus') should focus papyrus card")
    env1.onOpen("hyprswhkd")
    assert(count_key_prefix(last_tree, "row_") == 36, "onOpen('hyprswhkd') should filter to 36 bindings")

    -- Close button & onClose
    env1.onCloseClicked()
    assert(closed == true, "onCloseClicked must call panel.close()")
    env1.onClose()

    -- ── Test 2: panel.luau missing-file error state ───────────────────────────
    local env_err = setmetatable({}, { __index = _G })
    local err_tree = nil
    env_err.noctalia = make_noctalia(true)
    env_err.ui = make_ui()
    env_err.panel = { render = function(t) err_tree = t end, close = function() end }
    assert(loadfile(plugin_dir .. "/panel.luau", "t", env_err))()
    env_err.onOpen()
    assert(err_tree ~= nil and count_key_prefix(err_tree, "row_") == 0, "error state should render cleanly with 0 rows")

    -- ── Test 3: launcher.luau full query & activation lifecycle ───────────────
    local env2 = setmetatable({}, { __index = _G })
    local last_query, last_results = nil, nil
    env2.noctalia = make_noctalia(false)
    env2.launcher = {
      setResults = function(q, res) last_query, last_results = q, res end,
    }
    assert(loadfile(plugin_dir .. "/launcher.luau", "t", env2))()

    local valid_lcat = make_set(mock_data.launcher_categories)

    -- Unfiltered query returns all 179 bindings so native category pills never truncate
    env2.onQuery("")
    assert(last_query == "" and #last_results == 179, "unfiltered /keys must return all 179 bindings, got " .. tostring(#last_results))
    for _, r in ipairs(last_results) do
      assert(valid_lcat[r.category], "invalid launcher result category: " .. tostring(r.category))
      assert(VALID_GLYPHS[r.glyph], "invalid launcher glyph: " .. tostring(r.glyph))
      assert(r.score >= 0, "launcher score must be non-negative: " .. tostring(r.score))
    end

    -- Multi-word + source/flag query
    env2.onQuery("hyprswhkd chord")
    assert(#last_results == 26, "expected 26 hyprswhkd chord results, got " .. tostring(#last_results))
    for _, r in ipairs(last_results) do
      assert(r.score > 0, "filtered score should be > 0")
    end

    -- Activate real entry -> copies combo + notifies
    local picked = last_results[1]
    env2.onActivate(picked.id)
    assert(env2.noctalia.copied[1] == picked.title, "launcher onActivate must copy combo")

    -- Non-match returns friendly hint row (id = "") and onActivate("") is a safe no-op
    env2.onQuery("zzz_definitely_no_match")
    assert(#last_results == 1 and last_results[1].id == "" and last_results[1].glyph == "search-off", "expected search-off hint row")
    env2.onActivate("")
    assert(#env2.noctalia.copied == 1, "activating hint row must be a no-op")

    print("NOCTALIA_KEYBINDS_LUA_RUNTIME_OK")
  '';
in
  assert pkgs.lib.assertMsg (aevoraWired && zephyrusWired)
  "nixdots/keybinds must be enabled with a local path source on both aevora (got ${builtins.toJSON aevoraWired}) and zephyrus (got ${builtins.toJSON zephyrusWired})";
    pkgs.runCommandLocal "check-noctalia-keybinds-plugin" {
      nativeBuildInputs = [pkgs.python3 pkgs.lua];
    } ''
      python3 "${validator}" "${localPlugins}" "$TMPDIR/mock_data.lua" "$out"
      lua "${luaRuntimeHarness}" "${localPlugins}/keybinds" "$TMPDIR/mock_data.lua"
    ''
