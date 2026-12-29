--!nonstrict
-- Curated multi-column Bento keybinding dashboard panel (`nixdots/keybinds:panel`).
-- Reads static Nix-generated `bindings.json` once and caches static row nodes so
-- open, search, and tab switches stay well within Noctalia's Luau CPU budget.

local categories = {}
local totalBindings = 0
local loadError = nil

local query = ""
local searchRev = 0
local selectedCat = "all"
local sourceFilter = "all" -- "all" | "hypr" | "hyprswhkd"
local closeButton = true

local function formatCombo(cat, entry)
  local parts = {}
  if cat.prefix and cat.prefix ~= "" then
    table.insert(parts, cat.prefix)
    table.insert(parts, "→")
  end
  for i, k in ipairs(entry.keys or {}) do
    if k == ";" then
      table.insert(parts, ";")
    else
      if i > 1 and entry.keys[i - 1] ~= ";" then
        table.insert(parts, "+")
      end
      table.insert(parts, k)
    end
  end
  return table.concat(parts, " ")
end

local function loadCatalog()
  categories = {}
  totalBindings = 0
  loadError = nil

  local raw, readErr = noctalia.readFile("bindings.json")
  if not raw then
    loadError = tostring(readErr or "bindings.json missing")
    return
  end

  local decoded, decErr = noctalia.json.decode(raw)
  if type(decoded) ~= "table" or type(decoded.categories) ~= "table" then
    loadError = tostring(decErr or "invalid bindings.json schema")
    return
  end

  categories = decoded.categories
  local seq = 0
  for _, cat in ipairs(categories) do
    for _, entry in ipairs(cat.bindings or {}) do
      seq = seq + 1
      entry._id = "kb_" .. tostring(seq)
      entry._combo = formatCombo(cat, entry)
      entry._rowNode = nil
      entry._haystack = string.lower(table.concat({
        cat.tab or "",
        cat.title or "",
        cat.prefix or "",
        table.concat(entry.keys or {}, " "),
        entry.desc or "",
        entry.source or "",
        table.concat(entry.flags or {}, " "),
      }, " "))
      totalBindings = totalBindings + 1
    end
  end
end

loadCatalog()

local function keyPillColors(tok)
  if tok == "Super" then
    return "primary/0.20", "primary/0.55", "primary"
  elseif tok == "Shift" then
    return "secondary/0.20", "secondary/0.55", "secondary"
  elseif tok == "Ctrl" then
    return "tertiary/0.20", "tertiary/0.55", "tertiary"
  elseif tok == "Alt" then
    return "surface_container_high", "on_surface_variant/0.45", "on_surface_variant"
  end
  return "surface_container_high", "outline_variant", "on_surface"
end

local function buildKeyPill(tok)
  if tok == ";" or tok == "→" then
    return ui.label({
      text = tok,
      fontSize = 11,
      fontWeight = "bold",
      color = "primary",
    })
  end
  local fill, border, fg = keyPillColors(tok)
  return ui.row({
    paddingH = 6,
    paddingV = 2,
    radius = 5,
    fill = fill,
    border = border,
    borderWidth = 1,
    align = "center",
  }, {
    ui.label({
      text = tok,
      fontSize = 10,
      fontWeight = "semibold",
      color = fg,
    }),
  })
end

local function buildFlagBadge(flag)
  local color = "on_surface_variant"
  local fill = "surface_container_highest"
  if flag == "repeat" then
    color = "secondary"
    fill = "secondary/0.16"
  elseif flag == "locked" then
    color = "tertiary"
    fill = "tertiary/0.16"
  elseif flag == "mouse" then
    color = "primary"
    fill = "primary/0.16"
  end
  return ui.row({
    paddingH = 5,
    paddingV = 1,
    radius = 4,
    fill = fill,
    align = "center",
  }, {
    ui.label({
      text = flag,
      fontSize = 9,
      fontWeight = "medium",
      color = color,
    }),
  })
end

local function getBindingRow(entry)
  if entry._rowNode ~= nil then
    return entry._rowNode
  end

  local keyNodes = {}
  for _, tok in ipairs(entry.keys or {}) do
    table.insert(keyNodes, buildKeyPill(tok))
  end

  local metaNodes = {
    ui.label({
      text = entry.desc or "",
      fontSize = 12,
      color = "on_surface_variant",
      textAlign = "end",
      flexGrow = 1,
      maxLines = 1,
    }),
  }
  for _, flag in ipairs(entry.flags or {}) do
    if flag == "repeat" or flag == "locked" or flag == "mouse" then
      table.insert(metaNodes, buildFlagBadge(flag))
    end
  end

  local combo = entry._combo or ""
  entry._rowNode = ui.row({
    key = "row_" .. (entry._id or combo),
    align = "center",
    justify = "space_between",
    gap = 8,
    paddingH = 6,
    paddingV = 4,
    radius = 6,
    tooltip = "Click to copy: " .. combo,
    onClick = function()
      noctalia.copyToClipboard(combo, "text/plain")
      noctalia.notify(noctalia.tr("panel.copied"), combo)
    end,
  }, {
    ui.row({ gap = 4, align = "center" }, keyNodes),
    ui.row({ gap = 4, align = "center", flexGrow = 1, justify = "end" }, metaNodes),
  })
  return entry._rowNode
end

local function splitTokens(text)
  local tokens = {}
  for w in string.gmatch(text, "%S+") do
    table.insert(tokens, w)
  end
  return tokens
end

local function matchesExact(entry, tokens)
  if sourceFilter ~= "all" and entry.source ~= sourceFilter then
    return false
  end
  local hay = entry._haystack
  for _, tok in ipairs(tokens) do
    if string.find(hay, tok, 1, true) == nil then
      return false
    end
  end
  return true
end

local function matchesFuzzy(entry, tokens)
  if sourceFilter ~= "all" and entry.source ~= sourceFilter then
    return false
  end
  local hay = entry._haystack
  for _, tok in ipairs(tokens) do
    if string.find(hay, tok, 1, true) == nil and noctalia.fuzzyScore(tok, hay) == nil then
      return false
    end
  end
  return true
end

local function categoryHasSource(catId, src)
  if catId == "all" or src == "all" then
    return true
  end
  for _, cat in ipairs(categories) do
    if cat.id == catId then
      for _, entry in ipairs(cat.bindings or {}) do
        if entry.source == src then
          return true
        end
      end
      return false
    end
  end
  return false
end

local function buildCategoryCard(cat, rows)
  local headerNodes = {
    ui.glyph({ name = cat.icon or "keyboard", size = 15, color = "primary" }),
    ui.label({
      text = cat.title or cat.id or "",
      fontSize = 13,
      fontWeight = "semibold",
      color = "on_surface",
      flexGrow = 1,
    }),
  }
  if cat.prefix and cat.prefix ~= "" then
    table.insert(headerNodes, ui.row({
      paddingH = 6,
      paddingV = 2,
      radius = 6,
      fill = "primary/0.16",
      border = "primary/0.40",
      borderWidth = 1,
      align = "center",
    }, {
      ui.label({
        text = cat.prefix,
        fontSize = 10,
        fontWeight = "semibold",
        color = "primary",
      }),
    }))
  end
  table.insert(headerNodes, ui.label({
    text = tostring(#rows),
    fontSize = 11,
    color = "on_surface_variant",
  }))

  local cardChildren = {
    ui.row({ align = "center", gap = 8 }, headerNodes),
    ui.separator({ thickness = 1, color = "outline_variant/0.45", spacing = 2 }),
  }
  for _, entry in ipairs(rows) do
    table.insert(cardChildren, getBindingRow(entry))
  end

  return ui.column({
    key = "card_" .. tostring(cat.id or ""),
    fill = "surface_container",
    radius = 12,
    border = "outline_variant/0.60",
    borderWidth = 1,
    padding = 12,
    gap = 4,
    align = "stretch",
  }, cardChildren)
end

local render

local function setSourceFilter(src)
  sourceFilter = src
  if not categoryHasSource(selectedCat, src) then
    selectedCat = "all"
  end
  render()
end

render = function()
  local needle = string.lower(noctalia.string.trim(query))
  local tokens = splitTokens(needle)
  local function collectCards(matcher)
    local cards = {}
    local count = 0
    for _, cat in ipairs(categories) do
      if selectedCat == "all" or selectedCat == cat.id then
        local rows = {}
        for _, entry in ipairs(cat.bindings or {}) do
          if matcher(entry, tokens) then
            table.insert(rows, entry)
            count = count + 1
          end
        end
        if #rows > 0 then
          table.insert(cards, { cat = cat, rows = rows })
        end
      end
    end
    return cards, count
  end

  local filteredCards, matchedCount = collectCards(matchesExact)
  if matchedCount == 0 and #tokens > 0 then
    filteredCards, matchedCount = collectCards(matchesFuzzy)
  end

  -- Header row
  local countText = (matchedCount == totalBindings and selectedCat == "all" and sourceFilter == "all" and needle == "")
    and (tostring(totalBindings) .. " shortcuts")
    or (tostring(matchedCount) .. " / " .. tostring(totalBindings))

  local headerChildren = {
    ui.glyph({ name = "keyboard", size = 20, color = "primary" }),
    ui.label({
      text = noctalia.tr("panel.title"),
      fontSize = 17,
      fontWeight = "bold",
      color = "on_surface",
      flexGrow = 1,
    }),
    ui.row({
      paddingH = 8,
      paddingV = 3,
      radius = 8,
      fill = "surface_container_high",
      align = "center",
    }, {
      ui.label({
        text = countText,
        fontSize = 11,
        fontWeight = "medium",
        color = "on_surface_variant",
      }),
    }),
    ui.row({ gap = 4, align = "center" }, {
      ui.button({
        key = "src_all",
        text = "All",
        controlSize = "sm",
        variant = sourceFilter == "all" and "primary" or "ghost",
        selected = sourceFilter == "all",
        onClick = function()
          setSourceFilter("all")
        end,
      }),
      ui.button({
        key = "src_hypr",
        text = "Hyprland",
        controlSize = "sm",
        variant = sourceFilter == "hypr" and "primary" or "ghost",
        selected = sourceFilter == "hypr",
        onClick = function()
          setSourceFilter("hypr")
        end,
      }),
      ui.button({
        key = "src_hyprswhkd",
        text = "hyprswhkd",
        controlSize = "sm",
        variant = sourceFilter == "hyprswhkd" and "primary" or "ghost",
        selected = sourceFilter == "hyprswhkd",
        onClick = function()
          setSourceFilter("hyprswhkd")
        end,
      }),
    }),
  }
  if closeButton then
    table.insert(headerChildren, ui.button({
      key = "header_close",
      glyph = "close",
      variant = "ghost",
      controlSize = "sm",
      onClick = "onCloseClicked",
    }))
  end

  -- Search row
  local searchChildren = {
    ui.input({
      key = "kb_search_" .. tostring(searchRev),
      value = query,
      placeholder = noctalia.tr("panel.search_placeholder"),
      focus = true,
      controlSize = "sm",
      flexGrow = 1,
      onChange = "onSearchChange",
    }),
  }
  if query ~= "" then
    table.insert(searchChildren, ui.button({
      key = "search_clear",
      text = "Clear",
      variant = "outline",
      controlSize = "sm",
      onClick = "onClearSearch",
    }))
  end

  -- Compact category filter tabs (Tab / Shift+Tab cycle via onKey)
  local tabNodes = {
    ui.button({
      key = "tab_all",
      text = "All",
      fontSize = 11,
      controlSize = "sm",
      variant = selectedCat == "all" and "secondary" or "ghost",
      selected = selectedCat == "all",
      onClick = function()
        selectedCat = "all"
        render()
      end,
    }),
  }
  for _, cat in ipairs(categories) do
    local catId = cat.id
    local active = selectedCat == catId
    local tip = cat.title or catId
    if cat.prefix and cat.prefix ~= "" then
      tip = tip .. " (" .. cat.prefix .. ")"
    end
    table.insert(tabNodes, ui.button({
      key = "tab_" .. tostring(catId),
      text = cat.tab or cat.title or catId,
      fontSize = 11,
      controlSize = "sm",
      variant = active and "secondary" or "ghost",
      selected = active,
      tooltip = tip,
      onClick = function()
        selectedCat = catId
        render()
      end,
    }))
  end

  -- Body: balanced 2-column Bento card grid (1 full-width column when a single card matches)
  local bodyNode
  if loadError ~= nil then
    bodyNode = ui.column({
      flexGrow = 1,
      align = "center",
      justify = "center",
      padding = 24,
      gap = 8,
    }, {
      ui.glyph({ name = "alert-triangle", size = 28, color = "error" }),
      ui.label({ text = noctalia.tr("panel.load_error"), fontSize = 14, fontWeight = "semibold", color = "error" }),
      ui.label({ text = loadError, fontSize = 12, color = "on_surface_variant" }),
    })
  elseif #filteredCards == 0 then
    bodyNode = ui.column({
      flexGrow = 1,
      align = "center",
      justify = "center",
      padding = 32,
      gap = 8,
    }, {
      ui.glyph({ name = "search", size = 28, color = "on_surface_variant" }),
      ui.label({ text = noctalia.tr("panel.empty"), fontSize = 13, color = "on_surface_variant" }),
    })
  else
    local leftCards = {}
    local rightCards = {}
    local leftWeight = 0
    local rightWeight = 0

    for _, item in ipairs(filteredCards) do
      local card = buildCategoryCard(item.cat, item.rows)
      local weight = #item.rows + 3
      if leftWeight <= rightWeight then
        table.insert(leftCards, card)
        leftWeight = leftWeight + weight
      else
        table.insert(rightCards, card)
        rightWeight = rightWeight + weight
      end
    end

    local gridCols = {
      ui.column({ key = "col_left", flexGrow = 1, gap = 12, align = "stretch" }, leftCards),
    }
    if #rightCards > 0 then
      table.insert(gridCols, ui.column({ key = "col_right", flexGrow = 1, gap = 12, align = "stretch" }, rightCards))
    end

    bodyNode = ui.scroll({
      key = "kb_scroll",
      flexGrow = 1,
      gap = 12,
      align = "stretch",
    }, {
      ui.row({ gap = 12, align = "start" }, gridCols),
    })
  end

  panel.render(ui.column({ flexGrow = 1, gap = 10, align = "stretch" }, {
    ui.row({ align = "center", gap = 10 }, headerChildren),
    ui.row({ align = "center", gap = 8 }, searchChildren),
    ui.row({ align = "center", gap = 4 }, tabNodes),
    bodyNode,
  }))
end

local function applyOpenContext(context)
  if type(context) ~= "string" then
    return
  end
  local ctx = string.lower(noctalia.string.trim(context))
  if ctx == "" then
    return
  end
  if ctx == "hypr" or ctx == "hyprland" then
    sourceFilter = "hypr"
    return
  end
  if ctx == "hyprswhkd" then
    sourceFilter = "hyprswhkd"
    return
  end
  for _, cat in ipairs(categories) do
    if string.lower(cat.id or "") == ctx or string.lower(cat.tab or "") == ctx then
      selectedCat = cat.id
      return
    end
  end
  query = noctalia.string.trim(context)
end

function onOpen(context)
  closeButton = noctalia.getSetting("shell.show_close_buttons") ~= false
  query = ""
  selectedCat = "all"
  sourceFilter = "all"
  searchRev = searchRev + 1
  if loadError ~= nil then
    loadCatalog()
  end
  applyOpenContext(context)
  render()
end

function onClose()
  query = ""
end

function onSearchChange(value)
  query = tostring(value or "")
  render()
end

function onClearSearch()
  query = ""
  searchRev = searchRev + 1
  render()
end

function onKey(chord, pressed)
  if pressed ~= "true" and pressed ~= true then
    return
  end
  if chord ~= "Tab" and chord ~= "Shift+Tab" then
    return
  end
  local ids = { "all" }
  for _, cat in ipairs(categories) do
    table.insert(ids, cat.id)
  end
  local idx = 1
  for i, id in ipairs(ids) do
    if id == selectedCat then
      idx = i
      break
    end
  end
  if chord == "Tab" then
    idx = (idx % #ids) + 1
  else
    idx = ((idx - 2 + #ids) % #ids) + 1
  end
  selectedCat = ids[idx]
  render()
end

function onCloseClicked()
  panel.close()
end
