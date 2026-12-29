--!nonstrict
-- Noctalia launcher provider (`/keys`) backed by the same Nix-generated `bindings.json`.
-- Supports native launcher category pills ([[launcher_provider.category]]) and multi-word search.

local UNFILTERED_LIMIT = 250
local SEARCH_LIMIT = 50

local entries = {}
local byId = {}
local loaded = false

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

local function loadEntries()
  entries = {}
  byId = {}
  loaded = false
  local raw = noctalia.readFile("bindings.json")
  if not raw then
    return false
  end
  local decoded = noctalia.json.decode(raw)
  if type(decoded) ~= "table" or type(decoded.categories) ~= "table" then
    return false
  end
  local seq = 0
  for _, cat in ipairs(decoded.categories) do
    local catTab = cat.tab or cat.title or ""
    for _, entry in ipairs(cat.bindings or {}) do
      seq = seq + 1
      local id = "kb_" .. tostring(seq)
      local combo = formatCombo(cat, entry)
      local rec = {
        id = id,
        combo = combo,
        catTab = catTab,
        catTitle = cat.title or "",
        glyph = cat.icon or "keyboard",
        desc = entry.desc or "",
        badge = entry.source == "hyprswhkd" and "hyprswhkd" or "Hyprland",
        haystack = string.lower(table.concat({
          combo,
          catTab,
          cat.title or "",
          entry.desc or "",
          entry.source or "",
          table.concat(entry.flags or {}, " "),
        }, " ")),
      }
      table.insert(entries, rec)
      byId[id] = rec
    end
  end
  loaded = true
  return true
end

loadEntries()

local function splitTokens(text)
  local tokens = {}
  for w in string.gmatch(text, "%S+") do
    table.insert(tokens, w)
  end
  return tokens
end

local function scoreExact(rec, tokens)
  local total = 0
  for _, tok in ipairs(tokens) do
    if string.find(rec.haystack, tok, 1, true) == nil then
      return nil
    end
    local s = noctalia.fuzzyScore(tok, rec.haystack)
    total = total + ((s ~= nil and s > 0) and s or 0) + 10
  end
  return total
end

local function scoreFuzzy(rec, tokens)
  local total = 0
  for _, tok in ipairs(tokens) do
    local s = noctalia.fuzzyScore(tok, rec.haystack)
    if s == nil then
      return nil
    end
    total = total + (s > 0 and s or 1)
  end
  return total
end

function onQuery(text)
  local queryText = tostring(text or "")
  if not loaded and not loadEntries() then
    launcher.setResults(queryText, {
      {
        id = "",
        title = noctalia.tr("launcher.load_error"),
        subtitle = noctalia.tr("launcher.load_error_hint"),
        glyph = "alert-triangle",
      },
    })
    return
  end

  local needle = string.lower(noctalia.string.trim(queryText))
  local tokens = splitTokens(needle)
  local ranked = {}

  for _, rec in ipairs(entries) do
    if #tokens == 0 then
      table.insert(ranked, { rec = rec, score = 0 })
    else
      local score = scoreExact(rec, tokens)
      if score ~= nil then
        table.insert(ranked, { rec = rec, score = score })
      end
    end
  end

  if #tokens > 0 and #ranked == 0 then
    for _, rec in ipairs(entries) do
      local score = scoreFuzzy(rec, tokens)
      if score ~= nil then
        table.insert(ranked, { rec = rec, score = score })
      end
    end
  end

  if #tokens > 0 then
    table.sort(ranked, function(a, b)
      if a.score ~= b.score then
        return a.score > b.score
      end
      return a.rec.combo < b.rec.combo
    end)
  end

  local results = {}
  local limit = #tokens == 0 and math.min(#ranked, UNFILTERED_LIMIT) or math.min(#ranked, SEARCH_LIMIT)
  for i = 1, limit do
    local rec = ranked[i].rec
    table.insert(results, {
      id = rec.id,
      title = rec.combo,
      subtitle = rec.catTitle .. " — " .. rec.desc,
      glyph = rec.glyph,
      badge = rec.badge,
      category = rec.catTab,
      score = ranked[i].score,
    })
  end

  if #results == 0 then
    results[1] = {
      id = "",
      title = noctalia.tr("launcher.no_matches"),
      subtitle = noctalia.tr("launcher.try_different"),
      glyph = "search-off",
    }
  end

  launcher.setResults(queryText, results)
end

function onActivate(id)
  local rec = byId[tostring(id or "")]
  if rec == nil then
    return
  end
  noctalia.copyToClipboard(rec.combo, "text/plain")
  noctalia.notify(noctalia.tr("panel.copied"), rec.combo)
end
