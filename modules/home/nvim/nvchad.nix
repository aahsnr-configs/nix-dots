# Real NvChad v2.5 UI layer (`base46` v3.0, `nvchad-ui` v3.0, `nvzone/{volt,menu,minty}`)
# wired cleanly to Stylix's active Base24 palette and safe for ephemeral `tmpfs` / Nix store paths.
{
  stylixColors,
  stylixPolarity,
}: {pkgs, ...}: let
  c = stylixColors;

  stylixThemeText = ''
    local colors = require("base46.colors")

    local b00 = "${c.base00}"
    local b01 = "${c.base01}"
    local b02 = "${c.base02}"
    local b03 = "${c.base03}"
    local b04 = "${c.base04}"
    local b05 = "${c.base05}"
    local b08 = "${c.base08}"
    local b09 = "${c.base09}"
    local b0A = "${c.base0A}"
    local b0B = "${c.base0B}"
    local b0C = "${c.base0C}"
    local b0D = "${c.base0D}"
    local b0E = "${c.base0E}"
    local b0F = "${c.base0F}"
    local raw_b10 = "${c.base10 or ""}"
    local b10 = raw_b10 ~= "" and raw_b10 or colors.change_hex_lightness(b00, -3)
    local raw_b12 = "${c.base12 or ""}"
    local b12 = raw_b12 ~= "" and raw_b12 or colors.change_hex_lightness(b08, 6)
    local raw_b13 = "${c.base13 or ""}"
    local b13 = raw_b13 ~= "" and raw_b13 or colors.change_hex_lightness(b0A, 6)
    local raw_b14 = "${c.base14 or ""}"
    local b14 = raw_b14 ~= "" and raw_b14 or colors.change_hex_lightness(b0B, 6)
    local raw_b15 = "${c.base15 or ""}"
    local b15 = raw_b15 ~= "" and raw_b15 or colors.change_hex_lightness(b0C, 6)
    local raw_b16 = "${c.base16 or ""}"
    local b16 = raw_b16 ~= "" and raw_b16 or b0D
    local raw_b17 = "${c.base17 or ""}"
    local b17 = raw_b17 ~= "" and raw_b17 or colors.change_hex_lightness(b0E, 6)

    local M = {}

    M.base_30 = {
      white = b05,
      darker_black = b10,
      black = b00,
      black2 = colors.mix(b00, b01, 45),
      one_bg = b01,
      one_bg2 = colors.mix(b01, b02, 50),
      one_bg3 = b02,
      grey = colors.mix(b02, b03, 50),
      grey_fg = b03,
      grey_fg2 = colors.mix(b03, b04, 45),
      light_grey = b04,
      red = b08,
      baby_pink = b12,
      pink = b0F,
      line = colors.mix(b01, b03, 30),
      green = b0B,
      vibrant_green = b14,
      nord_blue = b16,
      blue = b0D,
      yellow = b0A,
      sun = b13,
      purple = b0E,
      dark_purple = b17,
      teal = b0C,
      orange = b09,
      cyan = b15,
      statusline_bg = colors.mix(b10, b01, 35),
      lightbg = colors.mix(b01, b02, 60),
      pmenu_bg = b0D,
      folder_bg = b0D,
    }

    M.base_16 = {
      base00 = "${c.base00}",
      base01 = "${c.base01}",
      base02 = "${c.base02}",
      base03 = "${c.base03}",
      base04 = "${c.base04}",
      base05 = "${c.base05}",
      base06 = "${c.base06}",
      base07 = "${c.base07}",
      base08 = "${c.base08}",
      base09 = "${c.base09}",
      base0A = "${c.base0A}",
      base0B = "${c.base0B}",
      base0C = "${c.base0C}",
      base0D = "${c.base0D}",
      base0E = "${c.base0E}",
      base0F = "${c.base0F}",
    }

    M.type = "${stylixPolarity}"

    M = require("base46").override_theme(M, "stylix")

    return M
  '';

  chadrcText = ''
    ---@type ChadrcConfig
    local M = {}

    M.base46 = {
      theme = "stylix",
      theme_toggle = { "stylix", "one_light" },
      transparency = false,
      integrations = {
        "dap",
        "diffview",
        "flash",
        "grug_far",
        "neotest",
        "nvshades",
        "rainbowdelimiters",
        "render-markdown",
        "snacks",
        "tiny-inline-diagnostic",
        "todo",
        "trouble",
        "vim-illuminate",
      },
      hl_override = {
        Comment = { italic = true },
        ["@comment"] = { italic = true },
      },
    }

    M.ui = {
      cmp = {
        icons_left = false,
        style = "default",
        abbr_maxwidth = 60,
        format_colors = { lsp = true, icon = "󱓻" },
      },
      telescope = { style = "borderless" },
      statusline = {
        enabled = true,
        theme = "default",
        separator_style = "default",
      },
      tabufline = {
        enabled = true,
        lazyload = false,
        treeOffsetFt = "NvimTree",
        order = { "treeOffset", "buffers", "tabs", "btns" },
        bufwidth = 21,
        numbers = false,
      },
    }

    M.nvdash = {
      load_on_startup = true,
      buttons = {
        { txt = "  Find File", keys = "ff", cmd = "Telescope find_files" },
        { txt = "  Recent Files", keys = "fo", cmd = "Telescope oldfiles" },
        { txt = "󰈭  Find Word", keys = "fw", cmd = "Telescope live_grep" },
        { txt = "  Restore Session", keys = "Ss", cmd = ":lua require('persistence').load()" },
        { txt = "󱥚  Themes", keys = "th", cmd = ":lua require('nvchad.themes').open()" },
        { txt = "  Mappings", keys = "ch", cmd = "NvCheatsheet" },
        { txt = "─", hl = "NvDashFooter", no_gap = true, rep = true },
        {
          txt = function()
            return "  NvChad v2.5 · Nixvim (" .. #vim.api.nvim_list_runtime_paths() .. " rtp entries)"
          end,
          hl = "NvDashFooter",
          no_gap = true,
          content = "fit",
        },
        { txt = "─", hl = "NvDashFooter", no_gap = true, rep = true },
      },
    }

    M.term = {
      startinsert = true,
      base46_colors = true,
      winopts = { number = false, relativenumber = false },
      sizes = { sp = 0.3, vsp = 0.2, ["bo sp"] = 0.3, ["bo vsp"] = 0.2 },
      float = {
        relative = "editor",
        row = 0.3,
        col = 0.25,
        width = 0.5,
        height = 0.4,
        border = "single",
      },
    }

    M.lsp = { signature = true }

    M.cheatsheet = {
      theme = "grid",
    }

    M.colorify = {
      enabled = true,
      mode = "virtual",
      virt_text = "󱓻 ",
      highlight = { hex = true, lspvars = true },
    }

    return M
  '';

  cacheStamp = builtins.hashString "sha256" (chadrcText + "\n" + stylixThemeText);
in {
  extraPlugins = with pkgs.vimPlugins; [
    plenary-nvim
    base46
    nvchad-ui
    nvzone-volt
    nvzone-menu
    nvzone-minty
  ];

  extraFiles = {
    "lua/themes/stylix.lua".text = stylixThemeText;
    "lua/chadrc.lua".text = chadrcText;
  };

  extraConfigLuaPre = ''
    vim.g.base46_cache = vim.fn.stdpath("data") .. "/base46/"
    vim.fn.mkdir(vim.g.base46_cache, "p")
    -- Suppress upstream `nvchad/au.lua` one-time blink.cmp migration popup on ephemeral boots / CI.
    vim.fn.mkdir(vim.fn.stdpath("data") .. "/nvnotify2", "p")

    do
      local stamp_path = vim.g.base46_cache .. ".nixvim_stamp"
      local expected_stamp = "${cacheStamp}"
      local current_stamp = nil
      local rf = io.open(stamp_path, "r")
      if rf then
        current_stamp = rf:read("*l")
        rf:close()
      end

      if current_stamp ~= expected_stamp or vim.uv.fs_stat(vim.g.base46_cache .. "defaults") == nil then
        require("base46").compile()
        local wf = io.open(stamp_path, "w")
        if wf then
          wf:write(expected_stamp)
          wf:close()
        end
      end
    end

    do
      local nvutils = require("nvchad.utils")
      local orig_list_themes = nvutils.list_themes
      nvutils.list_themes = function()
        local themes = orig_list_themes()
        local seen = {}
        for _, name in ipairs(themes) do
          seen[name] = true
        end
        local dark_extra, light_extra = {}, {}
        for _, path in ipairs(vim.api.nvim_get_runtime_file("lua/themes/*.lua", true)) do
          local name = vim.fn.fnamemodify(path, ":t:r")
          if name ~= "" and not seen[name] then
            seen[name] = true
            local ok, th = pcall(require, "themes." .. name)
            if ok and type(th) == "table" and th.type == "light" then
              table.insert(light_extra, name)
            else
              table.insert(dark_extra, name)
            end
          end
        end
        vim.list_extend(themes, dark_extra)
        vim.list_extend(themes, light_extra)
        return themes
      end

      local orig_replace_word = nvutils.replace_word
      nvutils.replace_word = function(old, new, filepath)
        filepath = filepath or (vim.fn.stdpath("config") .. "/lua/chadrc.lua")
        if vim.fn.filewritable(filepath) ~= 1 then
          return
        end
        return orig_replace_word(old, new, filepath)
      end
    end

    for _, name in ipairs({
      "defaults",
      "statusline",
      "syntax",
      "treesitter",
      "devicons",
      "blankline",
      "nvimtree",
      "whichkey",
      "git",
      "lsp",
      "blink",
      "telescope",
      "nvcheatsheet",
      "tbline",
      "dap",
      "diffview",
      "flash",
      "grug_far",
      "neotest",
      "nvshades",
      "render-markdown",
      "todo",
      "trouble",
      "rainbowdelimiters",
      "snacks",
      "tiny-inline-diagnostic",
      "vim-illuminate",
    }) do
      pcall(dofile, vim.g.base46_cache .. name)
    end
  '';

  extraConfigLua = ''
    require("nvchad")
  '';
}
