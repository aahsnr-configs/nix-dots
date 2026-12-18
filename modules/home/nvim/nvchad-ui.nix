# NvChad default UI and workflow parity: tabufline (bufferline), nvim-tree,
# toggleterm (<A-i>/<A-h>/<A-v>), colorizer ("󱓻 "), friendly-snippets, and
# NvChad-style top-prompt Telescope layout + keymaps.
{config, ...}: let
  c = config.plugins.mini.modules.base16.palette;
in {
  plugins = {
    # NvChad tabufline equivalent: top buffer bar with NvimTree offset and Stylix colors.
    bufferline = {
      enable = true;
      settings = {
        options = {
          mode = "buffers";
          always_show_bufferline = false;
          diagnostics = "nvim_lsp";
          separator_style = "thin";
          buffer_close_icon = "󰅖";
          modified_icon = "●";
          close_icon = "";
          indicator = {
            style = "icon";
            icon = "▎";
          };
          offsets = [
            {
              filetype = "NvimTree";
              text = "File Explorer";
              text_align = "center";
              highlight = "Directory";
              separator = true;
            }
          ];
        };
        highlights = {
          fill.bg = c.base00;
          background = {
            fg = c.base04;
            bg = c.base01;
          };
          buffer_selected = {
            fg = c.base05;
            bg = c.base00;
            bold = true;
            italic = false;
          };
          indicator_selected = {
            fg = c.base0D;
            bg = c.base00;
          };
          modified_selected = {
            fg = c.base0B;
            bg = c.base00;
          };
          separator = {
            fg = c.base00;
            bg = c.base01;
          };
          separator_selected = {
            fg = c.base00;
            bg = c.base00;
          };
        };
      };
    };

    # NvChad default sidebar file tree (<C-n> toggle, <leader>e focus).
    nvim-tree = {
      enable = true;
      autoClose = true;
      settings = {
        disable_netrw = false;
        hijack_netrw = false;
        hijack_cursor = true;
        sync_root_with_cwd = true;
        update_focused_file = {
          enable = true;
          update_root = false;
        };
        view = {
          width = 30;
          preserve_window_proportions = true;
        };
        renderer = {
          root_folder_label = false;
          highlight_git = true;
          indent_markers.enable = true;
          icons.show = {
            file = true;
            folder = true;
            folder_arrow = true;
            git = true;
          };
        };
        diagnostics.enable = true;
      };
    };

    # NvChad nvterm equivalent: toggleable float (<A-i>), horizontal (<A-h>), vertical (<A-v>).
    toggleterm = {
      enable = true;
      settings = {
        size = 15;
        shade_terminals = true;
        shading_factor = 2;
        start_in_insert = true;
        persist_size = true;
        direction = "float";
        float_opts = {
          border = "rounded";
        };
      };
    };

    # NvChad colorify equivalent: inline virtual-text swatch ("󱓻 ") for colors.
    colorizer = {
      enable = true;
      settings = {
        filetypes = ["*"];
        user_default_options = {
          RGB = true;
          RRGGBB = true;
          RRGGBBAA = true;
          names = false;
          rgb_fn = true;
          hsl_fn = true;
          css = false;
          tailwind = "lsp";
          mode = "virtualtext";
          virtualtext = "󱓻 ";
          virtualtext_inline = true;
          always_update = true;
        };
      };
    };

    # NvChad default multi-language snippet pack (auto-wired into LuaSnip + blink-cmp).
    friendly-snippets.enable = true;

    # NvChad top-prompt horizontal Telescope layout (merges cleanly with plugins.nix).
    telescope.settings.defaults = {
      prompt_prefix = "   ";
      selection_caret = " ";
      entry_prefix = " ";
      sorting_strategy = "ascending";
      layout_config = {
        horizontal = {
          prompt_position = "top";
          preview_width = 0.55;
        };
        width = 0.87;
        height = 0.80;
      };
    };
  };

  keymaps = [
    # NvChad buffer navigation & file shortcuts
    {
      mode = "n";
      key = "<Tab>";
      action = "<cmd>BufferLineCycleNext<CR>";
      options.desc = "Next buffer";
    }
    {
      mode = "n";
      key = "<S-Tab>";
      action = "<cmd>BufferLineCyclePrev<CR>";
      options.desc = "Previous buffer";
    }
    {
      mode = "n";
      key = "<leader>bn";
      action = "<cmd>enew<CR>";
      options.desc = "[B]uffer [n]ew";
    }
    {
      mode = "n";
      key = "<leader>bd";
      action = "<cmd>lua Snacks.bufdelete()<CR>";
      options.desc = "[B]uffer [d]elete";
    }
    {
      mode = "n";
      key = "<leader>bo";
      action = "<cmd>BufferLineCloseOthers<CR>";
      options.desc = "[B]uffer close [o]thers";
    }
    {
      mode = "n";
      key = "<C-s>";
      action = "<cmd>w<CR>";
      options.desc = "Save file";
    }
    {
      mode = "n";
      key = "<leader>rn";
      action = "<cmd>set relativenumber!<CR>";
      options.desc = "Toggle relative line numbers";
    }
    {
      mode = "n";
      key = "<leader>ch";
      action = "<cmd>WhichKey<CR>";
      options.desc = "Keymap cheatsheet (WhichKey)";
    }

    # NvChad NvimTree bindings
    {
      mode = "n";
      key = "<C-n>";
      action = "<cmd>NvimTreeToggle<CR>";
      options.desc = "Toggle file tree (NvimTree)";
    }
    {
      mode = "n";
      key = "<leader>e";
      action = "<cmd>NvimTreeFocus<CR>";
      options.desc = "Focus file tree (NvimTree)";
    }

    # NvChad terminal bindings (normal + terminal mode)
    {
      mode = ["n" "t"];
      key = "<A-i>";
      action = "<cmd>1ToggleTerm direction=float<CR>";
      options.desc = "Toggle floating terminal";
    }
    {
      mode = ["n" "t"];
      key = "<A-h>";
      action = "<cmd>2ToggleTerm direction=horizontal<CR>";
      options.desc = "Toggle horizontal terminal";
    }
    {
      mode = ["n" "t"];
      key = "<A-v>";
      action = "<cmd>3ToggleTerm direction=vertical size=60<CR>";
      options.desc = "Toggle vertical terminal";
    }
    {
      mode = "t";
      key = "<C-x>";
      action = "<C-\\><C-n>";
      options.desc = "Exit terminal mode";
    }

    # NvChad Telescope aliases (alongside existing Kickstart `<leader>s*` mappings)
    {
      mode = "n";
      key = "<leader>ff";
      action = "<cmd>Telescope find_files<CR>";
      options.desc = "[F]ind [F]iles";
    }
    {
      mode = "n";
      key = "<leader>fa";
      action = "<cmd>Telescope find_files follow=true no_ignore=true hidden=true<CR>";
      options.desc = "[F]ind [A]ll files";
    }
    {
      mode = "n";
      key = "<leader>fw";
      action = "<cmd>Telescope live_grep<CR>";
      options.desc = "[F]ind [W]ord (live grep)";
    }
    {
      mode = "n";
      key = "<leader>fb";
      action = "<cmd>Telescope buffers<CR>";
      options.desc = "[F]ind [B]uffers";
    }
    {
      mode = "n";
      key = "<leader>fo";
      action = "<cmd>Telescope oldfiles<CR>";
      options.desc = "[F]ind [O]ld files";
    }
    {
      mode = "n";
      key = "<leader>fz";
      action = "<cmd>Telescope current_buffer_fuzzy_find<CR>";
      options.desc = "[F]uzzy find in buffer";
    }
    {
      mode = "n";
      key = "<leader>gt";
      action = "<cmd>Telescope git_status<CR>";
      options.desc = "[G]it s[t]atus (Telescope)";
    }
    {
      mode = "n";
      key = "<leader>cm";
      action = "<cmd>Telescope git_commits<CR>";
      options.desc = "Git [c]o[m]mits (Telescope)";
    }
  ];
}
