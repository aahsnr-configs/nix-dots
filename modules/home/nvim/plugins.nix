# Theme, core UX, fuzzy finding, completion, snippets, and Tree-sitter plugins.
# Extension point: add new plugins here or split into `plugins/*.nix` as the list grows.
{config, ...}: {
  # Catppuccin Mocha matching the rest of nix-dots, with first-class plugin integrations.
  colorschemes.catppuccin = {
    enable = true;
    settings = {
      flavour = "mocha";
      term_colors = true;
      styles.comments = [];
      integrations = {
        blink_cmp = true;
        fidget = true;
        gitsigns = true;
        lsp_trouble = true;
        mini.enabled = true;
        snacks.enabled = true;
        telescope.enabled = true;
        treesitter = true;
        which_key = true;
      };
    };
  };

  plugins = {
    # Detect tabstop and shiftwidth automatically.
    guess-indent.enable = true;

    # Git gutter signs and hunk actions.
    gitsigns = {
      enable = true;
      settings.signs = {
        add.text = "+";
        change.text = "~";
        delete.text = "_";
        topdelete.text = "‾";
        changedelete.text = "~";
      };
    };

    # Pending keybind popup.
    which-key = {
      enable = true;
      settings = {
        delay = 0;
        icons.mappings = true;
        spec = [
          {
            __unkeyed-1 = "<leader>s";
            group = "[S]earch";
            mode = ["n" "v"];
          }
          {
            __unkeyed-1 = "<leader>t";
            group = "[T]oggle";
          }
          {
            __unkeyed-1 = "<leader>h";
            group = "Git [H]unk";
            mode = ["n" "v"];
          }
          {
            __unkeyed-1 = "<leader>x";
            group = "Diagnostics (Trouble)";
          }
          {
            __unkeyed-1 = "gr";
            group = "LSP Actions";
            mode = ["n"];
          }
        ];
      };
    };

    # Highlight TODO/FIXME/NOTE comments (integrates with Trouble via `<leader>xt`).
    todo-comments = {
      enable = true;
      settings.signs = false;
    };

    # Unified mini.nvim modules (icons, textobjects, autopairs, surround, statusline).
    mini = {
      enable = true;
      # Emulate nvim-web-devicons for Telescope, Oil, and Trouble without an extra plugin.
      mockDevIcons = true;
      modules = {
        icons = {};
        ai = {
          # Avoid conflicts with Neovim 0.12's built-in incremental selection (`an`/`in`).
          mappings = {
            around_next = "aa";
            inside_next = "ii";
          };
          n_lines = 500;
        };
        pairs = {};
        surround = {};
        statusline = {
          use_icons = true;
        };
      };
    };

    # Cohesive QoL modules: indent guides, LSP reference highlighting (`words`),
    # and large-file protection (`bigfile` / `quickfile`).
    snacks = {
      enable = true;
      settings = {
        bigfile.enabled = true;
        indent.enabled = true;
        quickfile.enabled = true;
        words.enabled = true;
      };
    };

    # Fuzzy finder + native FZF sorter + vim.ui.select integration.
    telescope = {
      enable = true;
      # Keep null so Nixvim does not set $BAT_THEME="catppuccin" and break modules/home/bat/.
      highlightTheme = null;
      extensions = {
        fzf-native.enable = true;
        ui-select.enable = true;
      };
      keymaps = {
        "<leader>sh" = {
          action = "help_tags";
          options.desc = "[S]earch [H]elp";
        };
        "<leader>sk" = {
          action = "keymaps";
          options.desc = "[S]earch [K]eymaps";
        };
        "<leader>sf" = {
          action = "find_files";
          options.desc = "[S]earch [F]iles";
        };
        "<leader>ss" = {
          action = "builtin";
          options.desc = "[S]earch [S]elect Telescope";
        };
        "<leader>sw" = {
          action = "grep_string";
          mode = ["n" "v"];
          options.desc = "[S]earch current [W]ord";
        };
        "<leader>sg" = {
          action = "live_grep";
          options.desc = "[S]earch by [G]rep";
        };
        "<leader>sd" = {
          action = "diagnostics";
          options.desc = "[S]earch [D]iagnostics";
        };
        "<leader>sr" = {
          action = "resume";
          options.desc = "[S]earch [R]esume";
        };
        "<leader>s." = {
          action = "oldfiles";
          options.desc = "[S]earch Recent Files (\".\" for repeat)";
        };
        "<leader>sc" = {
          action = "commands";
          options.desc = "[S]earch [C]ommands";
        };
        "<leader><leader>" = {
          action = "buffers";
          options.desc = "[ ] Find existing buffers";
        };
      };
    };

    # Buffer-native filesystem editor (uses mini.icons via mockDevIcons).
    oil = {
      enable = true;
      settings = {
        columns = ["icon"];
        view_options.show_hidden = true;
      };
    };

    # Structured diagnostics, references, TODO, and quickfix panel.
    trouble.enable = true;

    # Snippet engine + modern completion engine (auto-wires LSP capabilities).
    luasnip.enable = true;

    blink-cmp = {
      enable = true;
      setupLspCapabilities = true;
      settings = {
        keymap.preset = "default";
        appearance.nerd_font_variant = "mono";
        completion.documentation = {
          auto_show = false;
          auto_show_delay_ms = 500;
        };
        sources.default = [
          "lsp"
          "path"
          "snippets"
        ];
        snippets.preset = "luasnip";
        # Nixpkgs builds blink-cmp's Rust fuzzy library at build time (no runtime download).
        fuzzy.implementation = "prefer_rust_with_warning";
        signature.enabled = true;
      };
    };

    # Tree-sitter: targets nvim-treesitter `main` and Neovim v0.12's native APIs
    # (vim.treesitter.start, indentexpr, vim.treesitter.foldexpr) with Nix-built grammars.
    treesitter = {
      enable = true;
      highlight.enable = true;
      indent.enable = true;
      folding.enable = true;
      # Extension point: add language grammars here as needed.
      grammarPackages = with config.plugins.treesitter.package.builtGrammars; [
        bash
        c
        diff
        html
        lua
        luadoc
        markdown
        markdown_inline
        nix
        query
        vim
        vimdoc
      ];
    };
  };
}
