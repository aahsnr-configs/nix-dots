# Core UX, fuzzy finding, completion, snippets, and Tree-sitter plugins.
# Colorscheme is managed by Stylix (Flamingo Haze) via stylix.targets.nixvim.
# Extension point: add new plugins here or split into `plugins/*.nix` as the list grows.
{config, ...}: {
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
            __unkeyed-1 = "<leader>b";
            group = "[B]uffer";
          }
          {
            __unkeyed-1 = "<leader>f";
            group = "[F]ind / Format";
            mode = ["n" "v"];
          }
          {
            __unkeyed-1 = "<leader>g";
            group = "[G]it";
          }
          {
            __unkeyed-1 = "<leader>s";
            group = "[S]earch";
            mode = ["n" "v"];
          }
          {
            __unkeyed-1 = "<leader>S";
            group = "[S]ession";
          }
          {
            __unkeyed-1 = "<leader>t";
            group = "[T]oggle";
          }
          {
            __unkeyed-1 = "<leader>u";
            group = "[U]I";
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
          {
            __unkeyed-1 = "gs";
            group = "Surround";
            mode = ["n" "v"];
          }
        ];
      };
    };

    # Highlight TODO/FIXME/NOTE comments (integrates with Trouble via `<leader>xt`).
    todo-comments = {
      enable = true;
      settings.signs = false;
    };

    # Unified mini.nvim modules (icons, textobjects, autopairs, surround).
    mini = {
      enable = true;
      # Emulate nvim-web-devicons for Telescope, Oil, and Trouble without an extra plugin.
      mockDevIcons = true;
      modules = {
        icons = {};
        ai = {
          # Avoid conflicts with Neovim 0.12's built-in incremental selection (`an`/`in`)
          # without clobbering `aa`/`ii` textobjects (`aN`/`iN` for next, `aL`/`iL` for last).
          mappings = {
            around_next = "aN";
            inside_next = "iN";
            around_last = "aL";
            inside_last = "iL";
          };
          n_lines = 500;
        };
        pairs = {};
        surround = {
          # Move off default `s*` bindings so bare `s` in `qol.nix` (`flash.jump()`) does not shadow them.
          mappings = {
            add = "gsa";
            delete = "gsd";
            find = "gsf";
            find_left = "gsF";
            highlight = "gsh";
            replace = "gsr";
          };
        };
      };
    };

    # Fuzzy finder + native FZF sorter + vim.ui.select integration.
    telescope = {
      enable = true;
      # Keep null so Nixvim does not override $BAT_THEME and break modules/home/bat/.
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
