# Declarative Nixvim plugin stack matching `NvChad/NvChad` (`v2.5`) `lua/nvchad/plugins/init.lua`
# and `lua/nvchad/configs/*.lua`, omitting `mason.nvim` in favor of Nix-managed tooling.
{
  config,
  lib,
  pkgs,
  ...
}: let
  mkRaw = lib.nixvim.mkRaw;
in {
  plugins = {
    web-devicons = {
      enable = true;
      settings.override = mkRaw "require('nvchad.icons.devicons')";
    };

    indent-blankline = {
      enable = true;
      settings = {
        indent = {
          char = "│";
          highlight = "IblIndent";
        };
        scope = {
          char = "│";
          highlight = "IblScope";
        };
      };
      luaConfig.pre = ''
        do
          local hooks = require("ibl.hooks")
          hooks.register(hooks.type.WHITESPACE, hooks.builtin.hide_first_space_indent_level)
        end
      '';
      luaConfig.post = ''
        pcall(dofile, vim.g.base46_cache .. "blankline")
      '';
    };

    nvim-tree = {
      enable = true;
      settings = {
        filters.dotfiles = false;
        disable_netrw = true;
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
          icons.glyphs = {
            default = "󰈚";
            folder = {
              default = "";
              empty = "";
              empty_open = "";
              open = "";
              symlink = "";
            };
            git.unmerged = "";
          };
        };
      };
    };

    telescope = {
      enable = true;
      extensions = {
        fzf-native.enable = true;
        manix.enable = true;
      };
      enabledExtensions = ["themes" "terms"];
      settings.defaults = {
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
        mappings.n.q = mkRaw "require('telescope.actions').close";
      };
    };

    which-key = {
      enable = true;
      settings.spec = [
        {
          __unkeyed-1 = "<leader>c";
          group = "Code";
        }
        {
          __unkeyed-1 = "<leader>d";
          group = "Debug";
        }
        {
          __unkeyed-1 = "<leader>f";
          group = "Find / Format";
        }
        {
          __unkeyed-1 = "<leader>g";
          group = "Git";
        }
        {
          __unkeyed-1 = "<leader>l";
          group = "LaTeX (VimTeX)";
        }
        {
          __unkeyed-1 = "<leader>m";
          group = "Markdown / Marks";
        }
        {
          __unkeyed-1 = "<leader>o";
          group = "Overseer Tasks";
        }
        {
          __unkeyed-1 = "<leader>q";
          group = "Trouble / Diagnostics";
        }
        {
          __unkeyed-1 = "<leader>r";
          group = "REPL / Rename";
        }
        {
          __unkeyed-1 = "<leader>s";
          group = "Search & Replace";
        }
        {
          __unkeyed-1 = "<leader>S";
          group = "Session";
        }
        {
          __unkeyed-1 = "<leader>t";
          group = "Test / Themes";
        }
        {
          __unkeyed-1 = "<leader>u";
          group = "UI & Toggles";
        }
        {
          __unkeyed-1 = "<leader>w";
          group = "Workspace / WhichKey";
        }
      ];
    };

    fidget = {
      enable = true;
      settings.notification.window.winblend = 0;
    };

    friendly-snippets.enable = true;

    luasnip = {
      enable = true;
      settings = {
        history = true;
        enable_autosnippets = true;
        updateevents = "TextChanged,TextChangedI";
      };
      fromVscode = [{}];
      fromSnipmate = [{}];
      fromLua = [{}];
      luaConfig.post = ''
        -- fix luasnip #258
        vim.api.nvim_create_autocmd("InsertLeave", {
          callback = function()
            local ls = require("luasnip")
            if ls.session.current_nodes[vim.api.nvim_get_current_buf()] and not ls.session.jump_active then
              ls.unlink_current()
            end
          end,
        })
      '';
    };

    nvim-autopairs = {
      enable = true;
      settings = {
        fast_wrap = {};
        disable_filetype = ["TelescopePrompt" "vim"];
      };
    };

    blink-cmp-latex.enable = true;
    blink-cmp-spell.enable = true;
    blink-emoji.enable = true;

    blink-cmp = {
      enable = true;
      settings = {
        snippets.preset = "luasnip";
        cmdline.enabled = true;
        appearance.nerd_font_variant = "normal";
        fuzzy.implementation = "prefer_rust";
        sources = {
          default = [
            "lazydev"
            "lsp"
            "snippets"
            "buffer"
            "path"
          ];
          per_filetype = {
            tex = ["lsp" "snippets" "latex" "spell" "buffer" "path"];
            plaintex = ["lsp" "snippets" "latex" "spell" "buffer" "path"];
            markdown = ["lsp" "snippets" "latex" "spell" "emoji" "buffer" "path"];
            typst = ["lsp" "snippets" "latex" "spell" "buffer" "path"];
            gitcommit = ["lsp" "snippets" "spell" "emoji" "buffer" "path"];
            text = ["spell" "buffer" "path"];
          };
          providers = {
            lazydev = {
              name = "LazyDev";
              module = "lazydev.integrations.blink";
              score_offset = 100;
            };
            latex = {
              name = "Latex";
              module = "blink-cmp-latex";
              opts.insert_command = mkRaw ''
                function(ctx)
                  local ft = vim.api.nvim_get_option_value("filetype", { scope = "local", buf = ctx.bufnr })
                  return ft == "tex" or ft == "plaintex"
                end
              '';
            };
            spell = {
              name = "Spell";
              module = "blink-cmp-spell";
              opts = {
                max_entries = 5;
                use_cmp_spell_sorting = true;
              };
            };
            emoji = {
              name = "Emoji";
              module = "blink-emoji";
              score_offset = 15;
              opts.insert = true;
            };
          };
        };
        keymap = {
          preset = "default";
          "<CR>" = ["accept" "fallback"];
          "<Tab>" = ["select_next" "snippet_forward" "fallback"];
          "<S-Tab>" = ["select_prev" "snippet_backward" "fallback"];
        };
        completion = {
          documentation = {
            auto_show = true;
            auto_show_delay_ms = 200;
            window.border = "single";
          };
          menu = mkRaw "require('nvchad.blink').menu";
        };
      };
    };

    treesitter = {
      enable = true;
      highlight = {
        enable = true;
        # Let VimTeX own LaTeX syntax, math conceal, and `in_mathzone()`.
        disable = ["latex" "tex"];
      };
      indent.enable = true;
      folding.enable = true;
      nixvimInjections = true;
      grammarPackages = with config.plugins.treesitter.package.builtGrammars; [
        awk
        bash
        bibtex
        c
        cmake
        cpp
        css
        diff
        dockerfile
        editorconfig
        git_config
        git_rebase
        gitattributes
        gitcommit
        gitignore
        html
        ini
        javascript
        jq
        jsdoc
        json
        json5
        latex
        lua
        luadoc
        luap
        make
        markdown
        markdown_inline
        nix
        printf
        python
        query
        regex
        requirements
        rst
        scss
        ssh_config
        toml
        tsx
        typescript
        typst
        vim
        vimdoc
        xml
        yaml
      ];
    };

    # Toggleable format-on-save (`<leader>uf` global, `<leader>uF` buffer; `<leader>fm` manual).
    conform-nvim = {
      enable = true;
      settings = {
        notify_on_error = false;
        default_format_opts = {
          timeout_ms = 3000;
          lsp_format = "fallback";
        };
        format_on_save = mkRaw ''
          function(bufnr)
            if vim.g.autoformat == false or vim.b[bufnr].autoformat == false then
              return
            end
            return { timeout_ms = 1500, lsp_format = "fallback" }
          end
        '';
        formatters_by_ft = {
          bash = ["shfmt"];
          bats = ["shfmt"];
          bib = ["bibtex-tidy"];
          c = ["clang_format"];
          cpp = ["clang_format"];
          css = ["prettier"];
          html = ["prettier"];
          javascript = ["prettier"];
          javascriptreact = ["prettier"];
          json = ["prettier"];
          jsonc = ["prettier"];
          lua = ["stylua"];
          markdown = ["prettier"];
          nix = ["alejandra"];
          plaintex = ["tex-fmt"];
          python = ["ruff_organize_imports" "ruff_format"];
          scss = ["prettier"];
          sh = ["shfmt"];
          tex = ["tex-fmt"];
          toml = ["taplo"];
          typescript = ["prettier"];
          typescriptreact = ["prettier"];
          typst = ["typstyle"];
          yaml = ["prettier"];
          "_" = ["trim_whitespace"];
        };
        formatters = {
          alejandra.command = lib.getExe pkgs.alejandra;
          bibtex-tidy.command = lib.getExe pkgs.bibtex-tidy;
          clang_format.command = "${pkgs.clang-tools}/bin/clang-format";
          prettier.command = lib.getExe pkgs.prettier;
          ruff_format.command = lib.getExe pkgs.ruff;
          ruff_organize_imports.command = lib.getExe pkgs.ruff;
          shfmt.command = lib.getExe pkgs.shfmt;
          stylua.command = lib.getExe pkgs.stylua;
          taplo.command = lib.getExe pkgs.taplo;
          tex-fmt.command = lib.getExe pkgs.tex-fmt;
          typstyle.command = lib.getExe pkgs.typstyle;
        };
      };
    };
  };

  keymaps = [
    {
      mode = "n";
      key = "<leader>uf";
      action = mkRaw ''
        function()
          if vim.g.autoformat == false then
            vim.g.autoformat = true
            vim.notify("Autoformat (global): enabled", vim.log.levels.INFO)
          else
            vim.g.autoformat = false
            vim.notify("Autoformat (global): disabled", vim.log.levels.INFO)
          end
        end
      '';
      options.desc = "Toggle Autoformat (Global)";
    }
    {
      mode = "n";
      key = "<leader>uF";
      action = mkRaw ''
        function()
          if vim.b.autoformat == false then
            vim.b.autoformat = true
            vim.notify("Autoformat (buffer): enabled", vim.log.levels.INFO)
          else
            vim.b.autoformat = false
            vim.notify("Autoformat (buffer): disabled", vim.log.levels.INFO)
          end
        end
      '';
      options.desc = "Toggle Autoformat (Buffer)";
    }
    {
      mode = "n";
      key = "<leader>fn";
      action = "<cmd>Telescope manix<CR>";
      options.desc = "Find Nix Docs (Manix)";
    }
    {
      mode = "n";
      key = "<leader>fN";
      action = mkRaw "function() require('telescope').extensions.manix.manix({ cword = true }) end";
      options.desc = "Find Nix Docs (Word)";
    }
  ];
}
