# LazyVim v16.1.0 LSP, formatting (conform.nvim), and linting (nvim-lint) layer.
# Uses Neovim 0.12's native `vim.lsp.config` / `vim.lsp.enable` via Nixvim's `lsp.servers`.
{
  lib,
  pkgs,
  ...
}: let
  mkRaw = lib.nixvim.mkRaw;
in {
  plugins = {
    lspconfig.enable = true;

    lazydev = {
      enable = true;
      settings.library = [
        {
          path = "\${3rd}/luv/library";
          words = ["vim%.uv"];
        }
      ];
    };

    # Auto-injects SchemaStore JSON & YAML schemas into `lsp.servers.{jsonls,yamlls}`.
    schemastore = {
      enable = true;
      json.enable = true;
      yaml.enable = true;
    };

    # LazyVim formatting via conform.nvim (respects `<leader>uf` / `<leader>uF` autoformat toggles).
    conform-nvim = {
      enable = true;
      settings = {
        notify_on_error = false;
        default_format_opts = {
          timeout_ms = 3000;
          async = false;
          quiet = false;
          lsp_format = "fallback";
        };
        format_on_save = mkRaw ''
          function(bufnr)
            if vim.g.autoformat == false or vim.b[bufnr].autoformat == false then
              return
            end
            return { timeout_ms = 1000, lsp_format = "fallback" }
          end
        '';
        formatters_by_ft = {
          bash = ["shfmt"];
          c = ["clang_format"];
          cpp = ["clang_format"];
          css = ["prettier"];
          html = ["prettier"];
          javascript = ["prettier"];
          json = ["prettier"];
          jsonc = ["prettier"];
          lua = ["stylua"];
          markdown = ["prettier"];
          nix = ["alejandra"];
          python = ["ruff_organize_imports" "ruff_format"];
          sh = ["shfmt"];
          toml = ["taplo"];
          typescript = ["prettier"];
          typst = ["typstyle"];
          yaml = ["prettier"];
          "_" = ["trim_whitespace"];
        };
        formatters = {
          alejandra.command = lib.getExe pkgs.alejandra;
          clang_format.command = "${pkgs.clang-tools}/bin/clang-format";
          prettier.command = lib.getExe pkgs.prettier;
          ruff_format.command = lib.getExe pkgs.ruff;
          ruff_organize_imports.command = lib.getExe pkgs.ruff;
          shfmt.command = lib.getExe pkgs.shfmt;
          stylua.command = lib.getExe pkgs.stylua;
          taplo.command = lib.getExe pkgs.taplo;
          typstyle.command = lib.getExe pkgs.typstyle;
        };
      };
    };

    # LazyVim asynchronous linting via nvim-lint.
    lint = {
      enable = true;
      lintersByFt = {
        bash = ["shellcheck"];
        markdown = ["markdownlint-cli2"];
        nix = ["statix" "deadnix"];
        sh = ["shellcheck"];
      };
      linters = {
        deadnix.cmd = lib.getExe pkgs.deadnix;
        markdownlint-cli2.cmd = lib.getExe pkgs.markdownlint-cli2;
        shellcheck.cmd = lib.getExe pkgs.shellcheck;
        statix.cmd = lib.getExe pkgs.statix;
      };
      autoCmd = {
        event = ["BufWritePost" "BufReadPost" "InsertLeave"];
        callback = mkRaw ''
          function()
            if vim.bo.modifiable then
              require("lint").try_lint()
            end
          end
        '';
      };
    };
  };

  lsp = {
    inlayHints.enable = true;

    servers = {
      nixd.enable = true;

      lua_ls = {
        enable = true;
        config.settings.Lua = {
          workspace.checkThirdParty = false;
          codeLens.enable = true;
          completion.callSnippet = "Replace";
          doc.privateName = ["^_"];
          hint = {
            enable = true;
            setType = false;
            paramType = true;
            paramName = "Disable";
            semicolon = "Disable";
            arrayIndex = "Disable";
          };
          format.enable = false;
        };
      };

      bashls.enable = true;

      jsonls = {
        enable = true;
        config.settings.json.format.enable = true;
      };

      yamlls = {
        enable = true;
        config.settings = {
          redhat.telemetry.enabled = false;
          yaml = {
            keyOrdering = false;
            format.enable = true;
            validate = true;
          };
        };
      };

      taplo.enable = true;

      basedpyright = {
        enable = true;
        config.settings.basedpyright.analysis = {
          autoSearchPaths = true;
          diagnosticMode = "openFilesOnly";
          useLibraryCodeForTypes = true;
          typeCheckingMode = "standard";
        };
      };

      ruff = {
        enable = true;
        # Avoid duplicate hover popups alongside basedpyright.
        config.on_attach = mkRaw ''
          function(client)
            client.server_capabilities.hoverProvider = false
          end
        '';
      };

      clangd = {
        enable = true;
        config = {
          cmd = [
            "clangd"
            "--background-index"
            "--clang-tidy"
            "--header-insertion=iwyu"
            "--completion-style=detailed"
            "--function-arg-placeholders"
            "--fallback-style=llvm"
          ];
          init_options = {
            usePlaceholders = true;
            completeUnimported = true;
            clangdFileStatus = true;
          };
        };
      };

      marksman.enable = true;
      texlab.enable = true;
      tinymist = {
        enable = true;
        config.settings = {
          formatterMode = "typstyle";
          exportPdf = "onType";
          semanticTokens = "disable";
        };
      };
    };

    # LazyVim buffer-local LSP keymaps attached on LspAttach.
    keymaps = [
      {
        mode = "n";
        key = "<leader>cl";
        action = "<cmd>checkhealth vim.lsp<cr>";
        options.desc = "Lsp Info";
      }
      {
        mode = "n";
        key = "gd";
        action = mkRaw "function() Snacks.picker.lsp_definitions() end";
        options.desc = "Goto Definition";
      }
      {
        mode = "n";
        key = "gr";
        action = mkRaw "function() Snacks.picker.lsp_references() end";
        options = {
          desc = "References";
          nowait = true;
        };
      }
      {
        mode = "n";
        key = "gI";
        action = mkRaw "function() Snacks.picker.lsp_implementations() end";
        options.desc = "Goto Implementation";
      }
      {
        mode = "n";
        key = "gy";
        action = mkRaw "function() Snacks.picker.lsp_type_definitions() end";
        options.desc = "Goto T[y]pe Definition";
      }
      {
        mode = "n";
        key = "gD";
        lspBufAction = "declaration";
        options.desc = "Goto Declaration";
      }
      {
        mode = "n";
        key = "K";
        lspBufAction = "hover";
        options.desc = "Hover";
      }
      {
        mode = "n";
        key = "gK";
        lspBufAction = "signature_help";
        options.desc = "Signature Help";
      }
      {
        mode = "i";
        key = "<c-k>";
        lspBufAction = "signature_help";
        options.desc = "Signature Help";
      }
      {
        mode = ["n" "x"];
        key = "<leader>ca";
        lspBufAction = "code_action";
        options.desc = "Code Action";
      }
      {
        mode = ["n" "x"];
        key = "<leader>cc";
        action = mkRaw "vim.lsp.codelens.run";
        options.desc = "Run Codelens";
      }
      {
        mode = "n";
        key = "<leader>cC";
        action = mkRaw "vim.lsp.codelens.refresh";
        options.desc = "Refresh & Display Codelens";
      }
      {
        mode = "n";
        key = "<leader>cr";
        action = mkRaw ''
          function()
            return ":IncRename " .. vim.fn.expand("<cword>")
          end
        '';
        options = {
          desc = "Rename (IncRename)";
          expr = true;
        };
      }
      {
        mode = "n";
        key = "<leader>cR";
        action = mkRaw "function() Snacks.rename.rename_file() end";
        options.desc = "Rename File";
      }
    ];
  };
}
