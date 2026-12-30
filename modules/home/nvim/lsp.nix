# NvChad v2.5 LSP and asynchronous linting layer using Neovim 0.12 native `vim.lsp.config` /
# `vim.lsp.enable` via Nixvim's `lsp.servers` (no Mason; all servers and linters come from Nix).
{
  flakePath,
  hostName,
}: {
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

    # Auto-inject SchemaStore JSON & YAML schemas into `lsp.servers.{jsonls,yamlls}`.
    schemastore = {
      enable = true;
      json.enable = true;
      yaml.enable = true;
    };

    lint = {
      enable = true;
      lintersByFt = {
        bash = ["shellcheck"];
        bats = ["shellcheck"];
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
      nixd = {
        enable = true;
        config.settings.nixd = {
          nixpkgs.expr = ''import (builtins.getFlake "${flakePath}").inputs.nixpkgs { }'';
          formatting.command = [(lib.getExe pkgs.alejandra)];
          options = {
            nixos.expr = ''(builtins.getFlake "${flakePath}").nixosConfigurations.${hostName}.options'';
            home_manager.expr = ''(builtins.getFlake "${flakePath}").nixosConfigurations.${hostName}.options.home-manager.users.type.getSubOptions []'';
            nixvim.expr = ''(builtins.getFlake "${flakePath}").nixosConfigurations.${hostName}.options.home-manager.users.type.getSubOptions [].programs.nixvim.type.getSubOptions []'';
          };
        };
      };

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

      bashls = {
        enable = true;
        config.settings.bashIde = {
          globPattern = "*@(.sh|.inc|.bash|.command|.bats)";
          shellcheckArguments = ["--external-sources"];
          shfmt = {
            binaryNextLine = true;
            caseIndent = true;
            spaceRedirect = true;
          };
        };
      };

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
      texlab = {
        enable = true;
        config.settings.texlab = {
          auxDirectory = "build";
          bibtexFormatter = "texlab";
          latexFormatter = "tex-fmt";
          chktex = {
            onOpenAndSave = true;
            onEdit = false;
          };
          build = {
            executable = "latexmk";
            args = [
              "-lualatex"
              "-interaction=nonstopmode"
              "-synctex=1"
              "-shell-escape"
              "-outdir=build"
              "%f"
            ];
            forwardSearchAfter = false;
            onSave = false;
          };
          forwardSearch = {
            executable = "zathura";
            args = [
              "--synctex-forward"
              "%l:1:%f"
              "%p"
            ];
          };
        };
      };
      harper_ls = {
        enable = true;
        config.filetypes = [
          "tex"
          "plaintex"
          "bib"
          "markdown"
          "typst"
          "gitcommit"
        ];
      };
      tinymist = {
        enable = true;
        config.settings = {
          formatterMode = "typstyle";
          exportPdf = "onType";
          semanticTokens = "disable";
        };
      };

      vtsls = {
        enable = true;
        config.settings = {
          complete_function_calls = true;
          vtsls = {
            enableMoveToFileCodeAction = true;
            autoUseWorkspaceTsdk = true;
            experimental.completion.enableServerSideFuzzyMatch = true;
          };
          typescript = {
            updateImportsOnFileMove.enabled = "always";
            suggest.completeFunctionCalls = true;
            inlayHints = {
              enumMemberValues.enabled = true;
              functionLikeReturnTypes.enabled = true;
              parameterNames.enabled = "literals";
              parameterTypes.enabled = true;
              propertyDeclarationTypes.enabled = true;
              variableTypes.enabled = false;
            };
          };
          javascript = {
            updateImportsOnFileMove.enabled = "always";
            inlayHints = {
              enumMemberValues.enabled = true;
              functionLikeReturnTypes.enabled = true;
              parameterNames.enabled = "literals";
              parameterTypes.enabled = true;
            };
          };
        };
      };

      html.enable = true;
      cssls.enable = true;
      eslint = {
        enable = true;
        config.settings.workingDirectory.mode = "auto";
      };
    };

    # NvChad v2.5 `LspAttach` keymaps + Telescope references/implementations.
    keymaps = [
      {
        mode = "n";
        key = "gD";
        lspBufAction = "declaration";
        options.desc = "LSP Go to declaration";
      }
      {
        mode = "n";
        key = "gd";
        lspBufAction = "definition";
        options.desc = "LSP Go to definition";
      }
      {
        mode = "n";
        key = "<leader>wa";
        lspBufAction = "add_workspace_folder";
        options.desc = "LSP Add workspace folder";
      }
      {
        mode = "n";
        key = "<leader>wr";
        lspBufAction = "remove_workspace_folder";
        options.desc = "LSP Remove workspace folder";
      }
      {
        mode = "n";
        key = "<leader>wl";
        action = mkRaw ''
          function()
            print(vim.inspect(vim.lsp.buf.list_workspace_folders()))
          end
        '';
        options.desc = "LSP List workspace folders";
      }
      {
        mode = "n";
        key = "<leader>D";
        lspBufAction = "type_definition";
        options.desc = "LSP Go to type definition";
      }
      {
        mode = "n";
        key = "<leader>ra";
        action = mkRaw "require('nvchad.lsp.renamer')";
        options.desc = "LSP NvRenamer";
      }
      {
        mode = "n";
        key = "K";
        lspBufAction = "hover";
        options.desc = "LSP Hover";
      }
      {
        mode = "n";
        key = "gr";
        action = "<cmd>Telescope lsp_references<CR>";
        options.desc = "LSP References";
      }
      {
        mode = "n";
        key = "gI";
        action = "<cmd>Telescope lsp_implementations<CR>";
        options.desc = "LSP Implementations";
      }
      {
        mode = ["n" "x"];
        key = "<leader>ca";
        lspBufAction = "code_action";
        options.desc = "LSP Code action";
      }
      {
        mode = "n";
        key = "<leader>cl";
        action = "<cmd>checkhealth vim.lsp<CR>";
        options.desc = "LSP Info";
      }
    ];
  };

  autoGroups.nvchad_web_lsp.clear = true;

  autoCmd = [
    {
      desc = "ESLint fix-all buffer keymap";
      group = "nvchad_web_lsp";
      event = ["FileType"];
      pattern = ["javascript" "javascriptreact" "typescript" "typescriptreact"];
      callback = mkRaw ''
        function(event)
          vim.keymap.set("n", "<leader>cE", function()
            if vim.fn.exists(":LspEslintFixAll") == 2 then
              vim.cmd("LspEslintFixAll")
            elseif vim.fn.exists(":EslintFixAll") == 2 then
              vim.cmd("EslintFixAll")
            end
          end, {
            buffer = event.buf,
            desc = "ESLint Fix All",
          })
        end
      '';
    }
  ];

  extraConfigLua = ''
    require("nvchad.lsp").diagnostic_config()
    vim.diagnostic.config({ virtual_text = false })

    vim.lsp.config("*", {
      on_init = function(client, _)
        if vim.fn.has("nvim-0.11") ~= 1 then
          if client.supports_method("textDocument/semanticTokens") then
            client.server_capabilities.semanticTokensProvider = nil
          end
        else
          if client:supports_method("textDocument/semanticTokens") then
            client.server_capabilities.semanticTokensProvider = nil
          end
        end
      end,
    })
  '';
}
