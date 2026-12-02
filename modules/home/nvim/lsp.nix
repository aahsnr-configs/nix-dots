# Native Neovim v0.12 LSP configuration (`vim.lsp.config` / `vim.lsp.enable`),
# LSP status notifications (fidget), and formatting (conform-nvim).
{
  lib,
  pkgs,
  ...
}: {
  # Upstream default server configs for Neovim's built-in `vim.lsp`,
  # subtle LSP progress notifications (fidget), and formatting (conform-nvim).
  plugins = {
    lspconfig.enable = true;
    fidget.enable = true;

    # Triggered manually with `<leader>f`;
    # add `format_on_save = { timeout_ms = 500; lsp_format = "fallback"; };` when desired.
    conform-nvim = {
      enable = true;
      settings = {
        notify_on_error = false;
        default_format_opts.lsp_format = "fallback";
        # Extension point: map filetypes to external formatters here.
        formatters_by_ft = {
          lua = ["stylua"];
          nix = ["alejandra"];
        };
        formatters = {
          alejandra.command = lib.getExe pkgs.alejandra;
          stylua.command = lib.getExe pkgs.stylua;
        };
      };
    };
  };

  lsp = {
    # Enable LSP inlay hints globally via Neovim's native API.
    inlayHints.enable = true;

    # Extension point: add language servers here (Nixvim installs their packages automatically).
    servers = {
      lua_ls = {
        enable = true;
        config.settings.Lua = {
          runtime = {
            version = "LuaJIT";
            path = [
              "lua/?.lua"
              "lua/?/init.lua"
            ];
          };
          workspace.checkThirdParty = false;
          # Formatting is handled by stylua via conform-nvim.
          format.enable = false;
        };
      };

      stylua.enable = true;
      nixd.enable = true;
    };

    # Buffer-local LSP keymaps registered automatically on LspAttach.
    keymaps = [
      {
        mode = "n";
        key = "grn";
        lspBufAction = "rename";
        options.desc = "LSP: [R]e[n]ame";
      }
      {
        mode = ["n" "x"];
        key = "gra";
        lspBufAction = "code_action";
        options.desc = "LSP: [G]oto Code [A]ction";
      }
      {
        mode = "n";
        key = "grD";
        lspBufAction = "declaration";
        options.desc = "LSP: [G]oto [D]eclaration";
      }
      {
        mode = "n";
        key = "grr";
        action = "<cmd>Telescope lsp_references<CR>";
        options.desc = "LSP: [G]oto [R]eferences";
      }
      {
        mode = "n";
        key = "gri";
        action = "<cmd>Telescope lsp_implementations<CR>";
        options.desc = "LSP: [G]oto [I]mplementation";
      }
      {
        mode = "n";
        key = "grd";
        action = "<cmd>Telescope lsp_definitions<CR>";
        options.desc = "LSP: [G]oto [D]efinition";
      }
      {
        mode = "n";
        key = "gO";
        action = "<cmd>Telescope lsp_document_symbols<CR>";
        options.desc = "LSP: Open Document Symbols";
      }
      {
        mode = "n";
        key = "gW";
        action = "<cmd>Telescope lsp_dynamic_workspace_symbols<CR>";
        options.desc = "LSP: Open Workspace Symbols";
      }
      {
        mode = "n";
        key = "grt";
        action = "<cmd>Telescope lsp_type_definitions<CR>";
        options.desc = "LSP: [G]oto [T]ype Definition";
      }
    ];
  };
}
