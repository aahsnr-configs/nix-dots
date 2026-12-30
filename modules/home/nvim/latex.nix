# Wayland-native LaTeX writing environment on top of NvChad v2.5:
# - VimTeX using `zathura_simple` (D-Bus SyncTeX), `latexmk` + `lualatex` + `-shell-escape`, and `build/`.
# - `luasnip-latex-snippets` (Castel-style math autosnippets using VimTeX's `in_mathzone()`).
# - `nabla.nvim` live equation popup / virtual text previews.
# - Buffer-local prose wrapping, display-line navigation, conceal, and spellchecking.
{
  lib,
  pkgs,
  ...
}: let
  mkRaw = lib.nixvim.mkRaw;
in {
  extraPlugins = [
    pkgs.vimPlugins.luasnip-latex-snippets-nvim
  ];

  plugins = {
    vimtex = {
      enable = true;
      # Reuse nix-dots' custom CTAN TeX Live environment (`programs.texlive.package`) on PATH
      # instead of pulling a duplicate `pkgs.texliveMedium` closure.
      texlivePackage = null;
      # Wayland uses `zathura_simple` (D-Bus SyncTeX) so X11 `xdotool` is unnecessary.
      xdotoolPackage = null;
      settings = {
        view_method = "zathura_simple";
        # Avoid false `ldd $(which zathura)` warning on NixOS wrapper scripts.
        view_zathura_check_libsynctex = 0;
        compiler_method = "latexmk";
        compiler_latexmk_engines = {
          _ = "-lualatex";
        };
        compiler_latexmk = {
          aux_dir = "build";
          out_dir = "build";
          options = [
            "-shell-escape"
            "-verbose"
            "-file-line-error"
            "-synctex=1"
            "-interaction=nonstopmode"
          ];
        };
        syntax_enabled = 1;
        syntax_conceal_disable = 0;
        quickfix_mode = 0;
        quickfix_open_on_warning = 0;
        toc_config = {
          split_pos = "vert rightbelow";
          split_width = 36;
          show_help = 0;
        };
        # Keep `K` for texlab LSP hover.
        mappings_disable.n = ["K"];
      };
    };

    nabla.enable = true;
  };

  extraConfigLua = ''
    require("luasnip-latex-snippets")
  '';

  autoGroups.nvchad_latex.clear = true;

  autoCmd = [
    {
      desc = "LaTeX & BibTeX writing ergonomics (wrap, conceal, spell, gj/gk)";
      group = "nvchad_latex";
      event = ["FileType"];
      pattern = ["tex" "plaintex" "bib"];
      callback = mkRaw ''
        function(event)
          vim.opt_local.wrap = true
          vim.opt_local.linebreak = true
          vim.opt_local.breakindent = true
          vim.opt_local.conceallevel = 2
          vim.opt_local.spell = true
          vim.opt_local.spelllang = "en_us"

          vim.keymap.set({ "n", "x" }, "j", "v:count == 0 ? 'gj' : 'j'", {
            buffer = event.buf,
            expr = true,
            silent = true,
            desc = "Move down by display line",
          })
          vim.keymap.set({ "n", "x" }, "k", "v:count == 0 ? 'gk' : 'k'", {
            buffer = event.buf,
            expr = true,
            silent = true,
            desc = "Move up by display line",
          })
        end
      '';
    }
    {
      desc = "LaTeX equation preview (Nabla) and word count keymaps";
      group = "nvchad_latex";
      event = ["FileType"];
      pattern = ["tex" "plaintex"];
      callback = mkRaw ''
        function(event)
          vim.keymap.set("n", "<leader>lp", function()
            require("nabla").popup({ border = "single" })
          end, {
            buffer = event.buf,
            desc = "LaTeX Math Popup (Nabla)",
          })
          vim.keymap.set("n", "<leader>lP", function()
            require("nabla").toggle_virt()
          end, {
            buffer = event.buf,
            desc = "LaTeX Toggle Virtual Math (Nabla)",
          })
          vim.keymap.set("n", "<leader>lw", "<cmd>VimtexCountWords<CR>", {
            buffer = event.buf,
            desc = "LaTeX Word Count",
          })
        end
      '';
    }
  ];
}
