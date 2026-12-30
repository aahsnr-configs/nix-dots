# LazyVim v16.1.0 language extras: C/C++ (clangd-extensions), Markdown (render-markdown),
# LaTeX (vimtex using the system custom CTAN TeX Live), and Typst (typst-preview).
{lib, ...}: let
  mkRaw = lib.nixvim.mkRaw;
in {
  plugins = {
    clangd-extensions = {
      enable = true;
      enableOffsetEncodingWorkaround = true;
      settings.inlay_hints.inline = false;
    };

    render-markdown = {
      enable = true;
      settings = {
        code = {
          sign = false;
          width = "block";
          right_pad = 1;
        };
        heading = {
          sign = false;
          icons = [];
        };
        checkbox.enabled = false;
      };
    };

    vimtex = {
      enable = true;
      # Reuse nix-dots' custom CTAN TeX Live environment (`programs.texlive.package`) on PATH
      # instead of pulling a duplicate `pkgs.texliveMedium` closure.
      texlivePackage = null;
      settings = {
        view_method = "zathura";
        quickfix_mode = 0;
        mappings_disable.n = ["K"];
      };
    };

    typst-preview.enable = true;
  };

  autoGroups.lazyvim_lang_extras.clear = true;

  autoCmd = [
    {
      desc = "C/C++ switch source/header keymap";
      group = "lazyvim_lang_extras";
      event = ["FileType"];
      pattern = ["c" "cpp" "objc" "objcpp"];
      callback = mkRaw ''
        function(event)
          vim.keymap.set("n", "<leader>ch", "<cmd>LspClangdSwitchSourceHeader<cr>", {
            buffer = event.buf,
            desc = "Switch Source/Header (C/C++)",
          })
        end
      '';
    }
    {
      desc = "Typst live preview keymap";
      group = "lazyvim_lang_extras";
      event = ["FileType"];
      pattern = ["typst"];
      callback = mkRaw ''
        function(event)
          vim.keymap.set("n", "<leader>cp", "<cmd>TypstPreviewToggle<cr>", {
            buffer = event.buf,
            desc = "Toggle Typst Preview",
          })
        end
      '';
    }
  ];

  keymaps = [
    {
      mode = "n";
      key = "<leader>um";
      action = "<cmd>RenderMarkdown toggle<cr>";
      options.desc = "Toggle Render Markdown";
    }
  ];
}
