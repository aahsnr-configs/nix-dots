# Modern in-buffer Markdown rendering (render-markdown.nvim) and extra Tree-sitter grammars.
{config, ...}: {
  plugins = {
    render-markdown = {
      enable = true;
      settings = {
        enabled = true;
        file_types = ["markdown"];
        render_modes = ["n" "c" "t"];
        anti_conceal.enabled = true;
        # Native in-process LSP completions for checkboxes and callouts (works with blink-cmp).
        completions.lsp.enabled = true;
        heading = {
          sign = false;
          width = "block";
          left_pad = 1;
          right_pad = 2;
          border = true;
          icons = ["󰲡 " "󰲣 " "󰲥 " "󰲧 " "󰲩 " "󰲫 "];
        };
        code = {
          sign = false;
          width = "block";
          left_pad = 2;
          right_pad = 2;
          border = "thin";
          language_pad = 1;
        };
        bullet.right_pad = 1;
        checkbox.enabled = true;
        pipe_table.preset = "round";
        callout = {
          note.rendered = "󰋽 Note";
          tip.rendered = "󰌶 Tip";
          important.rendered = "󰅾 Important";
          warning.rendered = "󰀪 Warning";
          caution.rendered = "󰳦 Caution";
        };
      };
    };

    treesitter.grammarPackages = with config.plugins.treesitter.package.builtGrammars; [
      latex
      yaml
    ];
  };

  keymaps = [
    {
      mode = "n";
      key = "<leader>tm";
      action = "<cmd>RenderMarkdown toggle<CR>";
      options.desc = "[T]oggle [M]arkdown rendering";
    }
  ];
}
