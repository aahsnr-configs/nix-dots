# Best-practice Markdown & prose writing layer on top of NvChad v2.5:
# - In-buffer `render-markdown.nvim` (no external browser/Node preview server).
# - `bullets.vim` list/checkbox continuation (keeps NvChad `<leader>x` intact via `<leader>mx`).
# - `img-clip.nvim` Wayland clipboard paste into `./assets/`.
# - `otter.nvim` LSP inside fenced code blocks (activated on demand via `<leader>mo`).
# - `twilight.nvim` paragraph focus (paired with `zen-mode` on `<leader>uz` and `<leader>uT`).
# - Prose wrap, display-line `gj`/`gk`, undo breakpoints, reading-time counter, and Pandoc export.
{lib, ...}: let
  mkRaw = lib.nixvim.mkRaw;
in {
  plugins = {
    render-markdown = {
      enable = true;
      settings = {
        enabled = true;
        file_types = ["markdown"];
        render_modes = ["n" "c" "t"];
        anti_conceal.enabled = true;
        completions.blink.enabled = true;
        # Avoid external utftex/latex2text dependency; `<leader>me` uses `nabla.nvim`.
        latex.enabled = false;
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

    bullets = {
      enable = true;
      settings = {
        enabled_file_types = ["markdown" "text" "gitcommit"];
        # Avoid default `<leader>x` hijacking NvChad's close-buffer keymap.
        set_mappings = 0;
        custom_mappings = [
          ["imap" "<cr>" "<Plug>(bullets-newline)"]
          ["inoremap" "<C-cr>" "<cr>"]
          ["nmap" "o" "<Plug>(bullets-newline)"]
          ["vmap" "gN" "<Plug>(bullets-renumber)"]
          ["nmap" "gN" "<Plug>(bullets-renumber)"]
          ["nmap" "<leader>mx" "<Plug>(bullets-toggle-checkbox)"]
          ["imap" "<C-t>" "<Plug>(bullets-demote)"]
          ["nmap" ">>" "<Plug>(bullets-demote)"]
          ["vmap" ">" "<Plug>(bullets-demote)"]
          ["imap" "<C-d>" "<Plug>(bullets-promote)"]
          ["nmap" "<<" "<Plug>(bullets-promote)"]
          ["vmap" "<" "<Plug>(bullets-promote)"]
        ];
      };
    };

    img-clip = {
      enable = true;
      settings.default = {
        dir_path = "assets";
        relative_to_current_file = true;
        prompt_for_file_name = true;
        drag_and_drop.insert_mode = true;
      };
    };

    otter = {
      enable = true;
      autoActivate = false;
    };

    twilight = {
      enable = true;
      settings = {
        context = 10;
        treesitter = true;
      };
    };
  };

  autoGroups.nvchad_writing.clear = true;

  autoCmd = [
    {
      desc = "Prose wrap, conceal, spell, and display-line gj/gk navigation";
      group = "nvchad_writing";
      event = ["FileType"];
      pattern = ["markdown" "text" "gitcommit" "typst"];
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
      desc = "Insert undo breakpoints and reading-time word counter for writing buffers";
      group = "nvchad_writing";
      event = ["FileType"];
      pattern = ["markdown" "text" "gitcommit" "typst" "tex" "plaintex"];
      callback = mkRaw ''
        function(event)
          for _, key in ipairs({ ",", ".", "!", "?" }) do
            vim.keymap.set("i", key, key .. "<c-g>u", {
              buffer = event.buf,
              silent = true,
              desc = "Undo breakpoint after " .. key,
            })
          end

          vim.keymap.set("n", "<leader>mw", function()
            local wc = vim.fn.wordcount()
            local words = wc.visual_words or wc.words or 0
            local chars = wc.visual_chars or wc.chars or 0
            local lines = vim.api.nvim_buf_line_count(event.buf)
            local mins = math.max(1, math.ceil(words / 220))
            vim.notify(
              string.format("%d words · %d chars · %d lines · ~%d min read", words, chars, lines, mins),
              vim.log.levels.INFO,
              { title = "Word Count" }
            )
          end, {
            buffer = event.buf,
            desc = "Word Count & Reading Time",
          })
        end
      '';
    }
    {
      desc = "Markdown Otter LSP, Nabla math popup, and Pandoc export keymaps";
      group = "nvchad_writing";
      event = ["FileType"];
      pattern = ["markdown"];
      callback = mkRaw ''
        function(event)
          vim.keymap.set("n", "<leader>mo", function()
            require("otter").activate()
          end, {
            buffer = event.buf,
            desc = "Activate Otter LSP (Code Blocks)",
          })
          vim.keymap.set("n", "<leader>me", function()
            require("nabla").popup({ border = "single" })
          end, {
            buffer = event.buf,
            desc = "Markdown Math Popup (Nabla)",
          })
          vim.keymap.set("n", "<leader>mP", function()
            local file = vim.api.nvim_buf_get_name(event.buf)
            if file == "" then
              vim.notify("Save buffer before exporting with Pandoc", vim.log.levels.WARN)
              return
            end
            local base = vim.fn.fnamemodify(file, ":r")
            local targets = {
              { label = "PDF (lualatex)", ext = ".pdf", args = "--pdf-engine=lualatex" },
              { label = "HTML (standalone)", ext = ".html", args = "--standalone" },
              { label = "DOCX", ext = ".docx", args = "" },
            }
            vim.ui.select(targets, {
              prompt = "Export Markdown via Pandoc:",
              format_item = function(item)
                return item.label
              end,
            }, function(choice)
              if not choice then
                return
              end
              local out = base .. choice.ext
              local cmd = "pandoc " .. vim.fn.shellescape(file)
              if choice.args ~= "" then
                cmd = cmd .. " " .. choice.args
              end
              cmd = cmd .. " -o " .. vim.fn.shellescape(out)
              require("nvchad.term").runner({
                id = "langRunner",
                pos = "sp",
                cmd = cmd,
              })
            end)
          end, {
            buffer = event.buf,
            desc = "Export Markdown (Pandoc)",
          })
        end
      '';
    }
  ];

  keymaps = [
    {
      mode = "n";
      key = "<leader>um";
      action = "<cmd>RenderMarkdown toggle<CR>";
      options.desc = "Toggle Render Markdown";
    }
    {
      mode = "n";
      key = "<leader>uT";
      action = "<cmd>Twilight<CR>";
      options.desc = "Toggle Twilight";
    }
    {
      mode = "n";
      key = "<leader>mi";
      action = "<cmd>PasteImage<CR>";
      options.desc = "Paste Clipboard Image (img-clip)";
    }
  ];
}
