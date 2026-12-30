# LazyVim v16.1.0 autocommands (`lua/lazyvim/config/autocmds.lua`).
{lib, ...}: {
  autoGroups = {
    lazyvim_checktime.clear = true;
    lazyvim_highlight_yank.clear = true;
    lazyvim_resize_splits.clear = true;
    lazyvim_last_loc.clear = true;
    lazyvim_close_with_q.clear = true;
    lazyvim_man_unlisted.clear = true;
    lazyvim_wrap_spell.clear = true;
    lazyvim_json_conceal.clear = true;
    lazyvim_auto_create_dir.clear = true;
  };

  autoCmd = [
    {
      desc = "Reload files changed outside Neovim";
      group = "lazyvim_checktime";
      event = ["FocusGained" "TermClose" "TermLeave"];
      callback = lib.nixvim.mkRaw ''
        function()
          if vim.o.buftype ~= "nofile" then
            vim.cmd("checktime")
          end
        end
      '';
    }
    {
      desc = "Highlight on yank";
      group = "lazyvim_highlight_yank";
      event = ["TextYankPost"];
      callback = lib.nixvim.mkRaw ''
        function()
          (vim.hl or vim.highlight).on_yank()
        end
      '';
    }
    {
      desc = "Equalize splits when window is resized";
      group = "lazyvim_resize_splits";
      event = ["VimResized"];
      callback = lib.nixvim.mkRaw ''
        function()
          local current_tab = vim.fn.tabpagenr()
          vim.cmd("tabdo wincmd =")
          vim.cmd("tabnext " .. current_tab)
        end
      '';
    }
    {
      desc = "Restore last cursor position when opening a buffer";
      group = "lazyvim_last_loc";
      event = ["BufReadPost"];
      callback = lib.nixvim.mkRaw ''
        function(event)
          local exclude = { "gitcommit", "gitrebase" }
          local buf = event.buf
          if vim.tbl_contains(exclude, vim.bo[buf].filetype) or vim.b[buf].lazyvim_last_loc then
            return
          end
          vim.b[buf].lazyvim_last_loc = true
          local mark = vim.api.nvim_buf_get_mark(buf, '"')
          local lcount = vim.api.nvim_buf_line_count(buf)
          if mark[1] > 0 and mark[1] <= lcount then
            pcall(vim.api.nvim_win_set_cursor, 0, mark)
          end
        end
      '';
    }
    {
      desc = "Close utility filetypes with q";
      group = "lazyvim_close_with_q";
      event = ["FileType"];
      pattern = [
        "PlenaryTestPopup"
        "checkhealth"
        "dbout"
        "gitsigns-blame"
        "grug-far"
        "help"
        "lspinfo"
        "neotest-output"
        "neotest-output-panel"
        "neotest-summary"
        "notify"
        "qf"
        "spectre_panel"
        "startuptime"
        "tsplayground"
      ];
      callback = lib.nixvim.mkRaw ''
        function(event)
          vim.bo[event.buf].buflisted = false
          vim.schedule(function()
            vim.keymap.set("n", "q", function()
              vim.cmd("close")
              pcall(vim.api.nvim_buf_delete, event.buf, { force = true })
            end, {
              buffer = event.buf,
              silent = true,
              desc = "Quit buffer",
            })
          end)
        end
      '';
    }
    {
      desc = "Keep man pages unlisted";
      group = "lazyvim_man_unlisted";
      event = ["FileType"];
      pattern = ["man"];
      callback = lib.nixvim.mkRaw ''
        function(event)
          vim.bo[event.buf].buflisted = false
        end
      '';
    }
    {
      desc = "Enable wrap and spell in prose filetypes";
      group = "lazyvim_wrap_spell";
      event = ["FileType"];
      pattern = ["text" "plaintex" "typst" "gitcommit" "markdown"];
      callback = lib.nixvim.mkRaw ''
        function()
          vim.opt_local.wrap = true
          vim.opt_local.spell = true
        end
      '';
    }
    {
      desc = "Disable conceal in JSON files";
      group = "lazyvim_json_conceal";
      event = ["FileType"];
      pattern = ["json" "jsonc" "json5"];
      callback = lib.nixvim.mkRaw ''
        function()
          vim.opt_local.conceallevel = 0
        end
      '';
    }
    {
      desc = "Auto-create missing parent directories before writing a file";
      group = "lazyvim_auto_create_dir";
      event = ["BufWritePre"];
      callback = lib.nixvim.mkRaw ''
        function(event)
          if event.match:match("^%w%w+:[\\/][\\/]") then
            return
          end
          local file = vim.uv.fs_realpath(event.match) or event.match
          vim.fn.mkdir(vim.fn.fnamemodify(file, ":p:h"), "p")
        end
      '';
    }
  ];

  filetype.extension = {
    mdx = "markdown";
  };
}
