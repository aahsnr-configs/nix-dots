# Exact port of upstream `NvChad/NvChad` (`v2.5`) `lua/nvchad/autocmds.lua`.
# Omits `:TSInstallAll` because Treesitter grammars are Nix-precompiled.
{lib, ...}: let
  mkRaw = lib.nixvim.mkRaw;
in {
  autoGroups = {
    NvFilePost.clear = true;
    nvchad_qol.clear = true;
  };

  autoCmd = [
    {
      desc = "Emit User FilePost once after UIEnter on the first real file buffer";
      group = "NvFilePost";
      event = ["UIEnter" "BufReadPost" "BufNewFile"];
      callback = mkRaw ''
        function(args)
          if not vim.api.nvim_buf_is_valid(args.buf) then
            args.buf = vim.api.nvim_get_current_buf()
          end

          local file = vim.api.nvim_buf_get_name(args.buf)
          local buftype = vim.api.nvim_get_option_value("buftype", { buf = args.buf })

          if not vim.g.ui_entered and args.event == "UIEnter" then
            vim.g.ui_entered = true
          end

          if file ~= "" and buftype ~= "nofile" and vim.g.ui_entered then
            vim.api.nvim_exec_autocmds("User", { pattern = "FilePost", modeline = false })
            vim.api.nvim_del_augroup_by_name("NvFilePost")

            vim.schedule(function()
              vim.api.nvim_exec_autocmds("FileType", {})

              if vim.g.editorconfig then
                require("editorconfig").config(args.buf)
              end
            end)
          end
        end
      '';
    }
    {
      desc = "Start Treesitter highlighting on FileType";
      event = ["FileType"];
      pattern = ["*"];
      callback = mkRaw ''
        function(args)
          local ft = vim.bo[args.buf].filetype
          if ft == "tex" or ft == "plaintex" or ft == "latex" then
            return
          end
          pcall(vim.treesitter.start, args.buf)
        end
      '';
    }
    {
      desc = "Highlight yanked text";
      group = "nvchad_qol";
      event = ["TextYankPost"];
      callback = mkRaw ''
        function()
          vim.hl.on_yank({ timeout = 180 })
        end
      '';
    }
    {
      desc = "Auto-create missing parent directories on save";
      group = "nvchad_qol";
      event = ["BufWritePre"];
      callback = mkRaw ''
        function(event)
          if event.match:match("^%w%w+:[\\/][\\/]") then
            return
          end
          local file = vim.uv.fs_realpath(event.match) or event.match
          vim.fn.mkdir(vim.fn.fnamemodify(file, ":p:h"), "p")
        end
      '';
    }
    {
      desc = "Restore last cursor position on file open";
      group = "nvchad_qol";
      event = ["BufReadPost"];
      callback = mkRaw ''
        function(event)
          local exclude = { "gitcommit", "gitrebase" }
          local buf = event.buf
          if vim.tbl_contains(exclude, vim.bo[buf].filetype) or vim.b[buf].nvchad_last_loc then
            return
          end
          vim.b[buf].nvchad_last_loc = true
          local mark = vim.api.nvim_buf_get_mark(buf, '"')
          local lcount = vim.api.nvim_buf_line_count(buf)
          if mark[1] > 0 and mark[1] <= lcount then
            pcall(vim.api.nvim_win_set_cursor, 0, mark)
          end
        end
      '';
    }
    {
      desc = "Rebalance splits on terminal resize";
      group = "nvchad_qol";
      event = ["VimResized"];
      callback = mkRaw ''
        function()
          local current_tab = vim.fn.tabpagenr()
          vim.cmd("tabdo wincmd =")
          vim.cmd("tabnext " .. current_tab)
        end
      '';
    }
    {
      desc = "Reload externally changed buffers";
      group = "nvchad_qol";
      event = ["FocusGained" "TermClose" "TermLeave"];
      callback = mkRaw ''
        function()
          if vim.o.buftype ~= "nofile" then
            vim.cmd("checktime")
          end
        end
      '';
    }
    {
      desc = "Close auxiliary tool buffers with q";
      group = "nvchad_qol";
      event = ["FileType"];
      pattern = [
        "help"
        "qf"
        "man"
        "checkhealth"
        "lspinfo"
        "startuptime"
        "neotest-output"
        "neotest-output-panel"
        "neotest-summary"
        "gitsigns-blame"
      ];
      callback = mkRaw ''
        function(event)
          vim.bo[event.buf].buflisted = false
          vim.keymap.set("n", "q", function()
            vim.cmd("close")
            pcall(vim.api.nvim_buf_delete, event.buf, { force = true })
          end, {
            buffer = event.buf,
            silent = true,
            desc = "Close Window",
          })
        end
      '';
    }
  ];
}
