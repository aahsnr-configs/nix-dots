# LazyVim v16.1.0 editor layer: flash, grug-far, gitsigns, trouble, todo-comments,
# persistence, treesitter-context, inc-rename, dial, and yanky.
{lib, ...}: let
  mkRaw = lib.nixvim.mkRaw;
in {
  plugins = {
    flash.enable = true;

    grug-far = {
      enable = true;
      settings.headerMaxWidth = 80;
    };

    gitsigns = {
      enable = true;
      settings = {
        signs = {
          add.text = "▎";
          change.text = "▎";
          delete.text = "";
          topdelete.text = "";
          changedelete.text = "▎";
          untracked.text = "▎";
        };
        signs_staged = {
          add.text = "▎";
          change.text = "▎";
          delete.text = "";
          topdelete.text = "";
          changedelete.text = "▎";
        };
        on_attach = ''
          function(buffer)
            local gs = package.loaded.gitsigns
            local function map(mode, l, r, desc)
              vim.keymap.set(mode, l, r, { buffer = buffer, desc = desc, silent = true })
            end

            map("n", "]h", function()
              if vim.wo.diff then
                vim.cmd.normal({ "]c", bang = true })
              else
                gs.nav_hunk("next")
              end
            end, "Next Hunk")
            map("n", "[h", function()
              if vim.wo.diff then
                vim.cmd.normal({ "[c", bang = true })
              else
                gs.nav_hunk("prev")
              end
            end, "Prev Hunk")
            map("n", "]H", function() gs.nav_hunk("last") end, "Last Hunk")
            map("n", "[H", function() gs.nav_hunk("first") end, "First Hunk")
            map({ "n", "x" }, "<leader>ghs", ":Gitsigns stage_hunk<CR>", "Stage Hunk")
            map({ "n", "x" }, "<leader>ghr", ":Gitsigns reset_hunk<CR>", "Reset Hunk")
            map("n", "<leader>ghS", gs.stage_buffer, "Stage Buffer")
            map("n", "<leader>ghu", gs.undo_stage_hunk, "Undo Stage Hunk")
            map("n", "<leader>ghR", gs.reset_buffer, "Reset Buffer")
            map("n", "<leader>ghp", gs.preview_hunk_inline, "Preview Hunk Inline")
            map("n", "<leader>ghb", function() gs.blame_line({ full = true }) end, "Blame Line")
            map("n", "<leader>ghB", function() gs.blame() end, "Blame Buffer")
            map("n", "<leader>ghd", gs.diffthis, "Diff This")
            map("n", "<leader>ghD", function() gs.diffthis("~") end, "Diff This ~")
            map({ "o", "x" }, "ih", ":<C-U>Gitsigns select_hunk<CR>", "GitSigns Select Hunk")
          end
        '';
      };
    };

    trouble = {
      enable = true;
      settings.modes.lsp.win.position = "right";
    };

    todo-comments.enable = true;

    persistence.enable = true;

    treesitter-context = {
      enable = true;
      settings = {
        mode = "cursor";
        max_lines = 3;
      };
    };

    inc-rename.enable = true;

    # LazyVim dial.nvim augend groups (booleans, logical operators, dates, semver, hex, markdown headers).
    dial = {
      enable = true;
      luaConfig.post = ''
        do
          local augend = require("dial.augend")
          local logical_alias = augend.constant.new({
            elements = { "&&", "||" },
            word = false,
            cyclic = true,
          })
          local ordinal_numbers = augend.constant.new({
            elements = { "first", "second", "third", "fourth", "fifth", "sixth", "seventh", "eighth", "ninth", "tenth" },
            word = false,
            cyclic = true,
          })
          local weekdays = augend.constant.new({
            elements = { "Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday" },
            word = true,
            cyclic = true,
          })
          local months = augend.constant.new({
            elements = {
              "January", "February", "March", "April", "May", "June",
              "July", "August", "September", "October", "November", "December",
            },
            word = true,
            cyclic = true,
          })
          local capitalized_boolean = augend.constant.new({
            elements = { "True", "False" },
            word = true,
            cyclic = true,
          })
          require("dial.config").augends:register_group({
            default = {
              augend.integer.alias.decimal,
              augend.integer.alias.decimal_int,
              augend.integer.alias.hex,
              augend.date.alias["%Y/%m/%d"],
              augend.date.alias["%Y-%m-%d"],
              ordinal_numbers,
              weekdays,
              months,
              augend.constant.alias.bool,
              capitalized_boolean,
              logical_alias,
              augend.semver.alias.semver,
            },
          })
        end
      '';
    };

    yanky = {
      enable = true;
      settings.highlight.timer = 150;
    };
  };

  keymaps = [
    # Flash navigation
    {
      mode = ["n" "x" "o"];
      key = "s";
      action = mkRaw "function() require('flash').jump() end";
      options.desc = "Flash";
    }
    {
      mode = ["n" "x" "o"];
      key = "S";
      action = mkRaw "function() require('flash').treesitter() end";
      options.desc = "Flash Treesitter";
    }
    {
      mode = "o";
      key = "r";
      action = mkRaw "function() require('flash').remote() end";
      options.desc = "Remote Flash";
    }
    {
      mode = ["o" "x"];
      key = "R";
      action = mkRaw "function() require('flash').treesitter_search() end";
      options.desc = "Treesitter Search";
    }
    {
      mode = "c";
      key = "<c-s>";
      action = mkRaw "function() require('flash').toggle() end";
      options.desc = "Toggle Flash Search";
    }

    # Grug-Far search and replace
    {
      mode = ["n" "x"];
      key = "<leader>sr";
      action = mkRaw ''
        function()
          local grug = require("grug-far")
          local ext = vim.bo.buftype == "" and vim.fn.expand("%:e")
          grug.open({
            transient = true,
            prefills = {
              filesFilter = ext and ext ~= "" and "*." .. ext or nil,
            },
          })
        end
      '';
      options.desc = "Search and Replace";
    }

    # Trouble diagnostics / symbols / quickfix
    {
      mode = "n";
      key = "<leader>xx";
      action = "<cmd>Trouble diagnostics toggle<cr>";
      options.desc = "Diagnostics (Trouble)";
    }
    {
      mode = "n";
      key = "<leader>xX";
      action = "<cmd>Trouble diagnostics toggle filter.buf=0<cr>";
      options.desc = "Buffer Diagnostics (Trouble)";
    }
    {
      mode = "n";
      key = "<leader>cs";
      action = "<cmd>Trouble symbols toggle<cr>";
      options.desc = "Symbols (Trouble)";
    }
    {
      mode = "n";
      key = "<leader>cS";
      action = "<cmd>Trouble lsp toggle<cr>";
      options.desc = "LSP references/definitions/... (Trouble)";
    }
    {
      mode = "n";
      key = "<leader>xL";
      action = "<cmd>Trouble loclist toggle<cr>";
      options.desc = "Location List (Trouble)";
    }
    {
      mode = "n";
      key = "<leader>xQ";
      action = "<cmd>Trouble qflist toggle<cr>";
      options.desc = "Quickfix List (Trouble)";
    }
    {
      mode = "n";
      key = "[q";
      action = mkRaw ''
        function()
          if require("trouble").is_open() then
            require("trouble").prev({ skip_groups = true, jump = true })
          else
            local ok, err = pcall(vim.cmd.cprev)
            if not ok then vim.notify(err, vim.log.levels.ERROR) end
          end
        end
      '';
      options.desc = "Previous Trouble/Quickfix Item";
    }
    {
      mode = "n";
      key = "]q";
      action = mkRaw ''
        function()
          if require("trouble").is_open() then
            require("trouble").next({ skip_groups = true, jump = true })
          else
            local ok, err = pcall(vim.cmd.cnext)
            if not ok then vim.notify(err, vim.log.levels.ERROR) end
          end
        end
      '';
      options.desc = "Next Trouble/Quickfix Item";
    }

    # Todo-comments
    {
      mode = "n";
      key = "]t";
      action = mkRaw "function() require('todo-comments').jump_next() end";
      options.desc = "Next Todo Comment";
    }
    {
      mode = "n";
      key = "[t";
      action = mkRaw "function() require('todo-comments').jump_prev() end";
      options.desc = "Previous Todo Comment";
    }
    {
      mode = "n";
      key = "<leader>xt";
      action = "<cmd>Trouble todo toggle<cr>";
      options.desc = "Todo (Trouble)";
    }
    {
      mode = "n";
      key = "<leader>xT";
      action = "<cmd>Trouble todo toggle filter = {tag = {TODO,FIX,FIXME}}<cr>";
      options.desc = "Todo/Fix/Fixme (Trouble)";
    }
    {
      mode = "n";
      key = "<leader>st";
      action = mkRaw "function() Snacks.picker.todo_comments() end";
      options.desc = "Todo";
    }
    {
      mode = "n";
      key = "<leader>sT";
      action = mkRaw "function() Snacks.picker.todo_comments({ keywords = { 'TODO', 'FIX', 'FIXME' } }) end";
      options.desc = "Todo/Fix/Fixme";
    }

    # Persistence sessions
    {
      mode = "n";
      key = "<leader>qs";
      action = mkRaw "function() require('persistence').load() end";
      options.desc = "Restore Session";
    }
    {
      mode = "n";
      key = "<leader>qS";
      action = mkRaw "function() require('persistence').select() end";
      options.desc = "Select Session";
    }
    {
      mode = "n";
      key = "<leader>ql";
      action = mkRaw "function() require('persistence').load({ last = true }) end";
      options.desc = "Restore Last Session";
    }
    {
      mode = "n";
      key = "<leader>qd";
      action = mkRaw "function() require('persistence').stop() end";
      options.desc = "Don't Save Current Session";
    }

    # Treesitter-context toggle
    {
      mode = "n";
      key = "<leader>ut";
      action = "<cmd>TSContext toggle<cr>";
      options.desc = "Toggle Treesitter Context";
    }

    # Dial increment/decrement
    {
      mode = ["n" "v"];
      key = "<C-a>";
      action = mkRaw "function() return require('dial.map').manipulate('increment', vim.fn.mode() == 'n' and 'normal' or 'visual') end";
      options.desc = "Increment";
    }
    {
      mode = ["n" "v"];
      key = "<C-x>";
      action = mkRaw "function() return require('dial.map').manipulate('decrement', vim.fn.mode() == 'n' and 'normal' or 'visual') end";
      options.desc = "Decrement";
    }
    {
      mode = ["n" "v"];
      key = "g<C-a>";
      action = mkRaw "function() return require('dial.map').manipulate('increment', vim.fn.mode() == 'n' and 'gnormal' or 'gvisual') end";
      options.desc = "Increment (g)";
    }
    {
      mode = ["n" "v"];
      key = "g<C-x>";
      action = mkRaw "function() return require('dial.map').manipulate('decrement', vim.fn.mode() == 'n' and 'gnormal' or 'gvisual') end";
      options.desc = "Decrement (g)";
    }

    # Yanky ring & history
    {
      mode = ["n" "x"];
      key = "<leader>p";
      action = mkRaw "function() Snacks.picker.yanky() end";
      options.desc = "Open Yank History";
    }
    {
      mode = ["n" "x"];
      key = "y";
      action = "<Plug>(YankyYank)";
      options.desc = "Yank Text";
    }
    {
      mode = ["n" "x"];
      key = "p";
      action = "<Plug>(YankyPutAfter)";
      options.desc = "Put Text After Cursor";
    }
    {
      mode = ["n" "x"];
      key = "P";
      action = "<Plug>(YankyPutBefore)";
      options.desc = "Put Text Before Cursor";
    }
    {
      mode = ["n" "x"];
      key = "gp";
      action = "<Plug>(YankyGPutAfter)";
      options.desc = "Put Text After Selection";
    }
    {
      mode = ["n" "x"];
      key = "gP";
      action = "<Plug>(YankyGPutBefore)";
      options.desc = "Put Text Before Selection";
    }
    {
      mode = "n";
      key = "[y";
      action = "<Plug>(YankyCycleForward)";
      options.desc = "Cycle Forward Through Yank History";
    }
    {
      mode = "n";
      key = "]y";
      action = "<Plug>(YankyCycleBackward)";
      options.desc = "Cycle Backward Through Yank History";
    }
    {
      mode = "n";
      key = "]p";
      action = "<Plug>(YankyPutIndentAfterLinewise)";
      options.desc = "Put Indented After Cursor (Linewise)";
    }
    {
      mode = "n";
      key = "[p";
      action = "<Plug>(YankyPutIndentBeforeLinewise)";
      options.desc = "Put Indented Before Cursor (Linewise)";
    }
    {
      mode = "n";
      key = "=p";
      action = "<Plug>(YankyPutAfterFilter)";
      options.desc = "Put After Applying a Filter";
    }
    {
      mode = "n";
      key = "=P";
      action = "<Plug>(YankyPutBeforeFilter)";
      options.desc = "Put Before Applying a Filter";
    }
  ];
}
