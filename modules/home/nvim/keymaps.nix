# LazyVim v16.1.0 core keymaps (`lua/lazyvim/config/keymaps.lua`) and Snacks picker/toggle maps.
{lib, ...}: let
  mkRaw = lib.nixvim.mkRaw;
in {
  keymaps = [
    # Better up/down movement on wrapped lines
    {
      mode = ["n" "x"];
      key = "j";
      action = "v:count == 0 ? 'gj' : 'j'";
      options = {
        desc = "Down";
        expr = true;
        silent = true;
      };
    }
    {
      mode = ["n" "x"];
      key = "<Down>";
      action = "v:count == 0 ? 'gj' : 'j'";
      options = {
        desc = "Down";
        expr = true;
        silent = true;
      };
    }
    {
      mode = ["n" "x"];
      key = "k";
      action = "v:count == 0 ? 'gk' : 'k'";
      options = {
        desc = "Up";
        expr = true;
        silent = true;
      };
    }
    {
      mode = ["n" "x"];
      key = "<Up>";
      action = "v:count == 0 ? 'gk' : 'k'";
      options = {
        desc = "Up";
        expr = true;
        silent = true;
      };
    }

    # Window navigation & resizing
    {
      mode = "n";
      key = "<C-h>";
      action = "<C-w>h";
      options = {
        desc = "Go to Left Window";
        remap = true;
      };
    }
    {
      mode = "n";
      key = "<C-j>";
      action = "<C-w>j";
      options = {
        desc = "Go to Lower Window";
        remap = true;
      };
    }
    {
      mode = "n";
      key = "<C-k>";
      action = "<C-w>k";
      options = {
        desc = "Go to Upper Window";
        remap = true;
      };
    }
    {
      mode = "n";
      key = "<C-l>";
      action = "<C-w>l";
      options = {
        desc = "Go to Right Window";
        remap = true;
      };
    }
    {
      mode = "n";
      key = "<C-Up>";
      action = "<cmd>resize +2<cr>";
      options.desc = "Increase Window Height";
    }
    {
      mode = "n";
      key = "<C-Down>";
      action = "<cmd>resize -2<cr>";
      options.desc = "Decrease Window Height";
    }
    {
      mode = "n";
      key = "<C-Left>";
      action = "<cmd>vertical resize -2<cr>";
      options.desc = "Decrease Window Width";
    }
    {
      mode = "n";
      key = "<C-Right>";
      action = "<cmd>vertical resize +2<cr>";
      options.desc = "Increase Window Width";
    }

    # Move lines (Normal, Insert, Visual)
    {
      mode = "n";
      key = "<A-j>";
      action = "<cmd>execute 'move .+' . v:count1<cr>==";
      options.desc = "Move Down";
    }
    {
      mode = "n";
      key = "<A-k>";
      action = "<cmd>execute 'move .-' . (v:count1 + 1)<cr>==";
      options.desc = "Move Up";
    }
    {
      mode = "i";
      key = "<A-j>";
      action = "<esc><cmd>m .+1<cr>==gi";
      options.desc = "Move Down";
    }
    {
      mode = "i";
      key = "<A-k>";
      action = "<esc><cmd>m .-2<cr>==gi";
      options.desc = "Move Up";
    }
    {
      mode = "v";
      key = "<A-j>";
      action = ":<C-u>execute \"'<,'>move '>+\" . v:count1<cr>gv=gv";
      options.desc = "Move Down";
    }
    {
      mode = "v";
      key = "<A-k>";
      action = ":<C-u>execute \"'<,'>move '<-\" . (v:count1 + 1)<cr>gv=gv";
      options.desc = "Move Up";
    }

    # Buffers
    {
      mode = "n";
      key = "<S-h>";
      action = "<cmd>BufferLineCyclePrev<cr>";
      options.desc = "Prev Buffer";
    }
    {
      mode = "n";
      key = "<S-l>";
      action = "<cmd>BufferLineCycleNext<cr>";
      options.desc = "Next Buffer";
    }
    {
      mode = "n";
      key = "[b";
      action = "<cmd>BufferLineCyclePrev<cr>";
      options.desc = "Prev Buffer";
    }
    {
      mode = "n";
      key = "]b";
      action = "<cmd>BufferLineCycleNext<cr>";
      options.desc = "Next Buffer";
    }
    {
      mode = "n";
      key = "[B";
      action = "<cmd>BufferLineMovePrev<cr>";
      options.desc = "Move Buffer Prev";
    }
    {
      mode = "n";
      key = "]B";
      action = "<cmd>BufferLineMoveNext<cr>";
      options.desc = "Move Buffer Next";
    }
    {
      mode = "n";
      key = "<leader>bb";
      action = "<cmd>e #<cr>";
      options.desc = "Switch to Other Buffer";
    }
    {
      mode = "n";
      key = "<leader>`";
      action = "<cmd>e #<cr>";
      options.desc = "Switch to Other Buffer";
    }
    {
      mode = "n";
      key = "<leader>bd";
      action = mkRaw "function() Snacks.bufdelete() end";
      options.desc = "Delete Buffer";
    }
    {
      mode = "n";
      key = "<leader>bo";
      action = mkRaw "function() Snacks.bufdelete.other() end";
      options.desc = "Delete Other Buffers";
    }
    {
      mode = "n";
      key = "<leader>bD";
      action = "<cmd>:bd<cr>";
      options.desc = "Delete Buffer and Window";
    }
    {
      mode = "n";
      key = "<leader>bp";
      action = "<cmd>BufferLineTogglePin<cr>";
      options.desc = "Toggle Pin";
    }
    {
      mode = "n";
      key = "<leader>bP";
      action = "<cmd>BufferLineGroupClose ungrouped<cr>";
      options.desc = "Delete Non-Pinned Buffers";
    }
    {
      mode = "n";
      key = "<leader>br";
      action = "<cmd>BufferLineCloseRight<cr>";
      options.desc = "Delete Buffers to the Right";
    }
    {
      mode = "n";
      key = "<leader>bl";
      action = "<cmd>BufferLineCloseLeft<cr>";
      options.desc = "Delete Buffers to the Left";
    }

    # Clear search highlight with <Esc>
    {
      mode = ["i" "n" "s"];
      key = "<esc>";
      action = mkRaw ''
        function()
          vim.cmd("noh")
          return "<esc>"
        end
      '';
      options = {
        desc = "Escape and Clear hlsearch";
        expr = true;
      };
    }
    {
      mode = "n";
      key = "<leader>ur";
      action = "<Cmd>nohlsearch<Bar>diffupdate<Bar>normal! <C-L><CR>";
      options.desc = "Redraw / Clear hlsearch / Diff Update";
    }

    # Consistent n / N search direction
    {
      mode = "n";
      key = "n";
      action = "'Nn'[v:searchforward].'zv'";
      options = {
        desc = "Next Search Result";
        expr = true;
      };
    }
    {
      mode = ["x" "o"];
      key = "n";
      action = "'Nn'[v:searchforward]";
      options = {
        desc = "Next Search Result";
        expr = true;
      };
    }
    {
      mode = "n";
      key = "N";
      action = "'nN'[v:searchforward].'zv'";
      options = {
        desc = "Prev Search Result";
        expr = true;
      };
    }
    {
      mode = ["x" "o"];
      key = "N";
      action = "'nN'[v:searchforward]";
      options = {
        desc = "Prev Search Result";
        expr = true;
      };
    }

    # Undo break-points
    {
      mode = "i";
      key = ",";
      action = ",<c-g>u";
    }
    {
      mode = "i";
      key = ".";
      action = ".<c-g>u";
    }
    {
      mode = "i";
      key = ";";
      action = ";<c-g>u";
    }

    # Save file
    {
      mode = ["i" "x" "n" "s"];
      key = "<C-s>";
      action = "<cmd>w<cr><esc>";
      options.desc = "Save File";
    }

    # Keywordprg, visual indenting, commenting helpers, new file
    {
      mode = "n";
      key = "<leader>K";
      action = "<cmd>norm! K<cr>";
      options.desc = "Keywordprg";
    }
    {
      mode = "x";
      key = "<";
      action = "<gv";
      options.desc = "Indent Left";
    }
    {
      mode = "x";
      key = ">";
      action = ">gv";
      options.desc = "Indent Right";
    }
    {
      mode = "n";
      key = "gco";
      action = "o<esc>Vcx<esc><cmd>normal gcc<cr>fxa<bs>";
      options.desc = "Add Comment Below";
    }
    {
      mode = "n";
      key = "gcO";
      action = "O<esc>Vcx<esc><cmd>normal gcc<cr>fxa<bs>";
      options.desc = "Add Comment Above";
    }
    {
      mode = "n";
      key = "<leader>fn";
      action = "<cmd>enew<cr>";
      options.desc = "New File";
    }

    # Location list / Quickfix
    {
      mode = "n";
      key = "<leader>xl";
      action = mkRaw ''
        function()
          local ok, err = pcall(vim.fn.getloclist(0, { winid = 0 }).winid ~= 0 and vim.cmd.lclose or vim.cmd.lopen)
          if not ok and err then vim.notify(err, vim.log.levels.ERROR) end
        end
      '';
      options.desc = "Location List";
    }
    {
      mode = "n";
      key = "<leader>xq";
      action = mkRaw ''
        function()
          local ok, err = pcall(vim.fn.getqflist({ winid = 0 }).winid ~= 0 and vim.cmd.cclose or vim.cmd.copen)
          if not ok and err then vim.notify(err, vim.log.levels.ERROR) end
        end
      '';
      options.desc = "Quickfix List";
    }

    # Formatting
    {
      mode = ["n" "x"];
      key = "<leader>cf";
      action = mkRaw ''
        function()
          require("conform").format({ async = true, lsp_format = "fallback" })
        end
      '';
      options.desc = "Format";
    }
    {
      mode = ["n" "x"];
      key = "<leader>cF";
      action = mkRaw ''
        function()
          require("conform").format({ formatters = { "injected" }, timeout_ms = 3000 })
        end
      '';
      options.desc = "Format Injected Langs";
    }

    # Diagnostics
    {
      mode = "n";
      key = "<leader>cd";
      action = mkRaw "vim.diagnostic.open_float";
      options.desc = "Line Diagnostics";
    }
    {
      mode = "n";
      key = "]d";
      action = mkRaw "function() vim.diagnostic.jump({ count = 1, float = true }) end";
      options.desc = "Next Diagnostic";
    }
    {
      mode = "n";
      key = "[d";
      action = mkRaw "function() vim.diagnostic.jump({ count = -1, float = true }) end";
      options.desc = "Prev Diagnostic";
    }
    {
      mode = "n";
      key = "]e";
      action = mkRaw "function() vim.diagnostic.jump({ count = 1, severity = vim.diagnostic.severity.ERROR, float = true }) end";
      options.desc = "Next Error";
    }
    {
      mode = "n";
      key = "[e";
      action = mkRaw "function() vim.diagnostic.jump({ count = -1, severity = vim.diagnostic.severity.ERROR, float = true }) end";
      options.desc = "Prev Error";
    }
    {
      mode = "n";
      key = "]w";
      action = mkRaw "function() vim.diagnostic.jump({ count = 1, severity = vim.diagnostic.severity.WARN, float = true }) end";
      options.desc = "Next Warning";
    }
    {
      mode = "n";
      key = "[w";
      action = mkRaw "function() vim.diagnostic.jump({ count = -1, severity = vim.diagnostic.severity.WARN, float = true }) end";
      options.desc = "Prev Warning";
    }

    # Quit & inspect
    {
      mode = "n";
      key = "<leader>qq";
      action = "<cmd>qa<cr>";
      options.desc = "Quit All";
    }
    {
      mode = "n";
      key = "<leader>ui";
      action = mkRaw "vim.show_pos";
      options.desc = "Inspect Pos";
    }
    {
      mode = "n";
      key = "<leader>uI";
      action = mkRaw ''
        function()
          vim.treesitter.inspect_tree()
          vim.api.nvim_input("I")
        end
      '';
      options.desc = "Inspect Tree";
    }

    # Windows & Tabs
    {
      mode = "n";
      key = "<leader>-";
      action = "<C-W>s";
      options = {
        desc = "Split Window Below";
        remap = true;
      };
    }
    {
      mode = "n";
      key = "<leader>|";
      action = "<C-W>v";
      options = {
        desc = "Split Window Right";
        remap = true;
      };
    }
    {
      mode = "n";
      key = "<leader>wd";
      action = "<C-W>c";
      options = {
        desc = "Delete Window";
        remap = true;
      };
    }
    {
      mode = "n";
      key = "<leader><tab>l";
      action = "<cmd>tablast<cr>";
      options.desc = "Last Tab";
    }
    {
      mode = "n";
      key = "<leader><tab>o";
      action = "<cmd>tabonly<cr>";
      options.desc = "Close Other Tabs";
    }
    {
      mode = "n";
      key = "<leader><tab>f";
      action = "<cmd>tabfirst<cr>";
      options.desc = "First Tab";
    }
    {
      mode = "n";
      key = "<leader><tab><tab>";
      action = "<cmd>tabnew<cr>";
      options.desc = "New Tab";
    }
    {
      mode = "n";
      key = "<leader><tab>]";
      action = "<cmd>tabnext<cr>";
      options.desc = "Next Tab";
    }
    {
      mode = "n";
      key = "<leader><tab>d";
      action = "<cmd>tabclose<cr>";
      options.desc = "Close Tab";
    }
    {
      mode = "n";
      key = "<leader><tab>[";
      action = "<cmd>tabprevious<cr>";
      options.desc = "Previous Tab";
    }

    # Snacks: Explorer, Picker, Terminal, Git, Notifications, Scratch, Zen, Words
    {
      mode = "n";
      key = "<leader><space>";
      action = mkRaw "function() Snacks.picker.smart() end";
      options.desc = "Smart Find Files";
    }
    {
      mode = "n";
      key = "<leader>,";
      action = mkRaw "function() Snacks.picker.buffers() end";
      options.desc = "Buffers";
    }
    {
      mode = "n";
      key = "<leader>/";
      action = mkRaw "function() Snacks.picker.grep() end";
      options.desc = "Grep";
    }
    {
      mode = "n";
      key = "<leader>:";
      action = mkRaw "function() Snacks.picker.command_history() end";
      options.desc = "Command History";
    }
    {
      mode = "n";
      key = "<leader>e";
      action = mkRaw "function() Snacks.explorer() end";
      options.desc = "Explorer Snacks";
    }
    {
      mode = "n";
      key = "<leader>E";
      action = mkRaw "function() Snacks.explorer({ cwd = vim.uv.cwd() }) end";
      options.desc = "Explorer Snacks (cwd)";
    }
    {
      mode = "n";
      key = "<leader>fb";
      action = mkRaw "function() Snacks.picker.buffers() end";
      options.desc = "Buffers";
    }
    {
      mode = "n";
      key = "<leader>fB";
      action = mkRaw "function() Snacks.picker.buffers({ hidden = true, nofile = true }) end";
      options.desc = "Buffers (all)";
    }
    {
      mode = "n";
      key = "<leader>ff";
      action = mkRaw "function() Snacks.picker.files() end";
      options.desc = "Find Files";
    }
    {
      mode = "n";
      key = "<leader>fF";
      action = mkRaw "function() Snacks.picker.files({ hidden = true, ignored = true }) end";
      options.desc = "Find Files (all)";
    }
    {
      mode = "n";
      key = "<leader>fg";
      action = mkRaw "function() Snacks.picker.git_files() end";
      options.desc = "Find Files (git)";
    }
    {
      mode = "n";
      key = "<leader>fp";
      action = mkRaw "function() Snacks.picker.projects() end";
      options.desc = "Projects";
    }
    {
      mode = "n";
      key = "<leader>fr";
      action = mkRaw "function() Snacks.picker.recent() end";
      options.desc = "Recent";
    }
    {
      mode = "n";
      key = "<leader>fR";
      action = mkRaw "function() Snacks.picker.recent({ filter = { cwd = true } }) end";
      options.desc = "Recent (cwd)";
    }
    {
      mode = "n";
      key = "<leader>ft";
      action = mkRaw "function() Snacks.terminal() end";
      options.desc = "Terminal";
    }
    {
      mode = ["n" "t"];
      key = "<C-/>";
      action = mkRaw "function() Snacks.terminal() end";
      options.desc = "Toggle Terminal";
    }
    {
      mode = ["n" "t"];
      key = "<C-_>";
      action = mkRaw "function() Snacks.terminal() end";
      options.desc = "which_key_ignore";
    }

    # Git (Snacks)
    {
      mode = "n";
      key = "<leader>gg";
      action = mkRaw "function() Snacks.lazygit() end";
      options.desc = "Lazygit";
    }
    {
      mode = "n";
      key = "<leader>gl";
      action = mkRaw "function() Snacks.picker.git_log() end";
      options.desc = "Git Log";
    }
    {
      mode = "n";
      key = "<leader>gf";
      action = mkRaw "function() Snacks.picker.git_log_file() end";
      options.desc = "Git Current File History";
    }
    {
      mode = "n";
      key = "<leader>gs";
      action = mkRaw "function() Snacks.picker.git_status() end";
      options.desc = "Git Status";
    }
    {
      mode = "n";
      key = "<leader>gS";
      action = mkRaw "function() Snacks.picker.git_stash() end";
      options.desc = "Git Stash";
    }
    {
      mode = "n";
      key = "<leader>gd";
      action = mkRaw "function() Snacks.picker.git_diff() end";
      options.desc = "Git Diff (hunks)";
    }
    {
      mode = ["n" "x"];
      key = "<leader>gB";
      action = mkRaw "function() Snacks.gitbrowse() end";
      options.desc = "Git Browse (open)";
    }
    {
      mode = ["n" "x"];
      key = "<leader>gY";
      action = mkRaw ''
        function()
          Snacks.gitbrowse({ open = function(url) vim.fn.setreg("+", url) end, notify = false })
        end
      '';
      options.desc = "Git Browse (copy)";
    }

    # Search (Snacks picker)
    {
      mode = "n";
      key = "<leader>s\"";
      action = mkRaw "function() Snacks.picker.registers() end";
      options.desc = "Registers";
    }
    {
      mode = "n";
      key = "<leader>s/";
      action = mkRaw "function() Snacks.picker.search_history() end";
      options.desc = "Search History";
    }
    {
      mode = "n";
      key = "<leader>sa";
      action = mkRaw "function() Snacks.picker.autocmds() end";
      options.desc = "Autocmds";
    }
    {
      mode = "n";
      key = "<leader>sb";
      action = mkRaw "function() Snacks.picker.lines() end";
      options.desc = "Buffer Lines";
    }
    {
      mode = "n";
      key = "<leader>sB";
      action = mkRaw "function() Snacks.picker.grep_buffers() end";
      options.desc = "Grep Open Buffers";
    }
    {
      mode = "n";
      key = "<leader>sc";
      action = mkRaw "function() Snacks.picker.command_history() end";
      options.desc = "Command History";
    }
    {
      mode = "n";
      key = "<leader>sC";
      action = mkRaw "function() Snacks.picker.commands() end";
      options.desc = "Commands";
    }
    {
      mode = "n";
      key = "<leader>sd";
      action = mkRaw "function() Snacks.picker.diagnostics() end";
      options.desc = "Diagnostics";
    }
    {
      mode = "n";
      key = "<leader>sD";
      action = mkRaw "function() Snacks.picker.diagnostics_buffer() end";
      options.desc = "Buffer Diagnostics";
    }
    {
      mode = "n";
      key = "<leader>sg";
      action = mkRaw "function() Snacks.picker.grep() end";
      options.desc = "Grep";
    }
    {
      mode = "n";
      key = "<leader>sh";
      action = mkRaw "function() Snacks.picker.help() end";
      options.desc = "Help Pages";
    }
    {
      mode = "n";
      key = "<leader>sH";
      action = mkRaw "function() Snacks.picker.highlights() end";
      options.desc = "Highlights";
    }
    {
      mode = "n";
      key = "<leader>si";
      action = mkRaw "function() Snacks.picker.icons() end";
      options.desc = "Icons";
    }
    {
      mode = "n";
      key = "<leader>sj";
      action = mkRaw "function() Snacks.picker.jumps() end";
      options.desc = "Jumps";
    }
    {
      mode = "n";
      key = "<leader>sk";
      action = mkRaw "function() Snacks.picker.keymaps() end";
      options.desc = "Keymaps";
    }
    {
      mode = "n";
      key = "<leader>sl";
      action = mkRaw "function() Snacks.picker.loclist() end";
      options.desc = "Location List";
    }
    {
      mode = "n";
      key = "<leader>sM";
      action = mkRaw "function() Snacks.picker.man() end";
      options.desc = "Man Pages";
    }
    {
      mode = "n";
      key = "<leader>sm";
      action = mkRaw "function() Snacks.picker.marks() end";
      options.desc = "Marks";
    }
    {
      mode = "n";
      key = "<leader>sR";
      action = mkRaw "function() Snacks.picker.resume() end";
      options.desc = "Resume";
    }
    {
      mode = "n";
      key = "<leader>sq";
      action = mkRaw "function() Snacks.picker.qflist() end";
      options.desc = "Quickfix List";
    }
    {
      mode = "n";
      key = "<leader>ss";
      action = mkRaw "function() Snacks.picker.lsp_symbols() end";
      options.desc = "LSP Symbols";
    }
    {
      mode = "n";
      key = "<leader>sS";
      action = mkRaw "function() Snacks.picker.lsp_workspace_symbols() end";
      options.desc = "LSP Workspace Symbols";
    }
    {
      mode = "n";
      key = "<leader>su";
      action = mkRaw "function() Snacks.picker.undo() end";
      options.desc = "Undotree";
    }
    {
      mode = ["n" "x"];
      key = "<leader>sw";
      action = mkRaw "function() Snacks.picker.grep_word() end";
      options.desc = "Visual Selection or Word";
    }
    {
      mode = "n";
      key = "<leader>uC";
      action = mkRaw "function() Snacks.picker.colorschemes() end";
      options.desc = "Colorschemes";
    }
    {
      mode = "n";
      key = "<leader>n";
      action = mkRaw "function() Snacks.picker.notifications() end";
      options.desc = "Notification History";
    }
    {
      mode = "n";
      key = "<leader>un";
      action = mkRaw "function() Snacks.notifier.hide() end";
      options.desc = "Dismiss All Notifications";
    }
    {
      mode = "n";
      key = "<leader>.";
      action = mkRaw "function() Snacks.scratch() end";
      options.desc = "Toggle Scratch Buffer";
    }
    {
      mode = "n";
      key = "<leader>S";
      action = mkRaw "function() Snacks.scratch.select() end";
      options.desc = "Select Scratch Buffer";
    }
    {
      mode = "n";
      key = "<leader>z";
      action = mkRaw "function() Snacks.zen() end";
      options.desc = "Toggle Zen Mode";
    }
    {
      mode = "n";
      key = "<leader>Z";
      action = mkRaw "function() Snacks.zen.zoom() end";
      options.desc = "Toggle Zoom";
    }
    {
      mode = ["n" "t"];
      key = "]]";
      action = mkRaw "function() Snacks.words.jump(vim.v.count1) end";
      options.desc = "Next Reference";
    }
    {
      mode = ["n" "t"];
      key = "[[";
      action = mkRaw "function() Snacks.words.jump(-vim.v.count1) end";
      options.desc = "Prev Reference";
    }
  ];

  # LazyVim Snacks UI toggle mappings (`<leader>u*`, `<leader>wm`).
  extraConfigLuaPost = ''
    do
      local ok, Snacks = pcall(require, "snacks")
      if ok and Snacks.toggle then
        Snacks.toggle.option("spell", { name = "Spelling" }):map("<leader>us")
        Snacks.toggle.option("wrap", { name = "Wrap" }):map("<leader>uw")
        Snacks.toggle.option("relativenumber", { name = "Relative Number" }):map("<leader>uL")
        Snacks.toggle.diagnostics():map("<leader>ud")
        Snacks.toggle.line_number():map("<leader>ul")
        Snacks.toggle.option("conceallevel", { off = 0, on = vim.o.conceallevel > 0 and vim.o.conceallevel or 2, name = "Conceal Level" }):map("<leader>uc")
        Snacks.toggle.treesitter():map("<leader>uT")
        Snacks.toggle.inlay_hints():map("<leader>uh")
        Snacks.toggle.indent():map("<leader>ug")
        Snacks.toggle.dim():map("<leader>uD")
        Snacks.toggle.zoom():map("<leader>wm")
        Snacks.toggle({
          name = "Auto Format (Global)",
          get = function() return vim.g.autoformat ~= false end,
          set = function(state) vim.g.autoformat = state end,
        }):map("<leader>uf")
        Snacks.toggle({
          name = "Auto Format (Buffer)",
          get = function() return vim.b.autoformat ~= false end,
          set = function(state) vim.b.autoformat = state end,
        }):map("<leader>uF")
      end
    end
  '';
}
