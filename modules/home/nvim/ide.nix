# Complete IDE workspace, navigation, editing, task runner, breadcrumbs, and session plugins
# layered cleanly on top of NvChad v2.5 with collision-free keymaps.
{lib, ...}: let
  mkRaw = lib.nixvim.mkRaw;
in {
  plugins = {
    trouble = {
      enable = true;
      settings.modes.lsp.win.position = "right";
    };

    aerial = {
      enable = true;
      settings = {
        backends = [
          "lsp"
          "treesitter"
          "markdown"
          "man"
        ];
        layout = {
          default_direction = "prefer_right";
          min_width = 28;
        };
        attach_mode = "global";
      };
    };

    todo-comments.enable = true;

    grug-far = {
      enable = true;
      settings.headerMaxWidth = 80;
    };

    flash.enable = true;

    treesitter-context = {
      enable = true;
      settings = {
        mode = "cursor";
        max_lines = 3;
      };
    };

    treesitter-textobjects = {
      enable = true;
      settings.move.set_jumps = true;
    };

    mini = {
      enable = true;
      # Preserve `web-devicons` + `nvchad.icons.devicons`.
      mockDevIcons = false;
      modules = {
        ai = {
          n_lines = 500;
          custom_textobjects = {
            o = mkRaw ''
              require("mini.ai").gen_spec.treesitter({
                a = { "@block.outer", "@conditional.outer", "@loop.outer" },
                i = { "@block.inner", "@conditional.inner", "@loop.inner" },
              })
            '';
            f = mkRaw ''
              require("mini.ai").gen_spec.treesitter({ a = "@function.outer", i = "@function.inner" })
            '';
            c = mkRaw ''
              require("mini.ai").gen_spec.treesitter({ a = "@class.outer", i = "@class.inner" })
            '';
            t = [
              "<([%p%w]-)%f[^<%w][^<>]->.-</%1>"
              "^<.->().*()</[^/]->$"
            ];
            d = ["%f[%d]%d+"];
            e = [
              [
                "%u[%l%d]+%f[^%l%d]"
                "%f[%S][%l%d]+%f[^%l%d]"
                "%f[%P][%l%d]+%f[^%l%d]"
                "^[%l%d]+%f[^%l%d]"
              ]
              "^().*()$"
            ];
            u = mkRaw ''require("mini.ai").gen_spec.function_call()'';
            U = mkRaw ''require("mini.ai").gen_spec.function_call({ name_pattern = "[%w_]" })'';
          };
        };
        surround = {
          mappings = {
            add = "gsa";
            delete = "gsd";
            find = "gsf";
            find_left = "gsF";
            highlight = "gsh";
            replace = "gsr";
            update_n_lines = "gsn";
          };
        };
        move.mappings = {
          left = "";
          right = "";
          down = "<M-j>";
          up = "<M-k>";
          line_left = "";
          line_right = "";
          line_down = "<M-j>";
          line_up = "<M-k>";
        };
      };
    };

    ts-comments.enable = true;
    ts-autotag.enable = true;

    refactoring = {
      enable = true;
      enableTelescope = true;
    };

    undotree = {
      enable = true;
      settings = {
        WindowLayout = 2;
        ShortIndicators = 1;
        SetFocusWhenToggle = 1;
      };
    };

    overseer = {
      enable = true;
      settings = {
        dap = true;
        task_list.direction = "bottom";
      };
    };

    dropbar = {
      enable = true;
      settings.bar.enable = mkRaw ''
        function(buf, win, _)
          if
            not vim.api.nvim_buf_is_valid(buf)
            or not vim.api.nvim_win_is_valid(win)
            or vim.fn.win_gettype(win) ~= ""
            or vim.wo[win].diff
            or vim.bo[buf].buftype ~= ""
          then
            return false
          end

          local excluded = {
            NvimTree = true,
            nvdash = true,
            nvcheatsheet = true,
            Trouble = true,
            aerial = true,
            OverseerList = true,
            ["grug-far"] = true,
            undotree = true,
            ["dap-repl"] = true,
            dapui_scopes = true,
            dapui_breakpoints = true,
            dapui_stacks = true,
            dapui_watches = true,
            dapui_console = true,
            qf = true,
            help = true,
          }
          local ft = vim.bo[buf].filetype
          if excluded[ft] then
            return false
          end

          return vim.bo[buf].filetype == "markdown"
            or pcall(vim.treesitter.get_parser, buf)
            or #vim.lsp.get_clients({ bufnr = buf }) > 0
        end
      '';
    };

    persistence.enable = true;

    harpoon.enable = true;
  };

  keymaps = [
    # Trouble (`<leader>q*`; keeps NvChad `<leader>x` instant close-buffer)
    {
      mode = "n";
      key = "<leader>qq";
      action = "<cmd>Trouble diagnostics toggle<CR>";
      options.desc = "Trouble Diagnostics (Workspace)";
    }
    {
      mode = "n";
      key = "<leader>qQ";
      action = "<cmd>Trouble diagnostics toggle filter.buf=0<CR>";
      options.desc = "Trouble Diagnostics (Buffer)";
    }
    {
      mode = "n";
      key = "<leader>qs";
      action = "<cmd>Trouble symbols toggle focus=false<CR>";
      options.desc = "Trouble Symbols";
    }
    {
      mode = "n";
      key = "<leader>ql";
      action = "<cmd>Trouble lsp toggle focus=false win.position=right<CR>";
      options.desc = "Trouble LSP Definitions/Refs";
    }
    {
      mode = "n";
      key = "<leader>qL";
      action = "<cmd>Trouble loclist toggle<CR>";
      options.desc = "Trouble Location List";
    }
    {
      mode = "n";
      key = "<leader>qf";
      action = "<cmd>Trouble qflist toggle<CR>";
      options.desc = "Trouble Quickfix List";
    }
    {
      mode = "n";
      key = "<leader>qt";
      action = "<cmd>Trouble todo toggle<CR>";
      options.desc = "Trouble Todo List";
    }

    # Aerial code outline
    {
      mode = "n";
      key = "<leader>co";
      action = "<cmd>AerialToggle!<CR>";
      options.desc = "Code Outline (Aerial)";
    }
    {
      mode = "n";
      key = "<leader>cO";
      action = "<cmd>AerialNavToggle<CR>";
      options.desc = "Code Outline Nav (Aerial)";
    }

    # Todo comments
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
      options.desc = "Prev Todo Comment";
    }
    {
      mode = "n";
      key = "<leader>st";
      action = "<cmd>TodoTelescope<CR>";
      options.desc = "Search Todos (Telescope)";
    }

    # Grug-Far search & replace
    {
      mode = "n";
      key = "<leader>sr";
      action = mkRaw "function() require('grug-far').open({ transient = true }) end";
      options.desc = "Search & Replace (Grug-Far)";
    }
    {
      mode = "v";
      key = "<leader>sr";
      action = mkRaw "function() require('grug-far').with_visual_selection({ transient = true }) end";
      options.desc = "Search & Replace Selection (Grug-Far)";
    }
    {
      mode = "n";
      key = "<leader>sw";
      action = mkRaw "function() require('grug-far').open({ prefills = { search = vim.fn.expand('<cword>') }, transient = true }) end";
      options.desc = "Search & Replace Word (Grug-Far)";
    }

    # Flash navigation
    {
      mode = ["n" "x" "o"];
      key = "s";
      action = mkRaw "function() require('flash').jump() end";
      options.desc = "Flash Jump";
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

    # Treesitter context & UndoTree
    {
      mode = "n";
      key = "<leader>uc";
      action = "<cmd>TSContext toggle<CR>";
      options.desc = "Toggle Treesitter Context";
    }
    {
      mode = "n";
      key = "<leader>uu";
      action = "<cmd>UndotreeToggle<CR>";
      options.desc = "Toggle UndoTree";
    }

    # Treesitter textobjects moves (`main` branch API)
    {
      mode = ["n" "x" "o"];
      key = "]f";
      action = mkRaw "function() require('nvim-treesitter-textobjects.move').goto_next_start('@function.outer', 'textobjects') end";
      options.desc = "Next Function Start";
    }
    {
      mode = ["n" "x" "o"];
      key = "]F";
      action = mkRaw "function() require('nvim-treesitter-textobjects.move').goto_next_end('@function.outer', 'textobjects') end";
      options.desc = "Next Function End";
    }
    {
      mode = ["n" "x" "o"];
      key = "[f";
      action = mkRaw "function() require('nvim-treesitter-textobjects.move').goto_previous_start('@function.outer', 'textobjects') end";
      options.desc = "Prev Function Start";
    }
    {
      mode = ["n" "x" "o"];
      key = "[F";
      action = mkRaw "function() require('nvim-treesitter-textobjects.move').goto_previous_end('@function.outer', 'textobjects') end";
      options.desc = "Prev Function End";
    }
    {
      mode = ["n" "x" "o"];
      key = "]c";
      action = mkRaw "function() require('nvim-treesitter-textobjects.move').goto_next_start('@class.outer', 'textobjects') end";
      options.desc = "Next Class Start";
    }
    {
      mode = ["n" "x" "o"];
      key = "]C";
      action = mkRaw "function() require('nvim-treesitter-textobjects.move').goto_next_end('@class.outer', 'textobjects') end";
      options.desc = "Next Class End";
    }
    {
      mode = ["n" "x" "o"];
      key = "[c";
      action = mkRaw "function() require('nvim-treesitter-textobjects.move').goto_previous_start('@class.outer', 'textobjects') end";
      options.desc = "Prev Class Start";
    }
    {
      mode = ["n" "x" "o"];
      key = "[C";
      action = mkRaw "function() require('nvim-treesitter-textobjects.move').goto_previous_end('@class.outer', 'textobjects') end";
      options.desc = "Prev Class End";
    }
    {
      mode = ["n" "x" "o"];
      key = "]a";
      action = mkRaw "function() require('nvim-treesitter-textobjects.move').goto_next_start('@parameter.inner', 'textobjects') end";
      options.desc = "Next Parameter Start";
    }
    {
      mode = ["n" "x" "o"];
      key = "]A";
      action = mkRaw "function() require('nvim-treesitter-textobjects.move').goto_next_end('@parameter.inner', 'textobjects') end";
      options.desc = "Next Parameter End";
    }
    {
      mode = ["n" "x" "o"];
      key = "[a";
      action = mkRaw "function() require('nvim-treesitter-textobjects.move').goto_previous_start('@parameter.inner', 'textobjects') end";
      options.desc = "Prev Parameter Start";
    }
    {
      mode = ["n" "x" "o"];
      key = "[A";
      action = mkRaw "function() require('nvim-treesitter-textobjects.move').goto_previous_end('@parameter.inner', 'textobjects') end";
      options.desc = "Prev Parameter End";
    }

    # Refactoring
    {
      mode = ["n" "x"];
      key = "<leader>cr";
      action = mkRaw "function() require('telescope').extensions.refactoring.refactors() end";
      options.desc = "Refactor Menu (Telescope)";
    }

    # Overseer tasks
    {
      mode = "n";
      key = "<leader>oo";
      action = "<cmd>OverseerToggle<CR>";
      options.desc = "Overseer Toggle Task List";
    }
    {
      mode = "n";
      key = "<leader>or";
      action = "<cmd>OverseerRun<CR>";
      options.desc = "Overseer Run Task";
    }
    {
      mode = "n";
      key = "<leader>oa";
      action = "<cmd>OverseerTaskAction<CR>";
      options.desc = "Overseer Task Action";
    }
    {
      mode = "n";
      key = "<leader>ob";
      action = "<cmd>OverseerBuild<CR>";
      options.desc = "Overseer Build";
    }

    # Dropbar breadcrumb picker
    {
      mode = "n";
      key = "<leader>;";
      action = mkRaw "function() require('dropbar.api').pick() end";
      options.desc = "Pick Breadcrumb Symbol";
    }

    # Sessions (persistence.nvim)
    {
      mode = "n";
      key = "<leader>Ss";
      action = mkRaw "function() require('persistence').load() end";
      options.desc = "Restore Session (cwd)";
    }
    {
      mode = "n";
      key = "<leader>Sl";
      action = mkRaw "function() require('persistence').load({ last = true }) end";
      options.desc = "Restore Last Session";
    }
    {
      mode = "n";
      key = "<leader>Sd";
      action = mkRaw "function() require('persistence').stop() end";
      options.desc = "Don't Save Current Session";
    }

    # Harpoon v2
    {
      mode = "n";
      key = "<leader>a";
      action = mkRaw "function() require('harpoon'):list():add() end";
      options.desc = "Harpoon Add File";
    }
    {
      mode = "n";
      key = "<leader>H";
      action = mkRaw ''
        function()
          local h = require("harpoon")
          h.ui:toggle_quick_menu(h:list())
        end
      '';
      options.desc = "Harpoon Quick Menu";
    }
    {
      mode = "n";
      key = "<leader>1";
      action = mkRaw "function() require('harpoon'):list():select(1) end";
      options.desc = "Harpoon File 1";
    }
    {
      mode = "n";
      key = "<leader>2";
      action = mkRaw "function() require('harpoon'):list():select(2) end";
      options.desc = "Harpoon File 2";
    }
    {
      mode = "n";
      key = "<leader>3";
      action = mkRaw "function() require('harpoon'):list():select(3) end";
      options.desc = "Harpoon File 3";
    }
    {
      mode = "n";
      key = "<leader>4";
      action = mkRaw "function() require('harpoon'):list():select(4) end";
      options.desc = "Harpoon File 4";
    }
    {
      mode = "n";
      key = "<leader>5";
      action = mkRaw "function() require('harpoon'):list():select(5) end";
      options.desc = "Harpoon File 5";
    }
  ];
}
