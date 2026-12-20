# Quality-of-life modules: expanded snacks.nvim (NvDash-style dashboard, notifier,
# lazygit, bufdelete, input, scope, scroll), flash, grug-far,
# persistence, treesitter-context, and diffview.
{...}: {
  plugins = {
    snacks = {
      enable = true;
      settings = {
        bigfile.enabled = true;
        bufdelete.enabled = true;
        dashboard = {
          enabled = true;
          preset.keys = [
            {
              icon = " ";
              key = "f";
              desc = "Find File";
              action = ":Telescope find_files";
            }
            {
              icon = " ";
              key = "n";
              desc = "New File";
              action = ":ene | startinsert";
            }
            {
              icon = " ";
              key = "g";
              desc = "Find Text";
              action = ":Telescope live_grep";
            }
            {
              icon = " ";
              key = "r";
              desc = "Recent Files";
              action = ":Telescope oldfiles";
            }
            {
              icon = " ";
              key = "s";
              desc = "Restore Session";
              action = ":lua require('persistence').load()";
            }
            {
              icon = " ";
              key = "q";
              desc = "Quit";
              action = ":qa";
            }
          ];
        };
        indent.enabled = true;
        input.enabled = true;
        lazygit.enabled = true;
        notifier = {
          enabled = true;
          timeout = 3000;
        };
        quickfile.enabled = true;
        scope.enabled = true;
        scroll.enabled = true;
        # Disabled so the native gutter stays compact (snacks reserves extra left/right sign & fold slots).
        statuscolumn.enabled = false;
        words.enabled = true;
      };
    };

    flash = {
      enable = true;
      settings.modes.char.jump_labels = true;
    };

    grug-far = {
      enable = true;
      settings = {
        engine = "ripgrep";
        engines.ripgrep.showReplaceDiff = true;
      };
    };

    persistence = {
      enable = true;
      settings = {
        branch = true;
        need = 1;
      };
    };

    treesitter-context = {
      enable = true;
      settings = {
        max_lines = 3;
        multiline_threshold = 1;
        trim_scope = "outer";
      };
    };

    diffview.enable = true;
  };

  keymaps = [
    # Flash jump motions
    {
      mode = ["n" "x" "o"];
      key = "s";
      action = "<cmd>lua require('flash').jump()<CR>";
      options.desc = "Flash jump";
    }
    {
      mode = ["n" "x" "o"];
      key = "S";
      action = "<cmd>lua require('flash').treesitter()<CR>";
      options.desc = "Flash Treesitter";
    }
    {
      mode = "o";
      key = "r";
      action = "<cmd>lua require('flash').remote()<CR>";
      options.desc = "Remote Flash";
    }

    # Grug-far project-wide search & replace
    {
      mode = ["n" "v"];
      key = "<leader>sR";
      action = "<cmd>GrugFar<CR>";
      options.desc = "[S]earch and [R]eplace (GrugFar)";
    }

    # Persistence sessions (`<leader>S*`)
    {
      mode = "n";
      key = "<leader>Ss";
      action = "<cmd>lua require('persistence').load()<CR>";
      options.desc = "Restore [S]ession for cwd";
    }
    {
      mode = "n";
      key = "<leader>Sl";
      action = "<cmd>lua require('persistence').load({ last = true })<CR>";
      options.desc = "Restore [l]ast session";
    }
    {
      mode = "n";
      key = "<leader>Sd";
      action = "<cmd>lua require('persistence').stop()<CR>";
      options.desc = "[D]on't save current session";
    }

    # Git UI (Lazygit + Diffview)
    {
      mode = "n";
      key = "<leader>gg";
      action = "<cmd>lua Snacks.lazygit()<CR>";
      options.desc = "Open Lazy[g]it";
    }
    {
      mode = "n";
      key = "<leader>gd";
      action = "<cmd>DiffviewOpen<CR>";
      options.desc = "Open Git [d]iffview";
    }
    {
      mode = "n";
      key = "<leader>gh";
      action = "<cmd>DiffviewFileHistory %<CR>";
      options.desc = "Current file Git [h]istory";
    }
    {
      mode = "n";
      key = "<leader>gD";
      action = "<cmd>DiffviewClose<CR>";
      options.desc = "Close Git [D]iffview";
    }

    # Notification history
    {
      mode = "n";
      key = "<leader>un";
      action = "<cmd>lua Snacks.notifier.show_history()<CR>";
      options.desc = "Notification history";
    }
  ];
}
