# Integrated Quality-of-Life (QoL) layer for the NvChad v2.5 Nixvim IDE.
# Keeps `snacks.nvim` surgical (bigfile/quickfile/input/scroll only) and stays strictly
# collision-free with NvChad's `<C-n>`, `<A-h>`, `<leader>ma`, `<leader>x`, and `<leader>h`/`v`.
{lib, ...}: let
  mkRaw = lib.nixvim.mkRaw;
in {
  plugins = {
    snacks = {
      enable = true;
      settings = {
        bigfile.enabled = true;
        quickfile.enabled = true;
        input.enabled = true;
        scroll.enabled = true;
        dashboard.enabled = false;
        explorer.enabled = false;
        indent.enabled = false;
        lazygit.enabled = false;
        notifier.enabled = false;
        picker.enabled = false;
        statuscolumn.enabled = false;
        words.enabled = false;
      };
    };

    illuminate = {
      enable = true;
      settings = {
        delay = 150;
        large_file_cutoff = 2000;
        filetypes_denylist = [
          "NvimTree"
          "nvdash"
          "nvcheatsheet"
          "Trouble"
          "aerial"
          "OverseerList"
          "grug-far"
          "undotree"
          "TelescopePrompt"
          "DiffviewFiles"
        ];
      };
    };

    rainbow-delimiters = {
      enable = true;
      settings.blacklist = [
        "html"
        "xml"
      ];
    };

    tiny-inline-diagnostic = {
      enable = true;
      settings = {
        preset = "modern";
        options = {
          show_source.enabled = true;
          multilines.enabled = true;
        };
      };
      luaConfig.post = ''
        vim.diagnostic.config({ virtual_text = false })
      '';
    };

    treesj = {
      enable = true;
      settings = {
        use_default_keymaps = false;
        max_join_length = 160;
      };
    };

    yanky = {
      enable = true;
      enableTelescope = true;
      settings = {
        ring.storage = "shada";
        highlight = {
          on_put = true;
          on_yank = true;
          timer = 180;
        };
      };
    };

    guess-indent = {
      enable = true;
      settings.auto_cmd = true;
    };

    cloak = {
      enable = true;
      settings = {
        enabled = true;
        cloak_character = "*";
        highlight_group = "Comment";
        patterns = [
          {
            file_pattern = [
              ".env*"
              "*.env"
              "wrangler.toml"
              ".dev.vars"
              "secrets.*"
            ];
            cloak_pattern = [
              "=.+"
              ":.+"
            ];
          }
        ];
      };
    };

    dial = {
      enable = true;
      luaConfig.post = ''
        do
          local augend = require("dial.augend")
          require("dial.config").augends:register_group({
            default = {
              augend.integer.alias.decimal_int,
              augend.integer.alias.hex,
              augend.date.alias["%Y/%m/%d"],
              augend.date.alias["%Y-%m-%d"],
              augend.constant.alias.bool,
              augend.semver.alias.semver,
              augend.constant.new({ elements = { "and", "or" }, word = true, cyclic = true }),
              augend.constant.new({ elements = { "&&", "||" }, word = false, cyclic = true }),
              augend.constant.new({ elements = { "[ ]", "[x]" }, word = false, cyclic = true }),
            },
          })
        end
      '';
    };

    zen-mode = {
      enable = true;
      settings = {
        window = {
          width = 110;
          options = {
            signcolumn = "no";
            number = false;
            relativenumber = false;
          };
        };
        plugins.twilight.enabled = true;
      };
    };

    smart-splits = {
      enable = true;
      settings.ignored_filetypes = [
        "nofile"
        "quickfix"
        "prompt"
        "NvimTree"
        "aerial"
      ];
    };
  };

  keymaps = [
    # Illuminate reference jumps
    {
      mode = "n";
      key = "]]";
      action = mkRaw "function() require('illuminate').goto_next_reference(false) end";
      options.desc = "Next Symbol Reference";
    }
    {
      mode = "n";
      key = "[[";
      action = mkRaw "function() require('illuminate').goto_prev_reference(false) end";
      options.desc = "Prev Symbol Reference";
    }

    # Tiny inline diagnostics toggle
    {
      mode = "n";
      key = "<leader>ud";
      action = mkRaw "function() require('tiny-inline-diagnostic').toggle() end";
      options.desc = "Toggle Inline Diagnostics";
    }

    # TreeSJ split/join toggle
    {
      mode = "n";
      key = "<leader>cj";
      action = mkRaw "function() require('treesj').toggle() end";
      options.desc = "Toggle Split/Join (TreeSJ)";
    }

    # Yanky ring & Telescope history (avoids NvChad `<C-n>` NvimTreeToggle)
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
      options.desc = "Put Yanked Text After";
    }
    {
      mode = ["n" "x"];
      key = "P";
      action = "<Plug>(YankyPutBefore)";
      options.desc = "Put Yanked Text Before";
    }
    {
      mode = ["n" "x"];
      key = "gp";
      action = "<Plug>(YankyGPutAfter)";
      options.desc = "Put Yanked Text After Selection";
    }
    {
      mode = ["n" "x"];
      key = "gP";
      action = "<Plug>(YankyGPutBefore)";
      options.desc = "Put Yanked Text Before Selection";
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
      key = "<leader>fy";
      action = "<cmd>Telescope yank_history<CR>";
      options.desc = "Yank History (Telescope)";
    }

    # Cloak secret masking toggle
    {
      mode = "n";
      key = "<leader>uC";
      action = "<cmd>CloakToggle<CR>";
      options.desc = "Toggle Cloak Secret Masking";
    }

    # Dial enhanced increment/decrement
    {
      mode = "n";
      key = "<C-a>";
      action = mkRaw "function() require('dial.map').manipulate('increment', 'normal') end";
      options.desc = "Increment (Dial)";
    }
    {
      mode = "v";
      key = "<C-a>";
      action = mkRaw "function() require('dial.map').manipulate('increment', 'visual') end";
      options.desc = "Increment (Dial)";
    }
    {
      mode = "n";
      key = "<C-x>";
      action = mkRaw "function() require('dial.map').manipulate('decrement', 'normal') end";
      options.desc = "Decrement (Dial)";
    }
    {
      mode = "v";
      key = "<C-x>";
      action = mkRaw "function() require('dial.map').manipulate('decrement', 'visual') end";
      options.desc = "Decrement (Dial)";
    }
    {
      mode = "n";
      key = "g<C-a>";
      action = mkRaw "function() require('dial.map').manipulate('increment', 'gnormal') end";
      options.desc = "Increment Sequence (Dial)";
    }
    {
      mode = "v";
      key = "g<C-a>";
      action = mkRaw "function() require('dial.map').manipulate('increment', 'gvisual') end";
      options.desc = "Increment Sequence (Dial)";
    }
    {
      mode = "n";
      key = "g<C-x>";
      action = mkRaw "function() require('dial.map').manipulate('decrement', 'gnormal') end";
      options.desc = "Decrement Sequence (Dial)";
    }
    {
      mode = "v";
      key = "g<C-x>";
      action = mkRaw "function() require('dial.map').manipulate('decrement', 'gvisual') end";
      options.desc = "Decrement Sequence (Dial)";
    }

    # Zen mode toggle
    {
      mode = "n";
      key = "<leader>uz";
      action = "<cmd>ZenMode<CR>";
      options.desc = "Toggle Zen Mode";
    }

    # Smart-splits resizing (avoids NvChad `<A-h>`/`<A-v>` terminal toggles)
    {
      mode = "n";
      key = "<C-Left>";
      action = mkRaw "function() require('smart-splits').resize_left() end";
      options.desc = "Resize Split Left";
    }
    {
      mode = "n";
      key = "<C-Down>";
      action = mkRaw "function() require('smart-splits').resize_down() end";
      options.desc = "Resize Split Down";
    }
    {
      mode = "n";
      key = "<C-Up>";
      action = mkRaw "function() require('smart-splits').resize_up() end";
      options.desc = "Resize Split Up";
    }
    {
      mode = "n";
      key = "<C-Right>";
      action = mkRaw "function() require('smart-splits').resize_right() end";
      options.desc = "Resize Split Right";
    }
  ];
}
