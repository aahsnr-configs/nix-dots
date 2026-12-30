# LazyVim v16.1.0 UI layer: snacks.nvim, noice, bufferline, lualine, mini.icons/hipatterns, which-key.
# Styled with Stylix's active Base16 palette (`velvet-chrome` via `plugins.mini.modules.base16`).
{
  config,
  lib,
  ...
}: let
  mkRaw = lib.nixvim.mkRaw;
  c = config.plugins.mini.modules.base16.palette;

  stylixLualineTheme = {
    normal = {
      a = {
        fg = c.base00;
        bg = c.base0D;
        gui = "bold";
      };
      b = {
        fg = c.base05;
        bg = c.base01;
      };
      c = {
        fg = c.base04;
        bg = c.base00;
      };
    };
    insert = {
      a = {
        fg = c.base00;
        bg = c.base0B;
        gui = "bold";
      };
      b = {
        fg = c.base05;
        bg = c.base01;
      };
      c = {
        fg = c.base04;
        bg = c.base00;
      };
    };
    visual = {
      a = {
        fg = c.base00;
        bg = c.base0E;
        gui = "bold";
      };
      b = {
        fg = c.base05;
        bg = c.base01;
      };
      c = {
        fg = c.base04;
        bg = c.base00;
      };
    };
    replace = {
      a = {
        fg = c.base00;
        bg = c.base08;
        gui = "bold";
      };
      b = {
        fg = c.base05;
        bg = c.base01;
      };
      c = {
        fg = c.base04;
        bg = c.base00;
      };
    };
    command = {
      a = {
        fg = c.base00;
        bg = c.base0A;
        gui = "bold";
      };
      b = {
        fg = c.base05;
        bg = c.base01;
      };
      c = {
        fg = c.base04;
        bg = c.base00;
      };
    };
    terminal = {
      a = {
        fg = c.base00;
        bg = c.base0C;
        gui = "bold";
      };
      b = {
        fg = c.base05;
        bg = c.base01;
      };
      c = {
        fg = c.base04;
        bg = c.base00;
      };
    };
    inactive = {
      a = {
        fg = c.base03;
        bg = c.base01;
      };
      b = {
        fg = c.base03;
        bg = c.base01;
      };
      c = {
        fg = c.base03;
        bg = c.base00;
      };
    };
  };
in {
  plugins = {
    nui.enable = true;

    # LazyVim all-in-one QoL suite: dashboard, explorer, picker, notifier, indent, scope, scroll, terminal, zen, words.
    snacks = {
      enable = true;
      settings = {
        bigfile.enabled = true;
        explorer.enabled = true;
        indent.enabled = true;
        input.enabled = true;
        notifier = {
          enabled = true;
          timeout = 3000;
        };
        picker.enabled = true;
        quickfile.enabled = true;
        scope.enabled = true;
        scroll.enabled = true;
        statuscolumn.enabled = true;
        terminal.enabled = true;
        toggle.enabled = true;
        words.enabled = true;
        zen.enabled = true;
        dashboard = {
          enabled = true;
          preset = {
            header = ''
              ███╗   ██╗███████╗ ██████╗ ██╗   ██╗██╗███╗   ███╗
              ████╗  ██║██╔════╝██╔═══██╗██║   ██║██║████╗ ████║
              ██╔██╗ ██║█████╗  ██║   ██║██║   ██║██║██╔████╔██║
              ██║╚██╗██║██╔══╝  ██║   ██║╚██╗ ██╔╝██║██║╚██╔╝██║
              ██║ ╚████║███████╗╚██████╔╝ ╚████╔╝ ██║██║ ╚═╝ ██║
              ╚═╝  ╚═══╝╚══════╝ ╚═════╝   ╚═══╝  ╚═╝╚═╝     ╚═╝
            '';
            keys = [
              {
                icon = " ";
                key = "f";
                desc = "Find File";
                action = ":lua Snacks.dashboard.pick('files')";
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
                action = ":lua Snacks.dashboard.pick('live_grep')";
              }
              {
                icon = " ";
                key = "r";
                desc = "Recent Files";
                action = ":lua Snacks.dashboard.pick('oldfiles')";
              }
              {
                icon = " ";
                key = "s";
                desc = "Restore Session";
                section = "session";
              }
              {
                icon = " ";
                key = "q";
                desc = "Quit";
                action = ":qa";
              }
            ];
          };
          sections = [
            {section = "header";}
            {
              section = "keys";
              gap = 1;
              padding = 1;
            }
            {
              icon = " ";
              title = "Recent Files";
              section = "recent_files";
              indent = 2;
              padding = 1;
            }
            {
              icon = " ";
              title = "Projects";
              section = "projects";
              indent = 2;
              padding = 1;
            }
          ];
        };
      };
    };

    # LazyVim cmdline, messages, and LSP docs UI.
    noice = {
      enable = true;
      settings = {
        lsp.override = {
          "vim.lsp.util.convert_input_to_markdown_lines" = true;
          "vim.lsp.util.stylize_markdown" = true;
        };
        routes = [
          {
            filter = {
              event = "msg_show";
              any = [
                {find = "%d+L, %d+B";}
                {find = "; after #%d+";}
                {find = "; before #%d+";}
              ];
            };
            view = "mini";
          }
        ];
        presets = {
          bottom_search = true;
          command_palette = true;
          long_message_to_split = true;
          inc_rename = true;
          lsp_doc_border = true;
        };
      };
    };

    # LazyVim bufferline styled with Stylix Base16.
    bufferline = {
      enable = true;
      settings = {
        options = {
          close_command = mkRaw "function(n) Snacks.bufdelete(n) end";
          right_mouse_command = mkRaw "function(n) Snacks.bufdelete(n) end";
          diagnostics = "nvim_lsp";
          always_show_bufferline = false;
          diagnostics_indicator = mkRaw ''
            function(_, _, diag)
              local ret = (diag.error and " " .. diag.error .. " " or "")
                .. (diag.warning and " " .. diag.warning or "")
              return vim.trim(ret)
            end
          '';
          offsets = [
            {
              filetype = "snacks_layout_box";
              text = "Explorer";
              highlight = "Directory";
              text_align = "left";
            }
          ];
        };
        highlights = {
          fill.bg = c.base00;
          background = {
            fg = c.base04;
            bg = c.base01;
          };
          buffer_selected = {
            fg = c.base05;
            bg = c.base00;
            bold = true;
            italic = false;
          };
          indicator_selected = {
            fg = c.base0D;
            bg = c.base00;
          };
          modified_selected = {
            fg = c.base0B;
            bg = c.base00;
          };
          separator = {
            fg = c.base00;
            bg = c.base01;
          };
          separator_selected = {
            fg = c.base00;
            bg = c.base00;
          };
        };
      };
    };

    # LazyVim global statusline styled with Stylix Base16.
    lualine = {
      enable = true;
      settings = {
        options = {
          theme = stylixLualineTheme;
          globalstatus = true;
          disabled_filetypes.statusline = ["dashboard" "snacks_dashboard"];
        };
        sections = {
          lualine_a = ["mode"];
          lualine_b = ["branch"];
          lualine_c = [
            {
              __unkeyed-1 = "diagnostics";
              symbols = {
                error = " ";
                warn = " ";
                info = " ";
                hint = " ";
              };
            }
            {
              __unkeyed-1 = "filetype";
              icon_only = true;
              separator = "";
              padding = {
                left = 1;
                right = 0;
              };
            }
            {
              __unkeyed-1 = "filename";
              path = 1;
              symbols = {
                modified = " ●";
                readonly = " 󰌾";
                unnamed = "[No Name]";
              };
            }
          ];
          lualine_x = [
            {
              __unkeyed-1 = mkRaw "function() return require('noice').api.status.command.get() end";
              cond = mkRaw "function() return package.loaded['noice'] and require('noice').api.status.command.has() end";
              color.fg = c.base0E;
            }
            {
              __unkeyed-1 = mkRaw "function() return require('noice').api.status.mode.get() end";
              cond = mkRaw "function() return package.loaded['noice'] and require('noice').api.status.mode.has() end";
              color.fg = c.base09;
            }
            {
              __unkeyed-1 = mkRaw "function() return '  ' .. require('dap').status() end";
              cond = mkRaw "function() return package.loaded['dap'] and require('dap').status() ~= '' end";
              color.fg = c.base08;
            }
            {
              __unkeyed-1 = "diff";
              symbols = {
                added = " ";
                modified = " ";
                removed = " ";
              };
              diff_color = {
                added.fg = c.base0B;
                modified.fg = c.base0A;
                removed.fg = c.base08;
              };
            }
            {
              __unkeyed-1 = "lsp_status";
              icon = " ";
              ignore_lsp = ["render-markdown"];
              color.fg = c.base0D;
            }
          ];
          lualine_y = [
            {
              __unkeyed-1 = "progress";
              separator = " ";
              padding = {
                left = 1;
                right = 0;
              };
            }
            {
              __unkeyed-1 = "location";
              padding = {
                left = 0;
                right = 1;
              };
            }
          ];
          lualine_z = [
            (mkRaw "function() return ' ' .. os.date('%R') end")
          ];
        };
        extensions = ["man" "nvim-dap-ui" "quickfix" "trouble"];
      };
    };

    # Unified mini.nvim modules (merges cleanly with Stylix's `plugins.mini.modules.base16`).
    mini = {
      enable = true;
      mockDevIcons = true;
      modules = {
        icons = {
          file = {
            ".keep" = {
              glyph = "󰊢";
              hl = "MiniIconsGrey";
            };
            "devcontainer.json" = {
              glyph = "";
              hl = "MiniIconsAzure";
            };
          };
          filetype = {
            dotenv = {
              glyph = "";
              hl = "MiniIconsYellow";
            };
          };
        };
        hipatterns = {
          highlighters = {
            hex_color = mkRaw "require('mini.hipatterns').gen_highlighter.hex_color()";
          };
        };
      };
    };

    # LazyVim helix-style which-key popup and group hierarchy.
    which-key = {
      enable = true;
      settings = {
        preset = "helix";
        spec = [
          {
            __unkeyed-1 = "<leader><tab>";
            group = "tabs";
            mode = ["n" "x"];
          }
          {
            __unkeyed-1 = "<leader>b";
            group = "buffer";
            mode = ["n" "x"];
          }
          {
            __unkeyed-1 = "<leader>c";
            group = "code";
            mode = ["n" "x"];
          }
          {
            __unkeyed-1 = "<leader>d";
            group = "debug";
            mode = ["n" "x"];
          }
          {
            __unkeyed-1 = "<leader>dp";
            group = "profiler";
            mode = ["n" "x"];
          }
          {
            __unkeyed-1 = "<leader>f";
            group = "file/find";
            mode = ["n" "x"];
          }
          {
            __unkeyed-1 = "<leader>g";
            group = "git";
            mode = ["n" "x"];
          }
          {
            __unkeyed-1 = "<leader>gh";
            group = "hunks";
            mode = ["n" "x"];
          }
          {
            __unkeyed-1 = "<leader>q";
            group = "quit/session";
            mode = ["n" "x"];
          }
          {
            __unkeyed-1 = "<leader>s";
            group = "search";
            mode = ["n" "x"];
          }
          {
            __unkeyed-1 = "<leader>sn";
            group = "noice";
            mode = ["n" "x"];
          }
          {
            __unkeyed-1 = "<leader>t";
            group = "test";
            mode = ["n" "x"];
          }
          {
            __unkeyed-1 = "<leader>u";
            group = "ui";
            mode = ["n" "x"];
          }
          {
            __unkeyed-1 = "<leader>w";
            group = "windows";
            mode = ["n" "x"];
          }
          {
            __unkeyed-1 = "<leader>x";
            group = "diagnostics/quickfix";
            mode = ["n" "x"];
          }
          {
            __unkeyed-1 = "[";
            group = "prev";
            mode = ["n" "x"];
          }
          {
            __unkeyed-1 = "]";
            group = "next";
            mode = ["n" "x"];
          }
          {
            __unkeyed-1 = "g";
            group = "goto";
            mode = ["n" "x"];
          }
          {
            __unkeyed-1 = "gs";
            group = "surround";
            mode = ["n" "x"];
          }
          {
            __unkeyed-1 = "z";
            group = "fold";
            mode = ["n" "x"];
          }
        ];
      };
    };
  };

  keymaps = [
    {
      mode = "n";
      key = "<leader>?";
      action = mkRaw "function() require('which-key').show({ global = false }) end";
      options.desc = "Buffer Keymaps (which-key)";
    }
    # Noice keymaps (LazyVim defaults)
    {
      mode = "c";
      key = "<S-Enter>";
      action = mkRaw "function() require('noice').redirect(vim.fn.getcmdline()) end";
      options.desc = "Redirect Cmdline";
    }
    {
      mode = "n";
      key = "<leader>snl";
      action = mkRaw "function() require('noice').cmd('last') end";
      options.desc = "Noice Last Message";
    }
    {
      mode = "n";
      key = "<leader>snh";
      action = mkRaw "function() require('noice').cmd('history') end";
      options.desc = "Noice History";
    }
    {
      mode = "n";
      key = "<leader>sna";
      action = mkRaw "function() require('noice').cmd('all') end";
      options.desc = "Noice All";
    }
    {
      mode = "n";
      key = "<leader>snd";
      action = mkRaw "function() require('noice').cmd('dismiss') end";
      options.desc = "Dismiss All";
    }
    {
      mode = "n";
      key = "<leader>snt";
      action = mkRaw "function() require('noice').cmd('pick') end";
      options.desc = "Noice Picker";
    }
    {
      mode = ["i" "n" "s"];
      key = "<c-f>";
      action = mkRaw ''
        function()
          if not require("noice.lsp").scroll(4) then return "<c-f>" end
        end
      '';
      options = {
        desc = "Scroll Forward";
        expr = true;
        silent = true;
      };
    }
    {
      mode = ["i" "n" "s"];
      key = "<c-b>";
      action = mkRaw ''
        function()
          if not require("noice.lsp").scroll(-4) then return "<c-b>" end
        end
      '';
      options = {
        desc = "Scroll Backward";
        expr = true;
        silent = true;
      };
    }
  ];
}
