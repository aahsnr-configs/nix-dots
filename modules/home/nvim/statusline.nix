# NvChad-style global statusline using lualine.nvim and Stylix's Flamingo Haze Base16 palette.
# Uses 100% typed Nixvim options (zero raw Lua).
{config, ...}: let
  c = config.plugins.mini.modules.base16.palette;

  nvchadTheme = {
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
  plugins.lualine = {
    enable = true;
    settings = {
      options = {
        icons_enabled = true;
        theme = nvchadTheme;
        globalstatus = true;
        component_separators = {
          left = "";
          right = "";
        };
        # NvChad default geometry: slanted right edge on left blocks, curved left edge on right blocks.
        section_separators = {
          left = "";
          right = "";
        };
      };

      sections = {
        lualine_a = [
          {
            __unkeyed-1 = "mode";
            icon = "";
            padding = {
              left = 1;
              right = 1;
            };
          }
        ];
        lualine_b = [
          {
            __unkeyed-1 = "filetype";
            icon_only = true;
            padding = {
              left = 1;
              right = 0;
            };
          }
          {
            __unkeyed-1 = "filename";
            path = 0;
            symbols = {
              modified = " ●";
              readonly = " 󰌾";
              unnamed = "Empty";
            };
            padding = {
              left = 0;
              right = 1;
            };
          }
        ];
        lualine_c = [
          {
            __unkeyed-1 = "branch";
            icon = "";
            color.fg = c.base04;
          }
          {
            __unkeyed-1 = "diff";
            symbols = {
              added = " ";
              modified = " ";
              removed = " ";
            };
            diff_color = {
              added.fg = c.base0B;
              modified.fg = c.base0A;
              removed.fg = c.base08;
            };
          }
        ];
        lualine_x = [
          {
            __unkeyed-1 = "diagnostics";
            sources = ["nvim_diagnostic"];
            symbols = {
              error = " ";
              warn = " ";
              hint = "󰛩 ";
              info = "󰋼 ";
            };
            diagnostics_color = {
              error.fg = c.base08;
              warn.fg = c.base0A;
              hint.fg = c.base0E;
              info.fg = c.base0C;
            };
          }
          {
            __unkeyed-1 = "lsp_status";
            icon = " ";
            symbols = {
              spinner = ["" "󰪞" "󰪟" "󰪠" "󰪡" "󰪢" "󰪣" "󰪤" "󰪥"];
              done = "";
              separator = " ";
            };
            # Hide render-markdown's internal completion LSP so only real language servers show.
            ignore_lsp = ["render-markdown"];
            color.fg = c.base0D;
          }
        ];
        lualine_y = [
          {
            __unkeyed-1 = "%{fnamemodify(getcwd(), ':t')}";
            icon = {
              __unkeyed-1 = "󰉋";
              color.fg = c.base08;
            };
            padding = {
              left = 1;
              right = 1;
            };
          }
        ];
        lualine_z = [
          {
            __unkeyed-1 = "location";
            icon = "";
            padding = {
              left = 1;
              right = 1;
            };
          }
          {
            __unkeyed-1 = "progress";
            padding = {
              left = 0;
              right = 1;
            };
          }
        ];
      };

      extensions = [
        "man"
        "oil"
        "quickfix"
        "trouble"
      ];
    };
  };
}
