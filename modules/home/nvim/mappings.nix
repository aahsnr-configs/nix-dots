# Exact 1:1 port of upstream `NvChad/NvChad` (`v2.5`) `lua/nvchad/mappings.lua`,
# plus a `<C-t>` trigger for `nvzone/menu`.
{lib, ...}: let
  mkRaw = lib.nixvim.mkRaw;
in {
  keymaps = [
    # Insert mode navigation
    {
      mode = "i";
      key = "<C-b>";
      action = "<ESC>^i";
      options.desc = "move beginning of line";
    }
    {
      mode = "i";
      key = "<C-e>";
      action = "<End>";
      options.desc = "move end of line";
    }
    {
      mode = "i";
      key = "<C-h>";
      action = "<Left>";
      options.desc = "move left";
    }
    {
      mode = "i";
      key = "<C-l>";
      action = "<Right>";
      options.desc = "move right";
    }
    {
      mode = "i";
      key = "<C-j>";
      action = "<Down>";
      options.desc = "move down";
    }
    {
      mode = "i";
      key = "<C-k>";
      action = "<Up>";
      options.desc = "move up";
    }

    # Window navigation
    {
      mode = "n";
      key = "<C-h>";
      action = "<C-w>h";
      options.desc = "switch window left";
    }
    {
      mode = "n";
      key = "<C-l>";
      action = "<C-w>l";
      options.desc = "switch window right";
    }
    {
      mode = "n";
      key = "<C-j>";
      action = "<C-w>j";
      options.desc = "switch window down";
    }
    {
      mode = "n";
      key = "<C-k>";
      action = "<C-w>k";
      options.desc = "switch window up";
    }

    # General
    {
      mode = "n";
      key = "<Esc>";
      action = "<cmd>noh<CR>";
      options.desc = "general clear highlights";
    }
    {
      mode = "n";
      key = "<C-s>";
      action = "<cmd>w<CR>";
      options.desc = "general save file";
    }
    {
      mode = "n";
      key = "<C-c>";
      action = "<cmd>%y+<CR>";
      options.desc = "general copy whole file";
    }
    {
      mode = "n";
      key = "<leader>n";
      action = "<cmd>set nu!<CR>";
      options.desc = "toggle line number";
    }
    {
      mode = "n";
      key = "<leader>rn";
      action = "<cmd>set rnu!<CR>";
      options.desc = "toggle relative number";
    }
    {
      mode = "n";
      key = "<leader>ch";
      action = "<cmd>NvCheatsheet<CR>";
      options.desc = "toggle nvcheatsheet";
    }
    {
      mode = ["n" "x"];
      key = "<leader>fm";
      action = mkRaw ''
        function()
          require("conform").format({ lsp_fallback = true })
        end
      '';
      options.desc = "general format file";
    }
    {
      mode = "n";
      key = "<leader>ds";
      action = mkRaw "vim.diagnostic.setloclist";
      options.desc = "LSP diagnostic loclist";
    }

    # Tabufline
    {
      mode = "n";
      key = "<leader>b";
      action = "<cmd>enew<CR>";
      options.desc = "buffer new";
    }
    {
      mode = "n";
      key = "<Tab>";
      action = mkRaw ''
        function()
          require("nvchad.tabufline").next()
        end
      '';
      options.desc = "buffer goto next";
    }
    {
      mode = "n";
      key = "<S-Tab>";
      action = mkRaw ''
        function()
          require("nvchad.tabufline").prev()
        end
      '';
      options.desc = "buffer goto prev";
    }
    {
      mode = "n";
      key = "<leader>x";
      action = mkRaw ''
        function()
          require("nvchad.tabufline").close_buffer()
        end
      '';
      options.desc = "buffer close";
    }

    # Comment
    {
      mode = "n";
      key = "<leader>/";
      action = "gcc";
      options = {
        desc = "toggle comment";
        remap = true;
      };
    }
    {
      mode = "v";
      key = "<leader>/";
      action = "gc";
      options = {
        desc = "toggle comment";
        remap = true;
      };
    }

    # NvimTree
    {
      mode = "n";
      key = "<C-n>";
      action = "<cmd>NvimTreeToggle<CR>";
      options.desc = "nvimtree toggle window";
    }
    {
      mode = "n";
      key = "<leader>e";
      action = "<cmd>NvimTreeFocus<CR>";
      options.desc = "nvimtree focus window";
    }

    # Telescope
    {
      mode = "n";
      key = "<leader>fw";
      action = "<cmd>Telescope live_grep<CR>";
      options.desc = "telescope live grep";
    }
    {
      mode = "n";
      key = "<leader>fb";
      action = "<cmd>Telescope buffers<CR>";
      options.desc = "telescope find buffers";
    }
    {
      mode = "n";
      key = "<leader>fh";
      action = "<cmd>Telescope help_tags<CR>";
      options.desc = "telescope help page";
    }
    {
      mode = "n";
      key = "<leader>ma";
      action = "<cmd>Telescope marks<CR>";
      options.desc = "telescope find marks";
    }
    {
      mode = "n";
      key = "<leader>fo";
      action = "<cmd>Telescope oldfiles<CR>";
      options.desc = "telescope find oldfiles";
    }
    {
      mode = "n";
      key = "<leader>fz";
      action = "<cmd>Telescope current_buffer_fuzzy_find<CR>";
      options.desc = "telescope find in current buffer";
    }
    {
      mode = "n";
      key = "<leader>cm";
      action = "<cmd>Telescope git_commits<CR>";
      options.desc = "telescope git commits";
    }
    {
      mode = "n";
      key = "<leader>gt";
      action = "<cmd>Telescope git_status<CR>";
      options.desc = "telescope git status";
    }
    {
      mode = "n";
      key = "<leader>pt";
      action = "<cmd>Telescope terms<CR>";
      options.desc = "telescope pick hidden term";
    }
    {
      mode = "n";
      key = "<leader>th";
      action = mkRaw ''
        function()
          require("nvchad.themes").open()
        end
      '';
      options.desc = "telescope nvchad themes";
    }
    {
      mode = "n";
      key = "<leader>ff";
      action = "<cmd>Telescope find_files<CR>";
      options.desc = "telescope find files";
    }
    {
      mode = "n";
      key = "<leader>fa";
      action = "<cmd>Telescope find_files follow=true no_ignore=true hidden=true<CR>";
      options.desc = "telescope find all files";
    }

    # Terminal
    {
      mode = "t";
      key = "<C-x>";
      action = "<C-\\><C-N>";
      options.desc = "terminal escape terminal mode";
    }
    {
      mode = "n";
      key = "<leader>h";
      action = mkRaw ''
        function()
          require("nvchad.term").new({ pos = "sp" })
        end
      '';
      options.desc = "terminal new horizontal term";
    }
    {
      mode = "n";
      key = "<leader>v";
      action = mkRaw ''
        function()
          require("nvchad.term").new({ pos = "vsp" })
        end
      '';
      options.desc = "terminal new vertical term";
    }
    {
      mode = ["n" "t"];
      key = "<A-v>";
      action = mkRaw ''
        function()
          require("nvchad.term").toggle({ pos = "vsp", id = "vtoggleTerm" })
        end
      '';
      options.desc = "terminal toggleable vertical term";
    }
    {
      mode = ["n" "t"];
      key = "<A-h>";
      action = mkRaw ''
        function()
          require("nvchad.term").toggle({ pos = "sp", id = "htoggleTerm" })
        end
      '';
      options.desc = "terminal toggleable horizontal term";
    }
    {
      mode = ["n" "t"];
      key = "<A-i>";
      action = mkRaw ''
        function()
          require("nvchad.term").toggle({ pos = "float", id = "floatTerm" })
        end
      '';
      options.desc = "terminal toggle floating term";
    }

    # WhichKey
    {
      mode = "n";
      key = "<leader>wK";
      action = "<cmd>WhichKey <CR>";
      options.desc = "whichkey all keymaps";
    }
    {
      mode = "n";
      key = "<leader>wk";
      action = mkRaw ''
        function()
          vim.cmd("WhichKey " .. vim.fn.input("WhichKey: "))
        end
      '';
      options.desc = "whichkey query lookup";
    }

    # nvzone/menu
    {
      mode = "n";
      key = "<C-t>";
      action = mkRaw ''
        function()
          require("menu").open("default")
        end
      '';
      options.desc = "menu open default";
    }
  ];
}
