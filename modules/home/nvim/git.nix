# Full Git IDE layer on top of NvChad v2.5: gitsigns hunk/blame/textobject maps,
# diffview.nvim (diffs & 3-way merge view), and lazygit.nvim modal.
{lib, ...}: let
  mkRaw = lib.nixvim.mkRaw;
in {
  plugins = {
    gitsigns = {
      enable = true;
      settings = {
        signs = {
          delete.text = "󰍵";
          changedelete.text = "󱕖";
        };
        on_attach = mkRaw ''
          function(bufnr)
            local gs = require("gitsigns")
            local function map(mode, lhs, rhs, desc)
              vim.keymap.set(mode, lhs, rhs, { buffer = bufnr, desc = desc })
            end

            map("n", "]h", function()
              if vim.wo.diff then
                vim.cmd.normal({ "]c", bang = true })
              else
                gs.nav_hunk("next")
              end
            end, "Git Next Hunk")
            map("n", "[h", function()
              if vim.wo.diff then
                vim.cmd.normal({ "[c", bang = true })
              else
                gs.nav_hunk("prev")
              end
            end, "Git Prev Hunk")

            map("n", "<leader>gs", gs.stage_hunk, "Git Stage Hunk")
            map("v", "<leader>gs", function()
              gs.stage_hunk({ vim.fn.line("."), vim.fn.line("v") })
            end, "Git Stage Hunk")
            map("n", "<leader>gr", gs.reset_hunk, "Git Reset Hunk")
            map("v", "<leader>gr", function()
              gs.reset_hunk({ vim.fn.line("."), vim.fn.line("v") })
            end, "Git Reset Hunk")
            map("n", "<leader>gS", gs.stage_buffer, "Git Stage Buffer")
            map("n", "<leader>gR", gs.reset_buffer, "Git Reset Buffer")
            map("n", "<leader>gp", gs.preview_hunk_inline, "Git Preview Hunk Inline")
            map("n", "<leader>gb", function()
              gs.blame_line({ full = true })
            end, "Git Blame Line")
            map("n", "<leader>gB", gs.toggle_current_line_blame, "Git Toggle Inline Blame")
            map({ "o", "x" }, "ih", gs.select_hunk, "Git Select Hunk")
          end
        '';
      };
    };

    diffview = {
      enable = true;
      settings.enhanced_diff_hl = true;
    };

    lazygit.enable = true;
  };

  keymaps = [
    {
      mode = "n";
      key = "<leader>gg";
      action = "<cmd>LazyGit<CR>";
      options.desc = "LazyGit";
    }
    {
      mode = "n";
      key = "<leader>gd";
      action = "<cmd>DiffviewOpen<CR>";
      options.desc = "Diffview Open";
    }
    {
      mode = "n";
      key = "<leader>gD";
      action = "<cmd>DiffviewClose<CR>";
      options.desc = "Diffview Close";
    }
    {
      mode = "n";
      key = "<leader>gh";
      action = "<cmd>DiffviewFileHistory %<CR>";
      options.desc = "Diffview File History";
    }
    {
      mode = "n";
      key = "<leader>gH";
      action = "<cmd>DiffviewFileHistory<CR>";
      options.desc = "Diffview Repo History";
    }
  ];
}
