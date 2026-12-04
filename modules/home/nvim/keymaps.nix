# Core keymaps: navigation, diagnostics, formatting, Telescope extras, Gitsigns, Oil, and Trouble.
# Extension point: append new keymaps here or inside dedicated plugin modules.
{...}: {
  keymaps = [
    # Clear search highlights on <Esc>
    {
      mode = "n";
      key = "<Esc>";
      action = "<cmd>nohlsearch<CR>";
      options.desc = "Clear search highlights";
    }

    # Diagnostics & formatting
    {
      mode = "n";
      key = "<leader>q";
      action = "<cmd>lua vim.diagnostic.setloclist()<CR>";
      options.desc = "Open diagnostic [Q]uickfix list";
    }
    {
      mode = ["n" "v"];
      key = "<leader>f";
      action = "<cmd>lua require('conform').format({ async = true })<CR>";
      options.desc = "[F]ormat buffer";
    }

    # Exit terminal mode
    {
      mode = "t";
      key = "<Esc><Esc>";
      action = "<C-\\><C-n>";
      options.desc = "Exit terminal mode";
    }

    # Split window navigation
    {
      mode = "n";
      key = "<C-h>";
      action = "<C-w><C-h>";
      options.desc = "Move focus to the left window";
    }
    {
      mode = "n";
      key = "<C-l>";
      action = "<C-w><C-l>";
      options.desc = "Move focus to the right window";
    }
    {
      mode = "n";
      key = "<C-j>";
      action = "<C-w><C-j>";
      options.desc = "Move focus to the lower window";
    }
    {
      mode = "n";
      key = "<C-k>";
      action = "<C-w><C-k>";
      options.desc = "Move focus to the upper window";
    }

    # Telescope pickers with extra arguments
    {
      mode = "n";
      key = "<leader>/";
      action = "<cmd>Telescope current_buffer_fuzzy_find theme=dropdown winblend=10 previewer=false<CR>";
      options.desc = "[/] Fuzzily search in current buffer";
    }
    {
      mode = "n";
      key = "<leader>s/";
      action = "<cmd>Telescope live_grep grep_open_files=true<CR>";
      options.desc = "[S]earch [/] in Open Files";
    }

    # Gitsigns hunk navigation (preserve built-in diff mode ]c/[c when in vimdiff)
    {
      mode = "n";
      key = "]c";
      action.__raw = ''
        function()
          if vim.wo.diff then
            vim.cmd.normal({ "]c", bang = true })
          else
            require("gitsigns").nav_hunk("next")
          end
        end
      '';
      options.desc = "Jump to next git [c]hange (or diff hunk)";
    }
    {
      mode = "n";
      key = "[c";
      action.__raw = ''
        function()
          if vim.wo.diff then
            vim.cmd.normal({ "[c", bang = true })
          else
            require("gitsigns").nav_hunk("prev")
          end
        end
      '';
      options.desc = "Jump to previous git [c]hange (or diff hunk)";
    }
    {
      mode = "n";
      key = "<leader>hs";
      action = "<cmd>Gitsigns stage_hunk<CR>";
      options.desc = "git [s]tage hunk";
    }
    {
      mode = "v";
      key = "<leader>hs";
      action = ":Gitsigns stage_hunk<CR>";
      options.desc = "git [s]tage hunk";
    }
    {
      mode = "n";
      key = "<leader>hr";
      action = "<cmd>Gitsigns reset_hunk<CR>";
      options.desc = "git [r]eset hunk";
    }
    {
      mode = "v";
      key = "<leader>hr";
      action = ":Gitsigns reset_hunk<CR>";
      options.desc = "git [r]eset hunk";
    }
    {
      mode = "n";
      key = "<leader>hS";
      action = "<cmd>Gitsigns stage_buffer<CR>";
      options.desc = "git [S]tage buffer";
    }
    {
      mode = "n";
      key = "<leader>hR";
      action = "<cmd>Gitsigns reset_buffer<CR>";
      options.desc = "git [R]eset buffer";
    }
    {
      mode = "n";
      key = "<leader>hp";
      action = "<cmd>Gitsigns preview_hunk<CR>";
      options.desc = "git [p]review hunk";
    }
    {
      mode = "n";
      key = "<leader>hi";
      action = "<cmd>Gitsigns preview_hunk_inline<CR>";
      options.desc = "git preview hunk [i]nline";
    }
    {
      mode = "n";
      key = "<leader>hb";
      action = "<cmd>lua require('gitsigns').blame_line({ full = true })<CR>";
      options.desc = "git [b]lame line";
    }
    {
      mode = "n";
      key = "<leader>hd";
      action = "<cmd>Gitsigns diffthis<CR>";
      options.desc = "git [d]iff against index";
    }
    {
      mode = "n";
      key = "<leader>hD";
      action = "<cmd>Gitsigns diffthis ~<CR>";
      options.desc = "git [D]iff against last commit";
    }
    {
      mode = "n";
      key = "<leader>hQ";
      action = "<cmd>Gitsigns setqflist all<CR>";
      options.desc = "git hunk [Q]uickfix list (all files in repo)";
    }
    {
      mode = "n";
      key = "<leader>hq";
      action = "<cmd>Gitsigns setqflist<CR>";
      options.desc = "git hunk [q]uickfix list (all changes in this file)";
    }
    {
      mode = "n";
      key = "<leader>tb";
      action = "<cmd>Gitsigns toggle_current_line_blame<CR>";
      options.desc = "[T]oggle git show [b]lame line";
    }
    {
      mode = "n";
      key = "<leader>tw";
      action = "<cmd>Gitsigns toggle_word_diff<CR>";
      options.desc = "[T]oggle git intra-line [w]ord diff";
    }
    {
      mode = ["o" "x"];
      key = "ih";
      action = "<cmd>Gitsigns select_hunk<CR>";
      options.desc = "text object [i]nside [h]unk";
    }

    # Oil file explorer
    {
      mode = "n";
      key = "-";
      action = "<cmd>Oil<CR>";
      options.desc = "Open parent directory (Oil)";
    }

    # Trouble diagnostics, TODOs, and quickfix panel
    {
      mode = "n";
      key = "<leader>xx";
      action = "<cmd>Trouble diagnostics toggle<CR>";
      options.desc = "Workspace Diagnostics (Trouble)";
    }
    {
      mode = "n";
      key = "<leader>xX";
      action = "<cmd>Trouble diagnostics toggle filter.buf=0<CR>";
      options.desc = "Buffer Diagnostics (Trouble)";
    }
    {
      mode = "n";
      key = "<leader>xt";
      action = "<cmd>Trouble todo toggle<CR>";
      options.desc = "Todo Comments (Trouble)";
    }
    {
      mode = "n";
      key = "<leader>xq";
      action = "<cmd>Trouble qflist toggle<CR>";
      options.desc = "Quickfix List (Trouble)";
    }
  ];
}
