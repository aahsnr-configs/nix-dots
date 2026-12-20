# Core Neovim options, globals, clipboard, diagnostics, autocommands, and startup performance.
# Translated from kickstart.nvim (commit 4f379a4) for Neovim v0.12.7.
{...}: {
  # Leader keys must be set before plugins and keymaps are loaded.
  globals = {
    mapleader = " ";
    maplocalleader = " ";
    have_nerd_font = true;
  };

  opts = {
    # Line numbers and cursor context
    number = true;
    numberwidth = 2;
    cursorline = true;
    scrolloff = 10;
    signcolumn = "yes:1";
    foldcolumn = "0";
    termguicolors = true;
    laststatus = 3;
    sessionoptions = "buffers,curdir,folds,help,tabpages,winsize,winpos,terminal,localoptions";

    # Editing & indentation
    mouse = "a";
    showmode = false;
    breakindent = true;
    undofile = true;
    confirm = true;

    # Case-insensitive search unless uppercase or \C is used
    ignorecase = true;
    smartcase = true;

    # Responsiveness
    updatetime = 250;
    timeoutlen = 300;

    # Split behavior
    splitright = true;
    splitbelow = true;

    # Whitespace display & live substitution preview
    list = true;
    listchars = {
      tab = "» ";
      trail = "·";
      nbsp = "␣";
    };
    inccommand = "split";

    # Keep Tree-sitter folds open by default when opening files (Neovim 0.12 native folding)
    foldlevel = 99;
    foldlevelstart = 99;
  };

  # Sync Neovim clipboard with the system clipboard.
  clipboard.register = "unnamedplus";

  # Native Neovim v0.12 diagnostic configuration (replaces kickstart's vim.diagnostic.config).
  diagnostic.settings = {
    update_in_insert = false;
    severity_sort = true;
    float = {
      border = "rounded";
      source = "if_many";
    };
    # Severity 2 = vim.diagnostic.severity.WARN
    underline = {
      severity = {
        min = 2;
      };
    };
    virtual_text = true;
    virtual_lines = false;
    # Automatically open diagnostic float on `[d` / `]d` jumps (Neovim 0.11+ native)
    jump = {
      float = true;
    };
  };

  # Autocommand groups and autocommands.
  autoGroups = {
    kickstart-highlight-yank = {
      clear = true;
    };
  };

  autoCmd = [
    {
      desc = "Highlight when yanking (copying) text";
      event = ["TextYankPost"];
      group = "kickstart-highlight-yank";
      command = "lua vim.hl.on_yank()";
    }
  ];

  # Pre-compile generated init.lua and config files to LuaJIT bytecode at build time.
  performance.byteCompileLua.enable = true;
}
