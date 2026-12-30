# LazyVim v16.1.0 core Neovim options, globals, clipboard, diagnostics, and performance.
{lib, ...}: {
  globals = {
    mapleader = " ";
    maplocalleader = "\\";
    have_nerd_font = true;
    autoformat = true;
    markdown_recommended_style = 0;
  };

  opts = {
    autowrite = true;
    completeopt = "menu,menuone,noselect";
    conceallevel = 2;
    confirm = true;
    cursorline = true;
    expandtab = true;
    fillchars = {
      foldopen = "";
      foldclose = "";
      fold = " ";
      foldsep = " ";
      diff = "╱";
      eob = " ";
    };
    foldlevel = 99;
    foldlevelstart = 99;
    formatoptions = "jcroqlnt";
    grepformat = "%f:%l:%c:%m";
    grepprg = "rg --vimgrep";
    ignorecase = true;
    inccommand = "nosplit";
    jumpoptions = "view";
    laststatus = 3;
    linebreak = true;
    list = true;
    listchars = {
      tab = "» ";
      trail = "·";
      nbsp = "␣";
    };
    mouse = "a";
    number = true;
    pumblend = 10;
    pumheight = 10;
    relativenumber = true;
    ruler = false;
    scrolloff = 4;
    sessionoptions = [
      "buffers"
      "curdir"
      "tabpages"
      "winsize"
      "help"
      "globals"
      "skiprtp"
      "folds"
    ];
    shiftround = true;
    shiftwidth = 2;
    showmode = false;
    sidescrolloff = 8;
    signcolumn = "yes";
    smartcase = true;
    smartindent = true;
    smoothscroll = true;
    spelllang = ["en"];
    splitbelow = true;
    splitkeep = "screen";
    splitright = true;
    tabstop = 2;
    termguicolors = true;
    timeoutlen = 300;
    undofile = true;
    undolevels = 10000;
    updatetime = 200;
    virtualedit = "block";
    wildmode = "longest:full,full";
    winminwidth = 5;
    wrap = false;
  };

  # Sync Neovim clipboard with the system Wayland clipboard unless inside SSH.
  clipboard.register = "unnamedplus";

  # Append LazyVim's shortmess flags without clobbering Neovim defaults.
  extraConfigLuaPre = ''
    vim.opt.shortmess:append({ W = true, I = true, c = true, C = true })
  '';

  # LazyVim diagnostic presentation (Neovim 0.11/0.12 native signs & virtual text).
  diagnostic.settings = {
    underline = true;
    update_in_insert = false;
    severity_sort = true;
    float = {
      border = "rounded";
      source = "if_many";
    };
    virtual_text = {
      spacing = 4;
      source = "if_many";
      prefix = "●";
    };
    signs = {
      text = lib.nixvim.mkRaw ''
        {
          [vim.diagnostic.severity.ERROR] = " ",
          [vim.diagnostic.severity.WARN] = " ",
          [vim.diagnostic.severity.HINT] = " ",
          [vim.diagnostic.severity.INFO] = " ",
        }
      '';
    };
  };

  # Pre-compile generated init.lua and config files to LuaJIT bytecode at build time.
  performance.byteCompileLua.enable = true;
}
