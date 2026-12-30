# Exact port of upstream `NvChad/NvChad` (`v2.5`) `lua/nvchad/options.lua`.
# Omits Mason `PATH` mutation because all LSPs/formatters/linters are Nix-managed.
{...}: {
  globals = {
    mapleader = " ";
    maplocalleader = " ";

    # Disable unused default providers.
    loaded_node_provider = 0;
    loaded_python3_provider = 0;
    loaded_perl_provider = 0;
    loaded_ruby_provider = 0;
  };

  opts = {
    laststatus = 3;
    showmode = false;
    splitkeep = "screen";

    clipboard = "unnamedplus";
    cursorline = true;
    cursorlineopt = "number";

    # Indenting
    expandtab = true;
    shiftwidth = 2;
    smartindent = true;
    tabstop = 2;
    softtabstop = 2;

    fillchars = {
      eob = " ";
    };
    ignorecase = true;
    smartcase = true;
    mouse = "a";

    # Numbers
    number = true;
    numberwidth = 2;
    ruler = false;

    signcolumn = "yes";
    splitbelow = true;
    splitright = true;
    timeoutlen = 400;
    undofile = true;

    # Interval for writing swap file to disk, also used by gitsigns.
    updatetime = 250;

    termguicolors = true;
  };

  extraConfigLua = ''
    vim.opt.shortmess:append("sI")
    vim.opt.whichwrap:append("<>[]hl")
  '';
}
