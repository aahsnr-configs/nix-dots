# Core developer CLI tools, Nix formatters/linters, and LSP servers (shared across Emacs, Nixvim, Zsh).
{pkgs, ...}: {
  home.packages = with pkgs; [
    alejandra
    deadnix
    delta
    nil
    nixfmt
    nixpkgs-fmt
    nodejs_24
    lua5_1
    luarocks
    statix
    marksman
    pandoc
    gnuplot
    hunspell
    hunspellDicts.en_US
    cachix
    rust-analyzer
    typescript
    gopls
    ty
  ];
}
