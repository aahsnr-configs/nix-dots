# Home Manager entry point for Nixvim rewritten from scratch on NvChad v2.5 + UI v3.0 + Base46 v3.0.
# Submodules are loaded via `programs.nixvim.imports` so every file stays scoped inside
# `programs.nixvim` with direct access to `lib.nixvim`, while Stylix's `mini.base16` target
# is disabled so `base46` owns all highlights using the active Stylix Base24 palette.
{
  config,
  inputs,
  osConfig ? null,
  pkgs,
  ...
}: let
  stylixColors = config.lib.stylix.colors.withHashtag;
  stylixPolarity = config.stylix.polarity or "dark";
  hostName =
    if osConfig != null && (osConfig.networking.hostName or "") != ""
    then osConfig.networking.hostName
    else "aevora";
  flakePath = "${config.home.homeDirectory}/Git/configs/nix-dots";
in {
  imports = [inputs.nixvim.homeModules.nixvim];

  stylix.targets.nixvim.enable = false;

  programs.nixvim = {
    enable = true;
    # Reuse the system/Home Manager pkgs set instead of evaluating a second nixpkgs instance.
    nixpkgs.useGlobalPackages = true;

    # Keep Emacs as default EDITOR (configured via services.emacs.defaultEditor),
    # while aliasing vi/vim/vimdiff to this Nixvim build.
    defaultEditor = false;
    viAlias = true;
    vimAlias = true;
    vimdiffAlias = true;

    # Core CLI tools expected by NvChad & IDE plugins (Telescope, Grug-Far, LazyGit, Treesitter).
    # Wayland clipboard (`wl-clipboard`) is provided automatically by Nixvim's `waylandSupport`.
    extraPackages = with pkgs; [
      alejandra
      ast-grep
      bats
      bibtex-tidy
      deadnix
      fd
      git
      lazygit
      manix
      pandoc
      ripgrep
      shellcheck
      shfmt
      statix
      tex-fmt
      tree-sitter
    ];

    imports = [
      (import ./nvchad.nix {inherit stylixColors stylixPolarity;})
      ./options.nix
      ./autocmds.nix
      ./mappings.nix
      ./plugins.nix
      (import ./lsp.nix {inherit flakePath hostName;})
      ./lang.nix
      ./latex.nix
      ./writing.nix
      ./dap-test.nix
      ./ide.nix
      ./git.nix
      ./qol.nix
    ];
  };
}
