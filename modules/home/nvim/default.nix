# Home Manager entry point for Nixvim modeled from scratch on LazyVim v16.1.0.
# Submodules are loaded via `programs.nixvim.imports` so every file stays scoped
# inside `programs.nixvim` with direct access to `lib.nixvim` and Stylix's Base16 palette.
{
  inputs,
  pkgs,
  ...
}: {
  imports = [inputs.nixvim.homeModules.nixvim];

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

    # Core CLI tools expected by LazyVim (Snacks picker/lazygit/image, Grug-Far, Treesitter).
    # Wayland clipboard (`wl-clipboard`) is provided automatically by Nixvim's `waylandSupport`.
    extraPackages = with pkgs; [
      fd
      git
      lazygit
      ripgrep
      tree-sitter
    ];

    imports = [
      ./options.nix
      ./autocmds.nix
      ./keymaps.nix
      ./ui.nix
      ./editor.nix
      ./coding.nix
      ./lsp.nix
      ./lang.nix
      ./dap-test.nix
    ];
  };
}
