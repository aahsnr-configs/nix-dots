# Home Manager entry point for Nixvim.
# Submodules are loaded via `programs.nixvim.imports` so they stay scoped
# inside `programs.nixvim` without repeating the prefix and have access to `lib.nixvim`.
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

    # Core CLI tools expected by Telescope and Kickstart workflows.
    # Wayland clipboard (`wl-clipboard`) is provided automatically by Nixvim's `waylandSupport`.
    extraPackages = with pkgs; [
      fd
      git
      ripgrep
    ];

    # Extension point: add new submodule files here as your config grows.
    imports = [
      ./options.nix
      ./keymaps.nix
      ./lsp.nix
      ./markdown.nix
      ./nvchad-ui.nix
      ./plugins.nix
      ./qol.nix
      ./statusline.nix
    ];
  };
}
