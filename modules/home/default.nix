{...}: {
  home = {
    username = "ahsan";
    homeDirectory = "/home/ahsan";
    stateVersion = "27.05";
    extraOutputsToInstall = [
      "doc"
      "info"
      "devdoc"
    ];

    # Session-wide environment variables (EDITOR is managed cleanly by services.emacs.defaultEditor).
    sessionVariables = {
      BROWSER = "brave";
      TERMINAL = "kitty";
      DOCKER_HOST = "unix://$XDG_RUNTIME_DIR/podman/podman.sock";
    };

    # Consolidate PATH from export.zsh
    sessionPath = [
      "$HOME/bin"
      "$HOME/.cargo/bin"
      "$HOME/go/bin"
      "$HOME/.bun/bin"
      "$HOME/.cache/.bun/bin"
      "$HOME/.local/bin"
      "$HOME/.config/emacs/bin"
      "$HOME/.npm-global/bin"
      "$HOME/.local/share/pnpm/bin"
      "$HOME/.bin"
      "$HOME/.local/share/flatpak/exports/bin"
    ];
  };

  imports = [
    ./apparmor
    ./asdf
    ./antigravity
    ./atuin
    ./bat
    ./btop
    ./bwrap
    #./cliphist # Noctalia shell natively handles Wayland clipboard history
    ./cava
    ./direnv
    ./dev
    #./doom
    ./emacs
    ./eza
    ./fastfetch
    ./fd-find
    ./fzf
    ./gaming
    ./ghostty
    ./git
    ./herdr
    ./hypr
    ./imv
    ./keyring
    ./kilocode
    ./kitty
    ./lazygit
    ./llm-agents
    ./mcp
    ./mpv
    ./network-manager-applet
    ./nixpak
    ./noctalia
    ./nvim
    ./pay-respects
    ./pixi
    ./pkgs
    #./polkit # Noctalia shell provides the Polkit authentication agent
    ./pymol
    ./python
    ./rclone
    ./ripgrep
    ./starship
    ./scripts
    ./schizofox
    ./skills
    ./swappy
    ./texlive
    ./tldr
    ./tmux
    ./topgrade
    ./udiskie
    ./uv
    ./vscode
    ./xdg
    ./yazi
    ./zathura
    ./zen-browser
    ./zsh
    ./zoxide
  ];

  # Disable unused River Classic target so Stylix does not configure
  # `wayland.windowManager.river-classic.settings` when `stylix.autoEnable = true`.
  stylix.targets.river-classic.enable = false;

  # Let Home Manager install and manage itself.
  programs.home-manager.enable = true;
}
