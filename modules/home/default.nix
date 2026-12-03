{...}: {
  home = {
    username = "ahsan";
    homeDirectory = "/home/ahsan";
    stateVersion = "26.11";
    extraOutputsToInstall = [
      "doc"
      "info"
      "devdoc"
    ];

    # Set default editor and other environment variables
    sessionVariables = {
      BROWSER = "brave";
      TERMINAL = "kitty";
      EDITOR = "emacsclient -t -a 'emacs'";
      VISUAL = "emacsclient -c -a 'emacs'";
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
      "$HOME/.opencode/bin"
      "$HOME/.bin"
      "$HOME/.local/share/flatpak/exports/bin"
    ];
  };

  imports = [
    ./asdf
    ./antigravity
    ./atuin
    ./bat
    ./btop
    ./cliphist
    ./cava
    ./direnv
    ./dev
    #./doom
    ./emacs
    ./eza
    ./fastfetch
    ./fd-find
    ./fzf
    ./git
    ./hypr
    ./imv
    ./keyring
    ./kitty
    ./lazygit
    ./llm-agents
    ./mpv
    ./noctalia
    ./nvim
    ./pay-respects
    ./pixi
    ./pkgs
    ./polkit
    ./python
    ./rclone
    ./ripgrep
    ./starship
    ./scripts
    ./schizofox
    ./swappy
    ./texlive
    ./tldr
    ./tmux
    ./topgrade
    ./udiskie
    ./uv
    ./xdg
    ./yazi
    ./zathura
    ./zen-browser
    ./zoom
    ./zsh
    ./zoxide
  ];

  # Let Home Manager install and manage itself.
  programs.home-manager.enable = true;
}
