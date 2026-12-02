{...}: {
  programs.topgrade = {
    enable = true;
    settings = {
      misc = {
        no_self_update = true;
        cleanup = true;
        display_time = true;
        disable = [
          "system"
          "nix"
          "home_manager"
          "antigravity"
          "antigravity_cli"
          "antigravity_ide"
          "opencode"
          "skills"
          "emacs"
          "vim"
          "yazi"
          "tmux"
          "hyprpm"
          "tlmgr"
        ];
      };
      containers.runtime = "podman";
    };
  };
}
