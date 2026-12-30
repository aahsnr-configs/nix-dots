# Topgrade updater for non-Nix tools (Flatpak, Distrobox, Podman containers, user npm/gh extensions).
# Plain-English summary:
# - Targets Topgrade v18.0.0+ schema (`self_update` in `misc.disable` replaces removed `no_self_update`;
#   see https://github.com/topgrade-rs/topgrade/releases/tag/v18.0.0).
# - Explicitly disables steps managed declaratively by NixOS/Home Manager so Topgrade never tries
#   to mutate read-only `/nix/store` tools, pull predefined dotfile repos, or duplicate fwupd/freshclam timers.
{...}: {
  programs.topgrade = {
    enable = true;
    settings = {
      misc = {
        cleanup = true;
        display_time = true;
        disable = [
          # System & Nix layers (handled via flake rebuilds / weekly-update timer)
          "system"
          "nix"
          "home_manager"
          "self_update"
          "config_update"

          # Declarative AI / IDE / skills layers
          "antigravity"
          "antigravity_cli"
          "antigravity_ide"
          "skills"
          "github_cli_skills"
          "vscode"
          "claude_code"
          "claude_code_plugins"
          "codex"

          # Declarative editors, shell, CLI, and Python/TeX toolchains
          "emacs"
          "vim"
          "yazi"
          "tmux"
          "shell"
          "hyprpm"
          "tlmgr"
          "atuin"
          "asdf"
          "pixi"
          "uv"
          "pip3"
          "tldr"

          # Managed by NixOS system timers (freshclam / fwupd)
          "clam_av_db"
          "firmware"
        ];
      };
      git = {
        # Never auto-pull predefined dotfile/editor directories (~/.config/zsh, ~/.emacs.d, etc.).
        pull_predefined = false;
      };
      containers.runtime = "podman";
    };
  };
}
