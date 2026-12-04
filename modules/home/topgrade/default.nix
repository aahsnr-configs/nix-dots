# Topgrade updater for non-Nix tools (Flatpak, containers, language caches).
# Plain-English summary:
# - Explicitly disables steps managed declaratively by NixOS/Home Manager so Topgrade
#   never tries to overwrite read-only /nix/store tools or duplicate fwupd/freshclam timers.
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
          "atuin"
          "asdf"
          "pixi"
          "uv"
          "vscodium"
          "claude_code"
          "codex"
          "tldr"
          "clam_av_db"
          "firmware"
        ];
      };
      containers.runtime = "podman";
    };
  };
}
