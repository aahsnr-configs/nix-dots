{
  lib,
  pkgs,
  ...
}: {
  programs.tmux = {
    enable = true;
    terminal = "tmux-256color";
    baseIndex = 1;
    shell = lib.getExe pkgs.zsh;
    keyMode = "vi";
    mouse = true;
    focusEvents = false;
    aggressiveResize = true;
    clock24 = false;
    escapeTime = 0;
    historyLimit = 2000;
    extraConfig = ''
      new-session
      unbind C-b
      set -g prefix C-a
      bind -n -N "Send the prefix key through to the application" \
        C-a send-prefix

      set -ga terminal-overrides ",*256col*:Tc"
      set -ga terminal-overrides ",xterm-ghostty:Tc"
    '';
  };
}
