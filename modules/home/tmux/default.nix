# Tmux terminal multiplexer configuration.
# Plain-English summary:
# - Uses Ctrl-a as the prefix key (press Ctrl-a twice to send a literal Ctrl-a to apps).
# - Enables mouse support, vi copy-mode keys, zero Escape lag, and true-color passthrough.
{
  lib,
  pkgs,
  ...
}: {
  programs.tmux = {
    enable = true;
    prefix = "C-a";
    newSession = true;
    terminal = "tmux-256color";
    baseIndex = 1;
    shell = lib.getExe pkgs.zsh;
    keyMode = "vi";
    mouse = true;
    focusEvents = true;
    aggressiveResize = true;
    clock24 = false;
    escapeTime = 0;
    historyLimit = 2000;
    extraConfig = ''
      # Press prefix (Ctrl-a) twice to send Ctrl-a through to the inner program.
      bind -N "Send the prefix key through to the application" C-a send-prefix

      set -ga terminal-overrides ",*256col*:Tc"
      set -ga terminal-overrides ",xterm-ghostty:Tc"
    '';
  };
}
