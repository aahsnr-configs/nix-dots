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
    plugins = [
      {
        plugin = pkgs.tmuxPlugins.catppuccin;
        extraConfig = ''
          set -g @catppuccin_flavor 'macchiato'
          set -g @catppuccin_status_modules_right "application session user host date_time"
          set -ga terminal-overrides ",*256col*:Tc"
        '';
      }
    ];
    extraConfig = ''
      new-session
      unbind C-b
      set -g prefix C-a
      bind -n -N "Send the prefix key through to the application" \
        C-a send-prefix

      # Add to your OS-level ~/.tmux.conf
      set -ga terminal-overrides ",xterm-ghostty:Tc"

      # Noctalia theme
      set -gq @noctalia_surface "#141315"
      set -gq @noctalia_on_surface "#e5e1e4"
      set -gq @noctalia_surface_container_low "#1c1b1d"
      set -gq @noctalia_surface_container "#201f21"
      set -gq @noctalia_surface_container_high "#2a2a2c"
      set -gq @noctalia_surface_container_highest "#353436"
      set -gq @noctalia_on_surface_variant "#c9c5ce"
      set -gq @noctalia_outline "#928f97"
      set -gq @noctalia_outline_variant "#47464d"
      set -gq @noctalia_primary "#c7c3e3"
      set -gq @noctalia_on_primary "#2f2e47"
      set -gq @noctalia_primary_container "#3a3852"
      set -gq @noctalia_on_primary_container "#a5a2c1"
      set -gq @noctalia_secondary_container "#474551"
      set -gq @noctalia_on_secondary_container "#b7b3c1"
      set -gq @noctalia_tertiary_container "#4f3243"
      set -gq @noctalia_on_tertiary_container "#c19aaf"
      set -gq @noctalia_error_container "#93000a"
      set -gq @noctalia_on_error_container "#ffdad6"

      set -gqF status-style "bg=#{@noctalia_surface_container_low},fg=#{@noctalia_on_surface}"
      if-shell -F '#{==:#{@noctalia_inactive_tabs_use_background},off}' \
        'set -gqF window-status-style "fg=#{@noctalia_on_surface_variant}"' \
        'set -gqF window-status-style "bg=#{@noctalia_surface_container},fg=#{@noctalia_on_surface_variant}"'
      set -gqF window-status-current-style "bg=#{@noctalia_surface_container_highest},fg=#{@noctalia_on_surface},bold"
      set -gqF window-status-last-style "fg=#{@noctalia_on_surface},bold"
      set -gqF window-status-activity-style "bg=#{@noctalia_tertiary_container},fg=#{@noctalia_on_tertiary_container}"
      set -gqF window-status-bell-style "bg=#{@noctalia_error_container},fg=#{@noctalia_on_error_container},bold"
      set -gqF pane-border-style "fg=#{@noctalia_outline_variant}"
      set -gqF pane-active-border-style "##{?synchronize-panes,fg=#{@noctalia_error_container},fg=#{@noctalia_primary}}"
      set -gqF mode-style "bg=#{@noctalia_secondary_container},fg=#{@noctalia_on_secondary_container},bold"
      set -gqF message-style "bg=#{@noctalia_primary_container},fg=#{@noctalia_on_primary_container}"
      set -gqF message-command-style "bg=#{@noctalia_primary_container},fg=#{@noctalia_on_primary_container}"
      set -gqF popup-style "bg=#{@noctalia_surface},fg=#{@noctalia_on_surface}"
      set -gqF popup-border-style "fg=#{@noctalia_outline}"
      set -gqF menu-style "bg=#{@noctalia_surface_container_high},fg=#{@noctalia_on_surface}"
      set -gqF menu-selected-style "bg=#{@noctalia_primary},fg=#{@noctalia_on_primary},bold"
      set -gqF menu-border-style "fg=#{@noctalia_outline}"
      set -gqF copy-mode-match-style "bg=#{@noctalia_tertiary_container},fg=#{@noctalia_on_tertiary_container}"
      set -gqF copy-mode-current-match-style "bg=#{@noctalia_primary_container},fg=#{@noctalia_on_primary_container},bold"
      set -gqF copy-mode-selection-style "bg=#{@noctalia_secondary_container},fg=#{@noctalia_on_secondary_container}"
      set -gqF clock-mode-colour "#{@noctalia_primary}"
    '';
  };
}
