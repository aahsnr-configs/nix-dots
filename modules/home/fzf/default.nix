{pkgs, ...}: {
  programs.fzf = {
    enable = true;
    enableZshIntegration = true;
    defaultCommand = "${pkgs.fd}/bin/fd --type f --hidden --no-ignore --follow --exclude .git";
    defaultOptions = [
      "--layout=reverse"
      "--exact"
      "--border=rounded"
      "--margin=5%"
      "--height=85%"
      "--info=inline"
      "--preview-window=right:50%:wrap"
      "--color=bg+:#313244,bg:#1E1E2E,spinner:#F5E0DC,hl:#F38BA8"
      "--color=fg:#CDD6F4,header:#F38BA8,info:#CBA6F7,pointer:#F5E0DC"
      "--color=marker:#B4BEFE,fg+:#CDD6F4,prompt:#CBA6F7,hl+:#F38BA8"
      "--color=selected-bg:#45475A"
      "--color=border:#6C7086,label:#CDD6F4"
    ];
    fileWidget = {
      command = "${pkgs.fd}/bin/fd --type f --hidden --no-ignore --follow --exclude .git";
      options = [
        "--preview 'bat --color=always --style=numbers --line-range :500 {} 2>/dev/null || cat {}'"
        "--bind 'ctrl-/:toggle-preview'"
        "--bind 'ctrl-y:execute-silent(echo -n {+} | xclip -selection clipboard)'"
      ];
    };
    changeDirWidget = {
      command = "${pkgs.fd}/bin/fd --type d --hidden --no-ignore --follow --exclude .git";
      options = [
        "--preview 'eza --tree --level=2 --color=always --icons {} 2>/dev/null || ls -l {}'"
        "--bind 'ctrl-/:toggle-preview'"
      ];
    };
    historyWidget = {
      command = "";
      options = [
        "--preview 'echo {}'"
        "--preview-window up:3:hidden:wrap"
        "--bind 'ctrl-/:toggle-preview'"
        "--bind 'ctrl-y:execute-silent(echo -n {2..} | xclip -selection clipboard)+abort'"
        "--color header:italic"
        "--header 'Press CTRL-Y to copy command into clipboard'"
      ];
    };
  };
}
