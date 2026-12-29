# Zsh interactive shell configuration (vi-mode, fzf-tab completion, history search, helper functions).
# Plain-English summary:
# - Uses vi insert mode (`jk` returns to normal mode with 200ms KEYTIMEOUT) and fzf-powered Tab previews.
# - Keeps 50,000 deduplicated shared history lines under ~/.local/state/zsh/history.
# - Auto-exports GEMINI_API_KEY in interactive shells when `/run/agenix/gemini-api-key` is readable.
{
  config,
  lib,
  osConfig ? null,
  pkgs,
  ...
}: let
  isAevora = osConfig != null && (osConfig.networking.hostName or "") == "aevora";
in {
  programs.zsh = {
    enable = true;
    enableCompletion = true;
    dotDir = "${config.xdg.configHome}/zsh";
    defaultKeymap = "viins";
    history = {
      path = "${config.xdg.stateHome}/zsh/history";
      size = 50000;
      save = 50000;
      append = true;
      extended = true;
      expireDuplicatesFirst = true;
      findNoDups = true;
      ignoreAllDups = true;
      ignoreDups = true;
      ignoreSpace = true;
      saveNoDups = true;
      share = true;
    };
    setOptions = [
      "AUTO_CD"
      "AUTO_PUSHD"
      "PUSHD_IGNORE_DUPS"
      "PUSHD_SILENT"
      # Keep EXTENDED_GLOB off so `#` in Nix flake refs (e.g. `nix-dots#aevora`, `.#foo`)
      # and `^` in Git refs (`HEAD^`) are not treated as glob operators.
      "NOMATCH"
      "NOTIFY"
      "PROMPT_SUBST"
      "INTERACTIVE_COMMENTS"
      "GLOB_DOTS"
      "HIST_REDUCE_BLANKS"
      "HIST_VERIFY"
      "COMPLETE_IN_WORD"
      "ALWAYS_TO_END"
      "AUTO_MENU"
      "AUTO_LIST"
      "AUTO_PARAM_SLASH"
      "LIST_PACKED"
      "NO_BEEP"
      "NO_COMPLETE_ALIASES"
      "NO_MENU_COMPLETE"
      "NO_FLOW_CONTROL"
      "NO_HUP"
      "NO_CHECK_JOBS"
    ];
    autosuggestion = {
      enable = true;
      strategy = ["history"];
      highlight = "fg=8";
    };
    fastSyntaxHighlighting.enable = true;
    historySubstringSearch = {
      enable = true;
      searchUpKey = [];
      searchDownKey = "^[[B";
    };
    plugins = [
      {
        name = "zsh-autopair";
        src = pkgs.zsh-autopair;
        file = "share/zsh/zsh-autopair/autopair.zsh";
      }
      {
        name = "fzf-tab";
        src = pkgs.zsh-fzf-tab;
        file = "share/fzf-tab/fzf-tab.plugin.zsh";
      }
    ];
    sessionVariables = {
      XDG_BIN_HOME = "${config.home.homeDirectory}/.local/bin";
      BACKUP_DIR = "${config.home.homeDirectory}/backup";
      PAGER = "less";
      BAT_PAGER = "less -R -F -K";
      MANPAGER = "nvim +Man!";
      _ZO_EXCLUDE_DIRS = "${config.home.homeDirectory}:${config.home.homeDirectory}/private/*:/tmp/*:*/.git/*";
      _ZO_ECHO = 1;
      npm_config_prefix = "${config.home.homeDirectory}/.local";
      PNPM_HOME = "${config.home.homeDirectory}/.local/share/pnpm";
      DISABLE_AUTO_TITLE = "true";
      ZSH_DISABLE_COMPFIX = "true";
      ZSH_AUTOSUGGEST_BUFFER_MAX_SIZE = 20;
      ZSH_AUTOSUGGEST_USE_ASYNC = 1;
      ZSH_AUTOSUGGEST_MANUAL_REBIND = 1;
    };
    shellAliases =
      {
        su = "command su --shell=${lib.getExe pkgs.zsh}";
        suse = "podman run --rm -it suse-checker";
        gc = "git clone";
        ga = "git add";
        gp = "git push";
        clone-doom = "git clone --recurse-submodules git@github.com:aahsnr-configs/doom.git ~/.config/doom";
        aic = "aicommits";
        upgrade = "topgrade";
        tuimacs = "emacsclient -t -a 'emacs'";
        cat = "bat --paging=never";
        du = "dust";
        gg = "lazygit";
        vi = "nvim";
        box-stop = "distrobox-stop --all --yes";
        box-rm = "distrobox-rm --all --force";
        clr = "clear";
        gearlever = "flatpak run it.mijorus.gearlever";
        history = "fc -li 1";
      }
      // lib.optionalAttrs isAevora {
        nrs = "nixos-rebuild switch --sudo --flake ~/nix-dots#aevora";
      };
    initContent = lib.mkMerge [
      (lib.mkOrder 850 "AUTOPAIR_INHIBIT_INIT=1")
      (lib.mkOrder 1000 ''
        autoload -Uz bashcompinit && bashcompinit
        zmodload zsh/complist
        mkdir -p "''${XDG_CACHE_HOME:-$HOME/.cache}/zsh/zcompcache"

        zstyle ':completion:*' matcher-list 'm:{a-zA-Z}={A-Za-z}'
        zstyle ':completion:*' list-colors "''${(s.:.)LS_COLORS}"
        zstyle ':completion:*' rehash true
        zstyle ':completion:*' accept-exact '*(N)'
        zstyle ':completion:*' use-cache on
        zstyle ':completion:*' cache-path "''${XDG_CACHE_HOME:-$HOME/.cache}/zsh/zcompcache"
        zstyle ':completion:*' squeeze-slashes true
        zstyle ':completion:*' file-sort modification
        zstyle ':completion:*' list-prompt '%SAt %p: Hit TAB for more, or the character to insert%s'
        zstyle ':completion:*' select-prompt '%SScrolling active: current selection at %p%s'
        zstyle ':completion:*' group-name ""
        zstyle ':completion:*:descriptions' format '[%d]'
        zstyle ':completion:*:messages' format ' %F{purple} -- %d --%f'
        zstyle ':completion:*:warnings' format ' %F{red}-- no matches found --%f'
        zstyle ':completion:*:corrections' format ' %F{green}-- %d (errors: %e) --%f'
        zstyle ':completion:*:*:kill:*:processes' list-colors '=(#b) #([0-9]#) ([0-9a-z-]#)*=01;34=0=01'
        zstyle ':completion:*:*:*:*:processes' command "ps -u $USER -o pid,user,comm -w -w"
        zstyle ':completion:*:*:vim:*:*files' ignored-patterns '*~' '*.o' '*.pyc'
        zstyle ':completion:*:*:nvim:*:*files' ignored-patterns '*~' '*.o' '*.pyc'
        zstyle ':completion:*:git-checkout:*' sort false
        zstyle ':completion:*' menu no
        zstyle ':fzf-tab:complete:cd:*' fzf-preview 'eza -1 --color=always --icons $realpath 2>/dev/null || ls -1 --color=always $realpath'
        zstyle ':fzf-tab:complete:*:*' fzf-preview 'if [[ -f $realpath ]]; then bat --color=always --style=numbers --line-range :500 $realpath 2>/dev/null; elif [[ -d $realpath ]]; then eza --tree --level=2 --color=always --icons $realpath 2>/dev/null || ls -1 --color=always $realpath; fi'
        zstyle ':fzf-tab:*' use-fzf-default-opts yes
        zstyle ':fzf-tab:*' switch-group ',' '.'

        bindkey -v
        # 200ms key timeout so pressing "jk" quickly enters vi normal mode cleanly.
        KEYTIMEOUT=20

        zle-keymap-select() {
          if [[ $KEYMAP == vicmd || $1 == block ]]; then
            printf '\e[1 q'
          elif [[ $KEYMAP == main || $KEYMAP == viins || -z $KEYMAP || $1 == beam ]]; then
            printf '\e[5 q'
          fi
        }
        zle -N zle-keymap-select
        zle-line-init() { printf '\e[5 q' }
        zle -N zle-line-init
        zle-line-finish() { printf '\e[1 q' }
        zle -N zle-line-finish

        bindkey -M menuselect h vi-backward-char
        bindkey -M menuselect k vi-up-line-or-history
        bindkey -M menuselect l vi-forward-char
        bindkey -M menuselect j vi-down-line-or-history
        bindkey -M menuselect '^M' .accept-line
        bindkey -v '^?' backward-delete-char
        bindkey -v '^H' backward-delete-char
        bindkey -v '^[[3~' delete-char
        bindkey -v '^[[P' delete-char
        bindkey '^[[1;5C' forward-word
        bindkey '^[[1;5D' backward-word
        bindkey '^[[1;3C' forward-word
        bindkey '^[[1;3D' backward-word
        bindkey '^[[H' beginning-of-line
        bindkey '^[[F' end-of-line
        bindkey '^A' beginning-of-line
        bindkey '^E' end-of-line
        bindkey '^S' history-incremental-search-forward
        bindkey -M vicmd '/' history-incremental-search-backward
        bindkey -M vicmd '?' history-incremental-search-forward
        bindkey -M viins 'jk' vi-cmd-mode
        autoload -Uz edit-command-line
        zle -N edit-command-line
        bindkey -M vicmd v edit-command-line
        bindkey '^X^E' edit-command-line
        bindkey -M vicmd u undo
        bindkey -M vicmd '^R' redo
        bindkey '^U' backward-kill-line
        bindkey '^K' kill-line
        bindkey '^W' backward-kill-word
        bindkey '^Y' yank

        autopair-init
        bindkey '^ ' autosuggest-accept
        bindkey '^[[C' forward-char

        sudo-command-line() {
          [[ -z $BUFFER ]] && LBUFFER="$(fc -ln -1)"
          if [[ $BUFFER == sudo\ * ]]; then
            BUFFER="''${BUFFER#sudo }"
            (( CURSOR = CURSOR > 5 ? CURSOR - 5 : 0 ))
          else
            BUFFER="sudo $BUFFER"
            (( CURSOR += 5 ))
          fi
        }
        zle -N sudo-command-line
        bindkey '\e\e' sudo-command-line
        bindkey -M vicmd '\e\e' sudo-command-line
        bindkey -M viins '\e\e' sudo-command-line

        extract() {
          if [[ -z $1 ]]; then
            print -u2 'Usage: extract <archive>'
            return 1
          fi
          if [[ ! -f $1 ]]; then
            print -u2 -- "$1: file does not exist"
            return 1
          fi
          case $1 in
            *.tar.bz2|*.tbz2) tar xvjf "$1" ;;
            *.tar.gz|*.tgz) tar xvzf "$1" ;;
            *.tar.xz) tar xvJf "$1" ;;
            *.tar) tar xvf "$1" ;;
            *.lzma) unlzma "$1" ;;
            *.bz2) bunzip2 "$1" ;;
            *.rar|*.7z) 7z x "$1" ;;
            *.gz) gunzip "$1" ;;
            *.zip) unzip "$1" ;;
            *.Z) uncompress "$1" ;;
            *.xz) unxz "$1" ;;
            *.exe) cabextract "$1" ;;
            *) print -u2 -- "extract: unknown archive format: $1"; return 2 ;;
          esac
        }
        mkcd() { mkdir -p -- "$@" && cd -- "''${@: -1}" }
        up() {
          local limit=$1 d= i
          [[ $limit == <-> && $limit -gt 0 ]] || limit=1
          for ((i = 1; i <= limit; i++)); do d+='../'; done
          cd -- "''${d%/}"
        }
        command_not_found_handler() {
          local cmd=$1
          local -a suggestions
          suggestions=(''${(@f)"$(whence -wm "$cmd*" 2>/dev/null | head -n 5)"})
          print -u2 -- "zsh: command not found: $cmd"
          if (( ''${#suggestions} )) && [[ -n ''${suggestions[1]} ]]; then
            print -u2 'Did you mean one of these?'
            print -u2 -l -- "''${suggestions[@]}"
          fi
          return 127
        }
        export FZF_PREVIEW_COMMAND='
          if [[ -f {} ]]; then
            bat --color=always --style=numbers --line-range :500 {} 2>/dev/null || cat {}
          else
            eza --tree --level=2 --color=always --icons {} 2>/dev/null || ls -l {}
          fi'
        fcd() {
          local dir
          dir=$(find "''${1:-.}" -path '*/\.*' -prune -o -type d -print 2>/dev/null | fzf +m --header='Select directory') && cd -- "$dir"
        }
        fvim() {
          local file
          file=$(fzf --preview="$FZF_PREVIEW_COMMAND" --header='Select file to edit')
          [[ -n $file ]] && ''${=EDITOR:-nvim} "$file"
        }
        fh() {
          local command
          command=$(fc -l 1 | fzf +s --tac | sed -E 's/ *[0-9]*\*? *//')
          [[ -n $command ]] && print -z -- "$command"
        }
        urlencode() {
          python3 -c 'import sys, urllib.parse; print(urllib.parse.quote(sys.argv[1]))' "$1"
        }
        urldecode() {
          python3 -c 'import sys, urllib.parse; print(urllib.parse.unquote_plus(sys.argv[1]))' "$1"
        }

        export LESS_TERMCAP_mb=$'\e[1;32m'
        export LESS_TERMCAP_md=$'\e[1;34m'
        export LESS_TERMCAP_me=$'\e[0m'
        export LESS_TERMCAP_so=$'\e[01;47;34m'
        export LESS_TERMCAP_se=$'\e[0m'
        export LESS_TERMCAP_us=$'\e[1;4;31m'
        export LESS_TERMCAP_ue=$'\e[0m'
        export GROFF_NO_SGR=1
        export LESS='-R -i -M -F -X'
        export CLICOLOR=1
        export LSCOLORS=ExGxBxDxCxEgEdxbxgxcxd
        autoload -Uz url-quote-magic add-zsh-hook zmv
        zle -N self-insert url-quote-magic
        [[ -x $(command -v dircolors 2>/dev/null) ]] && eval "$(dircolors -b)"

        if (( $+commands[zoxide] )); then
          alias zz=zi
        fi
        [[ -s "$HOME/.bun/_bun" ]] && source "$HOME/.bun/_bun"
        if (( $+commands[gpgconf] )); then
          export GPG_TTY="$(tty 2>/dev/null)"
        fi
        if [[ -r /run/agenix/gemini-api-key ]]; then
          export GEMINI_API_KEY="$(< /run/agenix/gemini-api-key)"
        fi
        if [[ ''${INSIDE_EMACS%%,*} == ghostel ]]; then
          e() { ghostel_cmd find-file-other-window "$@"; }
          dow() { ghostel_cmd dired-other-window "''${1:-$PWD}"; }
          gst() { ghostel_cmd magit-status-setup-buffer "''${1:-$PWD}"; }
        fi
      '')
      (lib.mkOrder 1260 ''
        HISTORY_SUBSTRING_SEARCH_ENSURE_UNIQUE=1
        HISTORY_SUBSTRING_SEARCH_HIGHLIGHT_FOUND='bg=green,fg=black'
        HISTORY_SUBSTRING_SEARCH_HIGHLIGHT_NOT_FOUND='bg=red,fg=white'
        bindkey -M vicmd k history-substring-search-up
        bindkey -M vicmd j history-substring-search-down
      '')
      (lib.mkOrder 1300 ''
        FAST_HIGHLIGHT_STYLES[''${FAST_THEME_NAME}path]='fg=cyan'
        FAST_HIGHLIGHT_STYLES[''${FAST_THEME_NAME}command]='fg=green'
        FAST_HIGHLIGHT_STYLES[''${FAST_THEME_NAME}alias]='fg=green'
        FAST_HIGHLIGHT_STYLES[''${FAST_THEME_NAME}function]='fg=green'
      '')
    ];
  };

  home.packages = with pkgs; [
    cabextract
    dust
    p7zip
    zsh-completions
  ];
}
