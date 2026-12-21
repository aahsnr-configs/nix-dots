# Declarative Herdr terminal workspace manager for AI coding agents.
# Plain-English summary:
# - Installs `herdr` from `inputs.llm-agents-nix` (includes Zsh/Bash/Fish completions,
#   agent integrations, and bundled `SKILL.md`).
# - Deploys an immutable Stylix-themed `~/.config/herdr/config.toml` (all 19 Base24
#   theme tokens, Kitty-safe power-user keybindings, modal popups, custom sidebar/tab-bar
#   chrome, worktree directory, and larger scrollback) while leaving `~/.config/herdr/`
#   writable for `herdr.sock`, logs, and session state.
# - Wires native Herdr integrations for OpenCode (v1 server hook + v2 TUI plugin +
#   idempotent `~/.config/opencode/cli.json` registration) and Kilo Code CLI
#   (`~/.config/kilo/plugin/herdr-agent-state.js`). Antigravity (`agy`) integration lives
#   in `modules/home/antigravity/plugins.nix` as an atomic Antigravity plugin.
{
  config,
  inputs,
  lib,
  pkgs,
  ...
}: let
  cfg = config.nixDots.herdr;
  system = pkgs.stdenv.hostPlatform.system;
  tomlFormat = pkgs.formats.toml {};

  hasStylix =
    (config ? lib)
    && (config.lib ? stylix)
    && (config.lib.stylix ? colors)
    && (config.lib.stylix.colors ? withHashtag);
  c =
    if hasStylix
    then config.lib.stylix.colors.withHashtag
    else {};

  mkTomlFile = name: data:
    (tomlFormat.generate name data).overrideAttrs (old: {
      passthru = (old.passthru or {}) // {inherit data;};
    });

  defaultSettings = {
    onboarding = false;

    theme =
      {
        name = "terminal";
      }
      // lib.optionalAttrs hasStylix {
        # Map all 19 Herdr 0.9.5 `[theme.custom]` tokens directly to the active Stylix
        # Base24 palette (`velvet-chrome` / `molten-dusk` / `flamingo-noir`).
        custom = {
          panel_bg = "reset";
          sidebar_bg = c.base10;
          surface_dim = c.base11;
          surface0 = c.base01;
          surface1 = c.base02;
          active_row_bg = c.base01;
          selection_bg = c.base02;
          overlay0 = c.base03;
          overlay1 = c.base04;
          text = c.base05;
          subtext0 = c.base04;
          accent = c.base0D;
          red = c.base08;
          peach = c.base09;
          yellow = c.base0A;
          green = c.base0B;
          teal = c.base0C;
          blue = c.base16;
          mauve = c.base0E;
        };
      };

    terminal = {
      default_shell = lib.getExe pkgs.zsh;
      new_cwd = "follow";
      kitty_graphics = true;
    };

    server = {
      headless_cols = 160;
      headless_rows = 50;
    };

    worktrees = {
      directory = cfg.worktreesDirectory;
    };

    update = {
      version_check = false;
      manifest_check = false;
    };

    keys =
      {
        inherit (cfg) prefix;
        move_tab_previous = "prefix+shift+left";
        move_tab_next = "prefix+shift+right";
        switch_workspace = "prefix+shift+1..9";
        previous_workspace = "prefix+{";
        next_workspace = "prefix+}";
        next_agent = "prefix+a";
        previous_agent = "prefix+shift+a";
        last_pane = "prefix+backtick";
        open_worktree = "prefix+alt+o";
        remove_worktree = "prefix+alt+x";
        clear_pane = "prefix+ctrl+k";
        command = [
          {
            key = "prefix+alt+g";
            type = "popup";
            command = "lazygit";
            description = "Lazygit (git diff & commits)";
            width = "85%";
            height = "85%";
          }
          {
            key = "prefix+alt+y";
            type = "popup";
            command = "yazi";
            description = "Yazi file manager";
            width = "85%";
            height = "85%";
          }
          {
            key = "prefix+alt+b";
            type = "popup";
            command = "btop";
            description = "btop system monitor";
            width = "85%";
            height = "85%";
          }
          {
            key = "prefix+t";
            type = "popup";
            command = "exec \"${lib.getExe pkgs.zsh}\"";
            description = "Scratch terminal popup";
            width = "80%";
            height = "75%";
          }
          {
            key = "prefix+alt+k";
            type = "popup";
            command = "fkill";
            description = "Fuzzy process killer (fkill)";
            width = "70%";
            height = "60%";
          }
        ];
      }
      // lib.optionalAttrs cfg.directChords.enable {
        # Additive `ctrl+alt` direct chords verified conflict-free against Hyprland,
        # Kitty (`alt+1..3` and `ctrl+alt+r` are owned by Kitty), and Zsh.
        focus_pane_left = ["prefix+h" "ctrl+alt+h"];
        focus_pane_down = ["prefix+j" "ctrl+alt+j"];
        focus_pane_up = ["prefix+k" "ctrl+alt+k"];
        focus_pane_right = ["prefix+l" "ctrl+alt+l"];
        previous_tab = ["prefix+p" "ctrl+alt+["];
        next_tab = ["prefix+n" "ctrl+alt+]"];
        zoom = ["prefix+z" "ctrl+alt+z"];
        focus_agent = "ctrl+alt+1..9";
      };

    ui =
      {
        sidebar_width = 28;
        sidebar_max_width = 40;
        copy_on_select = true;
        prompt_new_tab_name = false;
        pane_borders = "auto";
        pane_scrollbars = false;
        show_agent_labels_on_pane_borders = true;
        agent_panel_sort = "priority";
        status_indicators = "symbols";
        window_title = "{workspace} · {tab} ({hostname})";
        tab_bar_right_separator = " · ";
        tab_bar_right = [
          {type = "zoom";}
          {type = "hostname";}
        ];
        sidebar = {
          agents = {
            row_gap = 0;
            rows = [
              [
                "state_icon"
                "machine"
                (
                  if hasStylix
                  then {
                    token = "workspace";
                    fg = c.base0D;
                    bold = true;
                  }
                  else {
                    token = "workspace";
                    bold = true;
                  }
                )
                "tab"
              ]
              ["terminal_title_stripped"]
              ["agent" "state_text"]
            ];
          };
          spaces = {
            row_gap = 0;
            rows = [
              [
                "state_icon"
                {
                  token = "workspace";
                  bold = true;
                }
              ]
              [
                (
                  if hasStylix
                  then {
                    token = "branch";
                    fg = c.base0C;
                  }
                  else "branch"
                )
                "git_status"
              ]
            ];
          };
        };
        toast = {
          delivery = "system";
          delay_seconds = 1;
          clipboard = {
            enabled = true;
            position = "bottom-center";
          };
        };
        sound.enabled = false;
      }
      // lib.optionalAttrs hasStylix {
        accent = c.base0D;
      };

    session = {
      resume_agents_on_restore = true;
      startup_per_agent_delay_ms = 100;
    };

    advanced = {
      scrollback_limit_bytes = 25000000;
    };
  };

  mergedSettings = lib.recursiveUpdate defaultSettings cfg.settings;
in {
  options.nixDots.herdr = {
    enable = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Enable declarative Herdr terminal workspace manager for AI coding agents.";
    };

    package = lib.mkOption {
      type = lib.types.package;
      default = inputs.llm-agents-nix.packages.${system}.herdr;
      description = "Herdr package to install (defaults to `inputs.llm-agents-nix` `herdr`).";
    };

    prefix = lib.mkOption {
      type = lib.types.str;
      default = "ctrl+b";
      description = "Prefix chord used to enter Herdr prefix mode.";
    };

    worktreesDirectory = lib.mkOption {
      type = lib.types.str;
      default = "~/Git/.worktrees";
      description = "Root directory under which Herdr creates managed Git worktree checkouts.";
    };

    directChords.enable = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Enable additive prefix-free `ctrl+alt` shortcuts (`h/j/k/l`, `[/]`, `z`, `1..9`) alongside `prefix+*` bindings.";
    };

    shellAliases.enable = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Add lightweight Zsh convenience aliases (`hd`, `hds`, `hda`, `hdreload`).";
    };

    integrations = {
      opencode.enable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Deploy Herdr's OpenCode v1/v2 server and TUI plugins and register `./herdr-opencode` in `~/.config/opencode/cli.json`.";
      };

      kilo.enable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Symlink Herdr's Kilo Code CLI plugin into `~/.config/kilo/plugin/herdr-agent-state.js`.";
      };
    };

    settings = lib.mkOption {
      inherit (tomlFormat) type;
      default = {};
      description = "Extra TOML settings deep-merged into `~/.config/herdr/config.toml`.";
    };
  };

  config = lib.mkIf cfg.enable {
    home.packages = [cfg.package];

    programs.zsh.shellAliases = lib.mkIf cfg.shellAliases.enable {
      hd = "herdr";
      hds = "herdr status";
      hda = "herdr agent list";
      hdreload = "herdr server reload-config";
    };

    xdg.configFile =
      {
        "herdr/config.toml".source = mkTomlFile "herdr-config.toml" mergedSettings;
      }
      // lib.optionalAttrs cfg.integrations.opencode.enable {
        "opencode/plugins/herdr-agent-state.js".source = "${cfg.package}/share/herdr/integrations/opencode/herdr-agent-state.js";
        "opencode/herdr-tui-session.js".source = "${cfg.package}/share/herdr/integrations/opencode/herdr-tui-session.js";
        "opencode/herdr-opencode/tui.js".source = "${cfg.package}/share/herdr/integrations/opencode/tui.js";
      }
      // lib.optionalAttrs cfg.integrations.kilo.enable {
        "kilo/plugin/herdr-agent-state.js".source = "${cfg.package}/share/herdr/integrations/kilo/herdr-agent-state.js";
      };

    # Keep `~/.config/opencode/cli.json` writable for OpenCode v2 TUI preferences while
    # idempotently ensuring `./herdr-opencode` is registered in `.plugins`.
    home.activation.herdrOpencodeCliJson = lib.mkIf cfg.integrations.opencode.enable (
      lib.hm.dag.entryAfter ["writeBoundary"] ''
        opencode_dir="${config.xdg.configHome}/opencode"
        cli_json="$opencode_dir/cli.json"
        if [ -z "''${DRY_RUN:-}" ]; then
          mkdir -p "$opencode_dir"
          if [ ! -e "$cli_json" ]; then
            printf '{\n  "plugins": ["./herdr-opencode"]\n}\n' > "$cli_json"
          elif [ -w "$cli_json" ]; then
            if tmp="$(mktemp "$opencode_dir/.cli.json.XXXXXX")" && \
               ${lib.getExe pkgs.jq} '.plugins = ((.plugins // []) + ["./herdr-opencode"] | unique)' "$cli_json" > "$tmp"; then
              mv "$tmp" "$cli_json"
            else
              rm -f "''${tmp:-}"
              echo "warning: nixDots.herdr: skipped updating non-JSON $cli_json" >&2
            fi
          fi
        fi
      ''
    );
  };
}
