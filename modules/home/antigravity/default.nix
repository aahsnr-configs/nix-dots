# Unified Google Antigravity Home Manager module (CLI + Desktop App + plugins + rules + MCP + auth).
# Plain-English summary:
# - Everything that configures Antigravity CLI (`agy`) and Antigravity 2.0 Desktop App lives here
#   under `nixDots.antigravity.*`, backed by Home Manager's native `programs.antigravity-cli`.
# - Mutable JSON files (`settings.json`, `keybindings.json`, `config.json`, `mcp_config.json`)
#   default to `0600` deep merges (`mutableSettings = true`) so in-app `/model`, `trustedWorkspaces`,
#   and UI toggles keep working while Nix defaults are re-enforced on every rebuild.
{
  config,
  lib,
  options,
  pkgs,
  ...
}: let
  cfg = config.nixDots.antigravity;
  jsonFormat = pkgs.formats.json {};

  sandboxActive =
    (options ? nixDots)
    && (options.nixDots ? sandbox)
    && config.nixDots.sandbox.enable;

  # Antigravity Cloud Code model IDs missing from billion-context's built-in table (#6963).
  biliModelIds = [
    "gemini-pro-orchestrator"
    "gemini-pro-orchestrator-argon"
    "gemini-pro-agent"
    "gemini-flash-worker-agy"
    "gemini-4-carbon-low"
    "gemini-4-carbon-medium"
    "gemini-4-carbon-high"
    "gemini-4-argon"
    "gemini-4-argon-low"
    "gemini-4-argon-medium"
    "gemini-4-argon-high"
    "gemini-4-hydrogen-low"
    "gemini-4-hydrogen-medium"
    "gemini-4-hydrogen-high"
    "gemini-4-hydrogen-xhigh"
    "gemini-4-neon-low"
    "gemini-4-neon-medium"
    "gemini-4-neon-high"
    "gemini-4-neon-xhigh"
    "gemini-pro-latest"
    "gemini-flash-latest"
    "gemini-flash-lite-latest"
  ];

  biliConfig = {
    autoUpdate = false;
    advisoryCheck = false;
    providers."https://daily-cloudcode-pa.googleapis.com" = {
      protocol = "google";
      models =
        builtins.listToAttrs (
          map (id: {
            name = id;
            value = {context = 1048576;};
          })
          biliModelIds
        )
        // cfg.bili.extraModels;
    };
    compress = {
      inherit (cfg.bili) maxContextLimit;
    };
  };

  biliConfigFile = (jsonFormat.generate "billion-context.json" biliConfig).overrideAttrs (old: {
    passthru = (old.passthru or {}) // {data = biliConfig;};
  });

  # Shared NixOS-safe environment guards scoped to enabled sub-features.
  commonSessionVars =
    lib.optionalAttrs cfg.cli.enable {
      # Stop `agy`'s built-in self-updater from failing against read-only /nix/store.
      AGY_CLI_DISABLE_AUTO_UPDATE = "true";
    }
    // lib.optionalAttrs (cfg.cli.enable && cfg.cli.autoCompactOverride != null && cfg.cli.autoCompactOverride != "") {
      # Applies to interactive CLI v1.5.15+ (ignored by `agy acp` per upstream #1812 and Desktop App).
      AGY_CLI_AUTO_COMPACT_OVERRIDE = cfg.cli.autoCompactOverride;
    }
    // lib.optionalAttrs (cfg.plugins.enable && cfg.plugins.agyFast) {
      # Stop agy-fast from attempting in-place self-updates on /nix/store symlinks.
      AGY_FAST_AUTO_UPDATE = "off";
      # Persist full truncated agy-fast outputs to disk for lossless follow-up reads.
      AGY_FAST_SPILL = "1";
    }
    // lib.optionalAttrs (cfg.plugins.enable && cfg.plugins.rtk) {
      # Disable anonymous RTK telemetry.
      RTK_TELEMETRY_DISABLED = "1";
    }
    // lib.optionalAttrs (cfg.plugins.enable && cfg.plugins.leanCtx) {
      # Disable lean-ctx update checks against immutable /nix/store packages.
      LEAN_CTX_NO_UPDATE_CHECK = "1";
    }
    // lib.optionalAttrs cfg.bili.enable {
      # Keep billion-context updates and advisory force-installs manual (upstream checks `!== "0"`).
      ACP_AUTO_UPDATE = "0";
      BILI_ADVISORY_CHECK = "0";
    };

  ratioType =
    lib.types.addCheck lib.types.number (v: v > 0 && v <= 1)
    // {
      description = "number strictly between 0 and 1 (inclusive)";
    };
  percentType =
    lib.types.strMatching "^(100(\\.0+)?|[1-9][0-9]?(\\.[0-9]+)?|0\\.[0-9]*[1-9][0-9]*)%$";
in {
  imports = [
    ./auth.nix
    ./cli.nix
    ./app.nix
    ./rules.nix
    ./mcp.nix
    ./plugins.nix
  ];

  options.nixDots.antigravity = {
    enable = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Enable the unified Antigravity CLI, Desktop App, plugin, rules, MCP, and auth module.";
    };

    mutableSettings = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = ''
        Merge declarative Antigravity JSON configs (`settings.json`, `keybindings.json`,
        `config.json`, `mcp_config.json`) into writable `0600` files on Home Manager activation so
        runtime `/model`, `trustedWorkspaces`, and Desktop App UI toggles keep working cleanly.
      '';
    };

    cli = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Install and configure Google Antigravity CLI (`agy`).";
      };

      autoCompactOverride = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = "500K";
        description = ''
          Value exported as `AGY_CLI_AUTO_COMPACT_OVERRIDE` when `cli.enable = true` (null disables).
          Applies only to interactive CLI v1.5.15+ (ignored by `agy acp` and Desktop App `language_server`).
        '';
      };

      settings = lib.mkOption {
        inherit (jsonFormat) type;
        default = {};
        description = "Extra settings merged into `~/.gemini/antigravity-cli/settings.json`.";
      };

      permissions = lib.mkOption {
        type = lib.types.nullOr (lib.types.submodule {
          options = {
            allow = lib.mkOption {
              type = lib.types.nullOr (lib.types.listOf lib.types.str);
              default = null;
              description = "Permissions allowed without prompting (null preserves runtime grants in mutable mode).";
            };
            deny = lib.mkOption {
              type = lib.types.nullOr (lib.types.listOf lib.types.str);
              default = null;
              description = "Permissions denied without prompting.";
            };
            ask = lib.mkOption {
              type = lib.types.nullOr (lib.types.listOf lib.types.str);
              default = null;
              description = "Permissions that always prompt before running.";
            };
          };
        });
        default = null;
        description = ''
          Optional fine-grained permission rules merged into `settings.json`.
          When `plugins.rtk = true`, mirror each `command(<cmd>)` rule with a `command(rtk <cmd>)`
          twin in the same list (`allow`/`ask`/`deny`) because Antigravity evaluates permissions
          after `rtk hook antigravity` rewrites `CommandLine` (upstream `rtk#4916`).
        '';
      };

      keybindings = lib.mkOption {
        type = lib.types.attrsOf (lib.types.listOf lib.types.str);
        default = {};
        description = ''
          Optional keybindings written to `~/.gemini/antigravity-cli/keybindings.json`, mapping
          command action names to lists of hotkey strings (e.g. `{ "cli.clear_screen" = ["ctrl+l"]; }`).
        '';
      };
    };

    app = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Install and configure Google Antigravity 2.0 Desktop App (`google-antigravity`).";
      };

      useFHS = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Run `google-antigravity` inside its `buildFHSEnv` wrapper (upstream default).";
      };

      browserPkg = lib.mkOption {
        type = lib.types.package;
        default =
          if sandboxActive
          then config.nixDots.sandbox.packages.brave
          else pkgs.brave;
        defaultText = lib.literalExpression "config.nixDots.sandbox.packages.brave or pkgs.brave";
        description = ''
          Browser package wired into `antigravity-nix`. Uses NixPak-sandboxed Brave when
          `nixDots.sandbox.enable = true` so Antigravity does not launch an unsandboxed Brave;
          falls back to `pkgs.brave` in standalone evaluations without `modules/home/nixpak`.
        '';
      };

      useUserProfile = lib.mkOption {
        type = lib.types.bool;
        default = false;
        description = ''
          Whether Antigravity's browser wrapper attaches to your live browser profile directory.
          Kept `false` by default because Brave runs inside a NixPak sandbox on nix-dots.
        '';
      };

      config = lib.mkOption {
        inherit (jsonFormat) type;
        default = {};
        description = "Extra settings merged into shared `~/.gemini/config/config.json` (used by App + CLI).";
      };
    };

    ide = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = false;
        description = "Install the separate Google Antigravity IDE (`google-antigravity-ide`) package.";
      };
    };

    auth = {
      mode = lib.mkOption {
        type = lib.types.enum [
          "oauth"
          "gemini-api-key"
          "adc"
        ];
        default = "oauth";
        description = ''
          Unified authentication strategy for Antigravity:
          - `"oauth"`: Personal Google OAuth via GNOME Keyring (`service=gemini`, `username=antigravity`)
            with optional first-boot seeding from `/run/agenix/antigravity-oauth-token` (App + CLI).
          - `"gemini-api-key"`: Direct Gemini API key (`modelProvider = "gemini"` + `/run/agenix/gemini-api-key`, CLI/SDK only).
          - `"adc"`: Google Cloud Application Default Credentials (`AGY_ADC_AUTH=true` + `/run/agenix/antigravity-adc`, App + CLI).
        '';
      };

      seedKeyringFromAgenix = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = ''
          In `"oauth"` mode, run a systemd user oneshot service that seeds GNOME Keyring from
          `auth.agenixPaths.oauthToken` only if no live Antigravity OAuth token exists yet.
        '';
      };

      agenixPaths = {
        oauthToken = lib.mkOption {
          type = lib.types.str;
          default = "/run/agenix/antigravity-oauth-token";
          description = "Path to the agenix-decrypted raw OAuth token JSON stored verbatim in GNOME Keyring's `login` collection.";
        };

        geminiApiKey = lib.mkOption {
          type = lib.types.str;
          default = "/run/agenix/gemini-api-key";
          description = "Path to the agenix-decrypted Gemini API key used in `gemini-api-key` mode.";
        };

        adc = lib.mkOption {
          type = lib.types.str;
          default = "/run/agenix/antigravity-adc";
          description = "Path to the agenix-decrypted Google Cloud ADC JSON used in `adc` mode.";
        };

        pluginSecrets = lib.mkOption {
          type = lib.types.str;
          default = "/run/agenix/antigravity-plugin-secrets";
          description = "Path to optional agenix-decrypted `~/.config/antigravity/plugin-secrets.json`.";
        };
      };
    };

    rules = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Declaratively deploy global `~/.gemini/AGENTS.md` instructions.";
      };

      agentsMd = lib.mkOption {
        type = lib.types.either lib.types.path lib.types.lines;
        default = ./AGENTS.md;
        description = "Path or inline Markdown written to `~/.gemini/AGENTS.md`.";
      };
    };

    mcp = {
      servers = lib.mkOption {
        inherit (jsonFormat) type;
        default = {
          consensus = {
            serverUrl = "https://mcp.consensus.app/mcp";
          };
        };
        description = "Shared MCP servers written to `~/.gemini/config/mcp_config.json` (used by CLI + App).";
      };
    };

    plugins = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Declaratively manage atomic Antigravity plugins under `~/.gemini/config/plugins/`.";
      };

      cleanHmBackups = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Remove stale `*.hm-bak` entries in `~/.gemini/config/plugins/` after link generation to prevent duplicate plugin discovery.";
      };

      agyFast = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Enable the `agy-fast` batched search/edit/outline/check plugin.";
      };

      agyMemory = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Enable the `agy-memory` project blackboard and session archive plugin.";
      };

      contextMode = lib.mkOption {
        type = lib.types.bool;
        default = false;
        description = ''
          Enable the opt-in `context-mode` SQLite FTS5 indexing plugin with the `#1410` cwd wrapper.
          Disabled by default because `billion-context` (`bili`) + `agy-fast` + `rtk` + scoped `lean-ctx`
          avoid `PreToolUse` hook contention, per-read Node latency, and the `ctx_search` naming clash.
        '';
      };

      keenable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Enable the `keenable` web search and page fetch MCP plugin.";
      };

      keenableSelect = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Enable the `keenable-select` multi-page structured research MCP plugin.";
      };

      leanCtx = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Enable the `lean-ctx` token-compression MCP server and plugin rules.";
      };

      pdfvision = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Enable the `pdfvision` PDF extraction MCP plugin.";
      };

      rtk = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Enable the `rtk` PreToolUse command-rewriting hook plugin.";
      };
    };

    bili = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = ''
          Declaratively manage `~/.config/billion-context/billion-context.json` (`autoUpdate = false`,
          `advisoryCheck = false`, 1M Gemini 4 / Antigravity context windows for upstream `#6963`,
          and `maxContextLimit`).
          Install/update the `bili` CLI via `npm install -g billion-context --prefix=~/.local` until PR `#6969` merges.
        '';
      };

      maxContextLimit = lib.mkOption {
        type = lib.types.either ratioType percentType;
        default = "10%";
        description = ''
          Normalized context usage threshold where `billion-context` triggers forced folding,
          specified as a ratio in `(0, 1]` (e.g. `0.1`) or percent string (e.g. `"10%"`, `"75%"`).
          Defaults to `"10%"` (~105K tokens on the 1M `1048576` Gemini 4 / Antigravity window).
        '';
      };

      extraModels = lib.mkOption {
        type = lib.types.attrsOf jsonFormat.type;
        default = {};
        description = "Additional `providers.<cloudcode>.models` overrides merged into `billion-context.json`.";
      };
    };
  };

  config = lib.mkIf cfg.enable {
    home = {
      packages = lib.mkIf (cfg.plugins.enable && (cfg.plugins.agyFast || cfg.plugins.agyMemory || cfg.plugins.contextMode)) [
        # Node 24 runtime required by agy-fast, agy-memory, and optional context-mode (node:sqlite).
        pkgs.nodejs
      ];
      sessionVariables = commonSessionVars;
    };

    xdg.configFile = lib.mkIf cfg.bili.enable {
      "billion-context/billion-context.json".source = biliConfigFile;
    };

    systemd.user.sessionVariables = commonSessionVars;
  };
}
