# Unified Google Antigravity Home Manager module (CLI + Desktop App + plugins + rules + MCP + auth).
# Plain-English summary:
# - Everything that configures Antigravity CLI (`agy`) and Antigravity 2.0 Desktop App lives here
#   under `nixDots.antigravity.*`, backed by Home Manager's native `programs.antigravity-cli`.
# - Mutable JSON files (`settings.json`, `config.json`, `mcp_config.json`) default to `0600` deep
#   merges (`mutableSettings = true`) so in-app `/model`, `trustedWorkspaces`, and UI toggles keep
#   working while Nix defaults are re-enforced on every rebuild.
{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.nixDots.antigravity;
  jsonFormat = pkgs.formats.json {};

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

  # Shared NixOS-safe environment guards exported to both login shells and Wayland/systemd GUI sessions.
  commonSessionVars =
    {
      # Stop `agy`'s built-in self-updater from failing against read-only /nix/store.
      AGY_CLI_DISABLE_AUTO_UPDATE = "true";
      # Stop agy-fast from attempting in-place self-updates on /nix/store symlinks.
      AGY_FAST_AUTO_UPDATE = "off";
      # Persist full truncated agy-fast outputs to disk for lossless follow-up reads.
      AGY_FAST_SPILL = "1";
      # Disable anonymous RTK telemetry.
      RTK_TELEMETRY_DISABLED = "1";
    }
    // lib.optionalAttrs cfg.bili.enable {
      # Keep billion-context updates manual until PR #6969 merges (avoid surprise mutators).
      ACP_AUTO_UPDATE = "false";
    }
    // lib.optionalAttrs (cfg.cli.autoCompactOverride != null && cfg.cli.autoCompactOverride != "") {
      AGY_CLI_AUTO_COMPACT_OVERRIDE = cfg.cli.autoCompactOverride;
    };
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
        Merge declarative Antigravity JSON configs (`settings.json`, `config.json`, `mcp_config.json`)
        into writable `0600` files on Home Manager activation so runtime `/model`, `trustedWorkspaces`,
        and Desktop App UI toggles keep working cleanly.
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
        description = "Value exported as `AGY_CLI_AUTO_COMPACT_OVERRIDE` (null disables).";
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
        description = "Optional fine-grained permission rules merged into `settings.json`.";
      };

      keybindings = lib.mkOption {
        inherit (jsonFormat) type;
        default = {};
        description = "Optional keybindings written to `~/.gemini/antigravity-cli/keybindings.json`.";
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
        default = pkgs.brave;
        description = "Browser package wired into `antigravity-nix` (defaults to Brave to match nix-dots).";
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
          description = "Path to the agenix-decrypted OAuth token JSON (or `go-keyring-base64:` string) for keyring seeding.";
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
          1M Gemini 4 / Antigravity context windows for upstream `#6963`, and `maxContextLimit`).
          Install/update the `bili` CLI via `npm install -g billion-context --prefix=~/.local` until PR `#6969` merges.
        '';
      };

      maxContextLimit = lib.mkOption {
        type = lib.types.int;
        default = 100000;
        description = "Token threshold where `billion-context` begins folding completed turns.";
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
      packages = lib.mkIf cfg.plugins.enable [
        # Node 24 runtime required by agy-fast, agy-memory, and optional context-mode (node:sqlite).
        pkgs.nodejs
      ];
      sessionVariables = commonSessionVars;
    };

    xdg.configFile = lib.mkIf cfg.bili.enable {
      "billion-context/billion-context.json".text = builtins.toJSON biliConfig;
    };

    systemd.user.sessionVariables = commonSessionVars;
  };
}
