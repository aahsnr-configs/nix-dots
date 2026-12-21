# Google Antigravity Home Manager module (Desktop App + CLI + MCP + rules + plugins).
# Plain-English summary:
# - Installs `antigravity` (`antigravity-app` Desktop Hub) and `antigravity-cli` (`agy`) from
#   `Hy4ri/antigravity-flake` (both include `antigravity-nix-sandbox-setup` for NixOS sandbox paths).
# - Uses Home Manager's native `programs.antigravity-cli` with `mutableSettings = true` so
#   `~/.gemini/antigravity-cli/settings.json` and `~/.gemini/config/mcp_config.json` receive
#   declarative Nix baselines while preserving runtime changes (`trustedWorkspaces`, `agy mcp`
#   add/disable, permission grants, and `Hy4ri`'s automatic NixOS sandbox path updates).
# - Deploys 8 immutable core plugins in `./plugins.nix` as individual symlinks (keeping
#   `~/.gemini/config/plugins/` writable for additional Marketplace plugins)
#   and immutable `~/.gemini/AGENTS.md`.
# - Leaves `~/.gemini/config/config.json` and `mcp_oauth_tokens.json` unmanaged so Antigravity
#   owns Desktop App UI state and OAuth 2.0 token refresh natively.
{
  config,
  inputs,
  lib,
  osConfig ? null,
  pkgs,
  ...
}: let
  cfg = config.nixDots.antigravity;
  system = pkgs.stdenv.hostPlatform.system;
  antigravityPkgs = inputs.antigravity-flake.packages.${system};
  jsonFormat = pkgs.formats.json {};

  consensusSecretEnabled =
    (osConfig != null)
    && (osConfig.nixDots.secrets.enable or false)
    && (osConfig.nixDots.secrets.consensusApiKey.enable or false);

  consensusSecretPath =
    if (osConfig != null) && (osConfig.age.secrets ? consensus-api-key)
    then osConfig.age.secrets.consensus-api-key.path
    else "/run/agenix/consensus-api-key";

  # Stdio-to-StreamableHTTP bridge for Consensus MCP backed by an agenix API key.
  # Bypasses Consensus's broken RFC 9728 OAuth PRM (`resource` omits `/mcp`) and
  # passes the key via `API_ACCESS_TOKEN` env var (never in `/nix/store`, `mcp_config.json`, or argv).
  consensusMcp = pkgs.writeShellApplication {
    name = "consensus-mcp";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.mcp-proxy
    ];
    text = ''
      key_file=${lib.escapeShellArg cfg.mcp.consensus.keyFile}
      if [ ! -r "$key_file" ]; then
        echo "consensus-mcp: API key not readable at $key_file (create a key at https://consensus.app/api-mcp/, encrypt secrets/consensus-api-key.age, and enable nixDots.secrets.consensusApiKey)" >&2
        exit 1
      fi
      API_ACCESS_TOKEN="$(tr -d '\r\n' < "$key_file")"
      export API_ACCESS_TOKEN
      exec mcp-proxy --transport streamablehttp "https://mcp.consensus.app/mcp"
    '';
  };

  effectiveMcpServers =
    lib.optionalAttrs cfg.mcp.consensus.enable {
      consensus = {
        command = "${consensusMcp}/bin/consensus-mcp";
      };
    }
    // cfg.mcp.servers;

  defaultCliSettings = {
    colorScheme = "tokyo night";
    editorMode = "vim";
    enableTerminalSandbox = true;
    toolPermission = "proceed-in-sandbox";
    allowNonWorkspaceAccess = false;
    notifications = true;
  };

  enableHmModule = cfg.cli.enable || cfg.rules.enable || (effectiveMcpServers != {});

  commonSessionVars =
    lib.optionalAttrs cfg.cli.enable {
      # Stop `agy`'s built-in self-updater from failing against read-only /nix/store.
      AGY_CLI_DISABLE_AUTO_UPDATE = "true";
    }
    // lib.optionalAttrs (cfg.cli.enable && cfg.cli.autoCompactOverride != null && cfg.cli.autoCompactOverride != "") {
      AGY_CLI_AUTO_COMPACT_OVERRIDE = cfg.cli.autoCompactOverride;
    }
    // lib.optionalAttrs (cfg.plugins.enable && cfg.plugins.agyFast) {
      AGY_FAST_AUTO_UPDATE = "off";
      AGY_FAST_SPILL = "1";
    }
    // lib.optionalAttrs (cfg.plugins.enable && cfg.plugins.rtk) {
      RTK_TELEMETRY_DISABLED = "1";
    }
    // lib.optionalAttrs (cfg.plugins.enable && cfg.plugins.leanCtx) {
      LEAN_CTX_NO_UPDATE_CHECK = "1";
    };
in {
  imports = [
    ./plugins.nix
  ];

  options.nixDots.antigravity = {
    enable = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Enable Google Antigravity Desktop App, CLI, plugins, rules, and MCP servers.";
    };

    desktop.enable = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Install Google Antigravity Desktop Hub (`antigravity-app`) from Hy4ri/antigravity-flake.";
    };

    cli = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Install and configure Google Antigravity CLI (`agy`) from Hy4ri/antigravity-flake.";
      };

      autoCompactOverride = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = "500K";
        description = "Value exported as `AGY_CLI_AUTO_COMPACT_OVERRIDE` when `cli.enable = true` (null disables).";
      };

      settings = lib.mkOption {
        inherit (jsonFormat) type;
        default = {};
        description = "Extra settings merged into mutable `~/.gemini/antigravity-cli/settings.json`.";
      };

      permissions = lib.mkOption {
        type = lib.types.nullOr (lib.types.submodule {
          options = {
            allow = lib.mkOption {
              type = lib.types.nullOr (lib.types.listOf lib.types.str);
              default = null;
              description = "Permissions allowed without prompting (null preserves runtime grants and sandbox rules).";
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
          twin in the same list (`allow`/`ask`/`deny`) per upstream `rtk#4916`.
        '';
      };
    };

    rules = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Declaratively deploy immutable global `~/.gemini/AGENTS.md` instructions.";
      };

      agentsMd = lib.mkOption {
        type = lib.types.either lib.types.path lib.types.lines;
        default = ./AGENTS.md;
        description = "Path or inline Markdown written to `~/.gemini/AGENTS.md`.";
      };
    };

    mcp = {
      consensus = {
        enable = lib.mkOption {
          type = lib.types.bool;
          default = consensusSecretEnabled;
          defaultText = lib.literalExpression "(osConfig.nixDots.secrets.enable or false) && (osConfig.nixDots.secrets.consensusApiKey.enable or false)";
          description = ''
            Enable the Consensus MCP stdio proxy (`pkgs.mcp-proxy` reading an agenix API key
            via `API_ACCESS_TOKEN`). Auto-enables when `nixDots.secrets.consensusApiKey.enable = true`.
          '';
        };

        keyFile = lib.mkOption {
          type = lib.types.str;
          default = consensusSecretPath;
          defaultText = lib.literalExpression "osConfig.age.secrets.consensus-api-key.path or \"/run/agenix/consensus-api-key\"";
          description = "Path to the single-line Consensus API key file read at runtime by `consensus-mcp`.";
        };
      };

      servers = lib.mkOption {
        inherit (jsonFormat) type;
        default = {};
        description = ''
          Extra standalone MCP servers merged into mutable `~/.gemini/config/mcp_config.json`
          (shared by Desktop App + CLI).
        '';
      };
    };

    plugins = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Declaratively deploy immutable core plugins under `~/.gemini/config/plugins/`.";
      };

      cleanHmBackups = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Remove stale `*.hm-bak` entries in `~/.gemini/config/plugins/` after link generation.";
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

      herdr = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Enable the `herdr` PreInvocation session-restore hook and control skill plugin.";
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
        description = "Enable the `lean-ctx` scoped symbol/callgraph MCP server and plugin rules.";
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
  };

  config = lib.mkIf cfg.enable {
    warnings = lib.optional (cfg.cli.enable && cfg.cli.permissions != null && (cfg.cli.settings ? permissions)) ''
      nixDots.antigravity: both `cli.permissions` and `cli.settings.permissions` are set; Home Manager merges `settings.permissions` over `permissions`, shadowing overlapping lists.
    '';

    programs.antigravity-cli = {
      enable = enableHmModule;
      package =
        if cfg.cli.enable
        then antigravityPkgs.antigravity-cli
        else null;
      mutableSettings = true;
      settings = lib.mkIf cfg.cli.enable (lib.recursiveUpdate defaultCliSettings cfg.cli.settings);
      permissions = lib.mkIf (cfg.cli.enable && cfg.cli.permissions != null) cfg.cli.permissions;
      mcpServers = lib.mkIf (effectiveMcpServers != {}) effectiveMcpServers;
      context = lib.mkIf cfg.rules.enable {
        AGENTS = cfg.rules.agentsMd;
      };
    };

    home = {
      packages =
        lib.optional (cfg.desktop.enable || cfg.cli.enable) pkgs.libsecret
        ++ lib.optional cfg.desktop.enable antigravityPkgs.antigravity
        ++ lib.optional (cfg.plugins.enable && (cfg.plugins.agyFast || cfg.plugins.agyMemory)) pkgs.nodejs;
      sessionVariables = commonSessionVars;
    };

    systemd.user.sessionVariables = commonSessionVars;
  };
}
