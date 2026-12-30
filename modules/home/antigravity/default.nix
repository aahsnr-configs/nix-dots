# Google Antigravity Home Manager module (Desktop App + CLI + MCP + rules + plugins).
# Plain-English summary:
# - Installs `pkgs.antigravity` (`antigravity-app` Desktop Hub) and `pkgs.antigravity-cli` (`agy`)
#   via the surgical `Hy4ri/antigravity-flake` overlays in `modules/system/nix/default.nix`
#   (both include `antigravity-nix-sandbox-setup` for NixOS sandbox paths).
# - Uses Home Manager's native `programs.antigravity-cli` with `mutableSettings = true` and
#   `enableMcpIntegration = true` so `~/.gemini/antigravity-cli/settings.json` and
#   `~/.gemini/config/mcp_config.json` receive declarative Nix baselines (including shared
#   `programs.mcp.servers` like `mcp-nixos`) while preserving runtime changes (`trustedWorkspaces`,
#   `agy mcp` add/disable, permission grants, and `Hy4ri`'s automatic NixOS sandbox path updates).
# - Deploys 8 immutable core plugins in `./plugins.nix` as individual symlinks (keeping
#   `~/.gemini/config/plugins/` writable for additional Marketplace plugins)
#   and immutable `~/.gemini/AGENTS.md`.
# - Leaves `~/.gemini/config/config.json` and `mcp_oauth_tokens.json` unmanaged so Antigravity
#   owns Desktop App UI state and OAuth 2.0 token refresh natively.
{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.nixDots.antigravity;
  jsonFormat = pkgs.formats.json {};

  defaultCliSettings = {
    colorScheme = "tokyo night";
    editorMode = "vim";
    enableTerminalSandbox = true;
    toolPermission = "proceed-in-sandbox";
    allowNonWorkspaceAccess = false;
    notifications = true;
  };

  enableHmModule =
    cfg.cli.enable
    || cfg.rules.enable
    || (cfg.mcp.servers != {})
    || (cfg.mcp.enableIntegration && config.programs.mcp.enable);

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
      AGY_FAST_SWARM_RULES = "off";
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
        default = "272K";
        description = "Value exported as `AGY_CLI_AUTO_COMPACT_OVERRIDE` when `cli.enable = true` (null disables).";
      };

      defaultModel = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = null;
        description = "Optional default model wired to `programs.antigravity-cli.defaultModel` (`$GEMINI_MODEL`).";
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
      enableIntegration = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = ''
          Merge shared `programs.mcp.servers` into writable `~/.gemini/config/mcp_config.json`
          via `programs.antigravity-cli.enableMcpIntegration`.
        '';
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
        description = "Enable the `pdfvision` token-efficient PDF text/search/crop MCP plugin and routing rules.";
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
        then pkgs.antigravity-cli
        else null;
      mutableSettings = true;
      enableMcpIntegration = cfg.mcp.enableIntegration;
      defaultModel = lib.mkIf (cfg.cli.enable && cfg.cli.defaultModel != null) cfg.cli.defaultModel;
      settings = lib.mkIf cfg.cli.enable (lib.recursiveUpdate defaultCliSettings cfg.cli.settings);
      permissions = lib.mkIf (cfg.cli.enable && cfg.cli.permissions != null) cfg.cli.permissions;
      mcpServers = lib.mkIf (cfg.mcp.servers != {}) cfg.mcp.servers;
      context = lib.mkIf cfg.rules.enable {
        AGENTS = cfg.rules.agentsMd;
      };
    };

    home = {
      packages =
        lib.optional (cfg.desktop.enable || cfg.cli.enable) pkgs.libsecret
        ++ lib.optional cfg.desktop.enable pkgs.antigravity
        ++ lib.optional (cfg.plugins.enable && (cfg.plugins.agyFast || cfg.plugins.agyMemory)) pkgs.nodejs;
      sessionVariables = commonSessionVars;
    };

    systemd.user.sessionVariables = commonSessionVars;
  };
}
