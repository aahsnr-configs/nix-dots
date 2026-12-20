# Google Antigravity Home Manager module (Desktop App + CLI + MCP + rules + plugins).
# Plain-English summary:
# - Installs `google-antigravity` (`useFHS = false`, patched for the 2.42.0 `antigravity-app`
#   binary rename) and configures Home Manager's native `programs.antigravity-cli` with
#   `mutableSettings = true` (required on NixOS so `agy`'s launcher can add `/nix/store`
#   terminal-sandbox rules to `~/.gemini/antigravity-cli/settings.json`).
# - Deploys 7 atomic plugins in `./plugins.nix`, shared `consensus` MCP, and `~/.gemini/AGENTS.md`.
{
  config,
  inputs,
  lib,
  options,
  pkgs,
  ...
}: let
  cfg = config.nixDots.antigravity;
  system = pkgs.stdenv.hostPlatform.system;
  antigravityPkgs = inputs.antigravity-nix.packages.${system};
  jsonFormat = pkgs.formats.json {};

  sandboxActive =
    (options ? nixDots)
    && (options.nixDots ? sandbox)
    && config.nixDots.sandbox.enable;

  # Native `autoPatchelfHook` build (`useFHS = false`) avoids nested `bwrap` around NixPak Brave
  # and `PR_SET_NO_NEW_PRIVS` blocking `sudo` in the integrated terminal.
  # Self-healing workaround for upstream `jacopone/antigravity-nix` hardcoding `antigravity`
  # after Google renamed the 2.42.0 binary to `antigravity-app`.
  appPackage =
    (antigravityPkgs.google-antigravity.override {
      useFHS = false;
      inherit (cfg.app) browserPkg;
      useUserProfile = false;
    }).overrideAttrs (old: {
      postInstall =
        (old.postInstall or "")
        + ''
          if [ ! -e "$out/lib/google-antigravity2/antigravity" ] \
            && [ -x "$out/lib/google-antigravity2/antigravity-app" ] \
            && ! grep -Fq "$out/lib/google-antigravity2/antigravity-app" "$out/bin/antigravity"; then
            substituteInPlace "$out/bin/antigravity" \
              --replace-fail \
                "$out/lib/google-antigravity2/antigravity" \
                "$out/lib/google-antigravity2/antigravity-app"
          fi
        '';
    });

  idePackage = antigravityPkgs.google-antigravity-ide.override {
    useFHS = false;
    inherit (cfg.app) browserPkg;
    useUserProfile = false;
  };

  defaultCliSettings = {
    colorScheme = "tokyo night";
    editorMode = "vim";
    enableTerminalSandbox = true;
    toolPermission = "proceed-in-sandbox";
    allowNonWorkspaceAccess = false;
    notifications = true;
  };

  enableHmModule = cfg.cli.enable || cfg.rules.enable || (cfg.mcp.servers != {});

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

    app = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Install Google Antigravity 2.0 Desktop App (`google-antigravity`).";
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
          `nixDots.sandbox.enable = true`; falls back to `pkgs.brave` in standalone evals.
        '';
      };
    };

    ide = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = false;
        description = "Install the separate legacy Google Antigravity IDE (`google-antigravity-ide`).";
      };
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
        description = "Value exported as `AGY_CLI_AUTO_COMPACT_OVERRIDE` when `cli.enable = true` (null disables).";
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
              description = "Permissions allowed without prompting (null preserves runtime grants).";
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
  };

  config = lib.mkIf cfg.enable {
    warnings = lib.optional (cfg.cli.enable && cfg.cli.permissions != null && (cfg.cli.settings ? permissions)) ''
      nixDots.antigravity: both `cli.permissions` and `cli.settings.permissions` are set; Home Manager merges `settings.permissions` over `permissions`, shadowing overlapping lists.
    '';

    programs.antigravity-cli = {
      enable = enableHmModule;
      package =
        if cfg.cli.enable
        then antigravityPkgs.google-antigravity-cli
        else null;
      mutableSettings = true;
      settings = lib.mkIf cfg.cli.enable (lib.recursiveUpdate defaultCliSettings cfg.cli.settings);
      permissions = lib.mkIf (cfg.cli.enable && cfg.cli.permissions != null) cfg.cli.permissions;
      mcpServers = lib.mkIf (cfg.mcp.servers != {}) cfg.mcp.servers;
      context = lib.mkIf cfg.rules.enable {
        AGENTS = cfg.rules.agentsMd;
      };
    };

    home = {
      packages =
        lib.optional (cfg.app.enable || cfg.cli.enable || cfg.ide.enable) pkgs.libsecret
        ++ lib.optional cfg.app.enable appPackage
        ++ lib.optional cfg.ide.enable idePackage
        ++ lib.optional (cfg.plugins.enable && (cfg.plugins.agyFast || cfg.plugins.agyMemory)) pkgs.nodejs;
      sessionVariables = commonSessionVars;
    };

    systemd.user.sessionVariables = commonSessionVars;
  };
}
