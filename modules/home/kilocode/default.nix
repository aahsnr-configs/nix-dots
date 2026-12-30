# Declarative Kilo Code CLI Home Manager module (`kilocode-cli`).
# Plain-English summary:
# - Installs `kilocode-cli` (`kilocode`) from `inputs.llm-agents-nix`.
# - With `mutableSettings = true` (default), writes immutable `~/.config/kilo/home-manager.json`
#   and exports `KILO_CONFIG` in both shell and user-systemd environments so interactive
#   edits in `~/.config/kilo/kilo.jsonc` stay writable and preserved.
# - Reads global skills natively from `~/.agents/skills` (managed by `modules/home/skills/`)
#   and enforces Kilo's `permission.skill` object rules so only skills approved for `"kilo"`
#   in `modules/home/skills/approved.nix` are auto-allowed.
# - Integrates shared `programs.mcp.servers` (e.g., `mcp-nixos`) plus optional `pdfvision`
#   MCP into Kilo's `mcp` config, and deploys global `~/.config/kilo/AGENTS.md`.
{
  config,
  inputs,
  lib,
  options,
  pkgs,
  ...
}: let
  cfg = config.nixDots.kilocode;
  jsonFormat = pkgs.formats.json {};
  system = pkgs.stdenv.hostPlatform.system;
  llmPackages = inputs.llm-agents-nix.packages.${system};

  mkJsonFile = name: data:
    (jsonFormat.generate name data).overrideAttrs (old: {
      passthru = (old.passthru or {}) // {inherit data;};
    });

  skillsActive =
    (options ? nixDots)
    && (options.nixDots ? skills)
    && config.nixDots.skills.enable;

  kiloAllowedIds =
    if skillsActive
    then config.nixDots.skills.resolved.kiloIds
    else [];

  kiloDeniedIds =
    if skillsActive
    then config.nixDots.skills.resolved.kiloDeniedIds
    else [];

  skillPermissionMap =
    {"*" = cfg.defaultSkillPolicy;}
    // lib.optionalAttrs (cfg.defaultSkillPolicy != "deny") (
      lib.genAttrs kiloDeniedIds (_: "deny")
    )
    // lib.genAttrs kiloAllowedIds (_: "allow");

  userPermission = cfg.settings.permission or {};
  userSkillPermission =
    if builtins.isAttrs userPermission && (userPermission ? skill) && builtins.isAttrs userPermission.skill
    then userPermission.skill
    else {};

  mergedPermission =
    (lib.recursiveUpdate userPermission cfg.extraPermissions)
    // {
      skill = skillPermissionMap // userSkillPermission;
    };

  transformEnvValue = v:
    if builtins.isAttrs v && (v ? file)
    then "{file:${v.file}}"
    else v;

  transformHmMcpServer = server: let
    isRemote = (server.url or null) != null;
    enabledVal =
      if (server.enabled or null) != null
      then server.enabled
      else if (server.disabled or null) != null
      then !server.disabled
      else true;
    envMap = lib.mapAttrs (_: transformEnvValue) (server.env or {});
    headersMap = server.headers or {};
  in
    if isRemote
    then
      {
        type = "remote";
        inherit (server) url;
        enabled = enabledVal;
      }
      // lib.optionalAttrs (headersMap != {}) {headers = headersMap;}
    else
      {
        type = "local";
        command = [server.command] ++ (server.args or []);
        enabled = enabledVal;
      }
      // lib.optionalAttrs (envMap != {}) {environment = envMap;};

  sharedMcpServers =
    if cfg.enableMcpIntegration && (options ? programs) && (options.programs ? mcp) && config.programs.mcp.enable
    then lib.mapAttrs (_: transformHmMcpServer) config.programs.mcp.servers
    else {};

  pdfvisionMcpServer = lib.optionalAttrs cfg.pdfvision.enable {
    pdfvision = {
      type = "local";
      command = ["${cfg.pdfvision.package}/bin/pdfvision" "mcp"];
      enabled = true;
    };
  };

  mergedMcp =
    sharedMcpServers
    // pdfvisionMcpServer
    // (cfg.settings.mcp or {})
    // cfg.mcpServers;

  configData =
    {"$schema" = "https://app.kilo.ai/config.json";}
    // (removeAttrs cfg.settings ["permission" "mcp"])
    // {
      permission = mergedPermission;
    }
    // lib.optionalAttrs (mergedMcp != {}) {
      mcp = mergedMcp;
    };

  configRelPath =
    if cfg.mutableSettings
    then "kilo/home-manager.json"
    else "kilo/kilo.json";

  kiloSessionVars = lib.optionalAttrs cfg.mutableSettings {
    KILO_CONFIG = "${config.xdg.configHome}/kilo/home-manager.json";
  };
in {
  options.nixDots.kilocode = {
    enable = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Enable declarative Kilo Code CLI (`kilocode-cli`) configuration with skill allowlist enforcement.";
    };

    package = lib.mkOption {
      type = lib.types.nullOr lib.types.package;
      default = llmPackages.kilocode-cli;
      description = "Kilo Code CLI package to install (defaults to `llm-agents-nix` `kilocode-cli`; set `null` to manage externally).";
    };

    mutableSettings = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Keep `~/.config/kilo/kilo.jsonc` writable while loading declarative settings via `KILO_CONFIG`.";
    };

    defaultSkillPolicy = lib.mkOption {
      type = lib.types.enum [
        "ask"
        "deny"
      ];
      default = "ask";
      description = ''
        Wildcard Kilo Code CLI permission policy for non-allowlisted skills (e.g. project-local skills):
        - `"ask"`: prompts before loading unapproved/project skills while auto-allowing approved global skills.
        - `"deny"`: rejects all skills not explicitly approved for Kilo.
      '';
    };

    shareGlobalAgentsMd = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Deploy global `AGENTS.md` to `~/.config/kilo/AGENTS.md`.";
    };

    agentsMd = lib.mkOption {
      type = lib.types.either lib.types.path lib.types.lines;
      default = ./AGENTS.md;
      description = "Path or inline Markdown written to `~/.config/kilo/AGENTS.md`.";
    };

    enableMcpIntegration = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Translate shared `programs.mcp.servers` into Kilo's `mcp` configuration.";
    };

    pdfvision = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Register `pdfvision` stdio MCP server in Kilo Code CLI for token-efficient PDF ingestion.";
      };

      package = lib.mkOption {
        type = lib.types.package;
        default = llmPackages.pdfvision;
        description = "Package providing the `pdfvision` MCP server binary.";
      };
    };

    mcpServers = lib.mkOption {
      inherit (jsonFormat) type;
      default = {};
      description = "Additional Kilo-native `mcp` server definitions merged over integrated MCP servers.";
    };

    extraPermissions = lib.mkOption {
      inherit (jsonFormat) type;
      default = {};
      description = "Additional Kilo `permission` rules merged alongside generated `permission.skill` allowlist rules.";
    };

    settings = lib.mkOption {
      inherit (jsonFormat) type;
      default = {};
      description = "Extra Kilo Code CLI settings merged into `kilo/home-manager.json` (or `kilo/kilo.json`).";
    };
  };

  config = lib.mkIf cfg.enable {
    home = {
      packages =
        lib.optional (cfg.package != null) cfg.package
        ++ lib.optional cfg.pdfvision.enable cfg.pdfvision.package;
      sessionVariables = kiloSessionVars;
    };

    systemd.user.sessionVariables = kiloSessionVars;

    xdg.configFile =
      {
        "${configRelPath}".source = mkJsonFile "kilo-config.json" configData;
      }
      // lib.optionalAttrs cfg.shareGlobalAgentsMd {
        "kilo/AGENTS.md" =
          if lib.isPath cfg.agentsMd
          then {source = cfg.agentsMd;}
          else {text = cfg.agentsMd;};
      };
  };
}
