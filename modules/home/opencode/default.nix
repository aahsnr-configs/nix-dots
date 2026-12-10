# Declarative OpenCode 2 Home Manager module backed by `programs.opencode`.
# Plain-English summary:
# - Installs `opencode2` from `llm-agents-nix` with `mutableSettings = true` (writes
#   `~/.config/opencode/home-manager.json` and exports `OPENCODE_CONFIG`).
# - Reads global skills natively from `~/.agents/skills` (managed by `modules/home/skills/`)
#   and enforces OpenCode v2 `permissions` rules so only skills explicitly approved for
#   `"opencode"` in `modules/home/skills/approved.nix` are auto-allowed.
# - Deploys OpenCode-specific global `AGENTS.md` instructions (`~/.config/opencode/AGENTS.md`),
#   avoiding Antigravity-only MCP/tool references.
{
  config,
  inputs,
  lib,
  options,
  pkgs,
  ...
}: let
  cfg = config.nixDots.opencode;
  jsonFormat = pkgs.formats.json {};
  system = pkgs.stdenv.hostPlatform.system;

  skillsActive =
    (options ? nixDots)
    && (options.nixDots ? skills)
    && config.nixDots.skills.enable;

  opencodeAllowedIds =
    if skillsActive
    then config.nixDots.skills.resolved.opencodeIds
    else [];

  opencodeDeniedIds =
    if skillsActive
    then config.nixDots.skills.resolved.opencodeDeniedIds
    else [];

  skillPermissions =
    [
      {
        action = "skill";
        resource = "*";
        effect = cfg.defaultSkillPolicy;
      }
    ]
    ++ lib.optionals (cfg.defaultSkillPolicy != "deny") (
      map (id: {
        action = "skill";
        resource = id;
        effect = "deny";
      })
      opencodeDeniedIds
    )
    ++ map (id: {
      action = "skill";
      resource = id;
      effect = "allow";
    })
    opencodeAllowedIds;

  userPermissions = cfg.settings.permissions or [];
  mergedPermissions = skillPermissions ++ cfg.extraPermissions ++ userPermissions;
  mergedSettings =
    (removeAttrs cfg.settings ["permissions"])
    // {
      permissions = mergedPermissions;
    };
in {
  options.nixDots.opencode = {
    enable = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Enable declarative OpenCode 2 configuration with skill allowlist enforcement.";
    };

    package = lib.mkOption {
      type = lib.types.nullOr lib.types.package;
      default = inputs.llm-agents-nix.packages.${system}.opencode2;
      description = "OpenCode package to install (defaults to `llm-agents-nix` `opencode2`; set `null` to manage externally).";
    };

    mutableSettings = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Keep `~/.config/opencode/opencode.json` writable while loading declarative settings via `OPENCODE_CONFIG`.";
    };

    defaultSkillPolicy = lib.mkOption {
      type = lib.types.enum [
        "ask"
        "deny"
      ];
      default = "ask";
      description = ''
        Wildcard OpenCode v2 permission policy for non-allowlisted skills (e.g. project-local skills):
        - `"ask"`: prompts before loading unapproved/project skills while auto-allowing approved global skills.
        - `"deny"`: hides and rejects all skills not explicitly approved for OpenCode.
      '';
    };

    shareGlobalAgentsMd = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Deploy global `AGENTS.md` to `~/.config/opencode/AGENTS.md`.";
    };

    agentsMd = lib.mkOption {
      type = lib.types.either lib.types.path lib.types.lines;
      default = ./AGENTS.md;
      description = "Path or inline Markdown written to `~/.config/opencode/AGENTS.md`.";
    };

    extraPermissions = lib.mkOption {
      type = lib.types.listOf jsonFormat.type;
      default = [];
      description = "Additional OpenCode v2 permission rules appended after the generated skill allowlist rules.";
    };

    settings = lib.mkOption {
      inherit (jsonFormat) type;
      default = {};
      description = "Extra OpenCode settings merged into `programs.opencode.settings` (`permissions` entries are appended).";
    };
  };

  config = lib.mkIf cfg.enable (
    {
      programs.opencode = {
        enable = true;
        inherit (cfg) package mutableSettings;
        context = lib.mkIf cfg.shareGlobalAgentsMd cfg.agentsMd;
        settings = mergedSettings;
      };

      # Mirror Home Manager's mutableSettings `OPENCODE_CONFIG` into the user
      # systemd environment so GUI-launched terminals/IDEs inherit it too.
      systemd.user.sessionVariables = lib.mkIf cfg.mutableSettings {
        OPENCODE_CONFIG = "${config.xdg.configHome}/opencode/home-manager.json";
      };
    }
    # Stylix currently injects `programs.opencode.tui.theme = "stylix"`, which OpenCode 2
    # ignores (replaced tui.json with cli.json) and triggers an HM evaluation warning.
    // lib.optionalAttrs (options ? stylix) {
      stylix.targets.opencode.enable = false;
    }
  );
}
