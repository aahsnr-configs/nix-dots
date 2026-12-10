# Unified, strict-allowlist declarative Agent Skills (`SKILL.md`) module.
# Plain-English summary:
# - Uses `Kyure-A/agent-skills-nix` as the single backend with `enableAll = false` and
#   zero default packs: only skills explicitly listed in `modules/home/skills/approved.nix`
#   (including any personal skills under `./local/`) are bundled and deployed.
# - Deploys one canonical read-only store symlink at `~/.agents/skills` (natively read by
#   OpenCode and other Agent Skills clients), wires Antigravity App + CLI + IDE via
#   `~/.gemini/config/skills.json` with an explicit `include_only` allowlist, and exports
#   `nixDots.skills.resolved` so `modules/home/opencode/` generates matching v2 `permissions`.
# - Audits unmanaged skill directories on activation (non-destructive warning) and cleans
#   stale `*.hm-bak` entries inside enabled real skill directories.
{
  config,
  inputs,
  lib,
  pkgs,
  ...
}: let
  cfg = config.nixDots.skills;

  defaultSources = {
    local = {
      path = ./local;
    };
    nix-skills = {
      path = inputs.nix-skills;
      subdir = "skills";
    };
    addyosmani-agent-skills = {
      path = inputs.addyosmani-agent-skills;
      subdir = "skills";
    };
    trailofbits-skills = {
      path = inputs.trailofbits-skills;
      subdir = "plugins/differential-review/skills";
    };
  };

  extraSourcesClean = lib.mapAttrs (_: s: removeAttrs s ["rev" "input"]) cfg.extraSources;
  allSources = defaultSources // extraSourcesClean;

  sourceRevs =
    {
      local = "local";
      nix-skills = inputs.nix-skills.rev or null;
      addyosmani-agent-skills = inputs.addyosmani-agent-skills.rev or null;
      trailofbits-skills = inputs.trailofbits-skills.rev or null;
    }
    // lib.mapAttrs (
      _: s:
        s.rev or (s.input.rev or null)
    )
    cfg.extraSources;

  skillDirOf = entry: let
    src = allSources.${entry.source};
    subdir = src.subdir or ".";
    base =
      if subdir == "." || subdir == ""
      then src.path
      else "${src.path}/${subdir}";
  in "${base}/${entry.path}";

  isValidEntry = _id: entry:
    (builtins.hasAttr entry.source allSources)
    && (builtins.pathExists "${skillDirOf entry}/SKILL.md");

  validApproved = lib.filterAttrs isValidEntry cfg.approved;

  sortedNames = attrs: lib.sort builtins.lessThan (builtins.attrNames attrs);

  allIds = lib.optionals cfg.enable (sortedNames cfg.approved);
  antigravityIds = lib.optionals cfg.enable (
    sortedNames (lib.filterAttrs (_: e: builtins.elem "antigravity" e.agents) cfg.approved)
  );
  opencodeIds = lib.optionals cfg.enable (
    sortedNames (lib.filterAttrs (_: e: builtins.elem "opencode" e.agents) cfg.approved)
  );
  opencodeDeniedIds = builtins.filter (id: !(builtins.elem id opencodeIds)) allIds;

  enabledTargetDests =
    lib.optional cfg.targets.agents.enable ".agents/skills"
    ++ lib.optional cfg.targets.kilo.enable ".kilo/skills"
    ++ lib.optional cfg.targets.claude.enable ".claude/skills";

  approvedAssertions = lib.concatLists (
    lib.mapAttrsToList (
      id: entry: let
        sourceExists = builtins.hasAttr entry.source allSources;
        expectedRev =
          if entry.source == "local"
          then "local"
          else sourceRevs.${entry.source} or null;
        skillFileExists = sourceExists && builtins.pathExists "${skillDirOf entry}/SKILL.md";
      in [
        {
          assertion = sourceExists;
          message = "nixDots.skills: approved skill '${id}' references unknown source '${entry.source}'.";
        }
        {
          assertion = entry.agents != [];
          message = "nixDots.skills: approved skill '${id}' must target at least one agent in `agents`.";
        }
        {
          assertion = !sourceExists || expectedRev == entry.reviewedRev;
          message = "nixDots.skills: approved skill '${id}' reviewedRev (${entry.reviewedRev}) does not match locked source '${entry.source}' rev (${toString expectedRev}); review upstream diff before bumping.";
        }
        {
          assertion = !sourceExists || skillFileExists;
          message = "nixDots.skills: approved skill '${id}' missing SKILL.md at '${
            if sourceExists
            then "${skillDirOf entry}/SKILL.md"
            else entry.path
          }'.";
        }
      ]
    )
    cfg.approved
  );

  # Assisted-by: Antigravity:gemini-4-argon (2026-12-11)
  # Build the read-only bundle directly via agent-skills-nix's library in
  # `atomic-link` mode so `programs.agent-skills.enable` stays false there and
  # never emits the upstream "no install targets are enabled" warning.
  agentLib = inputs.agent-skills.lib.agent-skills;

  explicitSkills =
    lib.mapAttrs (_id: entry: {
      from = entry.source;
      inherit (entry) path;
    })
    validApproved;

  atomicCatalog = agentLib.discoverCatalog allSources;
  atomicAllowlist = agentLib.allowlistFor {
    catalog = atomicCatalog;
    sources = allSources;
    enableAll = false;
    enable = [];
  };
  atomicSelection = agentLib.selectSkills {
    catalog = atomicCatalog;
    allowlist = atomicAllowlist;
    skills = explicitSkills;
    sources = allSources;
  };
  atomicBundle = agentLib.mkBundle {
    inherit pkgs;
    selection = atomicSelection;
  };

  bundleSource =
    if cfg.deploymentMode == "atomic-link"
    then atomicBundle
    else config.programs.agent-skills.bundlePath;

  atomicTargetFiles = lib.optionalAttrs (cfg.deploymentMode == "atomic-link") (
    lib.listToAttrs (
      map (dest: {
        name = dest;
        value = {
          source = bundleSource;
          force = true;
        };
      })
      enabledTargetDests
    )
  );

  antigravityManifestFile = lib.optionalAttrs cfg.targets.antigravityManifest.enable {
    ".gemini/config/skills.json".text = builtins.toJSON {
      entries = lib.optionals (antigravityIds != []) [
        {
          path = "${config.home.homeDirectory}/.agents/skills";
          include_only = antigravityIds;
        }
      ];
    };
  };

  hmBackupCleanupScript =
    lib.concatMapStringsSep "\n" (dest: ''
      skills_dir="${config.home.homeDirectory}/${dest}"
      if [ -d "$skills_dir" ] && [ ! -L "$skills_dir" ]; then
        for bak in "$skills_dir"/*.hm-bak; do
          [ -e "$bak" ] || [ -L "$bak" ] || continue
          run rm -rf "$bak"
        done
      fi
    '')
    enabledTargetDests;

  strayAuditDirs =
    [
      ".gemini/config/skills"
      ".gemini/antigravity-cli/skills"
      ".gemini/skills"
      ".gemini/antigravity/skills"
      ".config/opencode/skills"
    ]
    ++ lib.optional (!cfg.targets.kilo.enable) ".kilo/skills"
    ++ lib.optional (!cfg.targets.claude.enable) ".claude/skills";

  strayAuditScript = ''
    if [ -e "${config.home.homeDirectory}/.agents/skills.hm-bak" ] || [ -L "${config.home.homeDirectory}/.agents/skills.hm-bak" ]; then
      echo "[nixDots.skills] WARNING: legacy backup exists at ${config.home.homeDirectory}/.agents/skills.hm-bak; inspect and remove it once verified." >&2
    fi
    ${lib.concatMapStringsSep "\n" (relDir: ''
        audit_dir="${config.home.homeDirectory}/${relDir}"
        if [ -d "$audit_dir" ]; then
          for entry in "$audit_dir"/*; do
            [ -e "$entry" ] || [ -L "$entry" ] || continue
            echo "[nixDots.skills] WARNING: unmanaged skill path detected outside allowlist: $entry" >&2
          done
        fi
      '')
      strayAuditDirs}
  '';

  approvedSkillSubmodule = lib.types.submodule ({name, ...}: {
    options = {
      source = lib.mkOption {
        type = lib.types.nonEmptyStr;
        description = "Declared source name (`local`, `nix-skills`, `addyosmani-agent-skills`, `trailofbits-skills`, or an `extraSources` key).";
      };

      path = lib.mkOption {
        type = lib.types.nonEmptyStr;
        default = name;
        description = "Relative directory path of the skill inside the source's `subdir` (defaults to the skill ID).";
      };

      agents = lib.mkOption {
        type = lib.types.listOf (lib.types.enum [
          "antigravity"
          "opencode"
          "kilo"
          "claude"
        ]);
        description = "Agents permitted to load this approved skill.";
      };

      license = lib.mkOption {
        type = lib.types.nonEmptyStr;
        description = "SPDX or upstream license identifier verified during review.";
      };

      reviewedRev = lib.mkOption {
        type = lib.types.nonEmptyStr;
        description = "Audited 40-char commit SHA matching the pinned source input (or `\"local\"` for local skills).";
      };

      rationale = lib.mkOption {
        type = lib.types.str;
        default = "";
        description = "Brief justification for approving this skill globally.";
      };
    };
  });
in {
  imports = [
    inputs.agent-skills.homeManagerModules.default
  ];

  options.nixDots.skills = {
    enable = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Enable strict-allowlist declarative Agent Skills management for Antigravity and OpenCode.";
    };

    approved = lib.mkOption {
      type = lib.types.attrsOf approvedSkillSubmodule;
      default = {};
      description = "Explicit allowlist of approved global skills (populated from `./approved.nix` by default).";
    };

    extraSources = lib.mkOption {
      type = lib.types.attrsOf lib.types.anything;
      default = {};
      description = "Extra skill source definitions (`{ path, subdir?, rev?, input? }`) merged into discovery.";
    };

    deploymentMode = lib.mkOption {
      type = lib.types.enum [
        "atomic-link"
        "symlink-tree"
        "copy-tree"
      ];
      default = "atomic-link";
      description = ''
        How `~/.agents/skills` (and any opt-in targets) are materialized:
        - `"atomic-link"`: single read-only directory symlink to `/nix/store` (blocks imperative writes).
        - `"symlink-tree"` / `"copy-tree"`: `agent-skills-nix` `rsync --delete` sync (fallback if an editor requires a real directory).
      '';
    };

    targets = {
      agents.enable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Deploy canonical shared skill bundle to `~/.agents/skills` (natively read by OpenCode, etc.).";
      };

      antigravityManifest.enable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Write `~/.gemini/config/skills.json` pointing Antigravity App + CLI + IDE at `~/.agents/skills` with `include_only`.";
      };

      kilo.enable = lib.mkOption {
        type = lib.types.bool;
        default = false;
        description = "Opt-in deployment to `~/.kilo/skills` for `kilocode-cli`.";
      };

      claude.enable = lib.mkOption {
        type = lib.types.bool;
        default = false;
        description = "Opt-in deployment to `~/.claude/skills` for Claude Code.";
      };
    };

    auditStrayDirs = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Emit non-destructive activation warnings if unmanaged skills exist in secondary agent skill directories.";
    };

    cleanHmBackups = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Remove stale `*.hm-bak` entries inside enabled real skill directories after link generation.";
    };

    resolved = lib.mkOption {
      type = lib.types.attrsOf (lib.types.listOf lib.types.str);
      readOnly = true;
      default = {
        inherit allIds antigravityIds opencodeIds opencodeDeniedIds;
      };
      description = "Read-only sorted skill ID lists consumed by downstream modules (e.g. `modules/home/opencode/`).";
    };
  };

  config = lib.mkMerge [
    {
      nixDots.skills.approved = lib.mapAttrs (_: lib.mapAttrs (_: lib.mkDefault)) (import ./approved.nix);
    }

    (lib.mkIf cfg.enable {
      assertions =
        approvedAssertions
        ++ [
          {
            assertion = !cfg.targets.antigravityManifest.enable || cfg.targets.agents.enable;
            message = "nixDots.skills: `targets.antigravityManifest.enable` requires `targets.agents.enable = true`.";
          }
        ];

      programs.agent-skills = lib.mkIf (cfg.deploymentMode != "atomic-link") {
        enable = true;
        sources = allSources;

        skills = {
          enableAll = false;
          enable = [];
          explicit = explicitSkills;
        };

        targets = {
          agents = {
            enable = cfg.targets.agents.enable;
            dest = ".agents/skills";
            structure = cfg.deploymentMode;
          };
          kilo = {
            enable = cfg.targets.kilo.enable;
            dest = ".kilo/skills";
            structure = cfg.deploymentMode;
          };
          claude = {
            enable = cfg.targets.claude.enable;
            dest = ".claude/skills";
            structure = cfg.deploymentMode;
          };
        };
      };

      home = {
        file = atomicTargetFiles // antigravityManifestFile;

        activation = {
          agentSkillsCleanHmBackups = lib.mkIf (cfg.cleanHmBackups && enabledTargetDests != []) (
            lib.hm.dag.entryAfter ["linkGeneration"] hmBackupCleanupScript
          );

          agentSkillsAuditStrayDirs = lib.mkIf cfg.auditStrayDirs (
            lib.hm.dag.entryAfter ["linkGeneration"] strayAuditScript
          );
        };
      };
    })
  ];
}
