# Pure evaluation suite for the strict-allowlist Agent Skills and Kilo Code CLI Home Manager modules.
# Imported by `checks.x86_64-linux.eval-skills-home` (zero IFD, zero overlays, zero network, zero VM).
{flake}: let
  inherit (flake.inputs) home-manager nixpkgs;
  inherit (nixpkgs) lib;
  system = "x86_64-linux";
  pkgs = import nixpkgs {
    inherit system;
    config.allowUnfree = true;
  };

  evalHm = extraModules:
    home-manager.lib.homeManagerConfiguration {
      inherit pkgs;
      extraSpecialArgs = {
        inherit (flake) inputs;
        self = flake;
      };
      modules =
        [
          ../../../modules/home/mcp
          ../../../modules/home/skills
          ../../../modules/home/kilocode
          {
            home = {
              username = "ahsan";
              homeDirectory = "/home/ahsan";
              stateVersion = "27.05";
            };
          }
        ]
        ++ extraModules;
    };

  defaultCfg = (evalHm []).config;

  strictSplitCfg =
    (evalHm [
      {
        nixDots.skills = {
          targets = {
            kilo.enable = true;
            claude.enable = true;
          };
          approved.differential-review.agents = lib.mkForce ["antigravity"];
        };
        nixDots.kilocode.defaultSkillPolicy = "deny";
      }
    ]).config;

  askSplitCfg =
    (evalHm [
      {
        nixDots.skills.approved.differential-review.agents = lib.mkForce ["antigravity"];
      }
    ]).config;

  immutableKiloCfg =
    (evalHm [
      {
        nixDots.kilocode.mutableSettings = false;
      }
    ]).config;

  symlinkTreeCfg =
    (evalHm [
      {
        nixDots.skills.deploymentMode = "symlink-tree";
      }
    ]).config;

  emptyAntigravityCfg =
    (evalHm [
      {
        nixDots.skills.approved = lib.mkForce {
          nix-language = {
            source = "nix-skills";
            agents = ["kilo"];
            license = "MIT";
            reviewedRev = "f5c8e8b3b3255e323e5b84192d0b6ed2e79ef4f4";
          };
        };
      }
    ]).config;

  disabledCfg =
    (evalHm [
      {
        nixDots.skills.enable = false;
      }
    ]).config;

  badRevCfg =
    (evalHm [
      {
        nixDots.skills.approved.nix-language.reviewedRev = lib.mkForce "0000000000000000000000000000000000000000";
      }
    ]).config;

  unknownSourceCfg =
    (evalHm [
      {
        nixDots.skills.approved.bad-src = {
          source = "nonexistent-source";
          agents = ["antigravity"];
          license = "MIT";
          reviewedRev = "deadbeef";
        };
      }
    ]).config;

  emptyAgentsCfg =
    (evalHm [
      {
        nixDots.skills.approved.nix-language.agents = lib.mkForce [];
      }
    ]).config;

  missingLocalCfg =
    (evalHm [
      {
        nixDots.skills.approved.ghost-local = {
          source = "local";
          agents = ["antigravity"];
          license = "MIT";
          reviewedRev = "local";
        };
      }
    ]).config;

  failedAssertions = cfg:
    map (a: a.message) (builtins.filter (a: !a.assertion) cfg.assertions);

  failsEval = cfg:
    !(builtins.tryEval (failedAssertions cfg)).success;

  expectedApprovedSorted = [
    "code-review-and-quality"
    "differential-review"
    "home-manager"
    "nix-language"
    "nix-workflow"
    "nixos-operations"
    "nixpkgs-development"
    "source-driven-development"
  ];

  removedSkillIds = [
    "ponytail"
    "ponytail-review"
    "caveman"
    "ultracave"
    "caveman-commit"
    "caveman-review"
    "systematic-debugging"
    "verification-before-completion"
    "test-driven-development"
    "brainstorming"
    "writing-plans"
    "find-skills"
    "emacs-lisp"
    "nix-flakes"
  ];

  skillsManifest = builtins.fromJSON defaultCfg.home.file.".gemini/config/skills.json".text;
  strictManifest = builtins.fromJSON strictSplitCfg.home.file.".gemini/config/skills.json".text;
  emptyManifest = builtins.fromJSON emptyAntigravityCfg.home.file.".gemini/config/skills.json".text;

  defaultKiloData = defaultCfg.xdg.configFile."kilo/home-manager.json".source.passthru.data;
  strictKiloData = strictSplitCfg.xdg.configFile."kilo/home-manager.json".source.passthru.data;
  askSplitKiloData = askSplitCfg.xdg.configFile."kilo/home-manager.json".source.passthru.data;
  disabledKiloData = disabledCfg.xdg.configFile."kilo/home-manager.json".source.passthru.data;

  pkgNames = cfg: map (p: p.pname or p.name) cfg.home.packages;
  hasPkg = cfg: name: builtins.elem name (pkgNames cfg);
in
  # 1. Zero assertion failures across valid configurations.
  assert failedAssertions defaultCfg == [];
  assert failedAssertions strictSplitCfg == [];
  assert failedAssertions askSplitCfg == [];
  assert failedAssertions immutableKiloCfg == [];
  assert failedAssertions symlinkTreeCfg == [];
  assert failedAssertions emptyAntigravityCfg == [];
  assert failedAssertions disabledCfg == [];
  # 2. Default enabled state: zero warnings, atomic-link builds via library directly,
  #    and `symlink-tree` delegates cleanly to `programs.agent-skills` with strict allowlist.
  assert defaultCfg.warnings == [];
  assert symlinkTreeCfg.warnings == [];
  assert !defaultCfg.programs.agent-skills.enable;
  assert symlinkTreeCfg.programs.agent-skills.enable;
  assert symlinkTreeCfg.programs.agent-skills.skills.enableAll == false;
  assert symlinkTreeCfg.programs.agent-skills.skills.enable == [];
  assert defaultCfg.nixDots.skills.resolved.allIds == expectedApprovedSorted;
  assert defaultCfg.nixDots.skills.resolved.antigravityIds == expectedApprovedSorted;
  assert defaultCfg.nixDots.skills.resolved.kiloIds == expectedApprovedSorted;
  assert defaultCfg.nixDots.skills.resolved.kiloDeniedIds == [];
  assert !(defaultCfg.nixDots.skills.resolved ? opencodeIds);
  assert builtins.all (s: symlinkTreeCfg.programs.agent-skills.skills.explicit ? ${s}) expectedApprovedSorted;
  assert builtins.all (s: symlinkTreeCfg.programs.agent-skills.catalog ? ${s}) expectedApprovedSorted;
  assert builtins.all (s: !(builtins.elem s defaultCfg.nixDots.skills.resolved.allIds)) removedSkillIds;
  # 3. Single atomic read-only symlink at `~/.agents/skills`; `kilo` and `claude` off by default.
  assert defaultCfg.home.file ? ".agents/skills";
  assert !(defaultCfg.home.file.".agents/skills".recursive or false);
  assert !(defaultCfg.home.file ? ".kilo/skills");
  assert !(defaultCfg.home.file ? ".claude/skills");
  # 4. Antigravity manifest uses absolute path (no `~`) + exact `include_only` allowlist.
  assert defaultCfg.home.file ? ".gemini/config/skills.json";
  assert skillsManifest.entries
  == [
    {
      path = "/home/ahsan/.agents/skills";
      include_only = expectedApprovedSorted;
    }
  ];
  # 5. Activation hooks registered for stray-dir audit and backup cleanup.
  assert defaultCfg.home.activation ? agentSkillsAuditStrayDirs;
  assert defaultCfg.home.activation ? agentSkillsCleanHmBackups;
  # 6. Kilo Code CLI declarative config, global `AGENTS.md`, `KILO_CONFIG`, `permission.skill`, and MCPs.
  assert hasPkg defaultCfg "kilocode-cli";
  assert hasPkg defaultCfg "pdfvision";
  assert !(hasPkg defaultCfg "opencode2");
  assert !defaultCfg.programs.opencode.enable;
  assert defaultCfg.home.sessionVariables.KILO_CONFIG == "${defaultCfg.xdg.configHome}/kilo/home-manager.json";
  assert defaultCfg.systemd.user.sessionVariables.KILO_CONFIG == "${defaultCfg.xdg.configHome}/kilo/home-manager.json";
  assert defaultCfg.xdg.configFile ? "kilo/AGENTS.md";
  assert !(defaultCfg.xdg.configFile ? "kilo/kilo.json");
  assert immutableKiloCfg.xdg.configFile ? "kilo/kilo.json";
  assert !(immutableKiloCfg.home.sessionVariables ? KILO_CONFIG);
  assert defaultKiloData.permission.skill == ({"*" = "ask";} // lib.genAttrs expectedApprovedSorted (_: "allow"));
  assert defaultKiloData.mcp.nixos.type == "local";
  assert defaultKiloData.mcp.nixos.enabled == true;
  assert lib.hasSuffix "/bin/uvx" (builtins.head defaultKiloData.mcp.nixos.command);
  assert builtins.tail defaultKiloData.mcp.nixos.command == ["mcp-nixos"];
  assert defaultKiloData.mcp.pdfvision.type == "local";
  assert defaultKiloData.mcp.pdfvision.enabled == true;
  # 7. Strict split config: `deny` wildcard, opt-in kilo/claude, Antigravity-only skill excluded from Kilo.
  assert strictSplitCfg.home.file ? ".kilo/skills";
  assert strictSplitCfg.home.file ? ".claude/skills";
  assert builtins.elem "differential-review" (builtins.head strictManifest.entries).include_only;
  assert !(builtins.elem "differential-review" strictSplitCfg.nixDots.skills.resolved.kiloIds);
  assert strictKiloData.permission.skill."*" == "deny";
  assert !(strictKiloData.permission.skill ? differential-review);
  # 8. Ask split config: Antigravity-only skill explicitly denied in Kilo so it stays hidden.
  assert askSplitKiloData.permission.skill."*" == "ask";
  assert askSplitKiloData.permission.skill.differential-review == "deny";
  # 9. `symlink-tree` fallback delegates cleanly to `programs.agent-skills.targets.agents`.
  assert symlinkTreeCfg.programs.agent-skills.targets.agents.enable;
  assert symlinkTreeCfg.programs.agent-skills.targets.agents.structure == "symlink-tree";
  # 10. Empty Antigravity allowlist emits `entries = []` (never an empty `include_only`).
  assert emptyManifest.entries == [];
  # 11. Disabled skills module omits manifest + `.agents/skills` and leaves Kilo with zero `allow` rules.
  assert !disabledCfg.programs.agent-skills.enable;
  assert !(disabledCfg.home.file ? ".gemini/config/skills.json");
  assert !(disabledCfg.home.file ? ".agents/skills");
  assert disabledCfg.nixDots.skills.resolved.allIds == [];
  assert disabledKiloData.permission.skill == {"*" = "ask";};
  # 12. Negative assertions: bad rev, unknown source, empty agents, missing local SKILL.md.
  assert failsEval badRevCfg;
  assert failsEval unknownSourceCfg;
  assert failsEval emptyAgentsCfg;
  assert failsEval missingLocalCfg; true
