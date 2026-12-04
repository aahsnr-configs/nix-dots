# Declarative Antigravity plugins and curated on-demand skills under `~/.gemini/config/plugins/`.
# Plain-English summary:
# - Every plugin is deployed as an atomic symlink or `pkgs.linkFarm` directory so unlisted or
#   removed skills/files can never linger on disk.
# - Cleans stale `*.hm-bak` entries inside `~/.gemini/config/plugins/` after link generation so
#   Home Manager's `backupFileExtension = "hm-bak"` never causes Antigravity to load duplicates.
{
  config,
  inputs,
  lib,
  pkgs,
  ...
}: let
  cfg = config.nixDots.antigravity;
  pcfg = cfg.plugins;
  system = pkgs.stdenv.hostPlatform.system;
  llmPackages = inputs.llm-agents-nix.packages.${system};
  inherit (llmPackages) pdfvision rtk;
  leanCtx = llmPackages.lean-ctx;

  pluginsDir = ".gemini/config/plugins";

  mkJsonFile = name: data: pkgs.writeText name (builtins.toJSON data);

  # Curated allowlists for skill packs; `includeRules` stays opt-in to avoid
  # always-on prompt bloat and conflicting style rules across packs.
  selectedSkillPacks =
    lib.optionalAttrs pcfg.ponytail {
      ponytail = {
        src = inputs.ponytail;
        description = "Selected ponytail coding and code-review skills";
        skills = [
          "ponytail"
          "ponytail-review"
        ];
        includeRules = false;
        rulesSource = "${inputs.ponytail}/AGENTS.md";
      };
    }
    // lib.optionalAttrs pcfg.caveman {
      caveman = {
        src = inputs.caveman;
        description = "Selected caveman voice, commit, and code-review skills";
        skills = [
          "caveman"
          "ultracave"
          "caveman-commit"
          "caveman-review"
        ];
        includeRules = false;
        rulesSource = "${inputs.caveman}/src/rules/caveman-activate.md";
      };
    }
    // lib.optionalAttrs pcfg.superpowers {
      superpowers = {
        src = inputs.superpowers;
        description = "Selected superpowers debugging, TDD, planning, and review skills";
        skills = [
          "systematic-debugging"
          "test-driven-development"
          "verification-before-completion"
          "brainstorming"
          "writing-plans"
          "requesting-code-review"
          "receiving-code-review"
        ];
        includeRules = false;
        rulesSource = null;
      };
    };

  mkSkillPlugin = name: {
    src,
    description,
    skills,
    includeRules ? false,
    rulesSource ? null,
  }:
    pkgs.linkFarm "antigravity-plugin-${name}" (
      [
        {
          name = "plugin.json";
          path = mkJsonFile "${name}-plugin.json" {
            inherit name description;
          };
        }
      ]
      ++ map (skill: {
        name = "skills/${skill}";
        path = "${src}/skills/${skill}";
      })
      skills
      ++ (
        if includeRules && rulesSource != null
        then [
          {
            name = "rules/AGENTS.md";
            path = rulesSource;
          }
        ]
        else []
      )
    );

  skillPluginFiles = builtins.listToAttrs (map (name: {
    name = "${pluginsDir}/${name}";
    value.source = mkSkillPlugin name selectedSkillPacks.${name};
  }) (builtins.attrNames selectedSkillPacks));

  # Native RTK Antigravity plugin: PreToolUse command rewriter + awareness rule.
  rtkPlugin = pkgs.linkFarm "antigravity-plugin-rtk" [
    {
      name = "plugin.json";
      path = mkJsonFile "rtk-plugin.json" {
        name = "rtk";
        version = "1.0.0";
        description = "Antigravity plugin for transparent command rewriting and token optimization using rtk";
      };
    }
    {
      name = "hooks.json";
      path = mkJsonFile "rtk-hooks.json" {
        rtk-rewrite = {
          enabled = true;
          PreToolUse = [
            {
              matcher = "run_command";
              hooks = [
                {
                  type = "command";
                  command = "${rtk}/bin/rtk hook antigravity";
                  timeout = 10;
                }
              ];
            }
          ];
        };
      };
    }
    {
      name = "rules/AGENTS.md";
      path = "${rtk}/libexec/rtk/hooks/rtk-awareness.md";
    }
  ];

  # pdfvision stdio MCP server exposed via its own plugin mcp_config.json.
  pdfvisionPlugin = pkgs.linkFarm "antigravity-plugin-pdfvision" [
    {
      name = "plugin.json";
      path = mkJsonFile "pdfvision-plugin.json" {
        name = "pdfvision";
        description = "PDF text, layout, search, and page image extraction MCP server for AI agents";
      };
    }
    {
      name = "mcp_config.json";
      path = mkJsonFile "pdfvision-mcp-config.json" {
        mcpServers.pdfvision = {
          command = "${pdfvision}/bin/pdfvision";
          args = ["mcp"];
        };
      };
    }
  ];

  # Workaround for mksglu/context-mode#1410 (spawn-cwd): Antigravity launches plugin MCP servers
  # with cwd set to the plugin directory, causing `context-mode` to reject the workspace root.
  contextModeLauncher = pkgs.writeShellScript "context-mode-plugin-launch" ''
    set -euo pipefail

    PLUGIN_DIR="$HOME/.gemini/config/plugins/context-mode"
    if [ -n "''${PWD:-}" ] && [ "$PWD" != "$PLUGIN_DIR" ] && [ -d "$PWD" ]; then
      cd "$PWD"
    elif [ -n "''${CONTEXT_MODE_FALLBACK_CWD:-}" ] && [ -d "$CONTEXT_MODE_FALLBACK_CWD" ]; then
      cd "$CONTEXT_MODE_FALLBACK_CWD"
    fi

    exec ${pkgs.nodejs}/bin/node ${inputs.context-mode}/server.mjs --agent gemini "$@"
  '';

  contextModeSkill = pkgs.writeText "context-mode-SKILL.md" ''
    ---
    name: context-mode
    description: "Routing rules for context-mode in Antigravity CLI. Use for indexing large files, logs, or web documentation into local SQLite FTS5 and retrieving focused snippets without bloating the context window."
    ---

    # Context Mode Routing Rules (Antigravity CLI)

    - **Large files, logs, or reference docs (for analysis, not editing):** Index server-side with `ctx_index(path: "...")` using a descriptive `source` label, then query with `ctx_search(queries: [...], source: "...")`. Never pass large inline file dumps via `content`.
    - **Web documentation or external URLs:** Use `ctx_fetch_and_index(url: "...")`, then retrieve relevant sections with `ctx_search`.
    - **Batching queries:** Combine related questions into a single `ctx_search(queries: [...])` call instead of making separate calls.
    - **Diagnostics & maintenance:** Use `ctx_stats` to inspect token savings, `ctx_doctor` to verify runtime health, and `ctx_purge` to clear stale indexes.
    - **Files you intend to edit:** Use native file reads or `agy-fast` rather than `ctx_search`.
  '';

  # context-mode v2.2.7 pre-built zero-node_modules bundle running on Node 24 (`node:sqlite`).
  contextModePlugin = pkgs.linkFarm "antigravity-plugin-context-mode" [
    {
      name = "plugin.json";
      path = mkJsonFile "context-mode-plugin.json" {
        name = "context-mode";
        version = "2.2.7";
        description = "Local SQLite FTS5 indexing and context-window saver for Antigravity";
      };
    }
    {
      name = "mcp_config.json";
      path = mkJsonFile "context-mode-mcp-config.json" {
        mcpServers."context-mode" = {
          command = "${contextModeLauncher}";
          args = [];
          excludeTools = [
            "ctx_execute"
            "ctx_execute_file"
            "ctx_batch_execute"
          ];
        };
      };
    }
    {
      name = "skills/context-mode/SKILL.md";
      path = contextModeSkill;
    }
  ];

  # lean-ctx MCP server + concise routing rules packaged as an Antigravity plugin.
  # Shell command rewriting stays owned by `rtk` so two PreToolUse hooks never collide.
  leanCtxRules = pkgs.writeText "lean-ctx-AGENTS.md" ''
    # lean-ctx Rules

    - File editing stays on the host's native edit tool (`lean-ctx` handles read/search/symbol/callgraph acceleration).
    - Exclusive `lean-ctx` tools with no native trigger: `ctx_compose` (search + read + symbols), `ctx_search(action=symbol)`, `ctx_search(action=semantic)`, `ctx_callgraph` (callers), and `ctx_session` (memory).
  '';

  leanCtxPlugin = pkgs.linkFarm "antigravity-plugin-lean-ctx" [
    {
      name = "plugin.json";
      path = mkJsonFile "lean-ctx-plugin.json" {
        name = "lean-ctx";
        description = "Token-compression, symbol search, callgraph, and semantic code search MCP server";
      };
    }
    {
      name = "mcp_config.json";
      path = mkJsonFile "lean-ctx-mcp-config.json" {
        mcpServers."lean-ctx" = {
          command = "${leanCtx}/bin/lean-ctx";
        };
      };
    }
    {
      name = "rules/AGENTS.md";
      path = leanCtxRules;
    }
  ];

  toolPluginFiles =
    lib.optionalAttrs pcfg.agyFast {
      "${pluginsDir}/agy-fast".source = inputs.agy-fast;
    }
    // lib.optionalAttrs pcfg.agyMemory {
      "${pluginsDir}/agy-memory".source = inputs.agy-memory;
    }
    // lib.optionalAttrs pcfg.contextMode {
      "${pluginsDir}/context-mode".source = contextModePlugin;
    }
    // lib.optionalAttrs pcfg.keenable {
      "${pluginsDir}/keenable".source = inputs.keenable;
    }
    // lib.optionalAttrs pcfg.keenableSelect {
      "${pluginsDir}/keenable-select".source = inputs.keenable-select;
    }
    // lib.optionalAttrs pcfg.leanCtx {
      "${pluginsDir}/lean-ctx".source = leanCtxPlugin;
    }
    // lib.optionalAttrs pcfg.pdfvision {
      "${pluginsDir}/pdfvision".source = pdfvisionPlugin;
    }
    // lib.optionalAttrs pcfg.rtk {
      "${pluginsDir}/rtk".source = rtkPlugin;
    };
in {
  config = lib.mkIf (cfg.enable && pcfg.enable) {
    home = {
      packages = lib.optional pcfg.leanCtx leanCtx;
      file = toolPluginFiles // skillPluginFiles;

      activation.antigravityCleanPluginBackups = lib.mkIf pcfg.cleanHmBackups (
        lib.hm.dag.entryAfter ["linkGeneration"] ''
          plugins_dir="${config.home.homeDirectory}/${pluginsDir}"
          if [ -d "$plugins_dir" ]; then
            for bak in "$plugins_dir"/*.hm-bak; do
              [ -e "$bak" ] || [ -L "$bak" ] || continue
              run rm -rf "$bak"
            done
          fi
        ''
      );
    };
  };
}
