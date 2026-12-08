# Declarative Antigravity tool/MCP/hook plugins under `~/.gemini/config/plugins/`.
# Plain-English summary:
# - Every plugin is deployed as an atomic symlink or `pkgs.linkFarm` directory so unlisted or
#   removed files can never linger on disk.
# - Shared cross-agent skills live in `modules/home/skills/approved.nix` and are
#   discovered via `~/.gemini/config/skills.json` (`include_only`).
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
  jsonFormat = pkgs.formats.json {};
  tomlFormat = pkgs.formats.toml {};

  mkJsonFile = name: data:
    (jsonFormat.generate name data).overrideAttrs (old: {
      passthru = (old.passthru or {}) // {inherit data;};
    });
  mkTomlFile = name: data:
    (tomlFormat.generate name data).overrideAttrs (old: {
      passthru = (old.passthru or {}) // {inherit data;};
    });

  # Native RTK Antigravity plugin: PreToolUse command rewriter + awareness rule.
  rtkPlugin = pkgs.linkFarm "antigravity-plugin-rtk" [
    {
      name = "plugin.json";
      path = mkJsonFile "rtk-plugin.json" {
        name = "rtk";
        version = rtk.version or "1.0.0";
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
        version = pdfvision.version or "0.0.0";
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
  # with cwd set to `~/.gemini/config/plugins/context-mode`. Avoid leaving cwd inside the plugin
  # directory by moving to `CONTEXT_MODE_FALLBACK_CWD`, `OLDPWD`, or `$HOME` when needed.
  contextModeLauncher = pkgs.writeShellApplication {
    name = "context-mode-plugin-launch";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.nodejs
    ];
    text = ''
      plugin_dir="$HOME/.gemini/config/plugins/context-mode"
      plugin_real="$(readlink -f -- "$plugin_dir" 2>/dev/null || printf '%s' "$plugin_dir")"
      pkg_real="$(readlink -f -- "${inputs.context-mode}" 2>/dev/null || printf '%s' "${inputs.context-mode}")"

      is_plugin_dir() {
        local candidate="$1"
        local real
        real="$(readlink -f -- "$candidate" 2>/dev/null || printf '%s' "$candidate")"
        [ "$candidate" = "$plugin_dir" ] || [ "$real" = "$plugin_real" ] || [ "$real" = "$pkg_real" ]
      }

      if [ -n "''${PWD:-}" ] && [ -d "$PWD" ] && ! is_plugin_dir "$PWD"; then
        cd -- "$PWD"
      elif [ -n "''${CONTEXT_MODE_FALLBACK_CWD:-}" ] && [ -d "$CONTEXT_MODE_FALLBACK_CWD" ] && ! is_plugin_dir "$CONTEXT_MODE_FALLBACK_CWD"; then
        cd -- "$CONTEXT_MODE_FALLBACK_CWD"
      elif [ -n "''${OLDPWD:-}" ] && [ -d "$OLDPWD" ] && ! is_plugin_dir "$OLDPWD"; then
        cd -- "$OLDPWD"
      else
        cd -- "$HOME"
      fi

      exec node "${inputs.context-mode}/server.mjs" --agent gemini "$@"
    '';
  };

  contextModeSkill = pkgs.writeText "context-mode-SKILL.md" ''
    ---
    name: context-mode
    description: "Routing rules for context-mode in Antigravity CLI. Use for indexing large files, logs, or web documentation into local SQLite FTS5 and retrieving focused snippets without bloating the context window."
    ---

    # Context Mode Routing Rules (Antigravity CLI)

    - **Large files, logs, or reference docs (for analysis, not editing):** Index first with `ctx_index(path: "...")` (or `content:` / `url:`, optional `source:`), then query with `ctx_search(queries: [...])` (optional `scope`, `source`, `offset`, `sort`, `after`) to retrieve focused snippets without dumping whole files into context.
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
        mcpServers.context-mode = {
          command = "${contextModeLauncher}/bin/context-mode-plugin-launch";
          args = [];
          disabledTools = [
            "ctx_execute"
            "ctx_batch"
          ];
        };
      };
    }
    {
      name = "skills/context-mode/SKILL.md";
      path = contextModeSkill;
    }
  ];

  # lean-ctx MCP server scoped strictly to unique code-intelligence tools (no shell hooks, no proxy).
  # Shell command rewriting stays owned by `rtk`; wire-level folding stays owned by `bili`.
  leanCtxRules = pkgs.writeText "lean-ctx-AGENTS.md" ''
    # lean-ctx Rules (Scoped MCP-Only)

    - Use `lean-ctx_lean-ctx` exclusively for `ctx_compose` (search + read + symbols), `ctx_callgraph` (callers/impact), and `ctx_search(action="symbol"|"semantic")`.
    - File reads, literal/regex search, edits, and checks stay on native `read_file` / `edit_file`, `agy-fast`, and `rtk`.
    - Never enable `lean-ctx proxy` alongside `billion-context` (`bili`) or `lean-ctx` shell hooks alongside `rtk`.
  '';

  leanCtxPlugin = pkgs.linkFarm "antigravity-plugin-lean-ctx" [
    {
      name = "plugin.json";
      path = mkJsonFile "lean-ctx-plugin.json" {
        name = "lean-ctx";
        version = leanCtx.version or "0.0.0";
        description = "Scoped symbol search, callgraph, and ranked code-bundle MCP server";
      };
    }
    {
      name = "mcp_config.json";
      path = mkJsonFile "lean-ctx-mcp-config.json" {
        mcpServers.lean-ctx = {
          command = "${leanCtx}/bin/lean-ctx";
          env = {
            LEAN_CTX_HOOK_MODE = "mcp";
            LEAN_CTX_SHADOW_MODE = "false";
            LEAN_CTX_RULES_INJECTION = "off";
            LEAN_CTX_COMPRESSION = "off";
            LEAN_CTX_NO_UPDATE_CHECK = "1";
          };
          enabledTools = [
            "ctx_compose"
            "ctx_callgraph"
            "ctx_search"
          ];
        };
      };
    }
    {
      name = "rules/AGENTS.md";
      path = leanCtxRules;
    }
  ];

  # Declarative RTK defaults: lowest awareness verbosity (hook rewrites transparently), telemetry off.
  rtkConfig = {
    awareness.level = "default";
    telemetry.enabled = false;
    retriever.mode = "sqlite";
    hooks.exclude_commands = [];
  };

  # Declarative lean-ctx defaults: MCP-only, disable overlapping tools and automatic rule/hook mutation.
  leanCtxConfig = {
    hook_mode = "mcp";
    shadow_mode = false;
    rules_injection = "off";
    compression_level = "off";
    prefer_native_editor = true;
    disabled_tools = [
      "ctx_call"
      "ctx_shell"
      "shell"
      "ctx_read"
      "ctx_expand"
      "ctx_glob"
      "ctx_tree"
      "ctx_session"
      "ctx_execute"
      "ctx_edit"
      "ctx_patch"
    ];
    setup = {
      auto_inject_rules = false;
      auto_inject_skills = false;
      auto_update_mcp = false;
      manage_hooks = false;
    };
    telemetry = {
      enabled = false;
      preference = "explicitly_disabled";
    };
  };

  # Warn if effective permissions (`cli.permissions` or `cli.settings.permissions`) define
  # `command(...)` rules without `rtk` twins (upstream rtk#4916).
  cliPermissionsClean = lib.optionalAttrs (cfg.cli.permissions != null) (
    lib.filterAttrs (_: v: v != null) cfg.cli.permissions
  );
  settingsPermissions =
    if (cfg.cli.settings ? permissions) && builtins.isAttrs cfg.cli.settings.permissions
    then cfg.cli.settings.permissions
    else {};
  effectivePermissions = lib.recursiveUpdate cliPermissionsClean settingsPermissions;

  missingRtkPermissionTwins = listName: rules: let
    cmdRules =
      builtins.filter (
        r: lib.hasPrefix "command(" r && !(lib.hasPrefix "command(rtk " r) && r != "command(rtk)"
      )
      rules;
    twinOf = r: "command(rtk " + lib.removePrefix "command(" r;
    missing = builtins.filter (r: !(builtins.elem (twinOf r) rules)) cmdRules;
  in
    lib.optional (missing != []) ''
      nixDots.antigravity: effective `permissions.${listName}` contains command rules without `rtk` twins while `plugins.rtk = true` (Antigravity evaluates permissions after `rtk hook antigravity` rewrites `CommandLine`; upstream rtk#4916). Missing twins: ${lib.concatStringsSep ", " (map twinOf missing)}.
    '';

  rtkPermissionWarnings = lib.optionals (pcfg.rtk && cfg.cli.enable && effectivePermissions != {}) (
    (lib.optionals (builtins.isList (effectivePermissions.allow or null)) (missingRtkPermissionTwins "allow" effectivePermissions.allow))
    ++ (lib.optionals (builtins.isList (effectivePermissions.ask or null)) (missingRtkPermissionTwins "ask" effectivePermissions.ask))
    ++ (lib.optionals (builtins.isList (effectivePermissions.deny or null)) (missingRtkPermissionTwins "deny" effectivePermissions.deny))
  );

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
    warnings = rtkPermissionWarnings;

    home = {
      packages =
        lib.optional pcfg.leanCtx leanCtx
        ++ lib.optional pcfg.pdfvision pdfvision
        ++ lib.optional pcfg.rtk rtk;
      file = toolPluginFiles;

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

    xdg.configFile =
      lib.optionalAttrs pcfg.rtk {
        "rtk/config.toml".source = mkTomlFile "rtk-config.toml" rtkConfig;
      }
      // lib.optionalAttrs pcfg.leanCtx {
        "lean-ctx/config.toml".source = mkTomlFile "lean-ctx-config.toml" leanCtxConfig;
      };
  };
}
