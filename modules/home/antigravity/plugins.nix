# Declarative Antigravity core plugins under `~/.gemini/config/plugins/`.
# Plain-English summary:
# - Every core plugin is deployed as an individual read-only Nix symlink or `pkgs.linkFarm`
#   directory, keeping `~/.gemini/config/plugins/` writable so additional Marketplace plugins
#   coexist cleanly alongside Nix-managed plugins.
# - Wraps `agy-fast` and `agy-memory` to invoke Nix-pinned `${pkgs.nodejs}/bin/node`, shortens
#   `keenable-select`'s MCP server key (`keenable-select` -> `select`), bundles `herdr`'s
#   `PreInvocation` session-restore hook + `SKILL.md`, scopes `lean-ctx` strictly to MCP-only
#   (`enabledTools`), ships `pdfvision` with token-saving PDF routing rules, isolates `rtk`
#   as the sole `run_command` `PreToolUse` hook, and ships SVG logos so all 8 plugins pass
#   `agy plugin validate --strict`.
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
  inherit (llmPackages) herdr pdfvision rtk;
  leanCtx = llmPackages.lean-ctx;

  pluginsDir = ".gemini/config/plugins";
  jsonFormat = pkgs.formats.json {};
  tomlFormat = pkgs.formats.toml {};

  mkJsonFile = jsonFormat.generate;
  mkTomlFile = name: data:
    (tomlFormat.generate name data).overrideAttrs (old: {
      passthru = (old.passthru or {}) // {inherit data;};
    });

  nodeBin = "${pkgs.nodejs}/bin/node";

  # Wrap an upstream Node-based Antigravity plugin so `mcp_config.json` and `hooks.json`
  # invoke the Nix-pinned `pkgs.nodejs` store binary instead of relying on GUI `PATH`.
  wrapNodePlugin = name: src:
    pkgs.runCommandLocal "antigravity-plugin-${name}" {
      nativeBuildInputs = [pkgs.jq];
    } ''
      mkdir -p "$out"
      for entry in ${src}/* ${src}/.[!.]* ${src}/..?*; do
        [ -e "$entry" ] || continue
        base="$(basename "$entry")"
        if [ "$base" = "mcp_config.json" ] || [ "$base" = "hooks.json" ]; then
          continue
        fi
        ln -s "$entry" "$out/$base"
      done

      if [ -f ${src}/mcp_config.json ]; then
        jq --arg node ${lib.escapeShellArg nodeBin} '
          .mcpServers |= with_entries(
            if .value.command? == "node" then .value.command = $node else . end
          )
        ' ${src}/mcp_config.json > "$out/mcp_config.json"
      fi

      if [ -f ${src}/hooks.json ]; then
        jq --arg node ${lib.escapeShellArg nodeBin} '
          walk(
            if type == "object" and (.command? | type == "string") and (.command | startswith("node ")) then
              .command = ($node + (.command | ltrimstr("node")))
            else
              .
            end
          )
        ' ${src}/hooks.json > "$out/hooks.json"
      fi
    '';

  agyFastPlugin = wrapNodePlugin "agy-fast" inputs.agy-fast;
  agyMemoryPlugin = wrapNodePlugin "agy-memory" inputs.agy-memory;

  # Wrap `keenable-select` to shorten its MCP server key (`keenable-select` -> `select`),
  # keeping the full tool prefix (`mcp_keenable-select_select_`, 27 chars) within
  # Antigravity's strict 64-char tool-name budget while preserving OAuth and headers.
  keenableSelectPlugin =
    pkgs.runCommandLocal "antigravity-plugin-keenable-select" {
      nativeBuildInputs = [pkgs.jq];
    } ''
      mkdir -p "$out"
      for entry in ${inputs.keenable-select}/* ${inputs.keenable-select}/.[!.]* ${inputs.keenable-select}/..?*; do
        [ -e "$entry" ] || continue
        base="$(basename "$entry")"
        if [ "$base" = "mcp_config.json" ]; then
          continue
        fi
        ln -s "$entry" "$out/$base"
      done

      jq '
        if (.mcpServers | has("keenable-select")) then
          .mcpServers = ((.mcpServers | del(.["keenable-select"])) + { select: .mcpServers["keenable-select"] })
        else
          .
        end
      ' ${inputs.keenable-select}/mcp_config.json > "$out/mcp_config.json"
    '';

  rtkLogo = pkgs.writeText "rtk-logo.svg" ''
    <svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 128 128" width="128" height="128">
      <rect x="12" y="12" width="104" height="104" rx="24" fill="#0F766E"/>
      <path d="M36 46 L58 64 L36 82" fill="none" stroke="#F8FAFC" stroke-width="10" stroke-linecap="round" stroke-linejoin="round"/>
      <line x1="66" y1="82" x2="92" y2="82" stroke="#5EEAD4" stroke-width="10" stroke-linecap="round"/>
    </svg>
  '';

  pdfvisionLogo = pkgs.writeText "pdfvision-logo.svg" ''
    <svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 128 128" width="128" height="128">
      <rect x="12" y="12" width="104" height="104" rx="24" fill="#B91C1C"/>
      <path d="M40 30 H72 L88 46 V98 H40 Z" fill="none" stroke="#F8FAFC" stroke-width="7" stroke-linejoin="round"/>
      <path d="M72 30 V46 H88" fill="none" stroke="#F8FAFC" stroke-width="7" stroke-linejoin="round"/>
      <circle cx="62" cy="70" r="11" fill="none" stroke="#FDE68A" stroke-width="7"/>
      <line x1="70" y1="78" x2="80" y2="88" stroke="#FDE68A" stroke-width="7" stroke-linecap="round"/>
    </svg>
  '';

  leanCtxLogo = pkgs.writeText "lean-ctx-logo.svg" ''
    <svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 128 128" width="128" height="128">
      <rect x="12" y="12" width="104" height="104" rx="24" fill="#4338CA"/>
      <line x1="42" y1="44" x2="86" y2="44" stroke="#C7D2FE" stroke-width="6"/>
      <line x1="42" y1="44" x2="64" y2="86" stroke="#C7D2FE" stroke-width="6"/>
      <line x1="86" y1="44" x2="64" y2="86" stroke="#C7D2FE" stroke-width="6"/>
      <circle cx="42" cy="44" r="10" fill="#F8FAFC"/>
      <circle cx="86" cy="44" r="10" fill="#F8FAFC"/>
      <circle cx="64" cy="86" r="11" fill="#38BDF8"/>
    </svg>
  '';

  herdrLogo = pkgs.writeText "herdr-logo.svg" ''
    <svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 128 128" width="128" height="128">
      <rect x="12" y="12" width="104" height="104" rx="24" fill="#1E293B"/>
      <rect x="28" y="32" width="24" height="64" rx="6" fill="#38BDF8"/>
      <rect x="60" y="32" width="40" height="28" rx="6" fill="#F8FAFC"/>
      <rect x="60" y="68" width="40" height="28" rx="6" fill="#A78BFA"/>
    </svg>
  '';

  # Pin `bash` and `python3` in Herdr's upstream Antigravity session-reporting hook script
  # and mark it executable so the plugin works regardless of runtime `PATH`.
  herdrHookScript = pkgs.runCommandLocal "herdr-agent-state.sh" {} ''
    install -m755 ${herdr}/share/herdr/integrations/antigravity_cli/herdr-agent-state.sh "$out"
    substituteInPlace "$out" \
      --replace-fail '#!/bin/sh' '#!${pkgs.bash}/bin/bash' \
      --replace-fail 'command -v python3' 'command -v ${pkgs.python3}/bin/python3' \
      --replace-fail "python3 -c '" "${pkgs.python3}/bin/python3 -c '"
  '';

  # Native Herdr Antigravity plugin: PreInvocation session-restore hook + bundled Herdr SKILL.md.
  herdrPlugin = pkgs.linkFarm "antigravity-plugin-herdr" [
    {
      name = "plugin.json";
      path = mkJsonFile "herdr-plugin.json" {
        name = "herdr";
        version = herdr.version or "0.0.0";
        description = "Herdr session-restore hook (agy --conversation) and agent pane-control skill";
        logo = "assets/logo.svg";
      };
    }
    {
      name = "assets/logo.svg";
      path = herdrLogo;
    }
    {
      name = "hooks/herdr-agent-state.sh";
      path = herdrHookScript;
    }
    {
      name = "hooks.json";
      path = mkJsonFile "herdr-hooks.json" {
        herdr = {
          PreInvocation = [
            {
              type = "command";
              command = "./hooks/herdr-agent-state.sh session";
              timeout = 10;
            }
          ];
        };
      };
    }
    {
      name = "skills/herdr/SKILL.md";
      path = "${herdr}/share/skills/herdr/herdr/SKILL.md";
    }
  ];

  # Native RTK Antigravity plugin: PreToolUse command rewriter + awareness rule.
  rtkPlugin = pkgs.linkFarm "antigravity-plugin-rtk" [
    {
      name = "plugin.json";
      path = mkJsonFile "rtk-plugin.json" {
        name = "rtk";
        version = rtk.version or "1.0.0";
        description = "Antigravity plugin for transparent command rewriting and token optimization using rtk";
        logo = "assets/logo.svg";
      };
    }
    {
      name = "assets/logo.svg";
      path = rtkLogo;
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

  # pdfvision stdio MCP server + token-saving routing rules.
  pdfvisionRules = pkgs.writeText "pdfvision-AGENTS.md" ''
    # pdfvision Routing Rules (Token-Efficient PDF Ingestion)

    - For multi-page (>3 pages), text-heavy, searchable, or figure/table-cropped PDFs, prefer `pdfvision_pdfvision` over native `read_file`:
      - Call `read_pdf` without `pages` first for a compact document map and per-page quality flags.
      - Use `search_pdf` for server-side keyword/regex lookup across large PDFs instead of paginating full pages into context.
      - Use `render_pdf(ref)` to crop only the target figure or table instead of loading full-page images (avoids vision token bloat and >150k image TTFT cliffs).
    - Reserve native `read_file(DocumentOptions: { ContentLayers: ["page_image"] })` for short (1-3 page) purely visual/scanned PDFs or pages `pdfvision` flags as scanned/broken-font.
  '';

  pdfvisionPlugin = pkgs.linkFarm "antigravity-plugin-pdfvision" [
    {
      name = "plugin.json";
      path = mkJsonFile "pdfvision-plugin.json" {
        name = "pdfvision";
        version = pdfvision.version or "0.0.0";
        description = "Token-efficient PDF document map, server-side search, clean text, and cropped figure rendering MCP server";
        logo = "assets/logo.svg";
      };
    }
    {
      name = "assets/logo.svg";
      path = pdfvisionLogo;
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
    {
      name = "rules/AGENTS.md";
      path = pdfvisionRules;
    }
  ];

  # lean-ctx MCP server scoped strictly to unique code-intelligence tools (no shell hooks, no proxy).
  # Shell command rewriting stays owned by `rtk`.
  leanCtxRules = pkgs.writeText "lean-ctx-AGENTS.md" ''
    # lean-ctx Rules (Scoped MCP-Only)

    - Use `lean-ctx_lean-ctx` exclusively for `ctx_compose` (search + read + symbols), `ctx_callgraph` (callers/impact), and `ctx_search(action="symbol"|"semantic")`.
    - File reads, literal/regex search, edits, and checks stay on native `read_file` / `edit_file`, `agy-fast`, and `rtk`.
    - Never enable `lean-ctx` shell hooks alongside `rtk`.
  '';

  leanCtxPlugin = pkgs.linkFarm "antigravity-plugin-lean-ctx" [
    {
      name = "plugin.json";
      path = mkJsonFile "lean-ctx-plugin.json" {
        name = "lean-ctx";
        version = leanCtx.version or "0.0.0";
        description = "Scoped symbol search, callgraph, and ranked code-bundle MCP server";
        logo = "assets/logo.svg";
      };
    }
    {
      name = "assets/logo.svg";
      path = leanCtxLogo;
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
      "${pluginsDir}/agy-fast".source = agyFastPlugin;
    }
    // lib.optionalAttrs pcfg.agyMemory {
      "${pluginsDir}/agy-memory".source = agyMemoryPlugin;
    }
    // lib.optionalAttrs pcfg.herdr {
      "${pluginsDir}/herdr".source = herdrPlugin;
    }
    // lib.optionalAttrs pcfg.keenable {
      "${pluginsDir}/keenable".source = inputs.keenable;
    }
    // lib.optionalAttrs pcfg.keenableSelect {
      "${pluginsDir}/keenable-select".source = keenableSelectPlugin;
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
          plugins_dir=${lib.escapeShellArg "${config.home.homeDirectory}/${pluginsDir}"}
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
