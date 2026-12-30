# Pure evaluation suite for Antigravity (Hy4ri/antigravity-flake + core plugins + mutable CLI/MCP settings)
# and llm-agents Home Manager modules.
# Imported both by `checks.x86_64-linux.eval-agent-home` (pure) and
# `tests/agent-home-modules.nix` (backward-compatible standalone CLI entrypoint).
{flake}: let
  inherit (flake.inputs) home-manager nixpkgs;
  inherit (nixpkgs) lib;
  system = "x86_64-linux";
  pkgs = import nixpkgs {
    inherit system;
    config.allowUnfree = true;
    overlays = [
      flake.inputs.antigravity-flake.overlays.antigravity
      flake.inputs.antigravity-flake.overlays.antigravity-cli
    ];
  };

  evalHmBase = baseModules: extraModules:
    home-manager.lib.homeManagerConfiguration {
      inherit pkgs;
      extraSpecialArgs = {
        inherit (flake) inputs;
        self = flake;
      };
      modules =
        baseModules
        ++ [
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

  evalHm = evalHmBase [
    ../../../modules/home/mcp
    ../../../modules/home/antigravity
    ../../../modules/home/llm-agents
  ];

  defaultCfg = (evalHm []).config;
  standaloneCfg = (evalHmBase [../../../modules/home/antigravity] []).config;

  defaultModelCfg =
    (evalHm [
      {
        nixDots.antigravity.cli.defaultModel = "gemini-2.5-pro";
      }
    ]).config;

  disabledCfg =
    (evalHmBase [../../../modules/home/antigravity] [
      {
        nixDots.antigravity.enable = false;
      }
    ]).config;

  minimalDisabledCfg =
    (evalHmBase [../../../modules/home/antigravity] [
      {
        nixDots.antigravity = {
          desktop.enable = false;
          cli.enable = false;
          plugins.enable = false;
        };
      }
    ]).config;

  rtkWarnMissingCfg =
    (evalHm [
      {
        nixDots.antigravity.cli.permissions.deny = ["command(git reset --hard*)"];
      }
    ]).config;

  rtkWarnMatchedCfg =
    (evalHm [
      {
        nixDots.antigravity.cli.permissions.deny = [
          "command(git reset --hard*)"
          "command(rtk git reset --hard*)"
        ];
      }
    ]).config;

  rtkWarnSettingsPermsCfg =
    (evalHm [
      {
        nixDots.antigravity.cli.settings.permissions.ask = ["command(git push*)"];
      }
    ]).config;

  shadowedPermsNoPluginsCfg =
    (evalHm [
      {
        nixDots.antigravity = {
          plugins.enable = false;
          cli = {
            permissions.deny = ["command(rm -rf*)"];
            settings.permissions.deny = ["command(git push --force*)"];
          };
        };
      }
    ]).config;

  noNodePluginsCfg =
    (evalHmBase [../../../modules/home/antigravity] [
      {
        nixDots.antigravity.plugins = {
          agyFast = false;
          agyMemory = false;
          rtk = true;
        };
      }
    ]).config;

  herdrDefaultCfg = (evalHmBase [../../../modules/home/herdr] []).config;

  herdrDisabledCfg =
    (evalHmBase [../../../modules/home/herdr] [
      {
        nixDots.herdr.enable = false;
      }
    ]).config;

  herdrNoIntegrationsCfg =
    (evalHmBase [../../../modules/home/herdr] [
      {
        nixDots.herdr = {
          directChords.enable = false;
          shellAliases.enable = false;
          integrations = {
            kilo.enable = false;
          };
        };
      }
    ]).config;

  herdrCfgData = herdrDefaultCfg.xdg.configFile."herdr/config.toml".source.passthru.data;
  herdrNoDirectCfgData = herdrNoIntegrationsCfg.xdg.configFile."herdr/config.toml".source.passthru.data;

  pluginsSrc = builtins.readFile ../../../modules/home/antigravity/plugins.nix;
  rtkCfgData = defaultCfg.xdg.configFile."rtk/config.toml".source.passthru.data;
  leanCtxCfgData = defaultCfg.xdg.configFile."lean-ctx/config.toml".source.passthru.data;
  kilocodeAgentsMd = builtins.readFile ../../../modules/home/kilocode/AGENTS.md;

  pkgNames = cfg: map (p: p.pname or p.name) cfg.home.packages;
  hasPkg = cfg: name: builtins.elem name (pkgNames cfg);
  pluginFileNames = cfg:
    builtins.filter (n: lib.hasPrefix ".gemini/config/plugins/" n) (builtins.attrNames cfg.home.file);
  failedAssertions = cfg:
    map (a: a.message) (builtins.filter (a: !a.assertion) cfg.assertions);
in
  # Zero Home Manager assertion failures across all configurations.
  assert failedAssertions defaultCfg == [];
  assert failedAssertions standaloneCfg == [];
  assert failedAssertions defaultModelCfg == [];
  assert failedAssertions disabledCfg == [];
  assert failedAssertions minimalDisabledCfg == [];
  assert failedAssertions herdrDefaultCfg == [];
  assert failedAssertions herdrDisabledCfg == [];
  assert failedAssertions herdrNoIntegrationsCfg == [];
  # Top-level disable leaves zero Antigravity packages, env vars, plugins, or activations.
  assert !(hasPkg disabledCfg "antigravity");
  assert !(hasPkg disabledCfg "antigravity-cli");
  assert !(hasPkg disabledCfg "libsecret");
  assert !(hasPkg disabledCfg "nodejs");
  assert !(hasPkg disabledCfg "rtk");
  assert !(hasPkg disabledCfg "lean-ctx");
  assert !(hasPkg disabledCfg "pdfvision");
  assert !(disabledCfg.home.sessionVariables ? AGY_CLI_DISABLE_AUTO_UPDATE);
  assert !(disabledCfg.systemd.user.sessionVariables ? AGY_CLI_DISABLE_AUTO_UPDATE);
  assert !disabledCfg.programs.antigravity-cli.enable;
  assert pluginFileNames disabledCfg == [];
  assert !(disabledCfg.home.activation ? antigravityCleanPluginBackups);
  # Default packages from Hy4ri/antigravity-flake + core plugin runtime deps + shared MCP + llm-agents.
  assert hasPkg defaultCfg "antigravity";
  assert hasPkg defaultCfg "antigravity-cli";
  assert hasPkg defaultCfg "lean-ctx";
  assert hasPkg defaultCfg "libsecret";
  assert !(hasPkg defaultCfg "mcp-nixos");
  assert hasPkg defaultCfg "nodejs";
  assert hasPkg defaultCfg "pdfvision";
  assert hasPkg defaultCfg "rtk";
  assert hasPkg defaultCfg "gemini-cli";
  assert !(hasPkg defaultCfg "opencode2");
  # Standalone module includes `rtk`, `lean-ctx`, and `pdfvision` directly without `llm-agents`.
  assert hasPkg standaloneCfg "rtk";
  assert hasPkg standaloneCfg "lean-ctx";
  assert hasPkg standaloneCfg "pdfvision";
  # Node.js is omitted when no Node-based plugin (`agyFast`, `agyMemory`) is enabled.
  assert !(hasPkg noNodePluginsCfg "nodejs");
  assert hasPkg noNodePluginsCfg "rtk";
  # NixOS-safe environment guards exported to BOTH shells and systemd user GUI sessions.
  assert defaultCfg.home.sessionVariables.AGY_CLI_DISABLE_AUTO_UPDATE == "true";
  assert defaultCfg.home.sessionVariables.AGY_CLI_AUTO_COMPACT_OVERRIDE == "272K";
  assert defaultCfg.home.sessionVariables.AGY_FAST_AUTO_UPDATE == "off";
  assert defaultCfg.home.sessionVariables.AGY_FAST_SPILL == "1";
  assert defaultCfg.home.sessionVariables.AGY_FAST_SWARM_RULES == "off";
  assert defaultCfg.home.sessionVariables.RTK_TELEMETRY_DISABLED == "1";
  assert defaultCfg.home.sessionVariables.LEAN_CTX_NO_UPDATE_CHECK == "1";
  assert defaultCfg.systemd.user.sessionVariables.AGY_CLI_DISABLE_AUTO_UPDATE == "true";
  assert defaultCfg.systemd.user.sessionVariables.AGY_CLI_AUTO_COMPACT_OVERRIDE == "272K";
  assert defaultCfg.systemd.user.sessionVariables.AGY_FAST_AUTO_UPDATE == "off";
  assert defaultCfg.systemd.user.sessionVariables.AGY_FAST_SPILL == "1";
  assert defaultCfg.systemd.user.sessionVariables.AGY_FAST_SWARM_RULES == "off";
  assert defaultCfg.systemd.user.sessionVariables.RTK_TELEMETRY_DISABLED == "1";
  assert defaultCfg.systemd.user.sessionVariables.LEAN_CTX_NO_UPDATE_CHECK == "1";
  # Disabling desktop/cli/plugins suppresses corresponding packages and env vars.
  assert !(hasPkg minimalDisabledCfg "libsecret");
  assert !(minimalDisabledCfg.home.sessionVariables ? AGY_CLI_DISABLE_AUTO_UPDATE);
  assert !(minimalDisabledCfg.home.sessionVariables ? AGY_CLI_AUTO_COMPACT_OVERRIDE);
  assert !(minimalDisabledCfg.home.sessionVariables ? AGY_FAST_AUTO_UPDATE);
  assert !(minimalDisabledCfg.home.sessionVariables ? AGY_FAST_SPILL);
  assert !(minimalDisabledCfg.home.sessionVariables ? AGY_FAST_SWARM_RULES);
  assert !(minimalDisabledCfg.home.sessionVariables ? RTK_TELEMETRY_DISABLED);
  assert !(minimalDisabledCfg.home.sessionVariables ? LEAN_CTX_NO_UPDATE_CHECK);
  # Native HM programs.antigravity-cli with mutableSettings = true & enableMcpIntegration = true
  # (for Hy4ri sandbox helper, shared `programs.mcp.servers.nixos`, runtime trustedWorkspaces/permissions,
  # and interactive UI/`agy mcp` changes).
  assert defaultCfg.programs.mcp.enable;
  assert defaultCfg.programs.mcp.servers ? nixos;
  assert lib.hasSuffix "/bin/uvx" defaultCfg.programs.mcp.servers.nixos.command;
  assert defaultCfg.programs.mcp.servers.nixos.args == ["mcp-nixos"];
  assert defaultCfg.programs.antigravity-cli.enable;
  assert defaultCfg.programs.antigravity-cli.mutableSettings;
  assert defaultCfg.programs.antigravity-cli.enableMcpIntegration;
  assert defaultCfg.programs.antigravity-cli.settings.colorScheme == "tokyo night";
  assert defaultCfg.programs.antigravity-cli.settings.editorMode == "vim";
  assert defaultCfg.programs.antigravity-cli.settings.enableTerminalSandbox == true;
  assert defaultCfg.programs.antigravity-cli.settings.toolPermission == "proceed-in-sandbox";
  assert defaultCfg.programs.antigravity-cli.settings.allowNonWorkspaceAccess == false;
  assert defaultCfg.programs.antigravity-cli.mcpServers ? nixos;
  assert !(defaultCfg.programs.antigravity-cli.mcpServers ? pdfvision);
  assert !(defaultCfg.programs.antigravity-cli.mcpServers ? consensus);
  assert defaultModelCfg.home.sessionVariables.GEMINI_MODEL == "gemini-2.5-pro";
  assert defaultCfg.home.file ? ".gemini/AGENTS.md";
  # Mutable activation owns settings.json and mcp_config.json; config.json remains unmanaged.
  assert defaultCfg.home.activation ? antigravitySettings;
  assert defaultCfg.home.activation ? antigravityCleanPluginBackups;
  assert !(defaultCfg.home.file ? ".gemini/antigravity-cli/settings.json");
  assert !(defaultCfg.home.file ? ".gemini/config/mcp_config.json");
  assert !(defaultCfg.home.file ? ".gemini/config/config.json");
  # Default 8 immutable core plugins (parent dir stays writable for additional Marketplace plugins).
  assert pluginFileNames defaultCfg
  == [
    ".gemini/config/plugins/agy-fast"
    ".gemini/config/plugins/agy-memory"
    ".gemini/config/plugins/herdr"
    ".gemini/config/plugins/keenable"
    ".gemini/config/plugins/keenable-select"
    ".gemini/config/plugins/lean-ctx"
    ".gemini/config/plugins/pdfvision"
    ".gemini/config/plugins/rtk"
  ];
  assert !(defaultCfg.home.file ? ".gemini/config/plugins/superpowers");
  # Plugin invariants: enabledTools, Nix-pinned nodejs, shortened keenable-select server key,
  # herdr plugin, pdfvision routing rules, SVG logos.
  assert !(lib.hasInfix "excludeTools" pluginsSrc);
  assert lib.hasInfix "enabledTools" pluginsSrc;
  assert lib.hasInfix "LEAN_CTX_NO_UPDATE_CHECK" pluginsSrc;
  assert lib.hasInfix "pdfvisionRules" pluginsSrc;
  assert defaultCfg.home.file.".gemini/config/plugins/agy-fast".source.name == "antigravity-plugin-agy-fast";
  assert defaultCfg.home.file.".gemini/config/plugins/agy-memory".source.name == "antigravity-plugin-agy-memory";
  assert defaultCfg.home.file.".gemini/config/plugins/herdr".source.name == "antigravity-plugin-herdr";
  assert defaultCfg.home.file.".gemini/config/plugins/keenable-select".source.name == "antigravity-plugin-keenable-select";
  assert defaultCfg.home.file.".gemini/config/plugins/pdfvision".source.name == "antigravity-plugin-pdfvision";
  assert lib.hasInfix "assets/logo.svg" pluginsSrc;
  # Herdr Home Manager module: package, TOML defaults, Kilo integration (zero OpenCode), and clean disable.
  assert hasPkg herdrDefaultCfg "herdr";
  assert !(hasPkg herdrDisabledCfg "herdr");
  assert !(herdrDisabledCfg.xdg.configFile ? "herdr/config.toml");
  assert !(herdrDisabledCfg.xdg.configFile ? "kilo/plugin/herdr-agent-state.js");
  assert !(herdrDefaultCfg.xdg.configFile ? "opencode/plugins/herdr-agent-state.js");
  assert !(herdrDefaultCfg.xdg.configFile ? "opencode/herdr-tui-session.js");
  assert !(herdrDefaultCfg.xdg.configFile ? "opencode/herdr-opencode/tui.js");
  assert !(herdrDefaultCfg.home.activation ? herdrOpencodeCliJson);
  assert herdrDefaultCfg.xdg.configFile ? "kilo/plugin/herdr-agent-state.js";
  assert herdrDefaultCfg.programs.zsh.shellAliases.hd == "herdr";
  assert !(herdrNoIntegrationsCfg.xdg.configFile ? "kilo/plugin/herdr-agent-state.js");
  assert !(herdrNoIntegrationsCfg.programs.zsh.shellAliases ? hd);
  assert herdrCfgData.onboarding == false;
  assert herdrCfgData.update.version_check == false;
  assert herdrCfgData.update.manifest_check == false;
  assert herdrCfgData.server.headless_cols == 160;
  assert herdrCfgData.server.headless_rows == 50;
  assert herdrCfgData.worktrees.directory == "~/Git/.worktrees";
  assert herdrCfgData.keys.prefix == "ctrl+b";
  assert herdrCfgData.keys.focus_agent == "ctrl+alt+1..9";
  assert herdrCfgData.keys.switch_workspace == "prefix+shift+1..9";
  assert herdrCfgData.keys.last_pane == "prefix+backtick";
  assert herdrCfgData.keys.open_worktree == "prefix+alt+o";
  assert herdrCfgData.keys.remove_worktree == "prefix+alt+x";
  assert herdrCfgData.keys.clear_pane == "prefix+ctrl+k";
  assert builtins.length herdrCfgData.keys.command == 5;
  assert builtins.all (c: (c.description or "") != "") herdrCfgData.keys.command;
  assert !(herdrNoDirectCfgData.keys ? focus_agent);
  assert !(herdrNoDirectCfgData.keys ? focus_pane_left);
  assert !(herdrNoDirectCfgData.keys ? zoom);
  assert herdrCfgData.ui.agent_panel_sort == "priority";
  assert herdrCfgData.ui.status_indicators == "symbols";
  assert herdrCfgData.ui.pane_scrollbars == false;
  assert herdrCfgData.ui.prompt_new_tab_name == false;
  assert herdrCfgData.ui.window_title == "{workspace} · {tab} ({hostname})";
  assert builtins.length herdrCfgData.ui.tab_bar_right == 2;
  assert builtins.length herdrCfgData.ui.sidebar.agents.rows == 3;
  assert builtins.length herdrCfgData.ui.sidebar.spaces.rows == 2;
  assert herdrCfgData.ui.toast.delivery == "system";
  assert herdrCfgData.ui.sound.enabled == false;
  assert herdrCfgData.session.resume_agents_on_restore == true;
  assert herdrCfgData.advanced.scrollback_limit_bytes == 25000000;
  # RTK post-rewrite permission warning (`rtk#4916`) across both `cli.permissions` and `cli.settings.permissions`.
  assert lib.any (lib.hasInfix "command(rtk git reset --hard*)") rtkWarnMissingCfg.warnings;
  assert !(lib.any (lib.hasInfix "rtk#4916") rtkWarnMatchedCfg.warnings);
  assert lib.any (lib.hasInfix "command(rtk git push*)") rtkWarnSettingsPermsCfg.warnings;
  assert lib.any (lib.hasInfix "both `cli.permissions` and `cli.settings.permissions` are set") shadowedPermsNoPluginsCfg.warnings;
  # Declarative RTK and scoped MCP-only lean-ctx TOML configs.
  assert rtkCfgData.awareness.level == "default";
  assert rtkCfgData.telemetry.enabled == false;
  assert rtkCfgData.retriever.mode == "sqlite";
  assert rtkCfgData.hooks.exclude_commands == [];
  assert leanCtxCfgData.hook_mode == "mcp";
  assert leanCtxCfgData.shadow_mode == false;
  assert leanCtxCfgData.rules_injection == "off";
  assert leanCtxCfgData.compression_level == "off";
  assert leanCtxCfgData.setup.manage_hooks == false;
  assert leanCtxCfgData.setup.auto_inject_rules == false;
  assert leanCtxCfgData.telemetry.enabled == false;
  assert leanCtxCfgData.telemetry.preference == "explicitly_disabled";
  # Kilo Code CLI global AGENTS.md stays free of Antigravity-only tool/MCP references.
  assert !(lib.hasInfix "keenable_keenable" kilocodeAgentsMd);
  assert !(lib.hasInfix "lean-ctx_lean-ctx" kilocodeAgentsMd);
  assert !(lib.hasInfix "agy-fast" kilocodeAgentsMd);
  assert !(lib.hasInfix "AGY_CLI_AUTO_COMPACT_OVERRIDE" kilocodeAgentsMd);
  assert lib.hasInfix "pdfvision" kilocodeAgentsMd;
  assert lib.hasInfix "nixos" kilocodeAgentsMd; true
