# Pure evaluation suite for Antigravity and llm-agents Home Manager modules.
# Imported both by `checks.x86_64-linux.eval-agent-home` (pure) and
# `tests/agent-home-modules.nix` (backward-compatible standalone CLI entrypoint).
{flake}: let
  inherit (flake.inputs) home-manager nixpkgs;
  inherit (nixpkgs) lib;
  system = "x86_64-linux";
  pkgs = import nixpkgs {
    inherit system;
    config.allowUnfree = true;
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
    ../../../modules/home/antigravity
    ../../../modules/home/llm-agents
  ];

  defaultEval = evalHm [];
  defaultCfg = defaultEval.config;

  # Standalone evaluation without `modules/home/llm-agents` proves self-contained plugin deps.
  standaloneCfg = (evalHmBase [../../../modules/home/antigravity] []).config;

  apiKeyEval = evalHm [
    {
      nixDots.antigravity.auth.mode = "gemini-api-key";
    }
  ];
  apiKeyCfg = apiKeyEval.config;

  apiKeyOverrideCfg =
    (evalHm [
      {
        nixDots.antigravity = {
          auth.mode = "gemini-api-key";
          cli.settings.modelProvider = "vertex";
        };
      }
    ]).config;

  minimalDisabledCfg =
    (evalHmBase [../../../modules/home/antigravity] [
      {
        nixDots.antigravity = {
          app.enable = false;
          cli.enable = false;
          plugins.enable = false;
          bili.enable = false;
          auth.mode = "gemini-api-key";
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
          contextMode = false;
          rtk = true;
        };
      }
    ]).config;

  ratioBiliCfg =
    (evalHm [
      {
        nixDots.antigravity.bili.maxContextLimit = 0.15;
      }
    ]).config;

  badBiliLimit = builtins.tryEval (
    builtins.deepSeq (evalHm [{nixDots.antigravity.bili.maxContextLimit = 100000;}]).config.nixDots.antigravity.bili.maxContextLimit true
  );

  badKeybindings = builtins.tryEval (
    builtins.deepSeq (evalHm [{nixDots.antigravity.cli.keybindings."ctrl+k" = "clear";}]).config.nixDots.antigravity.cli.keybindings true
  );

  sandboxedAppCfg =
    (evalHmBase [
      ../../../modules/home/nixpak
      ../../../modules/home/antigravity
    ] []).config;

  adcEval = evalHm [
    {
      nixDots.antigravity.auth.mode = "adc";
    }
  ];
  adcCfg = adcEval.config;

  immutableEval = evalHm [
    {
      nixDots.antigravity = {
        mutableSettings = false;
        ide.enable = true;
        plugins.contextMode = true;
        bili.enable = false;
        cli.keybindings = {
          "cli.clear_screen" = ["ctrl+l"];
        };
      };
    }
  ];
  immutableCfg = immutableEval.config;

  pluginsSrc = builtins.readFile ../../../modules/home/antigravity/plugins.nix;
  biliCfgData = defaultCfg.xdg.configFile."billion-context/billion-context.json".source.passthru.data;
  rtkCfgData = defaultCfg.xdg.configFile."rtk/config.toml".source.passthru.data;
  leanCtxCfgData = defaultCfg.xdg.configFile."lean-ctx/config.toml".source.passthru.data;
  immutableSharedCfgData = immutableCfg.home.file.".gemini/config/config.json".source.passthru.data;
  immutableKeybindingsData = immutableCfg.home.file.".gemini/antigravity-cli/keybindings.json".source.passthru.data;
  opencodeAgentsMd = builtins.readFile ../../../modules/home/opencode/AGENTS.md;

  # Paseo Home Manager module evaluations (standalone, integrated, immutable, daemon, disabled).
  paseoStandaloneCfg =
    (evalHmBase [../../../modules/home/paseo] []).config;

  paseoIntegratedCfg =
    (evalHmBase [
      ../../../modules/home/antigravity
      ../../../modules/home/opencode
      ../../../modules/home/paseo
    ] []).config;

  paseoImmutableDaemonCfg =
    (evalHmBase [../../../modules/home/paseo] [
      {
        nixDots.paseo = {
          mutableSettings = false;
          desktop.enable = false;
          daemon = {
            enable = true;
            listen = "127.0.0.1:6799";
            extraArgs = ["--verbose"];
            environmentFile = "/run/agenix/paseo-env";
          };
          providers.antigravity.command = ["/run/current-system/sw/bin/agy"];
        };
      }
    ]).config;

  paseoDisabledCfg =
    (evalHmBase [../../../modules/home/paseo] [
      {
        nixDots.paseo.enable = false;
      }
    ]).config;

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
  assert failedAssertions apiKeyCfg == [];
  assert failedAssertions apiKeyOverrideCfg == [];
  assert failedAssertions minimalDisabledCfg == [];
  assert failedAssertions adcCfg == [];
  assert failedAssertions immutableCfg == [];
  assert failedAssertions sandboxedAppCfg == [];
  # Default packages: App + CLI + lean-ctx + nodejs + libsecret + agy-auth + llm-agents (IDE off by default).
  assert hasPkg defaultCfg "google-antigravity2";
  assert hasPkg defaultCfg "google-antigravity-cli";
  assert !(hasPkg defaultCfg "google-antigravity-ide");
  assert hasPkg defaultCfg "lean-ctx";
  assert hasPkg defaultCfg "libsecret";
  assert hasPkg defaultCfg "agy-auth";
  assert hasPkg defaultCfg "nodejs";
  assert hasPkg defaultCfg "rtk";
  assert hasPkg defaultCfg "pdfvision";
  assert hasPkg defaultCfg "gemini-cli";
  # Standalone module includes `rtk` and `pdfvision` directly without relying on `llm-agents`.
  assert hasPkg standaloneCfg "rtk";
  assert hasPkg standaloneCfg "pdfvision";
  assert hasPkg standaloneCfg "lean-ctx";
  # Node.js is omitted when no Node-based plugin (`agyFast`, `agyMemory`, `contextMode`) is enabled.
  assert !(hasPkg noNodePluginsCfg "nodejs");
  assert hasPkg noNodePluginsCfg "rtk";
  # When `modules/home/nixpak` is active, `app.browserPkg` defaults to NixPak-sandboxed Brave.
  assert sandboxedAppCfg.nixDots.antigravity.app.browserPkg == sandboxedAppCfg.nixDots.sandbox.packages.brave;
  assert sandboxedAppCfg.nixDots.antigravity.app.browserPkg != pkgs.brave;
  # IDE opt-in adds `google-antigravity-ide`.
  assert hasPkg immutableCfg "google-antigravity-ide";
  # NixOS-safe environment guards exported to BOTH shells and systemd user GUI sessions.
  assert defaultCfg.home.sessionVariables.AGY_CLI_DISABLE_AUTO_UPDATE == "true";
  assert defaultCfg.home.sessionVariables.AGY_CLI_AUTO_COMPACT_OVERRIDE == "500K";
  assert defaultCfg.home.sessionVariables.AGY_FAST_AUTO_UPDATE == "off";
  assert defaultCfg.home.sessionVariables.AGY_FAST_SPILL == "1";
  assert defaultCfg.home.sessionVariables.RTK_TELEMETRY_DISABLED == "1";
  assert defaultCfg.home.sessionVariables.LEAN_CTX_NO_UPDATE_CHECK == "1";
  assert defaultCfg.home.sessionVariables.ACP_AUTO_UPDATE == "0";
  assert defaultCfg.home.sessionVariables.BILI_ADVISORY_CHECK == "0";
  assert defaultCfg.systemd.user.sessionVariables.AGY_CLI_DISABLE_AUTO_UPDATE == "true";
  assert defaultCfg.systemd.user.sessionVariables.AGY_CLI_AUTO_COMPACT_OVERRIDE == "500K";
  assert defaultCfg.systemd.user.sessionVariables.AGY_FAST_AUTO_UPDATE == "off";
  assert defaultCfg.systemd.user.sessionVariables.AGY_FAST_SPILL == "1";
  assert defaultCfg.systemd.user.sessionVariables.RTK_TELEMETRY_DISABLED == "1";
  assert defaultCfg.systemd.user.sessionVariables.LEAN_CTX_NO_UPDATE_CHECK == "1";
  assert defaultCfg.systemd.user.sessionVariables.ACP_AUTO_UPDATE == "0";
  assert defaultCfg.systemd.user.sessionVariables.BILI_ADVISORY_CHECK == "0";
  assert !(immutableCfg.home.sessionVariables ? ACP_AUTO_UPDATE);
  assert !(immutableCfg.home.sessionVariables ? BILI_ADVISORY_CHECK);
  assert !(immutableCfg.xdg.configFile ? "billion-context/billion-context.json");
  # Disabling cli/plugins/bili suppresses all corresponding env vars and avoids mutating config.json.
  assert !(minimalDisabledCfg.home.sessionVariables ? AGY_CLI_DISABLE_AUTO_UPDATE);
  assert !(minimalDisabledCfg.home.sessionVariables ? AGY_CLI_AUTO_COMPACT_OVERRIDE);
  assert !(minimalDisabledCfg.home.sessionVariables ? AGY_FAST_AUTO_UPDATE);
  assert !(minimalDisabledCfg.home.sessionVariables ? AGY_FAST_SPILL);
  assert !(minimalDisabledCfg.home.sessionVariables ? RTK_TELEMETRY_DISABLED);
  assert !(minimalDisabledCfg.home.sessionVariables ? LEAN_CTX_NO_UPDATE_CHECK);
  assert !(minimalDisabledCfg.home.sessionVariables ? ACP_AUTO_UPDATE);
  assert !(minimalDisabledCfg.home.sessionVariables ? BILI_ADVISORY_CHECK);
  assert !(minimalDisabledCfg.home.activation ? antigravitySharedConfig);
  assert !(minimalDisabledCfg.home.file ? ".gemini/config/config.json");
  assert !(minimalDisabledCfg.programs.antigravity-cli.settings ? modelProvider);
  # Built-in Home Manager programs.antigravity-cli wiring & defaults.
  assert defaultCfg.programs.antigravity-cli.enable;
  assert defaultCfg.programs.antigravity-cli.mutableSettings;
  assert defaultCfg.programs.antigravity-cli.settings.colorScheme == "tokyo night";
  assert defaultCfg.programs.antigravity-cli.settings.editorMode == "vim";
  assert defaultCfg.programs.antigravity-cli.settings.enableTerminalSandbox == true;
  assert defaultCfg.programs.antigravity-cli.settings.toolPermission == "proceed-in-sandbox";
  assert defaultCfg.programs.antigravity-cli.settings.allowNonWorkspaceAccess == false;
  assert !(defaultCfg.programs.antigravity-cli.settings ? voice);
  assert !(defaultCfg.programs.antigravity-cli.settings ? modelProvider);
  # Shared MCP servers (`consensus`) + global rules (`~/.gemini/AGENTS.md`).
  assert defaultCfg.programs.antigravity-cli.mcpServers.consensus.serverUrl == "https://mcp.consensus.app/mcp";
  assert defaultCfg.home.file ? ".gemini/AGENTS.md";
  # OpenCode global AGENTS.md stays free of Antigravity-only tool/MCP references.
  assert !(lib.hasInfix "keenable_keenable" opencodeAgentsMd);
  assert !(lib.hasInfix "lean-ctx_lean-ctx" opencodeAgentsMd);
  assert !(lib.hasInfix "agy-fast" opencodeAgentsMd);
  assert !(lib.hasInfix "AGY_CLI_AUTO_COMPACT_OVERRIDE" opencodeAgentsMd);
  # Mutable activation hooks for settings.json, config.json, mcp_config.json, cleanup, and stale auth state.
  assert defaultCfg.home.activation ? antigravitySettings;
  assert defaultCfg.home.activation ? antigravitySharedConfig;
  assert defaultCfg.home.activation ? antigravityCleanPluginBackups;
  assert defaultCfg.home.activation ? antigravityClearGeminiApiKeyState;
  assert defaultCfg.home.activation ? antigravityClearAdcState;
  assert !(defaultCfg.home.file ? ".gemini/antigravity-cli/settings.json");
  assert !(defaultCfg.home.file ? ".gemini/config/config.json");
  assert !(defaultCfg.home.file ? ".gemini/config/mcp_config.json");
  # Immutable mode switches JSON outputs to declarative `home.file` symlinks + `mkImpureConfigCleanup`.
  assert immutableCfg.home.file ? ".gemini/antigravity-cli/settings.json";
  assert immutableCfg.home.file ? ".gemini/antigravity-cli/keybindings.json";
  assert immutableCfg.home.file ? ".gemini/config/config.json";
  assert immutableCfg.home.file ? ".gemini/config/mcp_config.json";
  assert immutableCfg.home.activation ? antigravityImmutableSharedConfig;
  assert immutableCfg.home.activation ? antigravityImmutableKeybindings;
  assert immutableSharedCfgData.plugins.agy-fast == {enabled = true;};
  assert immutableSharedCfgData.plugins.context-mode == {enabled = true;};
  assert immutableKeybindingsData == {"cli.clear_screen" = ["ctrl+l"];};
  assert !badKeybindings.success;
  # Default 7 atomic Antigravity plugins (`context-mode` is opt-in and off by default to avoid
  # hook contention, per-read Node latency, and the `ctx_search` naming clash with `lean-ctx`).
  assert pluginFileNames defaultCfg
  == [
    ".gemini/config/plugins/agy-fast"
    ".gemini/config/plugins/agy-memory"
    ".gemini/config/plugins/keenable"
    ".gemini/config/plugins/keenable-select"
    ".gemini/config/plugins/lean-ctx"
    ".gemini/config/plugins/pdfvision"
    ".gemini/config/plugins/rtk"
  ];
  assert builtins.elem ".gemini/config/plugins/context-mode" (pluginFileNames immutableCfg);
  # Antigravity `mcp_config.json` uses `disabledTools` / `enabledTools` and Context Mode v2 tool names.
  assert !(lib.hasInfix "excludeTools" pluginsSrc);
  assert !(lib.hasInfix "ctx_execute_file" pluginsSrc);
  assert !(lib.hasInfix "ctx_batch_execute" pluginsSrc);
  assert lib.hasInfix "\"ctx_batch\"" pluginsSrc;
  assert lib.hasInfix "ctx_index(path:" pluginsSrc;
  assert lib.hasInfix "disabledTools" pluginsSrc;
  assert lib.hasInfix "enabledTools" pluginsSrc;
  assert lib.hasInfix "LEAN_CTX_NO_UPDATE_CHECK" pluginsSrc;
  # RTK post-rewrite permission warning (`rtk#4916`) across both `cli.permissions` and `cli.settings.permissions`.
  assert lib.any (lib.hasInfix "command(rtk git reset --hard*)") rtkWarnMissingCfg.warnings;
  assert !(lib.any (lib.hasInfix "rtk#4916") rtkWarnMatchedCfg.warnings);
  assert lib.any (lib.hasInfix "command(rtk git push*)") rtkWarnSettingsPermsCfg.warnings;
  assert lib.any (lib.hasInfix "both `cli.permissions` and `cli.settings.permissions` are set") shadowedPermsNoPluginsCfg.warnings;
  # Declarative RTK, scoped MCP-only lean-ctx, and billion-context (`#6963` workaround) configs.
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
  assert biliCfgData.autoUpdate == false;
  assert biliCfgData.advisoryCheck == false;
  assert biliCfgData.compress.maxContextLimit == "10%";
  assert ratioBiliCfg.xdg.configFile."billion-context/billion-context.json".source.passthru.data.compress.maxContextLimit == 0.15;
  assert !badBiliLimit.success;
  assert biliCfgData.providers."https://daily-cloudcode-pa.googleapis.com".protocol == "google";
  assert biliCfgData.providers."https://daily-cloudcode-pa.googleapis.com".models."gemini-4-neon-xhigh".context == 1048576;
  assert biliCfgData.providers."https://daily-cloudcode-pa.googleapis.com".models."gemini-pro-orchestrator".context == 1048576;
  assert biliCfgData.providers."https://daily-cloudcode-pa.googleapis.com".models."gemini-flash-worker-agy".context == 1048576;
  # Auth Mode 1 (`oauth` default): keyring seed service present, no API-key/ADC leaks.
  assert defaultCfg.systemd.user.services ? antigravity-keyring-seed;
  assert !(defaultCfg.systemd.user.services ? antigravity-gemini-api-key-env);
  assert !(defaultCfg.home.sessionVariables ? AGY_ADC_AUTH);
  # Auth Mode 2 (`gemini-api-key`): `modelProvider = mkDefault "gemini"`, login-shell + default.target loader.
  assert apiKeyCfg.programs.antigravity-cli.settings.modelProvider == "gemini";
  assert apiKeyOverrideCfg.programs.antigravity-cli.settings.modelProvider == "vertex";
  assert apiKeyCfg.systemd.user.services ? antigravity-gemini-api-key-env;
  assert apiKeyCfg.systemd.user.services.antigravity-gemini-api-key-env.Install.WantedBy == ["default.target"];
  assert lib.hasInfix "GEMINI_API_KEY" apiKeyCfg.home.sessionVariablesExtra;
  assert !(apiKeyCfg.home.activation ? antigravityClearGeminiApiKeyState);
  assert !(apiKeyCfg.systemd.user.services ? antigravity-keyring-seed);
  # Auth Mode 3 (`adc`): sets AGY_ADC_AUTH + GOOGLE_APPLICATION_CREDENTIALS + config.json enableAdc.
  assert adcCfg.home.sessionVariables.AGY_ADC_AUTH == "true";
  assert adcCfg.home.sessionVariables.GOOGLE_APPLICATION_CREDENTIALS == "/run/agenix/antigravity-adc";
  assert adcCfg.systemd.user.sessionVariables.AGY_ADC_AUTH == "true";
  assert adcCfg.nixDots.antigravity.app.config.userSettings.enableAdc == true;
  assert !(adcCfg.home.activation ? antigravityClearAdcState);
  assert !(adcCfg.programs.antigravity-cli.settings ? modelProvider);
  assert !(adcCfg.systemd.user.services ? antigravity-keyring-seed);
  # Paseo module: standalone, integrated with Antigravity+OpenCode, immutable+daemon, disabled.
  assert failedAssertions paseoStandaloneCfg == [];
  assert failedAssertions paseoIntegratedCfg == [];
  assert failedAssertions paseoImmutableDaemonCfg == [];
  assert failedAssertions paseoDisabledCfg == [];
  assert hasPkg paseoStandaloneCfg "paseo";
  assert hasPkg paseoStandaloneCfg "paseo-desktop";
  assert paseoStandaloneCfg.home.activation ? paseoConfigActivation;
  assert paseoStandaloneCfg.home.activation ? "paseoPluginSetting-better-paseo-presentation";
  assert !(paseoStandaloneCfg.home.file ? ".paseo/config.json");
  assert !(paseoStandaloneCfg.systemd.user.services ? paseo);
  assert paseoStandaloneCfg.nixDots.paseo.resolvedConfig.version == 1;
  assert paseoStandaloneCfg.nixDots.paseo.resolvedConfig.daemon.listen == "127.0.0.1:6767";
  assert paseoStandaloneCfg.nixDots.paseo.resolvedConfig.daemon.relay.enabled == false;
  assert paseoStandaloneCfg.nixDots.paseo.resolvedConfig.pluginsEnabled == true;
  assert paseoStandaloneCfg.nixDots.paseo.resolvedConfig.agents.providers.copilot.enabled == false;
  assert !(paseoStandaloneCfg.nixDots.paseo.resolvedConfig.agents.providers ? antigravity);
  assert !(paseoStandaloneCfg.nixDots.paseo.resolvedConfig.agents.providers ? opencode);
  assert paseoIntegratedCfg.nixDots.paseo.resolvedConfig.agents.providers.antigravity.env.AGY_CLI_DISABLE_AUTO_UPDATE == "true";
  assert paseoIntegratedCfg.nixDots.paseo.resolvedConfig.agents.providers.antigravity.env.AGY_CLI_AUTO_COMPACT_OVERRIDE == "500K";
  assert paseoIntegratedCfg.nixDots.paseo.resolvedConfig.agents.providers.opencode.env.OPENCODE_CONFIG == "/home/ahsan/.config/opencode/home-manager.json";
  assert hasPkg paseoImmutableDaemonCfg "paseo";
  assert !(hasPkg paseoImmutableDaemonCfg "paseo-desktop");
  assert paseoImmutableDaemonCfg.home.file ? ".paseo/config.json";
  assert paseoImmutableDaemonCfg.home.file ? ".paseo/plugin-settings/better-paseo/presentation.json";
  assert paseoImmutableDaemonCfg.home.activation ? paseoImmutableConfig;
  assert !(paseoImmutableDaemonCfg.home.activation ? paseoConfigActivation);
  assert paseoImmutableDaemonCfg.systemd.user.services ? paseo;
  assert lib.hasInfix "--no-relay" (lib.concatStringsSep " " paseoImmutableDaemonCfg.systemd.user.services.paseo.Service.ExecStart);
  assert lib.hasInfix "--verbose" (lib.concatStringsSep " " paseoImmutableDaemonCfg.systemd.user.services.paseo.Service.ExecStart);
  assert paseoImmutableDaemonCfg.systemd.user.services.paseo.Service.EnvironmentFile == "/run/agenix/paseo-env";
  assert paseoImmutableDaemonCfg.nixDots.paseo.resolvedConfig.agents.providers.antigravity.command == ["/run/current-system/sw/bin/agy"];
  assert !(hasPkg paseoDisabledCfg "paseo");
  assert !(hasPkg paseoDisabledCfg "paseo-desktop");
  assert !(paseoDisabledCfg.home.activation ? paseoConfigActivation); true
