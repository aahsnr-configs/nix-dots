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

  evalHm = extraModules:
    home-manager.lib.homeManagerConfiguration {
      inherit pkgs;
      extraSpecialArgs = {
        inherit (flake) inputs;
        self = flake;
      };
      modules =
        [
          ../../../modules/home/antigravity
          ../../../modules/home/llm-agents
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

  defaultEval = evalHm [];
  defaultCfg = defaultEval.config;

  apiKeyEval = evalHm [
    {
      nixDots.antigravity.auth.mode = "gemini-api-key";
    }
  ];
  apiKeyCfg = apiKeyEval.config;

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
          "ctrl+k" = "clear";
        };
      };
    }
  ];
  immutableCfg = immutableEval.config;

  pluginsSrc = builtins.readFile ../../../modules/home/antigravity/plugins.nix;
  biliCfgJson = builtins.fromJSON defaultCfg.xdg.configFile."billion-context/billion-context.json".text;
  rtkToml = defaultCfg.xdg.configFile."rtk/config.toml".text;
  leanCtxToml = defaultCfg.xdg.configFile."lean-ctx/config.toml".text;

  pkgNames = cfg: map (p: p.pname or p.name) cfg.home.packages;
  hasPkg = cfg: name: builtins.elem name (pkgNames cfg);
  pluginFileNames = cfg:
    builtins.filter (n: lib.hasPrefix ".gemini/config/plugins/" n) (builtins.attrNames cfg.home.file);
  failedAssertions = cfg:
    map (a: a.message) (builtins.filter (a: !a.assertion) cfg.assertions);
in
  # Zero Home Manager assertion failures across all configurations.
  assert failedAssertions defaultCfg == [];
  assert failedAssertions apiKeyCfg == [];
  assert failedAssertions adcCfg == [];
  assert failedAssertions immutableCfg == [];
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
  # IDE opt-in adds `google-antigravity-ide`.
  assert hasPkg immutableCfg "google-antigravity-ide";
  # NixOS-safe environment guards exported to BOTH shells and systemd user GUI sessions.
  assert defaultCfg.home.sessionVariables.AGY_CLI_DISABLE_AUTO_UPDATE == "true";
  assert defaultCfg.home.sessionVariables.AGY_CLI_AUTO_COMPACT_OVERRIDE == "500K";
  assert defaultCfg.home.sessionVariables.AGY_FAST_AUTO_UPDATE == "off";
  assert defaultCfg.home.sessionVariables.AGY_FAST_SPILL == "1";
  assert defaultCfg.home.sessionVariables.RTK_TELEMETRY_DISABLED == "1";
  assert defaultCfg.home.sessionVariables.ACP_AUTO_UPDATE == "false";
  assert defaultCfg.systemd.user.sessionVariables.AGY_CLI_DISABLE_AUTO_UPDATE == "true";
  assert defaultCfg.systemd.user.sessionVariables.AGY_CLI_AUTO_COMPACT_OVERRIDE == "500K";
  assert defaultCfg.systemd.user.sessionVariables.AGY_FAST_AUTO_UPDATE == "off";
  assert defaultCfg.systemd.user.sessionVariables.AGY_FAST_SPILL == "1";
  assert defaultCfg.systemd.user.sessionVariables.RTK_TELEMETRY_DISABLED == "1";
  assert defaultCfg.systemd.user.sessionVariables.ACP_AUTO_UPDATE == "false";
  assert !(immutableCfg.home.sessionVariables ? ACP_AUTO_UPDATE);
  assert !(immutableCfg.xdg.configFile ? "billion-context/billion-context.json");
  # Built-in Home Manager programs.antigravity-cli wiring & defaults.
  assert defaultCfg.programs.antigravity-cli.enable;
  assert defaultCfg.programs.antigravity-cli.mutableSettings;
  assert defaultCfg.programs.antigravity-cli.settings.colorScheme == "tokyo night";
  assert defaultCfg.programs.antigravity-cli.settings.editorMode == "vim";
  assert defaultCfg.programs.antigravity-cli.settings.enableTerminalSandbox == true;
  assert defaultCfg.programs.antigravity-cli.settings.toolPermission == "proceed-in-sandbox";
  assert defaultCfg.programs.antigravity-cli.settings.voice.voice == "Olin";
  assert !(defaultCfg.programs.antigravity-cli.settings ? modelProvider);
  # Shared MCP servers (`consensus`) + global rules (`~/.gemini/AGENTS.md`).
  assert defaultCfg.programs.antigravity-cli.mcpServers.consensus.serverUrl == "https://mcp.consensus.app/mcp";
  assert defaultCfg.home.file ? ".gemini/AGENTS.md";
  # Mutable activation hooks for settings.json, config.json, mcp_config.json, and *.hm-bak cleanup.
  assert defaultCfg.home.activation ? antigravitySettings;
  assert defaultCfg.home.activation ? antigravitySharedConfig;
  assert defaultCfg.home.activation ? antigravityCleanPluginBackups;
  assert !(defaultCfg.home.file ? ".gemini/antigravity-cli/settings.json");
  assert !(defaultCfg.home.file ? ".gemini/config/config.json");
  assert !(defaultCfg.home.file ? ".gemini/config/mcp_config.json");
  # Immutable mode switches JSON outputs to declarative `home.file` symlinks (including keybindings).
  assert immutableCfg.home.file ? ".gemini/antigravity-cli/settings.json";
  assert immutableCfg.home.file ? ".gemini/antigravity-cli/keybindings.json";
  assert immutableCfg.home.file ? ".gemini/config/config.json";
  assert immutableCfg.home.file ? ".gemini/config/mcp_config.json";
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
  # Antigravity `mcp_config.json` uses `disabledTools` / `enabledTools` (never Gemini CLI's `excludeTools`).
  assert !(lib.hasInfix "excludeTools" pluginsSrc);
  assert lib.hasInfix "disabledTools" pluginsSrc;
  assert lib.hasInfix "enabledTools" pluginsSrc;
  # Declarative RTK, scoped MCP-only lean-ctx, and billion-context (`#6963` workaround) configs.
  assert lib.hasInfix "level = \"default\"" rtkToml;
  assert lib.hasInfix "enabled = false" rtkToml;
  assert lib.hasInfix "hook_mode = \"mcp\"" leanCtxToml;
  assert lib.hasInfix "shadow_mode = false" leanCtxToml;
  assert lib.hasInfix "rules_injection = \"off\"" leanCtxToml;
  assert lib.hasInfix "compression_level = \"off\"" leanCtxToml;
  assert lib.hasInfix "manage_hooks = false" leanCtxToml;
  assert lib.hasInfix "auto_inject_rules = false" leanCtxToml;
  assert biliCfgJson.autoUpdate == false;
  assert biliCfgJson.compress.maxContextLimit == 100000;
  assert biliCfgJson.providers."https://daily-cloudcode-pa.googleapis.com".protocol == "google";
  assert biliCfgJson.providers."https://daily-cloudcode-pa.googleapis.com".models."gemini-4-neon-xhigh".context == 1048576;
  assert biliCfgJson.providers."https://daily-cloudcode-pa.googleapis.com".models."gemini-pro-orchestrator".context == 1048576;
  assert biliCfgJson.providers."https://daily-cloudcode-pa.googleapis.com".models."gemini-flash-worker-agy".context == 1048576;
  # Auth Mode 1 (`oauth` default): keyring seed service present, no API-key/ADC leaks.
  assert defaultCfg.systemd.user.services ? antigravity-keyring-seed;
  assert !(defaultCfg.systemd.user.services ? antigravity-gemini-api-key-env);
  assert !(defaultCfg.home.sessionVariables ? AGY_ADC_AUTH);
  # Auth Mode 2 (`gemini-api-key`): couples `modelProvider = "gemini"` with agenix env loader.
  assert apiKeyCfg.programs.antigravity-cli.settings.modelProvider == "gemini";
  assert apiKeyCfg.systemd.user.services ? antigravity-gemini-api-key-env;
  assert !(apiKeyCfg.systemd.user.services ? antigravity-keyring-seed);
  # Auth Mode 3 (`adc`): sets AGY_ADC_AUTH + GOOGLE_APPLICATION_CREDENTIALS + config.json enableAdc.
  assert adcCfg.home.sessionVariables.AGY_ADC_AUTH == "true";
  assert adcCfg.home.sessionVariables.GOOGLE_APPLICATION_CREDENTIALS == "/run/agenix/antigravity-adc";
  assert adcCfg.systemd.user.sessionVariables.AGY_ADC_AUTH == "true";
  assert adcCfg.nixDots.antigravity.app.config.userSettings.enableAdc == true;
  assert !(adcCfg.programs.antigravity-cli.settings ? modelProvider);
  assert !(adcCfg.systemd.user.services ? antigravity-keyring-seed); true
