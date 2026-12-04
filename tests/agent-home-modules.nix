# Focused local test suite for Antigravity and llm-agents Home Manager modules.
# Evaluates the real Home Manager module graph (`programs.antigravity-cli`, `lib.hm.generators`,
# `systemd.user.services`, `home.activation`, `home.file`) across all auth modes (`oauth`,
# `gemini-api-key`, `adc`), mutable vs immutable configs, and package toggles without building
# full host toplevel derivations.
#
# Usage:
#   nix-instantiate --eval --strict tests/agent-home-modules.nix
let
  flake = builtins.getFlake (toString ../.);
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
          ../modules/home/antigravity
          ../modules/home/llm-agents
          {
            home = {
              username = "ahsan";
              homeDirectory = "/home/ahsan";
              stateVersion = "26.11";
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
        cli.keybindings = {
          "ctrl+k" = "clear";
        };
      };
    }
  ];
  immutableCfg = immutableEval.config;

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
  assert defaultCfg.home.sessionVariables.RTK_TELEMETRY_DISABLED == "1";
  assert defaultCfg.systemd.user.sessionVariables.AGY_CLI_DISABLE_AUTO_UPDATE == "true";
  assert defaultCfg.systemd.user.sessionVariables.AGY_CLI_AUTO_COMPACT_OVERRIDE == "500K";
  assert defaultCfg.systemd.user.sessionVariables.AGY_FAST_AUTO_UPDATE == "off";
  assert defaultCfg.systemd.user.sessionVariables.RTK_TELEMETRY_DISABLED == "1";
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
  # All 11 atomic plugin directories exposed cleanly under ~/.gemini/config/plugins/.
  assert pluginFileNames defaultCfg
  == [
    ".gemini/config/plugins/agy-fast"
    ".gemini/config/plugins/agy-memory"
    ".gemini/config/plugins/caveman"
    ".gemini/config/plugins/context-mode"
    ".gemini/config/plugins/keenable"
    ".gemini/config/plugins/keenable-select"
    ".gemini/config/plugins/lean-ctx"
    ".gemini/config/plugins/pdfvision"
    ".gemini/config/plugins/ponytail"
    ".gemini/config/plugins/rtk"
    ".gemini/config/plugins/superpowers"
  ];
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
