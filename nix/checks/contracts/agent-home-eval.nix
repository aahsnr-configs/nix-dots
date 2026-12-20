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
          app.enable = false;
          cli.enable = false;
          plugins.enable = false;
        };
      }
    ]).config;

  ideEnabledCfg =
    (evalHm [
      {
        nixDots.antigravity.ide.enable = true;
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

  sandboxedAppCfg =
    (evalHmBase [
      ../../../modules/home/nixpak
      ../../../modules/home/antigravity
    ] []).config;

  pluginsSrc = builtins.readFile ../../../modules/home/antigravity/plugins.nix;
  rtkCfgData = defaultCfg.xdg.configFile."rtk/config.toml".source.passthru.data;
  leanCtxCfgData = defaultCfg.xdg.configFile."lean-ctx/config.toml".source.passthru.data;
  opencodeAgentsMd = builtins.readFile ../../../modules/home/opencode/AGENTS.md;

  pkgNames = cfg: map (p: p.pname or p.name) cfg.home.packages;
  hasPkg = cfg: name: builtins.elem name (pkgNames cfg);
  desktopAppPkg = builtins.head (
    builtins.filter (p: (p.pname or "") == "google-antigravity2") defaultCfg.home.packages
  );
  pluginFileNames = cfg:
    builtins.filter (n: lib.hasPrefix ".gemini/config/plugins/" n) (builtins.attrNames cfg.home.file);
  failedAssertions = cfg:
    map (a: a.message) (builtins.filter (a: !a.assertion) cfg.assertions);
in
  # Zero Home Manager assertion failures across all configurations.
  assert failedAssertions defaultCfg == [];
  assert failedAssertions standaloneCfg == [];
  assert failedAssertions disabledCfg == [];
  assert failedAssertions minimalDisabledCfg == [];
  assert failedAssertions ideEnabledCfg == [];
  assert failedAssertions sandboxedAppCfg == [];
  # Top-level disable leaves zero Antigravity packages, env vars, plugins, or activations.
  assert !(hasPkg disabledCfg "google-antigravity2");
  assert !(hasPkg disabledCfg "google-antigravity-cli");
  assert !(hasPkg disabledCfg "google-antigravity-ide");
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
  # Default packages: App + CLI + lean-ctx + nodejs + libsecret + llm-agents (IDE off by default).
  assert hasPkg defaultCfg "google-antigravity2";
  assert hasPkg defaultCfg "google-antigravity-cli";
  assert !(hasPkg defaultCfg "google-antigravity-ide");
  assert hasPkg defaultCfg "lean-ctx";
  assert hasPkg defaultCfg "libsecret";
  assert hasPkg defaultCfg "nodejs";
  assert hasPkg defaultCfg "rtk";
  assert hasPkg defaultCfg "pdfvision";
  assert hasPkg defaultCfg "gemini-cli";
  # Desktop App uses native (`useFHS = false`) build with idempotent `antigravity-app` binary fix.
  assert !(lib.hasInfix "-fhs" desktopAppPkg.name);
  assert lib.hasInfix "antigravity-app" (desktopAppPkg.postInstall or "");
  assert lib.hasInfix "grep -Fq" (desktopAppPkg.postInstall or "");
  # Standalone module includes `rtk` and `pdfvision` directly without relying on `llm-agents`.
  assert hasPkg standaloneCfg "rtk";
  assert hasPkg standaloneCfg "pdfvision";
  assert hasPkg standaloneCfg "lean-ctx";
  # Node.js is omitted when no Node-based plugin (`agyFast`, `agyMemory`) is enabled.
  assert !(hasPkg noNodePluginsCfg "nodejs");
  assert hasPkg noNodePluginsCfg "rtk";
  # When `modules/home/nixpak` is active, `app.browserPkg` defaults to NixPak-sandboxed Brave.
  assert sandboxedAppCfg.nixDots.antigravity.app.browserPkg == sandboxedAppCfg.nixDots.sandbox.packages.brave;
  assert sandboxedAppCfg.nixDots.antigravity.app.browserPkg != pkgs.brave;
  # IDE opt-in adds `google-antigravity-ide`.
  assert hasPkg ideEnabledCfg "google-antigravity-ide";
  # NixOS-safe environment guards exported to BOTH shells and systemd user GUI sessions.
  assert defaultCfg.home.sessionVariables.AGY_CLI_DISABLE_AUTO_UPDATE == "true";
  assert defaultCfg.home.sessionVariables.AGY_CLI_AUTO_COMPACT_OVERRIDE == "500K";
  assert defaultCfg.home.sessionVariables.AGY_FAST_AUTO_UPDATE == "off";
  assert defaultCfg.home.sessionVariables.AGY_FAST_SPILL == "1";
  assert defaultCfg.home.sessionVariables.RTK_TELEMETRY_DISABLED == "1";
  assert defaultCfg.home.sessionVariables.LEAN_CTX_NO_UPDATE_CHECK == "1";
  assert defaultCfg.systemd.user.sessionVariables.AGY_CLI_DISABLE_AUTO_UPDATE == "true";
  assert defaultCfg.systemd.user.sessionVariables.AGY_CLI_AUTO_COMPACT_OVERRIDE == "500K";
  assert defaultCfg.systemd.user.sessionVariables.AGY_FAST_AUTO_UPDATE == "off";
  assert defaultCfg.systemd.user.sessionVariables.AGY_FAST_SPILL == "1";
  assert defaultCfg.systemd.user.sessionVariables.RTK_TELEMETRY_DISABLED == "1";
  assert defaultCfg.systemd.user.sessionVariables.LEAN_CTX_NO_UPDATE_CHECK == "1";
  # Disabling app/cli/plugins suppresses corresponding packages and env vars.
  assert !(hasPkg minimalDisabledCfg "libsecret");
  assert !(minimalDisabledCfg.home.sessionVariables ? AGY_CLI_DISABLE_AUTO_UPDATE);
  assert !(minimalDisabledCfg.home.sessionVariables ? AGY_CLI_AUTO_COMPACT_OVERRIDE);
  assert !(minimalDisabledCfg.home.sessionVariables ? AGY_FAST_AUTO_UPDATE);
  assert !(minimalDisabledCfg.home.sessionVariables ? AGY_FAST_SPILL);
  assert !(minimalDisabledCfg.home.sessionVariables ? RTK_TELEMETRY_DISABLED);
  assert !(minimalDisabledCfg.home.sessionVariables ? LEAN_CTX_NO_UPDATE_CHECK);
  # Built-in Home Manager programs.antigravity-cli wiring & defaults (always mutable for NixOS `agy-wrapper.sh`).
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
  # Native HM mutable activation for settings.json/mcp_config.json + plugin backup cleanup only (no config.json fight).
  assert defaultCfg.home.activation ? antigravitySettings;
  assert defaultCfg.home.activation ? antigravityCleanPluginBackups;
  assert !(defaultCfg.home.activation ? antigravitySharedConfig);
  assert !(defaultCfg.home.file ? ".gemini/antigravity-cli/settings.json");
  assert !(defaultCfg.home.file ? ".gemini/config/config.json");
  assert !(defaultCfg.home.file ? ".gemini/config/mcp_config.json");
  # Default 7 atomic Antigravity plugins.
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
  # Antigravity `mcp_config.json` uses `enabledTools` (never deprecated `excludeTools`).
  assert !(lib.hasInfix "excludeTools" pluginsSrc);
  assert lib.hasInfix "enabledTools" pluginsSrc;
  assert lib.hasInfix "LEAN_CTX_NO_UPDATE_CHECK" pluginsSrc;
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
  assert leanCtxCfgData.telemetry.preference == "explicitly_disabled"; true
