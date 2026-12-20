# Assisted-by: Antigravity:gemini-4-neon (2026-12-20)
# Declarative Paseo Home Manager module (CLI + Desktop App + optional user daemon).
# Plain-English summary:
# - Installs Paseo CLI/daemon (`paseo`, `paseo-server`) and Desktop App (`paseo-desktop`)
#   from `github:getpaseo/paseo`.
# - Merges declarative defaults into writable `0600` `~/.paseo/config.json` (and optional
#   plugin settings such as `better-paseo/presentation.json`) via `mkImpureConfigMerger`
#   so runtime plugin installs, passwords, and UI toggles survive Home Manager rebuilds.
# - Wires host-local privacy defaults (`127.0.0.1:6767`, `relay.enabled = false`),
#   disables Copilot, and propagates Antigravity and OpenCode environment variables so
#   Paseo-launched agents inherit `nix-dots` policies and `~/.agents/skills`.
{
  config,
  inputs,
  lib,
  options,
  pkgs,
  ...
}: let
  cfg = config.nixDots.paseo;
  jsonFormat = pkgs.formats.json {};
  system = pkgs.stdenv.hostPlatform.system;

  homePrefix = "${config.home.homeDirectory}/";
  homeDirInHome = lib.hasPrefix homePrefix cfg.homeDir;
  homeDirRel = lib.removePrefix homePrefix cfg.homeDir;

  antigravityCliActive =
    (options ? nixDots)
    && (options.nixDots ? antigravity)
    && config.nixDots.antigravity.enable
    && config.nixDots.antigravity.cli.enable;

  antigravityAutoCompact =
    if antigravityCliActive
    then config.nixDots.antigravity.cli.autoCompactOverride
    else null;

  opencodeMutableActive =
    (options ? nixDots)
    && (options.nixDots ? opencode)
    && config.nixDots.opencode.enable
    && config.nixDots.opencode.mutableSettings;

  defaultProviders =
    {
      copilot.enabled = false;
    }
    // lib.optionalAttrs antigravityCliActive {
      antigravity.env =
        {
          AGY_CLI_DISABLE_AUTO_UPDATE = "true";
        }
        // lib.optionalAttrs (antigravityAutoCompact != null && antigravityAutoCompact != "") {
          AGY_CLI_AUTO_COMPACT_OVERRIDE = antigravityAutoCompact;
        };
    }
    // lib.optionalAttrs opencodeMutableActive {
      opencode.env = {
        OPENCODE_CONFIG = "${config.xdg.configHome}/opencode/home-manager.json";
      };
    };

  mergedProviders = lib.recursiveUpdate defaultProviders cfg.providers;

  baseConfig = {
    "$schema" = "https://paseo.sh/schemas/paseo.config.v1.json";
    version = 1;
    app = {
      baseUrl = cfg.appBaseUrl;
    };
    daemon = {
      listen = cfg.daemon.listen;
      cors = {
        allowedOrigins = cfg.daemon.cors.allowedOrigins;
      };
      relay = {
        enabled = cfg.daemon.relay.enable;
      };
      tools = {
        enabled = cfg.daemon.tools.enable;
        groups = {
          inherit
            (cfg.daemon.tools.groups)
            orchestration
            schedules
            changeRequests
            browser
            ;
        };
      };
    };
    inherit (cfg) pluginsEnabled;
    agents = {
      idleRuntimeCleanup = cfg.agents.idleRuntimeCleanup;
      providers = mergedProviders;
    };
  };

  effectiveConfig = lib.recursiveUpdate baseConfig cfg.settings;
  configJsonFile = jsonFormat.generate "paseo-config.json" effectiveConfig;

  # Flatten `pluginSettings.<pluginId>.<fileKey>` into a list of file specs.
  pluginSettingEntries = lib.flatten (
    lib.mapAttrsToList (
      pluginId: files:
        lib.mapAttrsToList (fileKey: value: {
          inherit pluginId fileKey value;
          attrName = "paseoPluginSetting-${pluginId}-${fileKey}";
          relPath = "${homeDirRel}/plugin-settings/${pluginId}/${fileKey}.json";
          absPath = "${cfg.homeDir}/plugin-settings/${pluginId}/${fileKey}.json";
          file = jsonFormat.generate "paseo-plugin-${pluginId}-${fileKey}.json" value;
        })
        files
    )
    cfg.pluginSettings
  );

  immutableFiles =
    lib.optional (!cfg.mutableSettings) "${homeDirRel}/config.json"
    ++ lib.optionals (!cfg.mutableSettings) (map (entry: entry.relPath) pluginSettingEntries);

  immutableConfigCleanup =
    lib.concatMapStrings (
      relPath:
        lib.hm.generators.mkImpureConfigCleanup {
          file = config.home.file.${relPath};
        }
    )
    immutableFiles;

  defaultHomeDir = "${config.home.homeDirectory}/.paseo";

  daemonEnv =
    {
      PASEO_HOME = cfg.homeDir;
      PASEO_LISTEN = cfg.daemon.listen;
    }
    // cfg.daemon.environment;
in {
  options.nixDots.paseo = {
    enable = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Enable declarative Paseo CLI, Desktop App, and configuration management.";
    };

    package = lib.mkOption {
      type = lib.types.nullOr lib.types.package;
      default = inputs.paseo.packages.${system}.paseo;
      defaultText = lib.literalExpression "inputs.paseo.packages.\${system}.paseo";
      description = "Paseo CLI and daemon (`paseo`, `paseo-server`) package to install (set `null` to omit).";
    };

    desktop = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Install the Paseo Electron desktop application (`paseo-desktop`).";
      };

      package = lib.mkOption {
        type = lib.types.nullOr lib.types.package;
        default = inputs.paseo.packages.${system}.desktop;
        defaultText = lib.literalExpression "inputs.paseo.packages.\${system}.desktop";
        description = "Paseo desktop package to install when `desktop.enable = true`.";
      };
    };

    homeDir = lib.mkOption {
      type = lib.types.str;
      default = defaultHomeDir;
      defaultText = lib.literalExpression ''"\${config.home.homeDirectory}/.paseo"'';
      description = "Directory for Paseo state (`PASEO_HOME`).";
    };

    appBaseUrl = lib.mkOption {
      type = lib.types.str;
      default = "https://app.paseo.sh";
      description = "Base URL used for pairing links and app redirects (`app.baseUrl`).";
    };

    mutableSettings = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = ''
        Merge declarative settings into writable `0600` JSON files (`config.json` and
        `plugin-settings/<plugin>/<name>.json`) on Home Manager activation so runtime plugin
        installs, `paseo daemon set-password`, and UI toggles survive rebuilds.
      '';
    };

    pluginsEnabled = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Master switch for Paseo daemon plugins (`pluginsEnabled`).";
    };

    daemon = {
      enable = lib.mkOption {
        type = lib.types.bool;
        default = false;
        description = ''
          Run `paseo-server` as a persistent `systemd --user` service.
          Kept `false` by default because `paseo-desktop` manages its own local daemon
          instance; enable for headless or always-on background daemon workflows.
        '';
      };

      listen = lib.mkOption {
        type = lib.types.str;
        default = "127.0.0.1:6767";
        description = "Primary listen address for the Paseo daemon (`daemon.listen`).";
      };

      cors.allowedOrigins = lib.mkOption {
        type = lib.types.listOf lib.types.str;
        default = ["https://app.paseo.sh"];
        description = "Allowed CORS origins for browser requests (`daemon.cors.allowedOrigins`).";
      };

      relay.enable = lib.mkOption {
        type = lib.types.bool;
        default = false;
        description = "Enable outbound connection to the Paseo E2EE relay (`daemon.relay.enabled`).";
      };

      tools = {
        enable = lib.mkOption {
          type = lib.types.bool;
          default = true;
          description = "Inject Paseo built-in tools into launched agents (`daemon.tools.enabled`).";
        };

        groups = {
          orchestration = lib.mkOption {
            type = lib.types.bool;
            default = true;
            description = "Enable Paseo orchestration tools (`daemon.tools.groups.orchestration`).";
          };

          schedules = lib.mkOption {
            type = lib.types.bool;
            default = true;
            description = "Enable schedule and heartbeat tools (`daemon.tools.groups.schedules`).";
          };

          changeRequests = lib.mkOption {
            type = lib.types.bool;
            default = true;
            description = "Enable PR/MR change-request tools (`daemon.tools.groups.changeRequests`).";
          };

          browser = lib.mkOption {
            type = lib.types.bool;
            default = false;
            description = "Enable browser automation tools (`daemon.tools.groups.browser`).";
          };
        };
      };

      extraArgs = lib.mkOption {
        type = lib.types.listOf lib.types.str;
        default = [];
        description = "Extra CLI arguments appended to `paseo-server` when `daemon.enable = true`.";
      };

      environment = lib.mkOption {
        type = lib.types.attrsOf lib.types.str;
        default = {};
        description = "Extra environment variables for `systemd.user.services.paseo`.";
      };

      environmentFile = lib.mkOption {
        type = lib.types.nullOr lib.types.path;
        default = null;
        example = "/run/agenix/paseo-env";
        description = "Optional systemd `EnvironmentFile` for secrets (e.g. `PASEO_PASSWORD`) without entering `/nix/store`.";
      };
    };

    agents = {
      idleRuntimeCleanup = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = "Release resumable idle agent runtimes after one hour (`agents.idleRuntimeCleanup`).";
      };
    };

    providers = lib.mkOption {
      type = lib.types.attrsOf jsonFormat.type;
      default = {};
      description = ''
        Extra or overriding entries merged into `agents.providers` in `config.json`.
        By default, `copilot` is disabled and `antigravity`/`opencode` inherit their
        `nix-dots` environment guards when those modules are active.
      '';
    };

    pluginSettings = lib.mkOption {
      type = lib.types.attrsOf (lib.types.attrsOf jsonFormat.type);
      default = {
        better-paseo.presentation = {
          version = 1;
          values = {
            autoUpdateCheck = true;
            accent = "host";
            uiFont = "host";
            inlineCodeColor = "grey";
            monoFont = "host";
            customMonoFont = "";
            codeFontSize = null;
            blockFontSize = 13;
            toolDetail = "collapsed";
            pathDisplay = "relative";
            fileOpenApp = "system";
            hoverPreview = true;
            hoverDelaySeconds = 1;
            previewWrap = true;
            detailsFontSize = 13;
            blockDetails = true;
            previewLineNumbers = true;
            previewStripes = true;
            chatEnabled = true;
            timelineLevel = "detailed";
            enhancedUserBubble = false;
            selectionActions = true;
            assistantMarkdown = true;
            liveUiReplies = false;
            passThroughTools = "";
            googleFavicons = false;
            linkTitles = true;
            markdownVariant = "document";
            rowLabelStyle = "icon";
            compactRowSpacing = true;
            compactReplySpacing = true;
            language = "system";
          };
        };
      };
      description = ''
        Declarative plugin settings written to `<homeDir>/plugin-settings/<plugin>/<file>.json`.
        Merged with `$dynamic * $static` when `mutableSettings = true`.
      '';
    };

    settings = lib.mkOption {
      inherit (jsonFormat) type;
      default = {};
      description = "Freeform overrides deep-merged into `<homeDir>/config.json` (must match Paseo's strict `PersistedConfigSchema`).";
    };

    resolvedConfig = lib.mkOption {
      inherit (jsonFormat) type;
      readOnly = true;
      internal = true;
      default = effectiveConfig;
      description = "Read-only resolved `config.json` attribute set for contract inspection.";
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = !cfg.daemon.enable || cfg.package != null;
        message = "nixDots.paseo.daemon.enable requires nixDots.paseo.package to be non-null.";
      }
      {
        assertion = cfg.mutableSettings || homeDirInHome;
        message = "nixDots.paseo.mutableSettings = false requires nixDots.paseo.homeDir to be inside home.homeDirectory.";
      }
    ];

    home = {
      packages =
        lib.optional (cfg.package != null) cfg.package
        ++ lib.optional (cfg.desktop.enable && cfg.desktop.package != null) cfg.desktop.package;

      sessionVariables = lib.mkIf (cfg.homeDir != defaultHomeDir) {
        PASEO_HOME = cfg.homeDir;
      };

      file = lib.mkIf (!cfg.mutableSettings) (
        {
          "${homeDirRel}/config.json".source = configJsonFile;
        }
        // builtins.listToAttrs (
          map (entry: {
            name = entry.relPath;
            value = {source = entry.file;};
          })
          pluginSettingEntries
        )
      );

      activation = lib.mkMerge [
        (lib.mkIf (immutableConfigCleanup != "") {
          paseoImmutableConfig =
            lib.hm.dag.entryBetween ["linkGeneration"] ["writeBoundary"] immutableConfigCleanup;
        })
        (lib.mkIf cfg.mutableSettings {
          paseoConfigActivation = lib.hm.dag.entryAfter ["linkGeneration"] (
            lib.hm.generators.mkImpureConfigMerger {
              inherit pkgs;
              format = "json";
              empty = "{}";
              jqOperation = "$dynamic * $static";
              path = "${cfg.homeDir}/config.json";
              mode = "600";
              staticSettings = configJsonFile;
            }
          );
        })
        (lib.mkIf (cfg.mutableSettings && pluginSettingEntries != []) (
          builtins.listToAttrs (
            map (entry: {
              name = entry.attrName;
              value = lib.hm.dag.entryAfter ["linkGeneration"] (
                lib.hm.generators.mkImpureConfigMerger {
                  inherit pkgs;
                  format = "json";
                  empty = "{}";
                  jqOperation = "$dynamic * $static";
                  path = entry.absPath;
                  mode = "600";
                  staticSettings = entry.file;
                }
              );
            })
            pluginSettingEntries
          )
        ))
      ];
    };

    systemd.user = {
      sessionVariables = lib.mkIf (cfg.homeDir != defaultHomeDir) {
        PASEO_HOME = cfg.homeDir;
      };

      services.paseo = lib.mkIf cfg.daemon.enable {
        Unit = {
          Description = "Paseo self-hosted coding agent daemon";
          After = ["network.target"];
        };
        Service = {
          ExecStart =
            "${lib.getExe' cfg.package "paseo-server"}"
            + lib.optionalString (!cfg.daemon.relay.enable) " --no-relay"
            + lib.concatMapStrings (arg: " ${lib.escapeShellArg arg}") cfg.daemon.extraArgs;
          Environment = lib.mapAttrsToList (k: v: "${k}=${v}") daemonEnv;
          EnvironmentFile = lib.mkIf (cfg.daemon.environmentFile != null) cfg.daemon.environmentFile;
          Restart = "on-failure";
          RestartSec = 5;
        };
        Install = {
          WantedBy = ["default.target"];
        };
      };
    };
  };
}
