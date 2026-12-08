# Antigravity 2.0 Desktop App, optional IDE, and shared `~/.gemini/config/config.json`.
# Plain-English summary:
# - Installs `google-antigravity` (and optionally `google-antigravity-ide`) from `antigravity-nix`,
#   overriding `browserPkg` to Brave so nix-dots doesn't pull an extra Google Chrome package.
# - Deep-merges shared plugin enablement and `userSettings` into `~/.gemini/config/config.json`
#   with `0600` writable permissions so Desktop App UI toggles and sidecars continue to work.
{
  config,
  inputs,
  lib,
  options,
  pkgs,
  ...
}: let
  cfg = config.nixDots.antigravity;
  system = pkgs.stdenv.hostPlatform.system;
  antigravityPkgs = inputs.antigravity-nix.packages.${system};
  jsonFormat = pkgs.formats.json {};

  sandboxActive =
    (options ? nixDots)
    && (options.nixDots ? sandbox)
    && config.nixDots.sandbox.enable;

  isSandboxedBrave =
    sandboxActive && cfg.app.browserPkg.outPath == config.nixDots.sandbox.packages.brave.outPath;

  packageOverrides =
    {
      inherit (cfg.app) useFHS browserPkg useUserProfile;
    }
    // lib.optionalAttrs (cfg.app.useUserProfile && isSandboxedBrave) {
      browserProfileDir = "$HOME/.config/BraveSoftware/Brave-Browser";
    };

  appPackage = antigravityPkgs.google-antigravity.override packageOverrides;
  idePackage = antigravityPkgs.google-antigravity-ide.override packageOverrides;

  # Keep `~/.gemini/config/config.json`'s `plugins` map in sync with declarative plugin toggles
  # using Antigravity's `{ "enabled": bool }` object schema so `$dynamic * $static` preserves
  # runtime metadata (e.g. `installedFrom`). Only emitted when `plugins.enable = true`.
  mkPluginEntry = enabled: {inherit enabled;};
  managedPlugins = {
    agy-fast = mkPluginEntry cfg.plugins.agyFast;
    agy-memory = mkPluginEntry cfg.plugins.agyMemory;
    context-mode = mkPluginEntry cfg.plugins.contextMode;
    keenable = mkPluginEntry cfg.plugins.keenable;
    keenable-select = mkPluginEntry cfg.plugins.keenableSelect;
    lean-ctx = mkPluginEntry cfg.plugins.leanCtx;
    pdfvision = mkPluginEntry cfg.plugins.pdfvision;
    rtk = mkPluginEntry cfg.plugins.rtk;
  };

  sharedConfig =
    lib.recursiveUpdate
    (lib.optionalAttrs cfg.plugins.enable {plugins = managedPlugins;})
    cfg.app.config;

  hasSharedConfig = sharedConfig != {};
  sharedConfigPath = "${config.home.homeDirectory}/.gemini/config/config.json";
  sharedConfigFile = (jsonFormat.generate "antigravity-shared-config.json" sharedConfig).overrideAttrs (old: {
    passthru = (old.passthru or {}) // {data = sharedConfig;};
  });
in {
  config = lib.mkIf cfg.enable (lib.mkMerge [
    {
      home.packages =
        lib.optional cfg.app.enable appPackage
        ++ lib.optional cfg.ide.enable idePackage;
    }

    (lib.mkIf (hasSharedConfig && cfg.mutableSettings) {
      home.activation.antigravitySharedConfig = lib.hm.dag.entryAfter ["linkGeneration"] ''
        if [[ ! -v DRY_RUN && -L ${lib.escapeShellArg sharedConfigPath} ]]; then
          resolved_target="$(${lib.getExe' pkgs.coreutils "readlink"} -f -- ${lib.escapeShellArg sharedConfigPath} 2>/dev/null || true)"
          case "$resolved_target" in
            ${lib.escapeShellArg builtins.storeDir}/*-antigravity-shared-config.json)
              verboseEcho "Removing stale declarative symlink at ${sharedConfigPath} before mutable merge"
              run rm -- ${lib.escapeShellArg sharedConfigPath}
              ;;
          esac
        fi
        ${lib.hm.generators.mkImpureConfigMerger {
          inherit pkgs;
          format = "json";
          empty = "{}";
          jqOperation = "$dynamic * $static";
          path = sharedConfigPath;
          staticSettings = sharedConfigFile;
          mode = "600";
        }}
      '';
    })

    (lib.mkIf (hasSharedConfig && !cfg.mutableSettings) {
      home.file.".gemini/config/config.json".source = sharedConfigFile;
      home.activation.antigravityImmutableSharedConfig = lib.hm.dag.entryBetween ["linkGeneration"] ["writeBoundary"] (
        lib.hm.generators.mkImpureConfigCleanup {
          file = config.home.file.".gemini/config/config.json";
        }
      );
    })
  ]);
}
