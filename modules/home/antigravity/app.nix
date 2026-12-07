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
  pkgs,
  ...
}: let
  cfg = config.nixDots.antigravity;
  system = pkgs.stdenv.hostPlatform.system;
  antigravityPkgs = inputs.antigravity-nix.packages.${system};
  jsonFormat = pkgs.formats.json {};

  packageOverrides = {
    inherit (cfg.app) useFHS browserPkg useUserProfile;
  };

  appPackage = antigravityPkgs.google-antigravity.override packageOverrides;
  idePackage = antigravityPkgs.google-antigravity-ide.override packageOverrides;

  # Keep `~/.gemini/config/config.json`'s `plugins` map in sync with declarative plugin toggles.
  # Emit explicit false booleans too so disabling a previously enabled plugin reverts cleanly.
  managedPlugins = {
    agy-fast = cfg.plugins.enable && cfg.plugins.agyFast;
    agy-memory = cfg.plugins.enable && cfg.plugins.agyMemory;
    context-mode = cfg.plugins.enable && cfg.plugins.contextMode;
    keenable = cfg.plugins.enable && cfg.plugins.keenable;
    keenable-select = cfg.plugins.enable && cfg.plugins.keenableSelect;
    lean-ctx = cfg.plugins.enable && cfg.plugins.leanCtx;
    pdfvision = cfg.plugins.enable && cfg.plugins.pdfvision;
    rtk = cfg.plugins.enable && cfg.plugins.rtk;
  };

  sharedConfig =
    lib.recursiveUpdate {
      plugins = managedPlugins;
    }
    cfg.app.config;

  hasSharedConfig = sharedConfig != {};
  sharedConfigFile = jsonFormat.generate "antigravity-shared-config.json" sharedConfig;
in {
  config = lib.mkIf cfg.enable (lib.mkMerge [
    {
      home.packages =
        lib.optional cfg.app.enable appPackage
        ++ lib.optional cfg.ide.enable idePackage;
    }

    (lib.mkIf (hasSharedConfig && cfg.mutableSettings) {
      home.activation.antigravitySharedConfig = lib.hm.dag.entryAfter ["linkGeneration"] (
        lib.hm.generators.mkImpureConfigMerger {
          inherit pkgs;
          format = "json";
          empty = "{}";
          jqOperation = "$dynamic * $static";
          path = "${config.home.homeDirectory}/.gemini/config/config.json";
          staticSettings = sharedConfigFile;
          mode = "600";
        }
      );
    })

    (lib.mkIf (hasSharedConfig && !cfg.mutableSettings) {
      home.file.".gemini/config/config.json".source = sharedConfigFile;
    })
  ]);
}
