# Antigravity CLI (`agy`) configuration backed by Home Manager's built-in `programs.antigravity-cli`.
# Plain-English summary:
# - Installs `google-antigravity-cli` from `antigravity-nix` and merges declarative defaults into
#   `~/.gemini/antigravity-cli/settings.json` with `0600` writable permissions (`mutableSettings`).
# - Keeps optional keybindings in `~/.gemini/antigravity-cli/keybindings.json`.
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

  # Official Antigravity CLI settings defaults tailored for nix-dots.
  defaultCliSettings = {
    colorScheme = "tokyo night";
    editorMode = "vim";
    enableTerminalSandbox = true;
    toolPermission = "proceed-in-sandbox";
    allowNonWorkspaceAccess = true;
    notifications = true;
    voice = {
      voice = "Olin";
    };
  };

  mergedCliSettings = lib.recursiveUpdate defaultCliSettings cfg.cli.settings;

  hasKeybindings = cfg.cli.keybindings != {};
  keybindingsFile = jsonFormat.generate "antigravity-cli-keybindings.json" cfg.cli.keybindings;

  # Enable Home Manager's native module whenever CLI, global rules, or shared MCP servers are active.
  enableHmModule = cfg.cli.enable || cfg.rules.enable || (cfg.mcp.servers != {});
in {
  config = lib.mkIf cfg.enable (lib.mkMerge [
    {
      programs.antigravity-cli = {
        enable = enableHmModule;
        package =
          if cfg.cli.enable
          then antigravityPkgs.google-antigravity-cli
          else null;
        inherit (cfg) mutableSettings;
        settings = lib.mkIf cfg.cli.enable mergedCliSettings;
        permissions = lib.mkIf (cfg.cli.enable && cfg.cli.permissions != null) cfg.cli.permissions;
      };
    }

    (lib.mkIf (cfg.cli.enable && hasKeybindings && cfg.mutableSettings) {
      home.activation.antigravityKeybindings = lib.hm.dag.entryAfter ["linkGeneration"] (
        lib.hm.generators.mkImpureConfigMerger {
          inherit pkgs;
          format = "json";
          empty = "{}";
          jqOperation = "$dynamic * $static";
          path = "${config.home.homeDirectory}/.gemini/antigravity-cli/keybindings.json";
          staticSettings = keybindingsFile;
          mode = "600";
        }
      );
    })

    (lib.mkIf (cfg.cli.enable && hasKeybindings && !cfg.mutableSettings) {
      home.file.".gemini/antigravity-cli/keybindings.json".source = keybindingsFile;
    })
  ]);
}
