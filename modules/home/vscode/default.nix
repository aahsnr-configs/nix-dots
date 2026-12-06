# Declarative Visual Studio Code module for nix-dots (`aevora` & `zephyrus`).
# Plain-English summary:
# - Installs Official VS Code (`pkgs.vscode`) with native Wayland + `gnome-keyring` support,
#   strictly declarative extensions (`mutableExtensionsDir = false`), zero telemetry, zero
#   built-in Copilot/AI, Google Antigravity, Python (Pylance + Ruff) + Jupyter + Data Wrangler,
#   VSCodeVim (with full Jupyter Notebook Vim ergonomics), and a Doom Emacs `SPC` which-key tree.
# - Gated behind `nixDots.vscode.enable` (default `true`) so any host can opt out cleanly.
{
  config,
  inputs,
  lib,
  pkgs,
  ...
}: let
  cfg = config.nixDots.vscode;
  system = pkgs.stdenv.hostPlatform.system;
  antigravityCli = inputs.antigravity-nix.packages.${system}.google-antigravity-cli;

  vscodePackage = cfg.package.override {
    commandLineArgs = lib.concatStringsSep " " (
      [
        "--ozone-platform-hint=auto"
      ]
      ++ lib.optionals cfg.enableWaylandIme [
        "--enable-wayland-ime"
        "--wayland-text-input-version=3"
      ]
      ++ [
        "--password-store=gnome-libsecret"
        "--disable-telemetry"
      ]
    );
  };

  defaultExtensions = import ./extensions.nix {
    inherit inputs pkgs;
    vscodeVersion = cfg.package.version;
  };

  defaultSettings = import ./settings.nix {
    inherit config lib pkgs;
  };

  defaultKeybindings = import ./keybindings.nix {
    inherit lib;
  };
in {
  options.nixDots.vscode = {
    enable = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Enable the declarative VS Code module with Antigravity, Python/Jupyter, Vim, and Doom Emacs bindings.";
    };

    package = lib.mkOption {
      type = lib.types.package;
      default = pkgs.vscode;
      description = "Base VS Code package to wrap with Wayland, keyring, and zero-telemetry flags.";
    };

    enableWaylandIme = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Pass Wayland text-input-v3 IME flags (`--enable-wayland-ime`, `--wayland-text-input-version=3`). Disable if using fcitx5 and encountering Electron candidate-window bugs.";
    };

    linkAntigravityCli = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Symlink `~/.gemini/bin/agy` to the Nix-packaged `google-antigravity-cli` binary so the `Google.google-antigravity` VS Code extension reuses it instead of downloading an unpatched ELF binary.";
    };

    extraExtensions = lib.mkOption {
      type = lib.types.listOf lib.types.package;
      default = [];
      description = "Additional VS Code extensions appended to the default profile.";
    };

    extraSettings = lib.mkOption {
      type = lib.types.attrsOf lib.types.anything;
      default = {};
      description = "Extra settings recursively merged into `programs.vscode.profiles.default.userSettings`.";
    };

    extraKeybindings = lib.mkOption {
      type = lib.types.listOf (lib.types.attrsOf lib.types.anything);
      default = [];
      description = "Extra keybindings appended to `programs.vscode.profiles.default.keybindings`.";
    };
  };

  config = lib.mkIf cfg.enable {
    programs.vscode = {
      enable = true;
      package = vscodePackage;
      mutableExtensionsDir = false;

      # Runtime arguments read by VS Code before the workbench starts:
      # - `enable-crash-reporter = false` stops Chromium/Electron crashpad uploads.
      # - `password-store = "gnome-libsecret"` guarantees Secret Service auth persistence on Hyprland
      #   (used by Google Antigravity, GitHub/Git, and Remote SSH).
      argvSettings = {
        enable-crash-reporter = false;
        password-store = "gnome-libsecret";
      };

      profiles.default = {
        enableUpdateCheck = false;
        enableExtensionUpdateCheck = false;
        extensions = defaultExtensions ++ cfg.extraExtensions;
        userSettings = lib.recursiveUpdate defaultSettings cfg.extraSettings;
        keybindings = defaultKeybindings ++ cfg.extraKeybindings;
      };
    };

    home = {
      file = lib.optionalAttrs cfg.linkAntigravityCli {
        ".gemini/bin/agy" = {
          source = "${antigravityCli}/bin/agy";
          force = true;
        };
      };

      sessionVariables = {
        NIXOS_OZONE_WL = lib.mkDefault "1";
        AGY_CLI_DISABLE_AUTO_UPDATE = lib.mkDefault "true";
      };
    };

    systemd.user.sessionVariables = {
      NIXOS_OZONE_WL = lib.mkDefault "1";
      AGY_CLI_DISABLE_AUTO_UPDATE = lib.mkDefault "true";
      # Ensure GUI-launched VS Code inherits rootless Podman's Docker-compatible socket
      # for `docker-compose` / Dev Containers.
      DOCKER_HOST = lib.mkDefault "unix://$XDG_RUNTIME_DIR/podman/podman.sock";
    };
  };
}
