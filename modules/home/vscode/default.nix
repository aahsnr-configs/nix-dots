# Declarative Visual Studio Code module for nix-dots (`aevora` & `zephyrus`).
# Uses Home Manager's native `programs.vscode` (disable per-host via `programs.vscode.enable = lib.mkForce false`).
# Extensions come from `inputs.nix-vscode-extensions` (except `debugpy`/`jupyter`, which
# prefer NixOS-patched `pkgs.vscode-extensions`) and the `agy` CLI from `inputs.antigravity-nix`.
{
  config,
  inputs,
  lib,
  pkgs,
  ...
}: let
  system = pkgs.stdenv.hostPlatform.system;
  antigravityCli = inputs.antigravity-nix.packages.${system}.google-antigravity-cli;

  vscodePackage = pkgs.vscode.override {
    commandLineArgs = lib.concatStringsSep " " [
      "--ozone-platform-hint=auto"
      "--enable-wayland-ime"
      "--wayland-text-input-version=3"
      "--disable-telemetry"
    ];
  };
in {
  programs.vscode = {
    enable = lib.mkDefault true;
    package = lib.mkDefault vscodePackage;
    mutableExtensionsDir = lib.mkIf config.programs.vscode.enable false;

    argvSettings = lib.mkIf config.programs.vscode.enable {
      enable-crash-reporter = false;
      password-store = "gnome-libsecret";
    };

    profiles.default = lib.mkIf config.programs.vscode.enable {
      enableUpdateCheck = false;
      enableExtensionUpdateCheck = false;
      extensions = import ./extensions.nix {
        inherit inputs pkgs;
        vscodeVersion = config.programs.vscode.package.version;
      };
      userSettings = import ./settings.nix {
        inherit config lib pkgs;
      };
      keybindings = import ./keybindings.nix;
    };
  };

  home = lib.mkIf config.programs.vscode.enable {
    file.".gemini/bin/agy" = {
      source = antigravityCli.unwrapped or "${antigravityCli}/bin/agy";
      force = true;
    };

    sessionVariables = {
      NIXOS_OZONE_WL = lib.mkDefault "1";
      AGY_CLI_DISABLE_AUTO_UPDATE = lib.mkDefault "true";
      DOCKER_HOST = lib.mkDefault "unix://$XDG_RUNTIME_DIR/podman/podman.sock";
    };
  };

  systemd.user.sessionVariables = lib.mkIf config.programs.vscode.enable {
    NIXOS_OZONE_WL = lib.mkDefault "1";
    AGY_CLI_DISABLE_AUTO_UPDATE = lib.mkDefault "true";
    DOCKER_HOST = lib.mkDefault "unix://$XDG_RUNTIME_DIR/podman/podman.sock";
  };
}
