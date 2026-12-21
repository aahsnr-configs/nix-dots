# Declarative Visual Studio Code module for nix-dots (`aevora` & `zephyrus`).
# Uses Home Manager's native `programs.vscode` (disable per-host via `programs.vscode.enable = lib.mkForce false`).
# Extensions come from `inputs.nix-vscode-extensions` (with targeted NixOS ELF patches for
# native-binary extensions in `extensions.nix`) and the `agy` CLI from `inputs.antigravity-flake`.
{
  config,
  inputs,
  lib,
  pkgs,
  ...
}: let
  system = pkgs.stdenv.hostPlatform.system;
  antigravityCli = inputs.antigravity-flake.packages.${system}.antigravity-cli;

  # `pkgs.vscode` already injects Wayland Ozone + IME flags when `NIXOS_OZONE_WL=1`
  # and `WAYLAND_DISPLAY` are set; only pass `--disable-telemetry` here so headless CLI
  # invocations (`code --version`, etc.) stay clean and free of duplicate Wayland flags.
  vscodePackage = pkgs.vscode.override {
    commandLineArgs = "--disable-telemetry";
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
        inherit inputs lib pkgs;
        vscodeVersion = config.programs.vscode.package.version;
      };
      userSettings = import ./settings.nix {
        inherit config lib pkgs;
      };
      keybindings = import ./keybindings.nix;
    };
  };

  home = lib.mkIf config.programs.vscode.enable {
    # Symlink the Nix-built `agy` CLI into `~/.gemini/bin/agy` so the VS Code
    # `Google.google-antigravity` extension reuses it instead of downloading an unpatched binary.
    file.".gemini/bin/agy" = {
      source = "${antigravityCli}/bin/agy";
      force = true;
    };

    # When `antigravity-cli` changes in Nix, clear the extension's cached version sidecar
    # (`agy.version.json` / `agy.next`) so `Google.google-antigravity` re-detects the new version.
    activation.vscodeCleanAgySidecar = lib.hm.dag.entryAfter ["writeBoundary"] ''
      agy_dir="${config.home.homeDirectory}/.gemini/bin"
      stamp="$agy_dir/.nix-agy-store-path"
      target="${antigravityCli}"
      if [ -z "''${DRY_RUN:-}" ] && [ -d "$agy_dir" ]; then
        if [ ! -f "$stamp" ] || [ "$(cat "$stamp" 2>/dev/null || true)" != "$target" ]; then
          rm -f "$agy_dir/agy.version.json" "$agy_dir/agy.next"
          printf '%s\n' "$target" > "$stamp"
        fi
      fi
    '';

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
