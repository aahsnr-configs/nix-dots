# hyprswhkd Home Manager wiring: installs the unprivileged companion `hyprswhkd` CLI/signal proxy,
# provides a default comment-only fallback `hyprswhkdrc` (overridden by `binds.nix`),
# and runs `hyprswhkd.service` under `hyprland-session.target`.
{
  inputs,
  lib,
  pkgs,
  ...
}: let
  system = pkgs.stdenv.hostPlatform.system;
  hyprlandPkgs = inputs.hyprland.inputs.nixpkgs.legacyPackages.${system};
  hyprswhkdPkg = hyprlandPkgs.callPackage ./hyprswhkd {
    hyprland = inputs.hyprland.packages.${system}.hyprland;
  };
in {
  home.packages = [
    hyprswhkdPkg
  ];

  # Fallback starter hyprswhkdrc when `binds.nix` is not imported, plus live SIGUSR1
  # reload whenever `hyprswhkdrc` changes during Home Manager activation (`nrs`).
  xdg.configFile."hyprswhkd/hyprswhkdrc" = {
    text = lib.mkDefault ''
      # hyprswhkd configuration — 1-1 baskerville/sxhkd v0.6.3 syntax for Hyprland/Wayland.
      #
      # Reload:      pkill -USR1 -x hyprswhkd   (or: hyprctl hyprswhkd reload)
      # Toggle grab: pkill -USR2 -x hyprswhkd   (or: hyprctl hyprswhkd toggle_grab)
      # Abort chain: kill -ALRM "$HYPRSWHKD_PID" (or: hyprctl hyprswhkd abort_chain)
      # Status JSON: hyprctl hyprswhkd status
      # Offline lint: hyprswhkd --check --strict-warnings
    '';
    onChange = ''
      if ${pkgs.systemd}/bin/systemctl --user is-active --quiet hyprswhkd.service 2>/dev/null; then
        ${pkgs.systemd}/bin/systemctl --user kill -s USR1 hyprswhkd.service 2>/dev/null || true
      fi
    '';
  };

  systemd.user.services.hyprswhkd = {
    Unit = {
      Description = "hyprswhkd companion CLI/signal proxy (HYPRSWHKD_PID, SIGUSR1/SIGUSR2/SIGALRM)";
      PartOf = ["hyprland-session.target"];
      After = ["hyprland-session.target"];
      ConditionEnvironment = "HYPRLAND_INSTANCE_SIGNATURE";
    };
    Service = {
      Environment = [
        "HYPRSWHKD_SHELL=${pkgs.bash}/bin/sh"
        # Seamlessly re-attach across live `libhyprswhkd.so` unload/reload during `nrs` plugin hot-swaps.
        "HYPRSWHKD_RECONNECT=1"
      ];
      ExecStart = "${lib.getExe' hyprswhkdPkg "hyprswhkd"} -m -1";
      # Preserve GUI/TUI apps launched by hotkeys when restarting hyprswhkd.service.
      KillMode = "process";
      Restart = "on-failure";
      RestartSec = 1;
    };
    Install.WantedBy = ["hyprland-session.target"];
  };
}
