# hyprswhkd Home Manager wiring: installs the unprivileged companion `hyprswhkd` CLI/signal proxy,
# deploys a comment-only starter `hyprswhkdrc` (coexisting cleanly with `binds.nix` until bindings
# are migrated), and runs `hyprswhkd.service` under `hyprland-session.target`.
{
  inputs,
  lib,
  pkgs,
  ...
}: let
  system = pkgs.stdenv.hostPlatform.system;
  hyprswhkdPkg = pkgs.callPackage ./hyprswhkd {
    hyprland = inputs.hyprland.packages.${system}.hyprland;
  };
in {
  home.packages = [
    hyprswhkdPkg
  ];

  # Starter hyprswhkdrc (no active bindings yet; existing keybindings remain in `binds.nix` / `workspaces.nix`).
  xdg.configFile."hyprswhkd/hyprswhkdrc".text = ''
    # hyprswhkd configuration — 1-1 baskerville/sxhkd v0.6.3 syntax for Hyprland/Wayland.
    #
    # Reload:      pkill -USR1 -x hyprswhkd   (or: hyprctl hyprswhkd reload)
    # Toggle grab: pkill -USR2 -x hyprswhkd   (or: hyprctl hyprswhkd toggle_grab)
    # Abort chain: kill -ALRM "$HYPRSWHKD_PID" (or: hyprctl hyprswhkd abort_chain)
    # Status JSON: hyprctl hyprswhkd status
    # Offline lint: hyprswhkd --check --strict-warnings
    #
    # Existing Hyprland Lua keybindings remain in `modules/home/hypr/binds.nix` and
    # `modules/home/hypr/workspaces.nix` until you decide to port them here.
  '';

  systemd.user.services.hyprswhkd = {
    Unit = {
      Description = "hyprswhkd companion CLI/signal proxy (HYPRSWHKD_PID, SIGUSR1/SIGUSR2/SIGALRM)";
      PartOf = ["hyprland-session.target"];
      After = ["hyprland-session.target"];
      ConditionEnvironment = "HYPRLAND_INSTANCE_SIGNATURE";
    };
    Service = {
      ExecStart = "${lib.getExe' hyprswhkdPkg "hyprswhkd"} -m -1";
      Restart = "on-failure";
      RestartSec = 1;
    };
    Install.WantedBy = ["hyprland-session.target"];
  };
}
