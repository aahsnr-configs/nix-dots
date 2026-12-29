# App, scratchpad, Noctalia, and shell/screenshot keybindings managed by `hyprswhkd`
# (`baskerville/sxhkd` v0.6.3 syntax).
# Plain-English summary:
# - Owns the user/launcher/chord layer (9 top-level launchers + 26 chord bindings across 6 prefixes = 35 binds).
# - All compositor/WM, Papyrus/Leftscroll, pointer drag/wheel, hardware-key, and `zephyrus` lid-switch
#   bindings live in `binds.nix` with zero key overlap.
{
  config,
  lib,
  pkgs,
  ...
}: let
  inherit (import ./vars.nix {inherit lib;}) terminal browser guiFileManager editor ipc pypr;

  commandLauncher = lib.getExe (pkgs.writeShellApplication {
    name = "hypr-command-launcher";
    runtimeInputs = [config.programs.noctalia.package pkgs.bash pkgs.runapp];
    text = ''
      command=$(noctalia dmenu --prompt "Run command" </dev/null) || exit 0
      [[ -n "$command" ]] || exit 0
      exec runapp --slice=app.slice -- bash -lc "$command"
    '';
  });

  # Launch Hyprland-bound apps in isolated transient systemd units under built-in `app.slice`.
  runAppPrefix = "${lib.getExe pkgs.runapp} --slice=app.slice --";
  runApp = cmd: "${runAppPrefix} ${cmd}";
in {
  xdg.configFile."hyprswhkd/hyprswhkdrc".text = ''
    # hyprswhkd user/launcher keybindings (35 bindings; WM & Papyrus binds stay in `binds.nix`).
    #
    # Reload:      pkill -USR1 -x hyprswhkd   (or: hyprctl hyprswhkd reload)
    # Toggle grab: pkill -USR2 -x hyprswhkd   (or: hyprctl hyprswhkd toggle_grab)
    # Abort chain: kill -ALRM "$HYPRSWHKD_PID" (or: hyprctl hyprswhkd abort_chain)
    # Status JSON: hyprctl hyprswhkd status
    # Offline lint: hyprswhkd --check --strict-warnings

    # ── Top-level launchers, screenshots & scratchpads ──────────────────────────
    super + d
        ${ipc} panel-toggle launcher

    super + x
        ${ipc} panel-toggle session

    super + Return
        ${runApp terminal}

    {alt,ctrl,super} + Print
        screenshot -{r,f,w}

    super + shift + s
        screenshot -r

    super + shift + Return
        ${pypr} toggle term

    super + ctrl + b
        ${pypr} expose

    # ── One-shot app, scratchpad & Noctalia chord chains ────────────────────────

    # Scratchpads (super + p ; ...)
    super + p ; {t,n,y}
        ${pypr} toggle {term,tuifm,yazi}

    # GUI apps (super + g ; ...)
    super + g ; {b,f,e}
        ${runAppPrefix} {${browser},${guiFileManager},${editor}}

    # TUI apps (super + t ; ...)
    super + t ; {y,b,e,h}
        ${runAppPrefix} ${terminal} -e {yazi,btop,nvim,herdr}

    # Noctalia launchers (super + shift + l ; ...)
    super + shift + l ; v
        ${ipc} panel-toggle clipboard

    super + shift + l ; w
        ${ipc} panel-toggle launcher /win

    super + shift + l ; period
        ${commandLauncher}

    super + shift + l ; shift + period
        ${ipc} panel-toggle launcher /emo

    # Noctalia core (super + n ; ...)
    super + n ; c
        ${ipc} panel-toggle control-center

    super + n ; comma
        ${ipc} settings-toggle

    super + n ; a
        ${ipc} panel-toggle control-center calendar

    super + n ; i
        ${ipc} panel-toggle control-center system

    super + n ; p
        ${ipc} panel-toggle launcher '/pan notes'

    # Noctalia misc (super + m ; ...)
    super + m ; {i,w,b,n,p,k,x}
        ${ipc} {caffeine-toggle,wifi-toggle,bluetooth-toggle,nightlight-toggle,power-cycle,session lock,session lock-and-suspend}
  '';
}
