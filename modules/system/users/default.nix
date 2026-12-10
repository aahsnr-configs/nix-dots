# Main desktop user account (`ahsan`) and its default login shell (Zsh).
{
  config,
  lib,
  pkgs,
  ...
}: let
  # Assisted-by: Antigravity:gemini-4-argon (2026-12-11)
  hasDeclarativeAuth = u:
    (u.password or null)
    != null
    || (u.hashedPassword or null) != null
    || (u.hashedPasswordFile or null) != null
    || (u.initialPassword or null) != null
    || (u.initialHashedPassword or null) != null
    || (u.openssh.authorizedKeys.keys or []) != []
    || (u.openssh.authorizedKeys.keyFiles or []) != [];
  ahsanUser = config.users.users.ahsan or {};
  rootUser = config.users.users.root or {};
in {
  warnings =
    lib.optional ((!(config.users.mutableUsers or true) || (config.preservation.enable or false)) && !(hasDeclarativeAuth ahsanUser) && !(hasDeclarativeAuth rootUser))
    "nixDots: neither 'ahsan' nor 'root' has a declarative password or SSH authorizedKey while root is ephemeral (preservation.enable) or users.mutableUsers is false (Phase-1 lockout risk). Set an initialHashedPassword or authorizedKey before running disko-install, or enable nixDots.secrets (Phase 2).";

  users.users.ahsan = {
    isNormalUser = true;
    uid = 1000;
    # Keep user systemd services (like rclone or emacs daemon) alive when logged out.
    linger = true;
    description = "Ahsanur Rahman";
    # Keep group membership minimal: `input` is intentionally omitted because it lets
    # any user program read raw keystrokes from /dev/input/event*; udev uaccess handles
    # gamepads, audio, and displays safely for the active desktop session.
    extraGroups = [
      "wheel" # Allows running sudo
      "i2c" # Monitor brightness control via ddcutil
      "lp" # Printing access
      "scanner" # Scanner access (SANE/HPLIP)
      "networkmanager" # Manage Wi-Fi and VPN connections
    ];
    shell = pkgs.zsh;
  };
  programs.zsh.enable = true;
}
