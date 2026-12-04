# Main desktop user account (`ahsan`) and its default login shell (Zsh).
{pkgs, ...}: {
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
