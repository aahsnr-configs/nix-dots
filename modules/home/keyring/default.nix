{...}: {
  # Desktop secret storage (passwords, OAuth tokens, etc.) unlocked via PAM on login.
  services.gnome-keyring = {
    enable = true;
    components = ["secrets"];
  };

  # Native OpenSSH user agent (exposes $XDG_RUNTIME_DIR/ssh-agent for AddKeysToAgent=yes).
  services.ssh-agent.enable = true;
}
