# Tealdeer (fast Rust `tldr` command cheat sheets).
# Automatically refreshes its local page cache once every 30 days (720 hours) when run.
{...}: {
  programs.tealdeer = {
    enable = true;
    enableAutoUpdates = false;
    settings.updates = {
      auto_update = true;
      auto_update_interval_hours = 720;
    };
  };
}
