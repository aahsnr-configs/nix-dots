# NixOS display manager module for Noctalia Greeter (git flake via `noctalia-greeter/cachix`
# so it tracks the latest cached git build on `https://noctalia.cachix.org`).
# Imported from modules/system/default.nix because greetd, Polkit, and
# AccountsService are system-level services.
{
  config,
  inputs,
  ...
}: let
  c = config.lib.stylix.colors.withHashtag;
in {
  imports = [
    inputs.noctalia-greeter.nixosModules.default
  ];

  services.displayManager.noctalia-greeter = {
    enable = true;

    # Allow Noctalia Shell's constrained appearance sync to update wallpaper,
    # monitor layout, and runtime sync state without a Polkit password prompt.
    passwordless-sync-users = ["ahsan"];

    settings = {
      session = {
        default = "Hyprland";
      };

      user = {
        default = "ahsan";
      };

      # Use Stylix colors declaratively for the greeter palette while keeping
      # wallpaper and output layout synced from Noctalia Shell's sync.toml.
      appearance = {
        scheme = "Synced";
        theme_mode = config.stylix.polarity;
        font_family = config.stylix.fonts.sansSerif.name;
        password_style = "default";
        hide_logo = false;
        power_buttons_position = "bottom-right";
        scheme_selector_position = "top-right";
        palette = {
          primary = c.base0D;
          on_primary = c.base00;
          secondary = c.base0E;
          on_secondary = c.base00;
          tertiary = c.base0C;
          on_tertiary = c.base00;
          error = c.base08;
          on_error = c.base00;
          surface = c.base00;
          on_surface = c.base05;
          surface_variant = c.base01;
          on_surface_variant = c.base04;
          outline = c.base03;
          shadow = c.base00;
          hover = c.base0C;
          on_hover = c.base00;
        };
        wallpaper = {
          blur = 0.75;
          tint = 0.30;
        };
      };

      clock = {
        enabled = true;
        position = "above-panel";
        time_format = "{:%I:%M %p}";
        date_format = "%b %d, %Y";
        time_font_size = 48;
        date_font_size = 14;
      };

      # Mirror monitor layout, orientation, and scale synced from Noctalia Shell.
      output = {
        use_synced_settings = true;
      };

      cursor = {
        theme = config.stylix.cursor.name;
        size = config.stylix.cursor.size;
        path = "${config.stylix.cursor.package}";
      };

      keyboard = {
        layout = "us";
        numlock = true;
      };

      idle = {
        timeout = 300;
      };
    };
  };
}
