# User-space Bazzite-inspired gaming tools and launchers.
# Automatically enabled on hosts where nixDots.gaming.enable = true (`aevora` and `zephyrus`).
{
  lib,
  pkgs,
  osConfig ? null,
  ...
}: let
  gamingEnabled = osConfig != null && (osConfig.nixDots.gaming.enable or false);
in {
  config = lib.mkIf gamingEnabled {
    home.packages = with pkgs; [
      # Game launchers & Wine/Proton tooling
      lutris
      heroic
      umu-launcher
      protonup-qt
      winetricks

      # Overlays, shaders & controller utilities
      goverlay
      vkbasalt
      dualsensectl
    ];

    # Declarative MangoHud baseline: opt-in per game (`mangohud %command%`), hidden until Shift_R+F12.
    programs.mangohud = {
      enable = true;
      enableSessionWide = false;
      settings = {
        no_display = true;
        toggle_hud = "Shift_R+F12";
        fps = true;
        frametime = true;
        frame_timing = true;
        gpu_stats = true;
        gpu_temp = true;
        gpu_power = true;
        cpu_stats = true;
        cpu_temp = true;
        ram = true;
        vram = true;
        gamemode = true;
        vkbasalt = true;
        position = "top-left";
        # mkForce overrides Stylix's automatic MangoHud opacity setting to avoid a config collision.
        background_alpha = lib.mkForce 0.4;
      };
    };
  };
}
