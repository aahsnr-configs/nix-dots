# Per-app private XDG directories under ~/.var/app/<appId>, with read-only host
# GTK/Qt theme overlays so Stylix and Catppuccin themes apply inside sandboxes.
{
  config,
  lib,
  sloth,
  ...
}: {
  options.xdgStorage.enable =
    lib.mkEnableOption "private per-app XDG cache, config, data and state directories"
    // {
      default = true;
    };

  config.bubblewrap.bind = lib.mkIf config.xdgStorage.enable (
    with sloth; {
      rw = lib.mkBefore [
        [
          (mkdir appCacheDir)
          xdgCacheHome
        ]
        [
          (mkdir appConfigDir)
          xdgConfigHome
        ]
        [
          (mkdir appDataDir)
          xdgDataHome
        ]
        [
          (mkdir (concat' appDir "/state"))
          xdgStateHome
        ]
      ];
      ro = [
        (concat' xdgConfigHome "/gtk-2.0")
        (concat' xdgConfigHome "/gtk-3.0")
        (concat' xdgConfigHome "/gtk-4.0")
        (concat' xdgConfigHome "/qt5ct")
        (concat' xdgConfigHome "/qt6ct")
        (concat' xdgConfigHome "/Kvantum")
        (concat' xdgConfigHome "/kdeglobals")
      ];
    }
  );
}
