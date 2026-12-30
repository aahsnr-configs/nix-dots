{
  config,
  pkgs,
  ...
}: {
  # High-risk GUI apps (brave, brave-origin, obsidian, zoom, ferdium, ticktick,
  # appflowy, onlyoffice-desktopeditors, blender, transmission_4-gtk) are
  # wrapped in modules/home/nixpak/, and repomix is wrapped in modules/home/bwrap/.
  home.packages = with pkgs; [
    bazaar
    bitwarden-desktop
    nwg-look
    nix-index
    nix-prefetch-git
    nix-prefetch-github
    adw-gtk3
    qt6Packages.qt6ct
    trash-cli
    adwaita-icon-theme
    hicolor-icon-theme
    (config.stylix.icons.package or papirus-icon-theme)
    papers
    (pkgs.callPackage ./zotero.nix {})
  ];
}
