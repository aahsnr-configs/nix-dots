{...}: {
  # programs.mpv.package (with mpris, thumbnail, sponsorblock bundled) is set in
  # modules/home/nixpak/default.nix to satisfy Home Manager's mutual-exclusion
  # assertion between programs.mpv.package and programs.mpv.scripts.
  programs.mpv = {
    enable = true;
    config = {
      gpu-context = "wayland";
      hwdec = "auto";
      osc = "no";
      profile = "gpu-hq";
      vo = "gpu";
    };
  };
}
