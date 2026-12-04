# btop system monitor (CPU/RAM/GPU/disk/network) with vim navigation keys (j/k).
# Color theme is managed automatically by Stylix.
{...}: {
  programs.btop = {
    enable = true;
    settings = {
      vim_keys = true;
    };
  };
}
