{pkgs, ...}: {
  home.packages = [pkgs.asdf-vm];
  home.sessionPath = ["\${ASDF_DATA_DIR:-$HOME/.asdf}/shims"];
}
