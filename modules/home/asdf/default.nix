{
  config,
  lib,
  pkgs,
  ...
}: {
  home = {
    packages = [pkgs.asdf-vm];
    sessionPath = ["\${ASDF_DATA_DIR:-$HOME/.asdf}/shims"];
    file.".asdfrc".text = ''
      legacy_version_file = yes
    '';
  };

  programs.zsh.initContent = lib.mkIf config.programs.zsh.enable (
    lib.mkOrder 550 ''
      fpath=(
        ''${ASDF_DATA_DIR:-$HOME/.asdf}/completions
        $fpath
      )
    ''
  );
}
