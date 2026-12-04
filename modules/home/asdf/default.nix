# asdf runtime version manager (supports `.tool-versions` and legacy version files like `.nvmrc`).
# Works cleanly alongside `programs.nix-ld` when language shims download prebuilt native binaries.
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
