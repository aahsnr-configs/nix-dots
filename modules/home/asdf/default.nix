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
    file.".asdfrc".text = ''
      legacy_version_file = yes
    '';
  };

  # Append asdf shims after Nix profile paths so shims never shadow Nix system
  # python3 for `uv` (`only-system`). `asdf-vm` already provides `_asdf` in
  # `share/zsh/site-functions`.
  programs.zsh.initContent = lib.mkIf config.programs.zsh.enable (
    lib.mkOrder 1000 ''
      typeset -U path
      path+=("''${ASDF_DATA_DIR:-$HOME/.asdf}/shims")
    ''
  );
}
