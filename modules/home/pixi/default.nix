# Pixi cross-platform package/environment manager (conda-forge default, Zsh completions).
# Leaves your prompt clean (`change-ps1 = false`) so Starship handles prompt formatting.
{
  config,
  lib,
  pkgs,
  ...
}: {
  home = {
    packages = [pkgs.pixi];
    sessionPath = ["$HOME/.pixi/bin"];
  };

  xdg.configFile."pixi/config.toml".source = (pkgs.formats.toml {}).generate "pixi-config.toml" {
    default-channels = ["conda-forge"];
    shell.change-ps1 = false;
  };

  programs.zsh.initContent = lib.mkIf config.programs.zsh.enable (
    lib.mkOrder 1000 ''
      if (( $+commands[pixi] )); then
        eval "$(pixi completion --shell zsh)"
      fi
    ''
  );
}
