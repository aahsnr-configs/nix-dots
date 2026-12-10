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
  };

  xdg.configFile."pixi/config.toml".source = (pkgs.formats.toml {}).generate "pixi-config.toml" {
    default-channels = ["conda-forge"];
    shell.change-ps1 = false;
  };

  # Append ~/.pixi/bin after Nix profile paths so Pixi shims never shadow Nix
  # system python3 for `uv` (`only-system`).
  programs.zsh.initContent = lib.mkIf config.programs.zsh.enable (
    lib.mkOrder 1000 ''
      typeset -U path
      path+=("$HOME/.pixi/bin")
      if (( $+commands[pixi] )); then
        eval "$(pixi completion --shell zsh)"
      fi
    ''
  );
}
