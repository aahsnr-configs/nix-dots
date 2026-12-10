# Direnv automatically loads per-project `.envrc` environments when you `cd` into a folder.
# `hide_env_diff = true` keeps your terminal prompt quiet instead of printing long env diffs.
{...}: {
  programs.direnv = {
    enable = true;
    enableZshIntegration = true;
    nix-direnv.enable = true;
    config.global.hide_env_diff = true;
  };
}
