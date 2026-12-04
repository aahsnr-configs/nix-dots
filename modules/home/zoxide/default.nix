# Zoxide smart `cd` directory jumper (`z <partial-name>` and `zz` interactive picker in Zsh).
{...}: {
  programs.zoxide = {
    enable = true;
    enableZshIntegration = true;
  };
}
