# ~/nix-dots/modules/home/pay-respects/default.nix
{...}: {
  programs.pay-respects = {
    enable = true;
    enableZshIntegration = true;
    options = [
      "--alias"
      "f"
    ];
  };
}
