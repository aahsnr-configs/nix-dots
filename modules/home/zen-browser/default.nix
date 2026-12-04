# Zen Browser (Firefox-based browser) configured via the beta flake module and themed by Stylix.
{inputs, ...}: {
  imports = [
    inputs.zen-browser.homeModules.beta
  ];

  programs.zen-browser.enable = true;

  stylix.targets.zen-browser = {
    enable = true;
    profileNames = ["default"];
  };
}
