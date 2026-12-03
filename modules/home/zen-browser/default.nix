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
