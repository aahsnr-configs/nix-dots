{
  inputs,
  pkgs,
  ...
}: let
  packages = inputs.llm-agents-nix.packages.${pkgs.stdenv.hostPlatform.system};
in {
  home.packages = with packages; [
    kilocode-cli
    opencode2
    oh-my-opencode
    t3code-desktop
    zcode
    plannotator
    nono
    skills
    pdfvision
    rtk
  ];
}
