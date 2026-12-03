{
  inputs,
  pkgs,
  ...
}: let
  packages = inputs.llm-agents-nix.packages.${pkgs.stdenv.hostPlatform.system};
in {
  home.packages = with packages; [
    kilocode-cli
    gemini-cli
    t3code-desktop
    zcode
    plannotator
    nono
    pdfvision
    rtk
  ];
}
