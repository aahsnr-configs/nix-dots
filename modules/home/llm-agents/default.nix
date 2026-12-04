# AI coding CLI agents and helper tools from the `llm-agents-nix` flake input.
# Tip: run untrusted sessions under AppArmor via `aa-run ai-agent-restricted -- gemini`
# or inside an ephemeral Bubblewrap sandbox via `bwrap-run --rw --pasta -- <agent>`.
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
