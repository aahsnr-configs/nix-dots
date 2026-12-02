{
  inputs,
  pkgs,
  ...
}: let
  packages = inputs.antigravity-nix.packages.${pkgs.stdenv.hostPlatform.system};
in {
  home.packages = with packages; [
    google-antigravity
    google-antigravity-ide
    google-antigravity-cli
  ];
}
