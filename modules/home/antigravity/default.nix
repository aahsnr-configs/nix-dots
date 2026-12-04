# Google Antigravity desktop app, IDE, and CLI packages from the `antigravity-nix` flake input.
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
