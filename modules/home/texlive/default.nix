{
  lib,
  pkgs,
  ...
}: let
  upstream = import ./upstream/builder.nix {inherit lib pkgs;};

  # Place upstream CTAN tlnet derivations before Nixpkgs's baseScheme so
  # build-tex-env's genericClosure overrides older Nixpkgs revisions by pname
  # while keeping Nixpkgs's compiled engines and fallback packages.
  tex = pkgs.texlive.withPackages (
    ps:
      upstream.selected
      ++ [ps.${upstream.baseScheme}]
  );
in {
  home.packages = with pkgs; [
    tex
    texlab
    tectonic
    ghostscript
    imagemagick
  ];
}
