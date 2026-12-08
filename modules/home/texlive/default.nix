# Declarative TeX Live module using Home Manager's native `programs.texlive`
# (disable per-host via `programs.texlive.enable = lib.mkForce false`).
{
  config,
  lib,
  pkgs,
  ...
}: let
  upstream = import ./upstream/builder.nix {inherit lib pkgs;};
in {
  programs.texlive = {
    enable = lib.mkDefault true;

    # Home Manager's `programs.texlive` evaluates `lib.attrValues (extraPackages ps)`
    # (sorted lexicographically by key) when calling `texlive.withPackages`.
    # Keying `baseScheme` under `upstream.baseSchemeKey` ("~baseScheme", ASCII 0x7e)
    # guarantees it sorts after every upstream package so strictly newer CTAN
    # derivations win `genericClosure` deduplication while Nixpkgs keeps compiled
    # engines, fallback packages, and equal-or-newer revisions.
    extraPackages = lib.mkDefault (
      ps:
        upstream.selectNewerAttrs ps
        // {
          ${upstream.baseSchemeKey} = ps.${upstream.baseScheme};
        }
    );
  };

  home.packages = lib.mkIf config.programs.texlive.enable [
    pkgs.texlab
    pkgs.tectonic
    pkgs.ghostscript
    pkgs.imagemagick
  ];
}
