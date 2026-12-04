# Local nixpkgs overlay for custom upstream-tracked packages under `pkgs/` (Brave, Brave Origin).
# Version guard: if nixpkgs already ships an equal or newer version, nixpkgs wins automatically
# so local overrides never accidentally downgrade a package.
final: prev: let
  inherit (prev) lib;
  upstreamPkgs = import ../pkgs {
    pkgs = final;
    inherit prev;
  };
  applyGuard = name: pkg:
    if
      prev ? ${name}
      && (prev.${name} ? version)
      && (pkg ? version)
      && !(lib.versionOlder prev.${name}.version pkg.version)
    then prev.${name}
    else pkg;
in
  lib.mapAttrs applyGuard upstreamPkgs
