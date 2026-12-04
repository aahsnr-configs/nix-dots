# Auto-discovers every subdirectory under `pkgs/` that contains a `default.nix` and exposes it as a package.
{
  pkgs,
  prev ? pkgs,
  ...
}: let
  inherit (prev) lib;
  entries = builtins.readDir ./.;
  pkgDirs =
    lib.filterAttrs (
      name: type:
        type == "directory" && builtins.pathExists (./. + "/${name}/default.nix")
    )
    entries;
in
  lib.mapAttrs (
    name: _:
      pkgs.callPackage (./. + "/${name}") {
        inherit prev;
      }
  )
  pkgDirs
