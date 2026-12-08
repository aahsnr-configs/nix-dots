# Exposes packages listed in `pkgs/manifest.nix` directly (unguarded when locked)
# for `nix build .#<attrPath>`.
{pkgs}:
(import ./lib.nix).mkPackages {
  inherit pkgs;
  manifest = import ./manifest.nix;
  lock = builtins.fromJSON (builtins.readFile ./lock.json);
}
