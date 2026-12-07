# Exposes local packages under `pkgs/by-name/` directly (unguarded) for
# `nix build .#<name>` and `nix-update --flake <name>`.
{
  pkgs,
  prev ? pkgs,
}:
(import ./lib.nix).mkPackages {
  inherit pkgs prev;
  dir = ./by-name;
}
