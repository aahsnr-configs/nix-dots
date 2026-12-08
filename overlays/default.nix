# Local nixpkgs overlay driven by `pkgs/manifest.nix` and `pkgs/lock.json`.
# Supports top-level packages and dotted paths (including `python3*Packages` and
# `overrideScope` sets) with a `lib.versionOlder` no-downgrade guard so nixpkgs
# wins automatically whenever nixpkgs >= lock (preserving `cache.nixos.org` hits).
(import ../pkgs/lib.nix).mkOverlay {
  manifest = import ../pkgs/manifest.nix;
  lock = builtins.fromJSON (builtins.readFile ../pkgs/lock.json);
}
