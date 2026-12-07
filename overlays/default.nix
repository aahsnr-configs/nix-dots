# Local nixpkgs overlay for upstream-tracked packages under `pkgs/by-name/`.
# Auto-injects `prev.<name>` when overriding an existing nixpkgs package and
# enforces the `lib.versionOlder` no-downgrade guard so nixpkgs wins whenever
# nixpkgs >= local (preserving `cache.nixos.org` hits).
(import ../pkgs/lib.nix).mkOverlay ../pkgs/by-name
