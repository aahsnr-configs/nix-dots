{
  lib,
  pkgs,
  epkgs,
}: let
  manifest = import ./manifest.nix;
  overrides = import ./overrides.nix {inherit pkgs;};
  lock = builtins.fromJSON (builtins.readFile ./lock.json);

  fetchUpstreamSrc = meta:
    if meta.fetcher == "github"
    then
      pkgs.fetchFromGitHub {
        inherit (meta) owner repo rev hash;
      }
    else
      pkgs.fetchgit {
        inherit (meta) url rev hash;
      };

  # Only the 5 native C/C++/Zig binary packages are borrowed from Nix epkgs.
  nativeSet = lib.genAttrs manifest.nixNativePackages (name: epkgs.${name});

  # Isolated pure-Nix scope built strictly from upstream Git sources in lock.json.
  # Zero pure-Elisp packages are pulled from nixpkgs melpa/elpa/nongnu sets.
  upstreamPackages = lib.fix (self: let
    allAvailable = nativeSet // self;

    mkPkg = name: meta: let
      base = epkgs.melpaBuild ({
          pname = name;
          ename = name;
          version = "${meta.date}.0";
          commit = meta.rev;
          src = fetchUpstreamSrc meta;
          packageRequires =
            map (
              dep:
                allAvailable.${dep}
                or (throw "Upstream Emacs package '${name}' requires unresolved dependency '${dep}' (run: nix run .#update-emacs-packages)")
            )
            meta.requires;
        }
        // lib.optionalAttrs (meta ? files && meta.files != null) {
          inherit (meta) files;
        });
      overrideFn = overrides.${name} or (p: p);
    in
      overrideFn base;
  in
    lib.mapAttrs mkPkg lock.packages);
in {
  packages = upstreamPackages;
  nativePackages = nativeSet;
  selected =
    (map (name: upstreamPackages.${name}) manifest.packages)
    ++ (map (name: nativeSet.${name}) manifest.nixNativePackages)
    ++ [epkgs.treesit-grammars.with-all-grammars];
}
