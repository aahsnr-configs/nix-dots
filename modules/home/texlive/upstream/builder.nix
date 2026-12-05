{
  lib,
  pkgs,
}: let
  manifest = import ./manifest.nix;
  overrides = import ./overrides.nix {inherit pkgs;};
  lock = builtins.fromJSON (builtins.readFile ./lock.json);

  mkTlnetPkg = name: meta: let
    tarName = "${name}.r${toString meta.revision}.tar.xz";
    src = pkgs.fetchurl {
      urls = [
        "${lock.mirrors.ctan}/archive/${tarName}"
        "${lock.mirrors.archive}/archive/${tarName}"
      ];
      inherit (meta) sha512;
    };
    base = pkgs.stdenvNoCC.mkDerivation {
      pname = name;
      inherit (meta) version;
      inherit src;
      outputs = ["tex"];
      preHook = ''
        export out="''${out:-$tex}"
      '';
      dontConfigure = true;
      dontBuild = true;
      sourceRoot = ".";
      installPhase = ''
        runHook preInstall
        mkdir -p "$tex"
        if [ -d texmf-dist ]; then
          cp -r texmf-dist/. "$tex/"
        else
          for dir in tex fonts dvips metapost metafont bibtex makeindex scripts omega asymptote source; do
            if [ -d "$dir" ]; then
              cp -r "$dir" "$tex/"
            fi
          done
        fi
        runHook postInstall
      '';
      passthru =
        {
          inherit (meta) revision;
          tlDeps = ps:
            lib.filter (d: d != null) (
              map (dep: upstreamPackages.${dep} or ps.${dep} or null) (meta.deps or [])
            );
        }
        // lib.optionalAttrs ((meta.fontMaps or []) != []) {
          inherit (meta) fontMaps;
        };
      meta = {
        description = meta.shortdesc or "Upstream TeX Live package ${name}";
        homepage = "https://ctan.org/pkg/${name}";
        platforms = lib.platforms.all;
      };
    };
    overrideFn = overrides.${name} or (p: p);
  in
    overrideFn base;

  mkCustomPkg = name: meta: let
    src =
      if meta.fetcher == "github"
      then
        pkgs.fetchFromGitHub {
          inherit (meta) owner repo rev hash;
        }
      else
        pkgs.fetchgit {
          inherit (meta) url rev hash;
        };
    subdir = meta.subdir or ".";
    base = pkgs.stdenvNoCC.mkDerivation {
      pname = name;
      version = meta.date or "0-unstable";
      inherit src;
      outputs = ["tex"];
      preHook = ''
        export out="''${out:-$tex}"
      '';
      dontConfigure = true;
      dontBuild = true;
      installPhase = ''
        runHook preInstall
        mkdir -p "$tex/tex/latex/${name}"
        if [ -d "${subdir}/tex" ]; then
          cp -r "${subdir}/tex" "$tex/"
        else
          find "${subdir}" -maxdepth 2 \( -name '*.sty' -o -name '*.cls' -o -name '*.def' -o -name '*.cfg' -o -name '*.clo' \) \
            -exec cp -t "$tex/tex/latex/${name}" {} +
        fi
        runHook postInstall
      '';
      passthru = {
        tlDeps = ps:
          lib.filter (d: d != null) (
            map (dep: upstreamPackages.${dep} or ps.${dep} or null) (meta.deps or [])
          );
      };
    };
    overrideFn = overrides.${name} or (p: p);
  in
    overrideFn base;

  tlnetPackages = lib.mapAttrs mkTlnetPkg (lock.packages or {});
  customPackages = lib.mapAttrs mkCustomPkg (lock.customSources or {});
  upstreamPackages = tlnetPackages // customPackages;
in {
  packages = upstreamPackages;
  selected =
    (lib.attrValues tlnetPackages)
    ++ (lib.attrValues customPackages);
  inherit (manifest) baseScheme;
}
