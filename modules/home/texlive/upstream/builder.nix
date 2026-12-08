{
  lib,
  pkgs,
}: let
  manifest = import ./manifest.nix;
  overrides = import ./overrides.nix {inherit pkgs;};
  lock = builtins.fromJSON (builtins.readFile ./lock.json);

  missingScriptOverrides = lib.filter (
    name: (lock.packages or {}) ? ${name} && !(overrides ? ${name})
  ) (manifest.scriptPackages or []);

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
      dontUnpack = true;
      dontConfigure = true;
      dontBuild = true;
      installPhase = ''
        runHook preInstall
        mkdir -p "$tex"
        tar -xf "$src" -C "$tex" \
          --exclude='./tlpkg' --exclude='tlpkg' \
          --exclude='./source' --exclude='source' \
          --keep-old-files
        if [ -d "$tex/texmf-dist" ]; then
          cp -r "$tex/texmf-dist/." "$tex/"
          rm -rf "$tex/texmf-dist"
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
        outputsToInstall = [];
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
      else if meta.fetcher == "git"
      then
        pkgs.fetchgit {
          inherit (meta) url rev hash;
        }
      else
        throw "modules/home/texlive/upstream: unsupported customSources fetcher '${toString meta.fetcher}' for '${name}'";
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
          found=0
          while IFS= read -r -d "" f; do
            cp "$f" "$tex/tex/latex/${name}/"
            found=1
          done < <(find "${subdir}" -maxdepth 2 \( -name '*.sty' -o -name '*.cls' -o -name '*.def' -o -name '*.cfg' -o -name '*.clo' \) -print0)
          if [ "$found" -eq 0 ]; then
            echo "error: no TeX files found under '${subdir}' for customSources.${name}" >&2
            exit 1
          fi
        fi
        runHook postInstall
      '';
      passthru = {
        tlDeps = ps:
          lib.filter (d: d != null) (
            map (dep: upstreamPackages.${dep} or ps.${dep} or null) (meta.deps or [])
          );
      };
      meta = {
        description = meta.shortdesc or "Custom upstream TeX Live package ${name}";
        outputsToInstall = [];
        platforms = lib.platforms.all;
      };
    };
    overrideFn = overrides.${name} or (p: p);
  in
    overrideFn base;

  tlnetPackages = lib.mapAttrs mkTlnetPkg (lock.packages or {});
  customPackages = lib.mapAttrs mkCustomPkg (lock.customSources or {});
  upstreamPackages = tlnetPackages // customPackages;
in
  assert lib.assertMsg ((lock.schemaVersion or null) == 1)
  "modules/home/texlive/upstream/lock.json: expected schemaVersion 1";
  assert lib.assertMsg (missingScriptOverrides == [])
  "modules/home/texlive/upstream: scriptPackages missing entries in overrides.nix: ${lib.concatStringsSep ", " missingScriptOverrides}"; {
    packages = upstreamPackages;
    selected = lib.attrValues upstreamPackages;
    inherit (manifest) baseScheme;
  }
