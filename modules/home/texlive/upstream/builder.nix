{
  lib,
  pkgs,
}: let
  manifest = import ./manifest.nix;
  overrides = import ./overrides.nix {inherit lib pkgs;};
  lock = builtins.fromJSON (builtins.readFile ./lock.json);

  rawPackages = lock.packages or {};
  rawCustom = lock.customSources or {};
  allNames = builtins.attrNames rawPackages ++ builtins.attrNames rawCustom;

  missingScriptOverrides = lib.filter (
    name: rawPackages ? ${name} && !(overrides ? ${name})
  ) (manifest.scriptPackages or []);

  # Home Manager's `programs.texlive` passes `lib.attrValues (extraPackages ps)`
  # (sorted lexicographically) to `texlive.withPackages`. This sentinel sorts
  # after ASCII `[0-9A-Za-z_-]` so `baseScheme` always trails upstream overrides.
  baseSchemeKey = "~baseScheme";
  invalidSentinelOrder = lib.filter (name: !(name < baseSchemeKey)) allNames;

  parseRev = rev: let
    m = builtins.match "([0-9]+).*" (toString rev);
  in
    if m == null
    then 0
    else lib.toIntBase10 (builtins.head m);

  isNewerThanNixpkgs = ps: name: drv:
    !(ps ? ${name}) || parseRev drv.revision > parseRev (ps.${name}.revision or 0);

  preferUpstream = ps: name: drv:
    !(ps ? ${name}) || parseRev drv.revision >= parseRev (ps.${name}.revision or 0);

  resolvePkg = ps: name:
    customPackages.${
      name
    } or (
      if tlnetPackages ? ${name} && preferUpstream ps name tlnetPackages.${name}
      then tlnetPackages.${name}
      else ps.${name} or null
    );

  mkTlnetUrls = tarName:
    ["${lock.mirrors.ctan}/archive/${tarName}"]
    ++ lib.optional ((lock.mirrors.archive or null) != null) "${lock.mirrors.archive}/archive/${tarName}";

  mkLicenses = names:
    map (l: lib.licenses.${l}) (lib.filter (l: lib.licenses ? ${l}) names);

  mkTlnetPkg = name: meta: let
    revisionStr = toString meta.revision;
    stripPrefix = meta.stripPrefix or 1;
    hasRunfiles = meta.hasRunfiles or true;
    hasTlpkg = meta.hasTlpkg or false;
    docHash = meta.docHash or null;
    sourceHash = meta.sourceHash or null;
    hasDocfiles = docHash != null;
    hasSource = sourceHash != null;
    hasManpages = (meta.hasManpages or false) && hasDocfiles;
    hasInfo = (meta.hasInfo or false) && hasDocfiles;
    hasCatalogue = meta.hasCatalogue or true;
    catalogue = meta.catalogue or name;
    licenses = mkLicenses (meta.licenses or []);

    runSrc = pkgs.fetchurl {
      urls = mkTlnetUrls "${name}.r${revisionStr}.tar.xz";
      inherit (meta) hash;
    };

    pkgMeta =
      {
        description = meta.shortdesc or "Upstream TeX Live package ${name}";
        outputsToInstall = [];
        platforms = lib.platforms.all;
      }
      // lib.optionalAttrs hasCatalogue {
        homepage = "https://ctan.org/pkg/${catalogue}";
      }
      // lib.optionalAttrs (licenses != []) {
        license = licenses;
      };

    basePassthru =
      {
        pname = name;
        revision = revisionStr;
        inherit (meta) version;
        outputSpecified = true;
        tlDeps = ps:
          lib.filter (d: d != null) (
            map (resolvePkg ps) (meta.deps or [])
          );
      }
      // lib.optionalAttrs ((meta.fontMaps or []) != []) {
        inherit (meta) fontMaps;
      }
      // lib.optionalAttrs ((meta.hyphenPatterns or []) != []) {
        inherit (meta) hyphenPatterns;
      }
      // lib.optionalAttrs ((meta.formats or []) != []) {
        inherit (meta) formats;
      }
      // lib.optionalAttrs ((meta.postactionScript or null) != null) {
        inherit (meta) postactionScript;
      };

    mkContainer = {
      tlOutputName,
      src,
      strip ? stripPrefix,
      tarExcludes ? ["--exclude=tlpkg"],
      tarMembers ? [],
    }:
      removeAttrs (pkgs.stdenvNoCC.mkDerivation (finalAttrs: {
        pname = name;
        inherit (meta) version;
        inherit src;
        outputs = [tlOutputName];
        strictDeps = true;
        preHook = ''
          export out="''${${tlOutputName}}"
        '';
        dontUnpack = true;
        dontConfigure = true;
        dontBuild = true;
        dontFixup = true;
        installPhase = ''
          runHook preInstall
          mkdir -p "$out"
          tar -xf "${finalAttrs.src}" \
            --strip-components=${toString strip} \
            -C "$out" \
            --anchored \
            ${lib.concatStringsSep " " tarExcludes} \
            --keep-old-files \
            ${lib.concatStringsSep " " tarMembers}
          runHook postInstall
        '';
        passthru = basePassthru // {inherit tlOutputName;};
        meta = pkgMeta;
      })) ["out"];

    mkDocLinkContainer = tlOutputName: subdir:
      removeAttrs (pkgs.stdenvNoCC.mkDerivation (finalAttrs: {
        pname = name;
        inherit (meta) version;
        outputs = [tlOutputName];
        strictDeps = true;
        dontUnpack = true;
        dontConfigure = true;
        dontBuild = true;
        dontFixup = true;
        inherit (rawContainers) texdoc;
        preHook = ''
          export out="''${${tlOutputName}}"
        '';
        installPhase = ''
          runHook preInstall
          if [ -d "${finalAttrs.texdoc}/doc/${subdir}" ]; then
            mkdir -p "$out/share"
            ln -s "${finalAttrs.texdoc}/doc/${subdir}" "$out/share/${subdir}"
          else
            mkdir -p "$out"
          fi
          runHook postInstall
        '';
        passthru = basePassthru // {inherit tlOutputName;};
        meta = pkgMeta;
      })) ["out"];

    rawContainers =
      lib.optionalAttrs hasRunfiles {
        tex = mkContainer {
          tlOutputName = "tex";
          src = runSrc;
        };
      }
      // lib.optionalAttrs hasTlpkg {
        tlpkg = mkContainer {
          tlOutputName = "tlpkg";
          src = runSrc;
          strip = 1;
          tarExcludes = ["--exclude=tlpkg/tlpobj"];
          tarMembers = ["tlpkg"];
        };
      }
      // lib.optionalAttrs hasDocfiles {
        texdoc = mkContainer {
          tlOutputName = "texdoc";
          src = pkgs.fetchurl {
            urls = mkTlnetUrls "${name}.doc.r${revisionStr}.tar.xz";
            hash = docHash;
          };
        };
      }
      // lib.optionalAttrs hasSource {
        texsource = mkContainer {
          tlOutputName = "texsource";
          src = pkgs.fetchurl {
            urls = mkTlnetUrls "${name}.source.r${revisionStr}.tar.xz";
            hash = sourceHash;
          };
        };
      }
      // lib.optionalAttrs hasManpages {
        man = mkDocLinkContainer "man" "man";
      }
      // lib.optionalAttrs hasInfo {
        info = mkDocLinkContainer "info" "info";
      };

    # Expose sibling outputs on every container (mirroring build-texlive-package.nix)
    # without adding an `out` attribute on non-binary packages.
    containers = lib.mapAttrs (_: drv: drv // containers) rawContainers;

    outputs =
      lib.optional hasRunfiles "tex"
      ++ lib.optional hasDocfiles "texdoc"
      ++ lib.optional hasSource "texsource"
      ++ lib.optional hasTlpkg "tlpkg"
      ++ lib.optional hasManpages "man"
      ++ lib.optional hasInfo "info";

    primaryDrv =
      if hasRunfiles
      then containers.tex
      else if hasTlpkg
      then containers.tlpkg
      else throw "modules/home/texlive/upstream: locked package '${name}' has neither runfiles nor tlpkg";

    base =
      removeAttrs primaryDrv ["outputSpecified" "out"]
      // {inherit outputs;}
      // containers;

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
          fetchSubmodules = meta.fetchSubmodules or false;
        }
      else throw "modules/home/texlive/upstream: unsupported customSources fetcher '${toString meta.fetcher}' for '${name}'";
    subdir = meta.subdir or ".";
    tex = removeAttrs (pkgs.stdenvNoCC.mkDerivation (finalAttrs: {
      pname = name;
      version =
        if meta ? date
        then
          if lib.hasPrefix "0-unstable" (toString meta.date)
          then toString meta.date
          else "0-unstable-${toString meta.date}"
        else "0-unstable";
      inherit src;
      outputs = ["tex"];
      strictDeps = true;
      preHook = ''
        export out="$tex"
      '';
      dontConfigure = true;
      dontBuild = true;
      dontFixup = true;
      installPhase = ''
        runHook preInstall
        subdir=${lib.escapeShellArg subdir}
        pkgName=${lib.escapeShellArg finalAttrs.pname}
        mkdir -p "$out"

        hasTds=0
        for d in tex fonts bibtex dvips metapost scripts; do
          if [ -d "$subdir/$d" ]; then
            cp -r "$subdir/$d" "$out/"
            hasTds=1
          fi
        done

        if [ "$hasTds" -eq 0 ]; then
          found=0
          while IFS= read -r -d "" f; do
            case "$f" in
              *.bst) destDir="$out/bibtex/bst/$pkgName" ;;
              *) destDir="$out/tex/latex/$pkgName" ;;
            esac
            mkdir -p "$destDir"
            dest="$destDir/$(basename "$f")"
            if [ -e "$dest" ]; then
              echo "error: duplicate basename '$(basename "$f")' under '$subdir' for customSources.$pkgName" >&2
              exit 1
            fi
            cp "$f" "$dest"
            found=1
          done < <({
            find "$subdir" -maxdepth 1 -type f -name '*.tex' -print0
            find "$subdir" -mindepth 1 -maxdepth 2 \
              \( -type d \( \
                -name '.*' -o -name doc -o -name docs -o -name test -o -name tests \
                -o -name example -o -name examples -o -name sample -o -name samples \
                -o -name build \
              \) -prune \) \
              -o \( -type f \( \
                -name '*.sty' -o -name '*.cls' -o -name '*.def' -o -name '*.cfg' \
                -o -name '*.clo' -o -name '*.fd' -o -name '*.bbx' -o -name '*.cbx' \
                -o -name '*.lbx' -o -name '*.bst' -o -name '*.lua' -o -name '*.ltx' \
              \) -print0 \)
          })
          if [ "$found" -eq 0 ]; then
            echo "error: no TeX files found under '$subdir' for customSources.$pkgName" >&2
            exit 1
          fi
        fi
        runHook postInstall
      '';
      passthru = {
        pname = name;
        outputSpecified = true;
        tlOutputName = "tex";
        tlDeps = ps:
          lib.filter (d: d != null) (
            map (resolvePkg ps) (meta.deps or [])
          );
      };
      meta = {
        description = meta.shortdesc or "Custom upstream TeX Live package ${name}";
        outputsToInstall = [];
        platforms = lib.platforms.all;
      };
    })) ["out"];

    base =
      removeAttrs tex ["outputSpecified" "out"]
      // {
        outputs = ["tex"];
        inherit tex;
      };

    overrideFn = overrides.${name} or (p: p);
  in
    overrideFn base;

  tlnetPackages = lib.mapAttrs mkTlnetPkg rawPackages;
  customPackages = lib.mapAttrs mkCustomPkg rawCustom;
  upstreamPackages = tlnetPackages // customPackages;

  lockedCollections = lock.collections or {};
  lockedNixpkgsFallback = lock.nixpkgsFallback or [];
  skipUpstream = manifest.skipUpstream or [];

  expandRequested = names:
    lib.unique (
      lib.concatMap (
        name: lockedCollections.${name} or [name]
      )
      names
    );

  # Assisted-by: Antigravity:gemini-4-neon (2026-12-16)
  selectFor = ps: extraRequested: let
    roots = expandRequested ((manifest.packages or []) ++ builtins.attrNames rawCustom ++ extraRequested);
    lockedRoots = lib.filter (n: tlnetPackages ? ${n} || customPackages ? ${n}) roots;
    closure = builtins.genericClosure {
      startSet = map (n: {key = n;}) lockedRoots;
      operator = item: let
        deps =
          if rawPackages ? ${item.key}
          then rawPackages.${item.key}.deps or []
          else if rawCustom ? ${item.key}
          then rawCustom.${item.key}.deps or []
          else [];
      in
        map (d: {key = d;}) (lib.filter (d: tlnetPackages ? ${d} || customPackages ? ${d}) deps);
    };
    closureNames = map (x: x.key) closure;
  in
    builtins.listToAttrs (
      lib.filter (e: e.value != null) (
        map (name: {
          inherit name;
          value =
            customPackages.${
              name
            } or (
              if preferUpstream ps name tlnetPackages.${name}
              then tlnetPackages.${name}
              else ps.${name} or null
            );
        })
        closureNames
      )
    );

  isLocked = name:
    tlnetPackages ? ${name}
    || customPackages ? ${name}
    || lockedCollections ? ${name};

  selectNewerAttrs = ps:
    lib.filterAttrs (isNewerThanNixpkgs ps) tlnetPackages // customPackages;
  selectNewer = ps: lib.attrValues (selectNewerAttrs ps);
in
  assert lib.assertMsg ((lock.schemaVersion or null) == 2)
  "modules/home/texlive/upstream/lock.json: expected schemaVersion 2";
  assert lib.assertMsg (missingScriptOverrides == [])
  "modules/home/texlive/upstream: scriptPackages missing entries in overrides.nix: ${lib.concatStringsSep ", " missingScriptOverrides}";
  assert lib.assertMsg (invalidSentinelOrder == [])
  "modules/home/texlive/upstream: package names must sort before '${baseSchemeKey}': ${lib.concatStringsSep ", " invalidSentinelOrder}"; {
    packages = upstreamPackages;
    inherit
      selectNewerAttrs
      selectNewer
      selectFor
      isLocked
      baseSchemeKey
      skipUpstream
      ;
    inherit (manifest) baseScheme;
    nixpkgsPackages = manifest.nixpkgsPackages or [];
    nixpkgsFallback = lockedNixpkgsFallback;
    collections = lockedCollections;
  }
