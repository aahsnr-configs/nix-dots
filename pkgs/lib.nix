# Pure Nix engine for single-list upstream package tracking (`pkgs/manifest.nix` + `pkgs/lock.json`).
# Supports top-level packages and dotted paths (including `python3*Packages`, `overrideScope`
# sets, and nested attrsets), secondary dependency FOD hashes, strict no-downgrade guarding,
# and single-eval nixpkgs introspection for `pkgs/update.py`.
let
  validHintKeys = [
    "versionUrl"
    "redirectUrl"
    "regex"
    "stripPrefix"
    "url"
    "tagPrefix"
    "srcUrl"
    "versionRegex"
  ];

  validSrcKinds = [
    "urls"
    "github"
    "git"
    "fetchurl"
    "fetchzip"
  ];

  validDepKeys = [
    "cargoVendor"
    "cargoDeps"
    "goModules"
    "npmDeps"
    "pnpmDeps"
    "yarnOfflineCache"
    "mixFodDeps"
    "zigDeps"
    "fetchedMavenDeps"
    "composerVendor"
  ];

  hashAlgoOf = lib: h:
    if builtins.isString h && h != "" && lib.hasInfix "-" h
    then builtins.head (lib.splitString "-" h)
    else "sha256";

  applyGuard = {
    lib,
    base,
    candidate,
  }: let
    hasBase = base != null && (base ? version) && builtins.isString base.version;
    hasCandidate = candidate != null && (candidate ? version) && builtins.isString candidate.version;
  in
    if hasBase && hasCandidate && !(lib.versionOlder base.version candidate.version)
    then base
    else candidate;

  mkSrc = pkgs: oldSrc: s: let
    inherit (pkgs) lib;
    kind = s.kind or "urls";
  in
    if kind == "github"
    then
      pkgs.fetchFromGitHub (
        {
          inherit (s) owner repo hash;
        }
        // (
          if (s ? tag) && (s.tag != null)
          then {inherit (s) tag;}
          else {inherit (s) rev;}
        )
        // lib.optionalAttrs ((s ? githubBase) && (s.githubBase != null)) {
          inherit (s) githubBase;
        }
        // lib.optionalAttrs (s.fetchSubmodules or false) {fetchSubmodules = true;}
        // lib.optionalAttrs (s.leaveDotGit or false) {leaveDotGit = true;}
        // lib.optionalAttrs (s.deepClone or false) {deepClone = true;}
      )
    else if kind == "git"
    then
      pkgs.fetchgit (
        {
          inherit (s) url rev hash;
        }
        // lib.optionalAttrs (s.fetchSubmodules or false) {fetchSubmodules = true;}
        // lib.optionalAttrs (s.leaveDotGit or false) {leaveDotGit = true;}
        // lib.optionalAttrs (s.deepClone or false) {deepClone = true;}
      )
    else if kind == "fetchurl"
    then
      pkgs.fetchurl (
        {
          inherit (s) urls hash;
        }
        // lib.optionalAttrs ((s ? name) && (s.name != null)) {inherit (s) name;}
      )
    else if kind == "fetchzip"
    then
      pkgs.fetchzip (
        {
          inherit (s) urls hash;
        }
        // lib.optionalAttrs ((s ? name) && (s.name != null)) {inherit (s) name;}
      )
    else
      oldSrc.overrideAttrs (
        _:
          {
            inherit (s) urls;
            outputHash = s.hash;
            outputHashAlgo = hashAlgoOf lib s.hash;
          }
          // lib.optionalAttrs ((s ? name) && (s.name != null)) {inherit (s) name;}
      );

  applyLockEntry = {
    pkgs,
    base,
    entry,
  }: let
    inherit (pkgs) lib;
    overrideFn =
      if base ? overridePythonAttrs
      then base.overridePythonAttrs
      else base.overrideAttrs;
    deps = entry.deps or {};
    overrideFod = fod: newSrc: h:
      fod.overrideAttrs (_: {
        src = newSrc;
        outputHash = h;
        outputHashAlgo = hashAlgoOf lib h;
      });
  in
    overrideFn (old: let
      newSrc = mkSrc pkgs old.src entry.src;
      pname = old.pname or (lib.getName base);
      depAttrs =
        lib.optionalAttrs (deps ? cargoVendor) {
          cargoDeps = pkgs.rustPlatform.fetchCargoVendor (
            {
              inherit pname;
              inherit (entry) version;
              src = newSrc;
              hash = deps.cargoVendor;
            }
            // lib.optionalAttrs ((old ? cargoRoot) && (old.cargoRoot != null)) {
              inherit (old) cargoRoot;
            }
          );
        }
        // lib.optionalAttrs (deps ? cargoDeps) {
          cargoDeps = overrideFod old.cargoDeps newSrc deps.cargoDeps;
        }
        // lib.optionalAttrs (deps ? goModules) {
          vendorHash = deps.goModules;
          goModules = overrideFod old.goModules newSrc deps.goModules;
        }
        // lib.optionalAttrs (deps ? npmDeps) {
          npmDeps = pkgs.fetchNpmDeps {
            inherit pname;
            inherit (entry) version;
            src = newSrc;
            hash = deps.npmDeps;
          };
        }
        // lib.optionalAttrs (deps ? pnpmDeps) {
          pnpmDeps = overrideFod old.pnpmDeps newSrc deps.pnpmDeps;
        }
        // lib.optionalAttrs (deps ? yarnOfflineCache) {
          yarnOfflineCache = overrideFod old.yarnOfflineCache newSrc deps.yarnOfflineCache;
        }
        // lib.optionalAttrs (deps ? mixFodDeps) {
          mixFodDeps = overrideFod old.mixFodDeps newSrc deps.mixFodDeps;
        }
        // lib.optionalAttrs (deps ? zigDeps) {
          zigDeps = overrideFod old.zigDeps newSrc deps.zigDeps;
        }
        // lib.optionalAttrs (deps ? fetchedMavenDeps) {
          fetchedMavenDeps = overrideFod old.fetchedMavenDeps newSrc deps.fetchedMavenDeps;
        }
        // lib.optionalAttrs (deps ? composerVendor) {
          composerVendor = overrideFod old.composerVendor newSrc deps.composerVendor;
        };
    in
      {
        inherit (entry) version;
        src = newSrc;
      }
      // depAttrs);

  activeEntries = {
    lib,
    manifest,
    lock,
  }: let
    wanted = manifest.packages or [];
    locked = lock.packages or {};
  in
    lib.filterAttrs (name: _: builtins.elem name wanted) locked;

  applyNested = {
    lib,
    final,
    container,
    items,
  }: let
    grouped = lib.groupBy (item: builtins.head item.parts) items;
    updates = lib.mapAttrs (
      key: group: let
        leaves = builtins.filter (i: builtins.length i.parts == 1) group;
        deeper = map (i: i // {parts = builtins.tail i.parts;}) (
          builtins.filter (i: builtins.length i.parts > 1) group
        );
      in
        if leaves != []
        then let
          leaf = builtins.head leaves;
          base = container.${key};
          candidate = applyLockEntry {
            pkgs = final;
            inherit base;
            inherit (leaf) entry;
          };
        in
          applyGuard {inherit lib base candidate;}
        else
          applyNested {
            inherit lib final;
            container = container.${key};
            items = deeper;
          }
    ) (lib.filterAttrs (key: _: container ? ${key}) grouped);
  in
    container // updates;

  mkOverlay = {
    manifest,
    lock,
  }: final: prev: let
    inherit (prev) lib;
    active = activeEntries {inherit lib manifest lock;};
    items =
      lib.mapAttrsToList (
        attrPath: entry: {
          inherit attrPath entry;
          parts = lib.splitString "." attrPath;
        }
      )
      active;
    topItems = builtins.filter (i: builtins.length i.parts == 1) items;
    nestedItems = builtins.filter (i: builtins.length i.parts > 1) items;
    nestedByHead = lib.groupBy (i: builtins.head i.parts) nestedItems;

    applyGuarded = base: entry:
      applyGuard {
        inherit lib base;
        candidate = applyLockEntry {
          pkgs = final;
          inherit base entry;
        };
      };

    topAttrs = builtins.listToAttrs (
      builtins.concatMap (
        item: let
          name = builtins.head item.parts;
        in
          if prev ? ${name}
          then [
            {
              inherit name;
              value = applyGuarded prev.${name} item.entry;
            }
          ]
          else []
      )
      topItems
    );

    mkLeafOverlay = group: _scopeFinal: scopePrev:
      builtins.listToAttrs (
        builtins.concatMap (
          item: let
            leaf = builtins.elemAt item.parts 1;
          in
            if scopePrev ? ${leaf}
            then [
              {
                name = leaf;
                value = applyGuarded scopePrev.${leaf} item.entry;
              }
            ]
            else []
        )
        group
      );

    nestedAttrsList =
      lib.mapAttrsToList (
        head: group: let
          allDepthTwo = lib.all (i: builtins.length i.parts == 2) group;
          pyMatch = builtins.match "^(python3[0-9]*)Packages$" head;
          pyAttr =
            if pyMatch != null
            then builtins.head pyMatch
            else null;
          subItems = map (i: i // {parts = builtins.tail i.parts;}) group;
        in
          if !(prev ? ${head})
          then {}
          else if pyAttr != null && allDepthTwo && (prev ? ${pyAttr}) && (prev.${pyAttr} ? override)
          then {
            ${pyAttr} = prev.${pyAttr}.override (old: {
              packageOverrides =
                lib.composeExtensions
                (old.packageOverrides or (_: _: {}))
                (mkLeafOverlay group);
            });
            ${head} = final.${pyAttr}.pkgs;
          }
          else if allDepthTwo && (prev.${head} ? overrideScope)
          then {
            ${head} = prev.${head}.overrideScope (mkLeafOverlay group);
          }
          else {
            ${head} = applyNested {
              inherit lib final;
              container = prev.${head};
              items = subItems;
            };
          }
      )
      nestedByHead;
  in
    lib.foldl' (acc: set: acc // set) topAttrs nestedAttrsList;

  # Exposes every package in `manifest.packages` directly (unguarded when locked so
  # `nix build .#<attr>` always tests the exact `lock.json` entry).
  mkPackages = {
    pkgs,
    manifest,
    lock,
  }: let
    inherit (pkgs) lib;
    locked = lock.packages or {};
  in
    builtins.listToAttrs (
      builtins.concatMap (
        attrPath: let
          parts = lib.splitString "." attrPath;
        in
          if lib.hasAttrByPath parts pkgs
          then let
            base = lib.getAttrFromPath parts pkgs;
          in [
            {
              name = attrPath;
              value =
                if locked ? ${attrPath}
                then
                  applyLockEntry {
                    inherit pkgs base;
                    entry = locked.${attrPath};
                  }
                else base;
            }
          ]
          else []
      ) (manifest.packages or [])
    );

  # Compact status view for `--status` and contract checks.
  inspectPackages = {
    pkgs,
    manifest,
    lock,
  }: let
    inherit (pkgs) lib;
    locked = lock.packages or {};
  in
    builtins.listToAttrs (
      map (
        attrPath: let
          parts = lib.splitString "." attrPath;
          exists = lib.hasAttrByPath parts pkgs;
          base =
            if exists
            then lib.getAttrFromPath parts pkgs
            else null;
          nixpkgsVersion =
            if exists && (base ? version) && builtins.isString base.version
            then base.version
            else null;
          hasLock = locked ? ${attrPath};
          lockVersion =
            if hasLock
            then locked.${attrPath}.version or null
            else null;
          effectiveSource =
            if hasLock && lockVersion != null && nixpkgsVersion != null && lib.versionOlder nixpkgsVersion lockVersion
            then "lock"
            else "nixpkgs";
          staleLock =
            hasLock && lockVersion != null && nixpkgsVersion != null && !(lib.versionOlder nixpkgsVersion lockVersion);
        in {
          name = attrPath;
          value = {
            inherit
              exists
              nixpkgsVersion
              lockVersion
              effectiveSource
              staleLock
              ;
            hasHint = (manifest.hints or {}) ? ${attrPath};
          };
        }
      ) (manifest.packages or [])
    );

  # Rich single-eval metadata extracted directly from nixpkgs for the updater CLI.
  introspectManifest = {
    pkgs,
    manifest,
    lock,
  }: let
    inherit (pkgs) lib;
    hints = manifest.hints or {};
    locked = lock.packages or {};
  in
    builtins.listToAttrs (
      map (
        attrPath: let
          parts = lib.splitString "." attrPath;
          exists = lib.hasAttrByPath parts pkgs;
          pkg =
            if exists
            then lib.getAttrFromPath parts pkgs
            else null;
          src =
            if exists && (pkg ? src) && (pkg.src != null)
            then pkg.src
            else null;
          drvAttrs =
            if src != null
            then (src.drvAttrs or {})
            else {};
          rawUrls =
            if src == null
            then []
            else if (src ? urls) && builtins.isList src.urls
            then src.urls
            else if (drvAttrs ? urls) && builtins.isList drvAttrs.urls
            then drvAttrs.urls
            else if (src ? url) && builtins.isString src.url
            then [src.url]
            else if (drvAttrs ? url) && builtins.isString drvAttrs.url
            then [drvAttrs.url]
            else [];
          safeStr = v:
            if builtins.isString v
            then v
            else null;
          hasAttrNonNull = set: k: (set != null) && (set ? ${k}) && (set.${k} != null);
        in {
          name = attrPath;
          value = {
            inherit attrPath exists;
            pname = safeStr (
              if exists
              then (pkg.pname or null)
              else null
            );
            nixpkgsVersion = safeStr (
              if exists
              then (pkg.version or null)
              else null
            );
            lockVersion = safeStr (
              if locked ? ${attrPath}
              then (locked.${attrPath}.version or null)
              else null
            );
            homepage = safeStr (
              if exists && (pkg ? meta)
              then (pkg.meta.homepage or null)
              else null
            );
            hasSrc = src != null;
            srcInfo = lib.optionalAttrs (src != null) {
              name = safeStr (src.name or drvAttrs.name or null);
              owner = safeStr (src.owner or drvAttrs.owner or null);
              repo = safeStr (src.repo or drvAttrs.repo or null);
              tag = safeStr (src.tag or drvAttrs.tag or null);
              rev = safeStr (src.rev or drvAttrs.rev or null);
              githubBase = safeStr (src.githubBase or drvAttrs.githubBase or null);
              gitRepoUrl = safeStr (src.gitRepoUrl or ((src.passthru or {}).gitRepoUrl or null));
              urls = builtins.filter builtins.isString rawUrls;
              outputHashMode = safeStr (src.outputHashMode or drvAttrs.outputHashMode or null);
              fetchSubmodules = (drvAttrs.fetchSubmodules or false) == true;
              leaveDotGit = (drvAttrs.leaveDotGit or false) == true;
              deepClone = (drvAttrs.deepClone or false) == true;
            };
            deps = {
              cargoVendor = (hasAttrNonNull pkg "cargoDeps") && builtins.isAttrs pkg.cargoDeps && (pkg.cargoDeps ? vendorStaging);
              cargoDeps = (hasAttrNonNull pkg "cargoDeps") && builtins.isAttrs pkg.cargoDeps && !(pkg.cargoDeps ? vendorStaging);
              goModules = hasAttrNonNull pkg "goModules";
              npmDeps = hasAttrNonNull pkg "npmDeps";
              pnpmDeps = hasAttrNonNull pkg "pnpmDeps";
              yarnOfflineCache = hasAttrNonNull pkg "yarnOfflineCache";
              mixFodDeps = hasAttrNonNull pkg "mixFodDeps";
              zigDeps = hasAttrNonNull pkg "zigDeps";
              fetchedMavenDeps = hasAttrNonNull pkg "fetchedMavenDeps";
              composerVendor = hasAttrNonNull pkg "composerVendor";
            };
            hint = hints.${attrPath} or {};
          };
        }
      ) (manifest.packages or [])
    );
in {
  inherit
    validHintKeys
    validSrcKinds
    validDepKeys
    applyGuard
    mkSrc
    applyLockEntry
    mkOverlay
    mkPackages
    inspectPackages
    introspectManifest
    ;
}
