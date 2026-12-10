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
    "gitlab"
    "gitea"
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

  shouldApply = {
    lib,
    base,
    entry,
  }: let
    hasBase = base != null && (base ? version) && builtins.isString base.version;
    hasEntry = entry != null && (entry ? version) && builtins.isString entry.version;
  in
    !(hasBase && hasEntry && !(lib.versionOlder base.version entry.version));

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
    else if kind == "gitlab"
    then
      pkgs.fetchFromGitLab (
        {
          inherit (s) owner repo hash;
        }
        // (
          if (s ? tag) && (s.tag != null)
          then {inherit (s) tag;}
          else {inherit (s) rev;}
        )
        // lib.optionalAttrs ((s ? domain) && (s.domain != null)) {
          inherit (s) domain;
        }
        // lib.optionalAttrs ((s ? group) && (s.group != null)) {
          inherit (s) group;
        }
        // lib.optionalAttrs (s.fetchSubmodules or false) {fetchSubmodules = true;}
        // lib.optionalAttrs (s.leaveDotGit or false) {leaveDotGit = true;}
        // lib.optionalAttrs (s.deepClone or false) {deepClone = true;}
      )
    else if kind == "gitea"
    then
      pkgs.fetchFromGitea (
        {
          inherit (s) domain owner repo hash;
        }
        // (
          if (s ? tag) && (s.tag != null)
          then {inherit (s) tag;}
          else {inherit (s) rev;}
        )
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
    overrideFn = base.overridePythonAttrs or base.overrideAttrs;
    deps = entry.deps or {};
    overrideFod = fod: newSrc: h:
      fod.overrideAttrs (_: {
        inherit (entry) version;
        src = newSrc;
        outputHash = h;
        outputHashAlgo = hashAlgoOf lib h;
      });
    pickNonEmptyStr = a: b: k:
      if (a ? ${k}) && builtins.isString a.${k} && a.${k} != ""
      then a.${k}
      else if (b ? ${k}) && builtins.isString b.${k} && b.${k} != ""
      then b.${k}
      else null;
    pickNonEmptyList = a: b: k:
      if (a ? ${k}) && builtins.isList a.${k} && a.${k} != []
      then a.${k}
      else if (b ? ${k}) && builtins.isList b.${k} && b.${k} != []
      then b.${k}
      else null;
  in
    overrideFn (old: let
      newSrc = mkSrc pkgs old.src entry.src;
      pname = old.pname or (lib.getName base);
      oldVendor =
        if (old ? cargoDeps) && builtins.isAttrs old.cargoDeps && (old.cargoDeps ? vendorStaging) && builtins.isAttrs old.cargoDeps.vendorStaging
        then old.cargoDeps.vendorStaging
        else {};
      cargoRoot = pickNonEmptyStr oldVendor old "cargoRoot";
      cargoSourceRoot = pickNonEmptyStr oldVendor old "sourceRoot";
      cargoPatches = pickNonEmptyList oldVendor old "patches";
      cargoPrePatch = pickNonEmptyStr oldVendor old "prePatch";
      cargoPostPatch = pickNonEmptyStr oldVendor old "postPatch";
      cargoPatchFlags = pickNonEmptyList oldVendor old "patchFlags";

      oldNpm =
        if (old ? npmDeps) && builtins.isAttrs old.npmDeps
        then old.npmDeps
        else {};
      oldNpmEnv =
        if (oldNpm ? env) && builtins.isAttrs oldNpm.env
        then oldNpm.env
        else {};
      oldEnv =
        if (old ? env) && builtins.isAttrs old.env
        then old.env
        else {};
      rawFetcherVer =
        oldNpm.fetcherVersion
        or old.npmDepsFetcherVersion
        or oldNpmEnv.NPM_FETCHER_VERSION
        or oldEnv.NIX_NPM_FETCHER_VERSION
        or null;
      npmFetcherVersion =
        if builtins.isInt rawFetcherVer
        then rawFetcherVer
        else if builtins.isString rawFetcherVer && rawFetcherVer != ""
        then lib.toInt rawFetcherVer
        else null;
      npmForceGitDeps =
        (oldNpm.forceGitDeps or false)
        || (old.forceGitDeps or false)
        || ((oldNpmEnv.FORCE_GIT_DEPS or false) == true)
        || ((oldNpmEnv.FORCE_GIT_DEPS or "") == "1");
      npmForceEmptyCache =
        (oldNpm.forceEmptyCache or false)
        || (old.forceEmptyCache or false)
        || ((oldNpmEnv.FORCE_EMPTY_CACHE or false) == true)
        || ((oldNpmEnv.FORCE_EMPTY_CACHE or "") == "1");
      npmRoot = pickNonEmptyStr oldNpm old "npmRoot";
      npmSourceRoot = pickNonEmptyStr oldNpm old "sourceRoot";
      npmPatches = pickNonEmptyList oldNpm old "patches";
      npmPrePatch = pickNonEmptyStr oldNpm old "prePatch";
      npmPostPatch = pickNonEmptyStr oldNpm old "postPatch";
      npmPatchFlags = pickNonEmptyList oldNpm old "patchFlags";

      depAttrs =
        lib.optionalAttrs (deps ? cargoVendor) {
          cargoDeps = pkgs.rustPlatform.fetchCargoVendor (
            {
              inherit pname;
              inherit (entry) version;
              src = newSrc;
              hash = deps.cargoVendor;
            }
            // lib.optionalAttrs (cargoRoot != null) {inherit cargoRoot;}
            // lib.optionalAttrs (cargoSourceRoot != null) {sourceRoot = cargoSourceRoot;}
            // lib.optionalAttrs (cargoPatches != null) {patches = cargoPatches;}
            // lib.optionalAttrs (cargoPrePatch != null) {prePatch = cargoPrePatch;}
            // lib.optionalAttrs (cargoPostPatch != null) {postPatch = cargoPostPatch;}
            // lib.optionalAttrs (cargoPatchFlags != null) {patchFlags = cargoPatchFlags;}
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
          npmDeps = pkgs.fetchNpmDeps (
            {
              name = "${pname}-${entry.version}-npm-deps";
              src = newSrc;
              hash = deps.npmDeps;
            }
            // lib.optionalAttrs (npmRoot != null) {inherit npmRoot;}
            // lib.optionalAttrs (npmSourceRoot != null) {sourceRoot = npmSourceRoot;}
            // lib.optionalAttrs (npmPatches != null) {patches = npmPatches;}
            // lib.optionalAttrs (npmPrePatch != null) {prePatch = npmPrePatch;}
            // lib.optionalAttrs (npmPostPatch != null) {postPatch = npmPostPatch;}
            // lib.optionalAttrs (npmPatchFlags != null) {patchFlags = npmPatchFlags;}
            // lib.optionalAttrs npmForceGitDeps {forceGitDeps = true;}
            // lib.optionalAttrs npmForceEmptyCache {forceEmptyCache = true;}
            // lib.optionalAttrs (npmFetcherVersion != null) {fetcherVersion = npmFetcherVersion;}
          );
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
        passthru =
          (old.passthru or {})
          // lib.optionalAttrs ((base ? version) && builtins.isString base.version) {
            nixpkgsBaseVersion = base.version;
          };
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
        in
          if
            shouldApply {
              inherit lib base;
              inherit (leaf) entry;
            }
          then
            applyGuard {
              inherit lib base;
              candidate = applyLockEntry {
                pkgs = final;
                inherit base;
                inherit (leaf) entry;
              };
            }
          else base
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
      if shouldApply {inherit lib base entry;}
      then
        applyGuard {
          inherit lib base;
          candidate = applyLockEntry {
            pkgs = final;
            inherit base entry;
          };
        }
      else base;

    topEntryByName = builtins.listToAttrs (
      map (item: {
        name = builtins.head item.parts;
        value = item.entry;
      })
      topItems
    );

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
          then let
            withPkgOverrides = prev.${pyAttr}.override (old: {
              packageOverrides =
                lib.composeExtensions
                (old.packageOverrides or (_: _: {}))
                (mkLeafOverlay group);
            });
            finalPy =
              if topEntryByName ? ${pyAttr}
              then applyGuarded withPkgOverrides topEntryByName.${pyAttr}
              else withPkgOverrides;
          in {
            ${pyAttr} = finalPy;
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
          urls = builtins.filter builtins.isString rawUrls;
          gitRepoUrl = safeStr (src.gitRepoUrl or ((src.passthru or {}).gitRepoUrl or null));
          srcHomepage = safeStr ((src.meta or {}).homepage or null);
          srcOwner = safeStr (src.owner or drvAttrs.owner or null);
          srcRepo = safeStr (src.repo or drvAttrs.repo or null);
          hasGithubBase = src != null && ((src ? githubBase) || (drvAttrs ? githubBase));
          githubBase = safeStr (src.githubBase or drvAttrs.githubBase or null);
          domain = safeStr (src.domain or drvAttrs.domain or null);
          isGitLabSrc =
            lib.any (lib.hasInfix "/api/v4/projects/") urls
            || (
              srcOwner
              != null
              && srcRepo != null
              && !hasGithubBase
              && (
                (domain != null && lib.hasInfix "gitlab" domain)
                || (gitRepoUrl != null && lib.hasInfix "gitlab" gitRepoUrl)
                || (srcHomepage != null && lib.hasInfix "gitlab" srcHomepage)
                || lib.any (lib.hasInfix "gitlab") urls
              )
            );
          fetcherKind =
            if src == null
            then null
            else if isGitLabSrc
            then "gitlab"
            else if srcOwner != null && srcRepo != null && hasGithubBase
            then
              if githubBase == null || githubBase == "github.com" || lib.hasInfix "github" githubBase
              then "github"
              else "gitea"
            else null;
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
              owner = srcOwner;
              repo = srcRepo;
              tag = safeStr (src.tag or drvAttrs.tag or null);
              rev = safeStr (src.rev or drvAttrs.rev or null);
              inherit domain githubBase gitRepoUrl urls fetcherKind;
              homepage = srcHomepage;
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
