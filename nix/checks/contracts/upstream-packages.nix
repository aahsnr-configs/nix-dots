# Pillar 1: Single-List Upstream Package Manifest, Lockfile & Overlay Contract.
# Validates `pkgs/manifest.nix` and `pkgs/lock.json` schemas, verifies every
# listed attribute exists in nixpkgs, and unit-tests `pkgs/lib.nix` guard,
# fetcher, dependency override, and dotted-path scoping logic without
# hardcoding package names.
{
  self,
  pkgs,
}: let
  inherit (pkgs) lib;
  upstreamLib = import ../../../pkgs/lib.nix;
  manifest = import ../../../pkgs/manifest.nix;
  lock = builtins.fromJSON (builtins.readFile ../../../pkgs/lock.json);
  overlay = import ../../../overlays;

  wanted = manifest.packages or [];
  hints = manifest.hints or {};
  locked = lock.packages or {};
  system = pkgs.stdenv.hostPlatform.system;
  flakePkgs = self.packages.${system};

  isNonEmptyStr = v: builtins.isString v && v != "";
  isSriHash = v: builtins.isString v && (lib.hasPrefix "sha256-" v || lib.hasPrefix "sha512-" v || lib.hasPrefix "sha1-" v);

  hintValid = name: h:
    builtins.elem name wanted
    && builtins.isAttrs h
    && lib.all (k: builtins.elem k upstreamLib.validHintKeys) (builtins.attrNames h)
    && (!(h ? redirectUrl) || ((h ? regex) && isNonEmptyStr h.regex));

  srcValid = s: let
    kind = s.kind or "";
  in
    builtins.isAttrs s
    && builtins.elem kind upstreamLib.validSrcKinds
    && isSriHash (s.hash or null)
    && (
      if kind == "github"
      then isNonEmptyStr (s.owner or null) && isNonEmptyStr (s.repo or null) && (isNonEmptyStr (s.tag or null) || isNonEmptyStr (s.rev or null))
      else if kind == "gitlab"
      then
        isNonEmptyStr (s.owner or null)
        && isNonEmptyStr (s.repo or null)
        && (isNonEmptyStr (s.tag or null) || isNonEmptyStr (s.rev or null))
        && (!(s ? domain) || (s.domain == null) || isNonEmptyStr s.domain)
        && (!(s ? group) || (s.group == null) || isNonEmptyStr s.group)
      else if kind == "gitea"
      then
        isNonEmptyStr (s.domain or null)
        && isNonEmptyStr (s.owner or null)
        && isNonEmptyStr (s.repo or null)
        && (isNonEmptyStr (s.tag or null) || isNonEmptyStr (s.rev or null))
      else if kind == "git"
      then isNonEmptyStr (s.url or null) && isNonEmptyStr (s.rev or null)
      else builtins.isList (s.urls or null) && (s.urls != []) && lib.all isNonEmptyStr s.urls
    );

  lockEntryValid = _: e:
    builtins.isAttrs e
    && isNonEmptyStr (e.version or null)
    && srcValid (e.src or null)
    && builtins.isAttrs (e.deps or {})
    && lib.all (k: builtins.elem k upstreamLib.validDepKeys && isSriHash e.deps.${k}) (builtins.attrNames (e.deps or {}));

  # Generic synthetic unit tests (independent of active packages in manifest.nix).
  mkStub = version: tag: {
    inherit version tag;
    pname = "demo";
    src = {
      urls = ["https://example.invalid/demo-${version}.tar.gz"];
      overrideAttrs = f:
        {
          urls = ["https://example.invalid/demo-${version}.tar.gz"];
        }
        // f {urls = ["https://example.invalid/demo-${version}.tar.gz"];};
    };
    overrideAttrs = f: let
      old = {
        inherit version tag;
        pname = "demo";
        src = {
          urls = ["https://example.invalid/demo-${version}.tar.gz"];
          overrideAttrs = sf:
            {
              urls = ["https://example.invalid/demo-${version}.tar.gz"];
            }
            // sf {};
        };
      };
    in
      old // (f old) // {tag = "overridden";};
  };

  mkPyStub = version:
    (mkStub version "nixpkgs")
    // {
      overridePythonAttrs = f: let
        old = mkStub version "nixpkgs";
      in
        old // (f old) // {tag = "py-overridden";};
    };

  synthLockEntry = version: {
    inherit version;
    src = {
      kind = "urls";
      urls = ["https://example.invalid/demo-${version}.tar.gz"];
      hash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=";
    };
    deps = {};
  };

  guardOlder = upstreamLib.applyGuard {
    inherit lib;
    base = mkStub "1.0.0" "nixpkgs";
    candidate = mkStub "1.2.0" "lock";
  };
  guardNewer = upstreamLib.applyGuard {
    inherit lib;
    base = mkStub "2.0.0" "nixpkgs";
    candidate = mkStub "1.2.0" "lock";
  };
  guardEqual = upstreamLib.applyGuard {
    inherit lib;
    base = mkStub "1.2.0" "nixpkgs";
    candidate = mkStub "1.2.0" "lock";
  };

  # Test dotted-path overlay (python3 + python3Packages coexistence, overrideScope, plain nested,
  # caught-up lazy guard skipping overrideAttrs, removed entry ignored).
  synthManifest = {
    packages = [
      "topPkg"
      "caughtUpPkg"
      "python3"
      "python3Packages.pyPkg"
      "scopedSet.scPkg"
      "nestedSet.deep.leaf"
    ];
    hints = {};
  };
  synthLock = {
    schemaVersion = 1;
    packages = {
      "topPkg" = synthLockEntry "2.0.0";
      "caughtUpPkg" = synthLockEntry "1.5.0";
      "python3" = synthLockEntry "3.99.0";
      "python3Packages.pyPkg" = synthLockEntry "3.0.0";
      "scopedSet.scPkg" = synthLockEntry "4.0.0";
      "nestedSet.deep.leaf" = synthLockEntry "5.0.0";
      "removedPkg" = synthLockEntry "9.0.0";
    };
  };
  mkPyInterp = version: pyPkgs: let
    baseStub = mkStub version "nixpkgs";
    selfInterp =
      baseStub
      // {
        pkgs = pyPkgs;
        overrideAttrs = f: let
          overridden = baseStub.overrideAttrs f;
        in
          overridden
          // {
            pkgs = pyPkgs;
            inherit (selfInterp) override;
          };
        override = fn: let
          args = fn {packageOverrides = _: _: {};};
          newPkgs = pyPkgs // (args.packageOverrides newPkgs pyPkgs);
        in
          mkPyInterp version newPkgs;
      };
  in
    selfInterp;
  synthPrev =
    pkgs
    // {
      topPkg = mkStub "1.0.0" "nixpkgs";
      caughtUpPkg =
        (mkStub "2.0.0" "nixpkgs")
        // {
          overrideAttrs = _: throw "caughtUpPkg.overrideAttrs must not be evaluated when base >= lock";
        };
      removedPkg = mkStub "1.0.0" "nixpkgs";
      python3 = mkPyInterp "3.14.0" {
        pyPkg = mkPyStub "1.0.0";
        pySibling = mkPyStub "1.0.0";
      };
      python3Packages = {
        pyPkg = mkPyStub "1.0.0";
        pySibling = mkPyStub "1.0.0";
      };
      scopedSet = {
        scPkg = mkStub "1.0.0" "nixpkgs";
        scSibling = mkStub "1.0.0" "nixpkgs";
        overrideScope = ext: let
          base = {
            scPkg = mkStub "1.0.0" "nixpkgs";
            scSibling = mkStub "1.0.0" "nixpkgs";
          };
        in
          base // (ext base base);
      };
      nestedSet = {
        deep = {
          leaf = mkStub "1.0.0" "nixpkgs";
          sibling = mkStub "1.0.0" "nixpkgs";
        };
      };
    };
  synthFinal =
    synthPrev
    // (upstreamLib.mkOverlay {
        manifest = synthManifest;
        lock = synthLock;
      }
      synthFinal
      synthPrev);

  # Dynamic overlay check over all real active locked entries (zero hardcoded package names).
  activeTopNames = builtins.filter (
    name: builtins.elem name wanted && !(lib.hasInfix "." name) && (pkgs ? ${name})
  ) (builtins.attrNames locked);
  stubOlderPrev =
    pkgs
    // builtins.listToAttrs (map (n: {
        name = n;
        value = pkgs.${n} // {version = "0.0.1";};
      })
      activeTopNames);
  stubNewerPrev =
    pkgs
    // builtins.listToAttrs (map (n: {
        name = n;
        value = pkgs.${n} // {version = "9999.0.0";};
      })
      activeTopNames);
  appliedOlder = overlay pkgs stubOlderPrev;
  appliedNewer = overlay pkgs stubNewerPrev;

  checks = {
    manifestPackagesIsList = builtins.isList wanted;
    manifestPackagesNonEmptyStrings = lib.all isNonEmptyStr wanted;
    manifestPackagesUnique = builtins.length wanted == builtins.length (lib.unique wanted);
    manifestHintsValid = lib.all lib.id (lib.mapAttrsToList hintValid hints);
    allManifestPackagesExist = lib.all (p: lib.hasAttrByPath (lib.splitString "." p) pkgs) wanted;
    allFlakePackagesAreDerivations = lib.all lib.isDerivation (builtins.attrValues flakePkgs);
    allFlakePackagesHaveVersion = lib.all (p: isNonEmptyStr (p.version or null)) (builtins.attrValues flakePkgs);
    lockSchemaVersionOne = (lock.schemaVersion or null) == 1;
    lockEntriesValid = lib.all lib.id (lib.mapAttrsToList lockEntryValid locked);
    guardUpgradesOlder = guardOlder.tag == "lock" && guardOlder.version == "1.2.0";
    guardNeverDowngradesNewer = guardNewer.tag == "nixpkgs" && guardNewer.version == "2.0.0";
    guardPrefersNixpkgsOnEqual = guardEqual.tag == "nixpkgs";
    overlayTopLevelWorks =
      synthFinal.topPkg.version
      == "2.0.0"
      && (synthFinal.topPkg.passthru.nixpkgsBaseVersion or null) == "1.0.0";
    overlaySkipsOverrideAttrsWhenCaughtUp = synthFinal.caughtUpPkg.version == "2.0.0";
    overlayPythonPackageOverridesWorks =
      synthFinal.python3.version
      == "3.99.0"
      && synthFinal.python3.pkgs.pyPkg.version == "3.0.0"
      && synthFinal.python3.pkgs.pyPkg.tag == "py-overridden"
      && synthFinal.python3Packages.pyPkg.version == "3.0.0"
      && synthFinal.python3Packages.pySibling.version == "1.0.0";
    srcValidAcceptsGitLabAndGitea =
      srcValid {
        kind = "gitlab";
        domain = "gitlab.freedesktop.org";
        group = "mesa";
        owner = "drm";
        repo = "demo";
        tag = "v1.0.0";
        hash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=";
      }
      && srcValid {
        kind = "gitea";
        domain = "codeberg.org";
        owner = "foo";
        repo = "bar";
        tag = "v1.0.0";
        hash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=";
      }
      && !(srcValid {
        kind = "gitea";
        owner = "foo";
        repo = "bar";
        tag = "v1.0.0";
        hash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=";
      });
    overlayOverrideScopeWorks =
      synthFinal.scopedSet.scPkg.version
      == "4.0.0"
      && synthFinal.scopedSet.scSibling.version == "1.0.0";
    overlayNestedAttrsetWorks =
      synthFinal.nestedSet.deep.leaf.version
      == "5.0.0"
      && synthFinal.nestedSet.deep.sibling.version == "1.0.0";
    overlayIgnoresRemovedManifestEntry = synthFinal.removedPkg.version == "1.0.0";
    overlayUpgradesAllRealOlder =
      lib.all (n: appliedOlder.${n}.version == locked.${n}.version) activeTopNames;
    overlayNeverDowngradesAllRealNewer =
      lib.all (n: appliedNewer.${n}.version == "9999.0.0") activeTopNames;
  };
in
  assert lib.assertMsg (builtins.all lib.id (builtins.attrValues checks))
  "Upstream packages contract failed: ${builtins.toJSON checks}";
    pkgs.runCommandLocal "check-contract-upstream-packages" {} ''
      cat > "$out" <<'EOF'
      ${builtins.toJSON checks}
      EOF
    ''
