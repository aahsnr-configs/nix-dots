# Pillar 1: Upstream Package Architecture, Schema, and Overlay Guard Contract.
# Verifies every directory under `pkgs/by-name/`, validates `passthru.upstream`
# metadata, and unit-tests `pkgs/lib.nix` guard semantics without hardcoding
# specific package names.
{
  self,
  pkgs,
}: let
  inherit (pkgs) lib;
  upstreamLib = import ../../../pkgs/lib.nix;
  overlay = import ../../../overlays;
  byNameDir = ../../../pkgs/by-name;

  rawEntries =
    if builtins.pathExists byNameDir
    then builtins.readDir byNameDir
    else {};
  subDirs = lib.filterAttrs (_: type: type == "directory") rawEntries;
  discovered = upstreamLib.discoverDir lib byNameDir;

  localPkgs = self.packages.${pkgs.stdenv.hostPlatform.system};
  metaMap = self.lib.upstreamMeta.${pkgs.stdenv.hostPlatform.system};

  # Validate declarative `passthru.upstream` metadata for every discovered package.
  metaValid = _: meta: let
    updater = meta.updater;
    updaterValid =
      builtins.elem updater.type upstreamLib.validUpdaterTypes
      && (updater.type != "url-text" || (updater ? url && builtins.isString updater.url && updater.url != ""))
      && (
        updater.type != "http-redirect"
        || (
          updater ? url
          && builtins.isString updater.url
          && updater.url != ""
          && updater ? regex
          && builtins.isString updater.regex
          && updater.regex != ""
        )
      );
  in
    builtins.elem meta.policy upstreamLib.validPolicies
    && updaterValid
    && builtins.isString meta.file
    && builtins.isBool meta.retirable
    && builtins.isBool meta.forceOverride;

  # Generic synthetic tests for `applyGuard` (independent of active packages).
  mkStub = version: tag: upstream:
    pkgs.hello
    // {
      inherit version tag;
      passthru = {inherit upstream;};
    };

  guardOlder = upstreamLib.applyGuard {
    inherit lib;
    prev.demo = mkStub "1.0.0" "nixpkgs" {};
    name = "demo";
    pkg = mkStub "1.2.0" "local" {};
  };
  guardNewer = upstreamLib.applyGuard {
    inherit lib;
    prev.demo = mkStub "2.0.0" "nixpkgs" {};
    name = "demo";
    pkg = mkStub "1.2.0" "local" {};
  };
  guardEqualDefault = upstreamLib.applyGuard {
    inherit lib;
    prev.demo = mkStub "1.2.0" "nixpkgs" {};
    name = "demo";
    pkg = mkStub "1.2.0" "local" {};
  };
  guardEqualForced = upstreamLib.applyGuard {
    inherit lib;
    prev.demo = mkStub "1.2.0" "nixpkgs" {};
    name = "demo";
    pkg = mkStub "1.2.0" "local" {forceOverride = true;};
  };
  guardNewerForcedStillSafe = upstreamLib.applyGuard {
    inherit lib;
    prev.demo = mkStub "2.0.0" "nixpkgs" {};
    name = "demo";
    pkg = mkStub "1.2.0" "local" {forceOverride = true;};
  };
  guardStandalone = upstreamLib.applyGuard {
    inherit lib;
    prev = {};
    name = "only-local";
    pkg = mkStub "0.5.0" "local" {policy = "standalone";};
  };

  # Dynamic overlay check over all real packages in `pkgs/by-name/` (zero hardcoded names).
  stubOlderPrev =
    pkgs
    // lib.mapAttrs (name: _: (pkgs.${name} or pkgs.hello) // {version = "0.0.1";}) localPkgs;
  stubNewerPrev =
    pkgs
    // lib.mapAttrs (name: _: (pkgs.${name} or pkgs.hello) // {version = "9999.0.0";}) localPkgs;
  overlayAppliedOlder = overlay pkgs stubOlderPrev;
  overlayAppliedNewer = overlay pkgs stubNewerPrev;

  checks = {
    allByNameDirsHavePackageNix = builtins.attrNames subDirs == builtins.attrNames discovered;
    allPackagesAreDerivations = lib.all lib.isDerivation (builtins.attrValues localPkgs);
    allPackagesHaveVersion =
      lib.all (p: builtins.isString (p.version or null) && p.version != "") (builtins.attrValues localPkgs);
    allMetadataValid = lib.all lib.id (builtins.attrValues (lib.mapAttrs metaValid metaMap));
    guardUpgradesOlder = guardOlder.tag == "local" && guardOlder.version == "1.2.0";
    guardNeverDowngradesNewer = guardNewer.tag == "nixpkgs" && guardNewer.version == "2.0.0";
    guardPrefersNixpkgsOnEqual = guardEqualDefault.tag == "nixpkgs";
    guardRespectsForceOverrideOnEqual = guardEqualForced.tag == "local";
    guardForceOverrideNeverDowngrades = guardNewerForcedStillSafe.tag == "nixpkgs";
    guardAllowsStandalone = guardStandalone.tag == "local" && guardStandalone.version == "0.5.0";
    overlayUpgradesAllOlder =
      lib.all (name: overlayAppliedOlder.${name}.version != "0.0.1") (builtins.attrNames localPkgs);
    overlayNeverDowngradesAllNewer =
      lib.all (name: overlayAppliedNewer.${name}.version == "9999.0.0") (builtins.attrNames localPkgs);
  };
in
  assert lib.assertMsg (builtins.all lib.id (builtins.attrValues checks))
  "Upstream packages contract failed: ${builtins.toJSON checks}";
    pkgs.runCommandLocal "check-contract-upstream-packages" {} ''
      cat > "$out" <<'EOF'
      ${builtins.toJSON checks}
      EOF
    ''
