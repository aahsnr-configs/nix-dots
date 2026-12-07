# Pure package discovery, recursion-safe override calling, no-downgrade overlay guard,
# and single-eval metadata inspection for `pkgs/by-name/<name>/package.nix`.
let
  validPolicies = [
    "bridge"
    "track"
    "standalone"
  ];

  validUpdaterTypes = [
    "nix-update"
    "url-text"
    "http-redirect"
    "update-script"
    "manual"
  ];

  discoverDir = lib: dir: let
    entries =
      if builtins.pathExists dir
      then builtins.readDir dir
      else {};
  in
    lib.filterAttrs (
      name: type:
        type == "directory" && builtins.pathExists (dir + "/${name}/package.nix")
    )
    entries;

  callLocalPackage = {
    lib,
    final,
    prev ? final,
    name,
    path,
  }: let
    fn = import path;
    fnArgs = builtins.functionArgs fn;
    # Automatically inject `prev.<name>` when overriding an existing nixpkgs package,
    # avoiding infinite recursion while keeping standard `pkgs.callPackage` signatures.
    autoArgs = lib.optionalAttrs (prev ? ${name} && fnArgs ? ${name}) {
      ${name} = prev.${name};
    };
  in
    final.callPackage fn autoArgs;

  applyGuard = {
    lib,
    prev,
    name,
    pkg,
  }: let
    upstream = (pkg.passthru or {}).upstream or {};
    force = upstream.forceOverride or false;
    hasPrev = prev ? ${name} && (prev.${name} ? version);
    hasLocal = pkg ? version;
    strictDowngrade =
      hasPrev
      && hasLocal
      && (lib.versionOlder pkg.version prev.${name}.version);
    nixpkgsCaughtUp =
      hasPrev
      && hasLocal
      && !(lib.versionOlder prev.${name}.version pkg.version);
  in
    if strictDowngrade
    then prev.${name}
    else if nixpkgsCaughtUp && !force
    then prev.${name}
    else pkg;

  mkPackages = {
    pkgs,
    prev ? pkgs,
    dir ? ./by-name,
  }: let
    inherit (pkgs) lib;
    pkgDirs = discoverDir lib dir;
  in
    lib.mapAttrs (
      name: _:
        callLocalPackage {
          inherit lib prev name;
          final = pkgs;
          path = dir + "/${name}/package.nix";
        }
    )
    pkgDirs;

  mkOverlay = dir: final: prev: let
    inherit (prev) lib;
    localPkgs = mkPackages {
      inherit prev dir;
      pkgs = final;
    };
  in
    lib.mapAttrs (
      name: pkg:
        applyGuard {
          inherit lib prev name pkg;
        }
    )
    localPkgs;

  inspectPackages = {
    pkgs,
    dir ? ./by-name,
    relDir ? "pkgs/by-name",
  }: let
    inherit (pkgs) lib;
    localPkgs = mkPackages {
      inherit pkgs dir;
    };
  in
    lib.mapAttrs (
      name: pkg: let
        rawUpstream = (pkg.passthru or {}).upstream or {};
        hasPrev = pkgs ? ${name} && (pkgs.${name} ? version);
        nixpkgsVersion =
          if hasPrev
          then pkgs.${name}.version
          else null;
        localVersion = pkg.version or null;
        policy =
          rawUpstream.policy
          or (
            if hasPrev
            then "bridge"
            else "standalone"
          );
        forceOverride = rawUpstream.forceOverride or false;
        strictDowngrade =
          hasPrev
          && (localVersion != null)
          && (lib.versionOlder localVersion nixpkgsVersion);
        nixpkgsCaughtUp =
          hasPrev
          && (localVersion != null)
          && !(lib.versionOlder nixpkgsVersion localVersion);
        effectiveSource =
          if strictDowngrade || (nixpkgsCaughtUp && !forceOverride)
          then "nixpkgs"
          else "local";
        retirable = policy == "bridge" && effectiveSource == "nixpkgs";
        updater =
          {
            type = "nix-update";
          }
          // (rawUpstream.updater or {});
        file = rawUpstream.file or "${relDir}/${name}/package.nix";
      in {
        inherit
          localVersion
          nixpkgsVersion
          policy
          forceOverride
          effectiveSource
          retirable
          file
          updater
          ;
        inNixpkgs = hasPrev;
      }
    )
    localPkgs;
in {
  inherit
    validPolicies
    validUpdaterTypes
    discoverDir
    callLocalPackage
    applyGuard
    mkPackages
    mkOverlay
    inspectPackages
    ;
}
