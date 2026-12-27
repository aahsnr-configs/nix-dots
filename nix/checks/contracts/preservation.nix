# Pillar 1: Formal Ephemeral-Root (preservation) Completeness & Anti-Collision Prover.
# Introspects `aevora` and `zephyrus`'s real evaluated NixOS module graphs to catch:
# - Missing `neededForBoot` mounts on `/persist` or `/var/log`
# - Bind-mount shadowing of NixOS-managed `/etc` paths
# - Enabled systemd services declaring `StateDirectory` under `/var/lib` not covered
#   by `preservation.nix` (or explicitly allowlisted as ephemeral)
# - Misplaced SSH host keys or agenix identity paths on ephemeral `/`
{
  pkgs,
  aevoraCfg,
  zephyrusCfg,
}: let
  inherit (pkgs) lib;

  # Services whose /var/lib StateDirectory is intentionally ephemeral on tmpfs `/`
  # or managed under a parent directory already persisted (e.g., /var/lib/systemd, /var/lib/private).
  ephemeralAllowlist = [
    "systemd-rfkill"
    "systemd-backlight"
    "systemd-coredump"
    "systemd-hostnamed"
    "systemd-localed"
    "systemd-timedated"
    "boltd"
    "switcheroo-control"
    "iio-sensor-proxy"
    "geoclue"
    "rtkit-daemon"
    "polkit"
    "thermald"
    "supergfxd"
    "input-remapper"
    "lactd"
    "private"
    "dhcpcd"
    "fprint"
    "sddm"
    "greetd"
    "gdm"
  ];

  toList = v:
    if v == null
    then []
    else if builtins.isList v
    then v
    else lib.filter (s: s != "") (lib.splitString " " (toString v));

  normalizeStateDir = raw: let
    stripped = lib.head (lib.splitString ":" raw);
  in
    if lib.hasPrefix "/" stripped
    then stripped
    else "/var/lib/${stripped}";

  # Preservation bind-mounts under /etc that are intentionally writable state subdirs
  # (never shadow /etc/ssh or /etc/cups which carry NixOS-generated configs).
  allowedEtcBindDirs = [
    "/etc/NetworkManager/system-connections"
    "/etc/lact"
    "/etc/asusd"
  ];

  auditHost = hostName: cfg: let
    persist = cfg.preservation.preserveAt."/persist";

    preservedDirs =
      map (d:
        if builtins.isString d
        then d
        else d.directory)
      persist.directories;

    preservedFiles =
      map (f:
        if builtins.isString f
        then f
        else f.file)
      persist.files;

    etcPaths = map (n: "/etc/${n}") (builtins.attrNames cfg.environment.etc);

    enabledServiceStateDirs = lib.concatLists (
      lib.mapAttrsToList (
        svcName: svc:
          if !(svc.enable or false)
          then []
          else
            map (dir: {
              service = svcName;
              path = normalizeStateDir dir;
            }) (toList (svc.serviceConfig.StateDirectory or null))
      )
      cfg.systemd.services
    );

    isCoveredByPreservation = path:
      builtins.any (p: path == p || lib.hasPrefix "${p}/" path) preservedDirs;

    uncoveredStateDirs =
      builtins.filter (
        entry:
          !(isCoveredByPreservation entry.path)
          && !(builtins.elem entry.service ephemeralAllowlist)
          && !(builtins.elem (baseNameOf entry.path) ephemeralAllowlist)
      )
      enabledServiceStateDirs;

    shadowedEtcDirs =
      builtins.filter (
        d:
          lib.hasPrefix "/etc/" d
          && !(builtins.elem d allowedEtcBindDirs)
          && builtins.any (e: e == d || lib.hasPrefix "${d}/" e) etcPaths
      )
      preservedDirs;

    tmpfilesRules = cfg.systemd.tmpfiles.rules;
    hasTmpfileRule = needle: lib.any (r: lib.hasInfix needle r) tmpfilesRules;

    checks = {
      rootIsTmpfs = cfg.fileSystems."/".fsType == "tmpfs";
      persistNeededForBoot = cfg.fileSystems."/persist".neededForBoot == true;
      varLogNeededForBoot = cfg.fileSystems."/var/log".neededForBoot == true;
      sshKeysLiveOnPersist =
        cfg.services.openssh.hostKeys
        != []
        && builtins.all (k: lib.hasPrefix "/persist/etc/ssh/" k.path) cfg.services.openssh.hostKeys;
      agenixUsesPersistHostKey =
        cfg.age.identityPaths
        == [
          "/persist/etc/age/host.key"
          "/persist/etc/ssh/ssh_host_ed25519_key"
        ];
      machineIdPreservedInInitrd =
        builtins.any (
          f: builtins.isAttrs f && (f.file or null) == "/etc/machine-id" && (f.inInitrd or false)
        )
        persist.files;
      zephyrusPreservesAsusdAndPpd =
        hostName
        != "zephyrus"
        || (
          builtins.elem "/etc/asusd" preservedDirs
          && builtins.elem "/var/lib/power-profiles-daemon" preservedDirs
        );
      machineIdCommitSuppressed = builtins.elem "systemd-machine-id-commit.service" cfg.systemd.suppressedSystemUnits;
      persistSshTmpfileExists =
        hasTmpfileRule "d /persist/etc/ssh 0755 root root"
        && hasTmpfileRule "d /persist/etc/age 0755 root root";
      homeLocalParentTmpfileExists =
        hasTmpfileRule "d /home/ahsan/.local 0755 ahsan users"
        && hasTmpfileRule "d /home/ahsan/.local/share 0755 ahsan users";
      noShadowedEtcDirs = shadowedEtcDirs == [];
      noUncoveredStateDirs = uncoveredStateDirs == [];
    };

    report =
      checks
      // {
        inherit hostName shadowedEtcDirs uncoveredStateDirs;
        preservedDirCount = builtins.length preservedDirs;
        preservedFileCount = builtins.length preservedFiles;
        auditedStateDirCount = builtins.length enabledServiceStateDirs;
        auditedStateDirs = enabledServiceStateDirs;
      };
  in
    assert lib.assertMsg checks.noShadowedEtcDirs
    "[${hostName}] Preservation bind-mount shadows NixOS environment.etc: ${builtins.toJSON shadowedEtcDirs}";
    assert lib.assertMsg checks.noUncoveredStateDirs
    "[${hostName}] Enabled systemd service StateDirectory missing from preservation.nix (or ephemeralAllowlist): ${builtins.toJSON uncoveredStateDirs}";
    assert lib.assertMsg (builtins.all lib.id (builtins.attrValues checks))
    "[${hostName}] Preservation contract failed: ${builtins.toJSON report}"; report;

  reports = {
    aevora = auditHost "aevora" aevoraCfg;
    zephyrus = auditHost "zephyrus" zephyrusCfg;
  };
in
  pkgs.runCommandLocal "check-contract-preservation" {} ''
    cat > "$out" <<'EOF'
    ${builtins.toJSON reports}
    EOF
  ''
