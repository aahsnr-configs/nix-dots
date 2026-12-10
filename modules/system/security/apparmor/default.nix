# Selective, strictly enforce-only AppArmor confinement subsystem for nix-dots.
# Plain-English summary:
# - Protects 21 targets (6 system daemons + 15 CLI/desktop/AI profiles); every active `nixdots-*`
#   profile runs strictly in `enforce` mode (never silent `complain`).
# - All 15 sensitive boundaries (SSH keys, agenix secrets, keyring, GPG, Bitwarden, `.env`,
#   `$PATH` bin dirs, nix-dots repo writes, privilege sockets) are DENIED by default unless explicitly opted in.
# - Run `sudo nixdots-aa-status` to check active profiles & recent denials; boot into the
#   `no-apparmor` systemd-boot entry if an AppArmor rule ever blocks troubleshooting.
{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.nixDots.apparmor;
  aaLib = import ./lib.nix {inherit lib;};

  inherit (lib) mkEnableOption mkIf mkMerge mkOption types;

  effectiveEnable = cfg.enable && config.security.apparmor.enable;

  # Bridge Home Manager `nixDots.apparmor` declarations cleanly (one-way: HM -> NixOS).
  hasHomeManager =
    lib.hasAttrByPath ["home-manager" "users" "ahsan" "nixDots" "apparmor"] config;
  homeAppArmor =
    if hasHomeManager
    then config.home-manager.users.ahsan.nixDots.apparmor
    else {
      applications = {};
      sessionReadPackages = [];
    };

  overrideAllows = name: defaultEnable: let
    ov = cfg.profileOverrides.${name} or null;
  in
    if ov == "enforce"
    then true
    else if ov == "disable"
    then false
    else defaultEnable;

  allKnownProfileNames =
    builtins.attrNames cfg.applications
    ++ builtins.attrNames homeAppArmor.applications
    ++ builtins.attrNames cfg.services;

  systemEnabledApps = lib.filterAttrs (name: app: overrideAllows name app.enable) cfg.applications;
  homeEnabledApps = lib.filterAttrs (name: app: overrideAllows name app.enable) homeAppArmor.applications;
  enabledApps = systemEnabledApps // homeEnabledApps;
  enabledServices = lib.filterAttrs (name: svc: overrideAllows name svc.enable) cfg.services;

  profileNameFor = name: "nixdots-${name}";

  flagsFor = name: mode:
    if mode == "none"
    then "flags=(mediate_deleted)"
    else if mode == "ipc"
    then "flags=(attach_disconnected.ipc,mediate_deleted)"
    else "flags=(attach_disconnected.path=/apparmor-disconnected/${profileNameFor name},mediate_deleted)";

  quotePath = path: ''"${lib.replaceStrings ["\\" "\""] ["\\\\" "\\\""] path}"'';

  closureRulesFor = baseRules: name: roots:
    pkgs.apparmorRulesFromClosure {inherit name baseRules;} (lib.unique roots);

  directExecutionRules = path: ''
    ${path}/bin/** ixr,
    ${path}/lib/** ixr,
    ${path}/lib64/** ixr,
    ${path}/libexec/** ixr,
  '';

  etcReadRuleFor = etcPath: let
    hasEtc = lib.hasAttrByPath ["environment" "etc" etcPath "source"] config;
    resolvedSource =
      if hasEtc
      then lib.removeSuffix "/" (toString config.environment.etc.${etcPath}.source)
      else "";
  in ''
    /etc/${etcPath}{,/**} r,
    ${lib.optionalString (hasEtc && resolvedSource != "") ''
      ${resolvedSource}{,/**} r,
    ''}
  '';

  # Allow loading NSS shared libraries (systemd-resolved, myhostname, etc.) from their Nix store paths.
  nssModuleRules = lib.concatMapStrings (
    m: "${m}/lib{,64}/libnss_*.so* mr,\n"
  ) (lib.unique (config.system.nssModules.list or []));

  # Resolved fonts & fontconfig rules shared by `fonts` capability.
  fontPackageReadRules = lib.concatMapStrings (pkg: ''
    ${pkg}{,/**} r,
  '') (lib.unique config.fonts.packages);

  # Non-dot top-level user files + udisks2 removable media mounts (/run/media/*).
  # Note: explicit `deny` rules in sensitiveGroups ALWAYS override these allow rules,
  # blocking ~/Git/**/.env*, ~/bin/**, ~/go/bin/**, ~/Git/**/.git/hooks/**, and writes to nix-dots.
  userFilesReadRules = ''
    @{HOME}/ r,
    @{HOME}/[^.]* r,
    @{HOME}/[^.]*/{,**} r,
    /run/media/ r,
    /run/media/*/{,**} r,
  '';

  # Deliberately omits `l` (hardlink) to eliminate hardlink path-aliasing bypasses.
  userFilesWriteRules = ''
    owner @{HOME}/[^.]* rwk,
    owner @{HOME}/[^.]*/{,**} rwk,
    owner /run/media/*/{,**} rwk,
  '';

  serviceRuntimeIntrospectionRules = ''
    /proc/[0-9]*/{cgroup,mountinfo} r,
    owner @{PROC}/@{pid}/{stat,statm,fd/} r,
    /proc/sys/net/core/somaxconn r,
    /proc/sys/crypto/fips_enabled r,
    /proc/cpuinfo r,
    /sys/fs/cgroup/**/cpu.max r,
  '';

  appRuntimeIntrospectionRules = ''
    /proc/ r,
    /proc/[0-9]*/{cgroup,stat} r,
    owner @{PROC}/@{pid}/{cmdline,fd/,mountinfo,mounts,statm,smaps,smaps_rollup,status} r,
    owner @{PROC}/@{pid}/task/ r,
    owner @{PROC}/@{pid}/task/[0-9]*/{stat,status} r,
    owner @{PROC}/@{pid}/task/[0-9]*/comm rw,
    /proc/stat r,
    /proc/version r,
    /proc/cpuinfo r,
    /proc/sys/crypto/fips_enabled r,
    /proc/sys/fs/inotify/max_user_watches r,
    /proc/sys/kernel/{arch,osrelease,yama/ptrace_scope} r,
    /sys/devices/system/cpu/{,possible,present,online,kernel_max} r,
    /sys/devices/system/cpu/cpu[0-9]*/cache/index[0-9]*/size r,
    /sys/fs/cgroup/**/{cpu.max,memory.high,memory.max} r,
    deny owner @{PROC}/@{pid}/{clear_refs,oom_score_adj} w,
  '';

  systemBusRulesFor = peers: ''
    include <abstractions/dbus-strict>
    /run/dbus/system_bus_socket rw,
    ${lib.concatMapStringsSep "\n" (
        peer: "dbus (send, receive) bus=system peer=(name=${peer}),"
      )
      peers}
  '';

  # Compute exact store attachment paths for an application entry.
  attachmentsForApp = app:
    if app.attachMode != "path"
    then []
    else let
      attachPkg =
        if app.attachmentPackage != null
        then app.attachmentPackage
        else app.package;
      relPaths = [app.executable] ++ app.extraAttachments;
    in
      if attachPkg == null
      then []
      else map (rel: "${attachPkg}/${rel}") relPaths;

  attachmentExprForApp = app:
    if app.attachMode != "path"
    then ""
    else let
      attachPkg =
        if app.attachmentPackage != null
        then app.attachmentPackage
        else app.package;
      relPaths = [app.executable] ++ app.extraAttachments;
    in
      if attachPkg == null || relPaths == []
      then ""
      else if builtins.length relPaths == 1
      then "${attachPkg}/${builtins.head relPaths}"
      else "${attachPkg}/{${lib.concatStringsSep "," relPaths}}";

  # Generate a strictly enforce-only service policy.
  mkServicePolicy = name: svc: let
    profName = profileNameFor name;
    hasCap = cap: lib.elem cap svc.capabilities;
    closureFile =
      if svc.packageRoots == []
      then null
      else closureRulesFor aaLib.closureReadRules profName svc.packageRoots;
    profileText = ''
      abi <abi/5.0>,
      include <tunables/global>

      profile ${profName} ${flagsFor name svc.disconnectedMode} {
        include <abstractions/base>
        ${lib.optionalString (closureFile != null) ''include "${closureFile}"''}

        ${lib.concatMapStrings (pkg: directExecutionRules "${pkg}") (lib.unique (svc.packageRoots ++ svc.executionPackages))}
        ${lib.concatMapStrings etcReadRuleFor svc.etcReadPaths}
        ${lib.concatMapStrings (p: "${p} r,\n") svc.extraStoreReadPaths}

        ${lib.optionalString (hasCap "network") ''
        include <abstractions/nameservice>
        include <abstractions/ssl_certs>
        include <abstractions/openssl>
        ${nssModuleRules}
        @{run}/systemd/resolve/io.systemd.Resolve rw,
        network inet stream,
        network inet dgram,
        network inet6 stream,
        network inet6 dgram,
        network netlink raw,
        network netlink dgram,
        /proc/sys/net/core/somaxconn r,
        /proc/sys/net/ipv4/ip_local_port_range r,
        /proc/sys/crypto/fips_enabled r,
      ''}

        ${lib.optionalString (hasCap "system-bus") (systemBusRulesFor svc.systemBusPeers)}

        ${lib.optionalString (hasCap "runtime-introspection") serviceRuntimeIntrospectionRules}

        ${lib.optionalString (hasCap "usb") ''
        /dev/bus/usb/ r,
        /dev/bus/usb/[0-9]*/[0-9]* rw,
        /sys/bus/usb/devices/{,**} r,
        /sys/devices/**/usb[0-9]*/{,**} r,
        /run/udev/data/{+usb:*,c189:*} r,
      ''}

        ${lib.optionalString (hasCap "unix") ''
        network unix stream,
        network unix dgram,
        network unix seqpacket,
      ''}

        ${lib.optionalString (hasCap "tmp") ''
        owner /tmp/{,**} rwk,
        owner /var/tmp/{,**} rwk,
      ''}

        ${lib.concatMapStrings (p: "${p} r,\n") svc.readOnlyPaths}
        ${lib.concatMapStrings (p: "${p} rwk,\n") svc.readWritePaths}

        # Never allow services to touch user secrets or escalate via Nix/libvirt.
        deny @{HOME}/{,**} rwklmx,
        deny /run/agenix{,.d}/{,**} rwklmx,
        deny /persist/etc/ssh/{,**} rwklmx,
        deny /etc/ssh/ssh_host_*_key rwklmx,
        deny /nix/var/nix/daemon-socket/{,**} rwklmx,
        deny /nix/var/determinate/{,**} rwklmx,

        ${svc.extraRules}
      }
    '';
  in {
    state = "enforce";
    profile = profileText;
  };

  # Generate a strictly enforce-only application policy (path-attached or named aa-exec).
  mkAppPolicy = name: app: let
    profName = profileNameFor name;
    hasCap = cap: lib.elem cap app.capabilities;
    attachExpr = attachmentExprForApp app;
    header =
      if app.attachMode == "path"
      then "profile ${profName} ${attachExpr} ${flagsFor name app.disconnectedMode}"
      else "profile ${profName} ${flagsFor name app.disconnectedMode}";

    roots = lib.unique (
      lib.optional (app.package != null) app.package
      ++ lib.optional (app.attachmentPackage != null) app.attachmentPackage
      ++ app.closurePackages
      ++ app.executionPackages
      ++ lib.optionals ((hasCap "fonts" || hasCap "desktop") && (config.fonts.fontconfig.enable or false)) (config.fonts.fontconfig.confPackages or [])
      ++ lib.optionals (hasCap "gpu" && (config.hardware.graphics.enable or false)) (
        [config.hardware.graphics.package]
        ++ (config.hardware.graphics.extraPackages or [])
      )
      ++ lib.optionals (hasCap "desktop") homeAppArmor.sessionReadPackages
    );

    closureFile =
      if roots == []
      then null
      else closureRulesFor aaLib.closureReadRules profName roots;

    sensitiveDenies =
      lib.concatMapStrings (
        group:
          lib.optionalString (!(lib.elem group app.sensitiveAccess))
          aaLib.sensitiveGroups.${group}.denyRules
      )
      aaLib.sensitiveGroupNames;

    sensitiveAllows =
      lib.concatMapStrings (
        group:
          lib.optionalString (lib.elem group app.sensitiveAccess)
          aaLib.sensitiveGroups.${group}.allowRules
      )
      aaLib.sensitiveGroupNames;

    homePathRules =
      lib.concatMapStrings (rel: ''
        owner ${quotePath "@{HOME}/${rel}"} rwk,
        owner ${quotePath "@{HOME}/${rel}/"} rwk,
        owner ${quotePath "@{HOME}/${rel}/**"} rwk,
      '')
      app.homePaths;

    profileText = ''
      abi <abi/5.0>,
      include <tunables/global>

      ${header} {
        include <abstractions/base>
        ${lib.optionalString (closureFile != null) ''include "${closureFile}"''}

        ${lib.optionalString (app.attachMode == "path") (
        lib.concatMapStrings (p: "${p} mr,\n") (attachmentsForApp app)
      )}
        ${lib.concatMapStrings (pkg: directExecutionRules "${pkg}") (lib.unique app.executionPackages)}

        ${lib.optionalString (hasCap "terminal") ''
        include <abstractions/consoles>
        /dev/tty rw,
        /dev/pts/[0-9]* rw,
      ''}

        ${lib.optionalString (hasCap "fonts") ''
        include <abstractions/fonts>
        ${etcReadRuleFor "fonts"}
        /var/cache/fontconfig/{,**} r,
        owner @{HOME}/.cache/fontconfig/{,**} mrwk,
        owner @{HOME}/.local/cache/fontconfig/{,**} mrwk,
        ${fontPackageReadRules}
      ''}

        ${lib.optionalString (hasCap "desktop") ''
        include <abstractions/fonts>
        include <abstractions/dconf>
        include <abstractions/gnome>
        include <abstractions/dbus-session-strict>
        / r,
        /etc/ r,
        ${etcReadRuleFor "fonts"}
        /var/cache/fontconfig/{,**} r,
        owner @{HOME}/.cache/fontconfig/{,**} mrwk,
        owner @{HOME}/.local/cache/fontconfig/{,**} mrwk,
        owner @{HOME}/.local/cache/{,**} rwk,
        owner @{HOME}/.config/gtk-{3,4}.0/{,**} r,
        owner @{HOME}/.config/dconf/{,**} r,
        owner @{run}/user/[0-9]*/dconf/user rw,
        /nix/store/** r,
        ${fontPackageReadRules}
      ''}

        ${lib.optionalString (hasCap "wayland") ''
        include <abstractions/wayland>
        owner @{run}/user/[0-9]*/wayland-[0-9]* rw,
        owner @{run}/user/[0-9]*/wayland-proxy-* rw,
      ''}

        ${lib.optionalString (hasCap "x11") ''
        include <abstractions/X>
      ''}

        ${lib.optionalString (hasCap "gpu") ''
        include <abstractions/dri-common>
        include <abstractions/mesa>
        include <abstractions/nvidia>
        include <abstractions/vulkan>
        /dev/dri/ r,
        /dev/dri/card[0-9]* rw,
        /dev/dri/renderD[0-9]* rw,
        /dev/nvidia[0-9]* rw,
        /dev/nvidiactl rw,
        /dev/nvidia-modeset rw,
        /dev/nvidia-uvm{,-tools} rw,
        /dev/nvidia-caps{,/**} rw,
        /etc/{,static/}egl/{,**} r,
        /sys/class/drm/{,**} r,
        /sys/dev/char/{,**} r,
        /sys/devices/pci[0-9a-fA-F]*/**/drm/{,**} r,
        /sys/devices/pci[0-9a-fA-F]*/**/{vendor,device,subsystem_vendor,subsystem_device,revision,boot_vga,uevent,config} r,
        /run/opengl-driver{,-32}{,/**} r,
        owner @{HOME}/.local/cache/nvidia/GLCache/** rwk,
        owner @{HOME}/.local/cache/mesa_shader_cache{,_db}/{,**} rwk,
        owner @{HOME}/.local/cache/radv_builtin_shaders*/{,**} rwk,
      ''}

        ${lib.optionalString (hasCap "audio") ''
        include <abstractions/audio>
        owner @{run}/user/[0-9]*/pipewire-[0-9]* rw,
        owner @{run}/user/[0-9]*/pulse/{,**} rw,
      ''}

        ${lib.optionalString (hasCap "portal") ''
        include <abstractions/xdg-desktop>
        dbus (send, receive) bus=session peer=(name=org.freedesktop.portal.Desktop),
      ''}

        ${lib.optionalString (hasCap "session-bus") ''
        include <abstractions/dbus-session>
        owner @{run}/user/[0-9]*/bus rw,
      ''}

        ${lib.optionalString (hasCap "system-bus") (systemBusRulesFor app.systemBusPeers)}

        ${lib.optionalString (hasCap "network") ''
        include <abstractions/nameservice>
        include <abstractions/ssl_certs>
        include <abstractions/openssl>
        ${nssModuleRules}
        @{run}/systemd/resolve/io.systemd.Resolve rw,
        network inet stream,
        network inet dgram,
        network inet6 stream,
        network inet6 dgram,
        network netlink raw,
        network netlink dgram,
        /proc/sys/net/core/somaxconn r,
        /proc/sys/net/ipv4/ip_local_port_range r,
        /proc/sys/crypto/fips_enabled r,
      ''}

        ${lib.optionalString (hasCap "fuse") ''
        /dev/fuse rw,
        ${etcReadRuleFor "fuse.conf"}
      ''}

        ${lib.optionalString (hasCap "shared-memory") ''
        owner /dev/shm/** rwk,
      ''}

        ${lib.optionalString (hasCap "runtime-introspection") appRuntimeIntrospectionRules}

        ${lib.optionalString (hasCap "user-files-read") userFilesReadRules}
        ${lib.optionalString (hasCap "user-files-write") userFilesWriteRules}

        ${lib.optionalString (hasCap "developer-exec") ''
        /nix/store/** r,
        /nix/store/** mr,
        /nix/store/*/{bin,libexec,lib,lib64,share}/** ixr,
        /run/current-system/sw/** r,
        /run/current-system/sw/bin/** ixr,
        /etc/profiles/per-user/** r,
        /etc/profiles/per-user/*/bin/** ixr,
        /etc/{passwd,group,nsswitch.conf,localtime,zoneinfo/**,ssl/**,static/**,os-release} r,
        owner /tmp/{,**} rwk,
        owner /var/tmp/{,**} rwk,
        owner @{HOME}/.cache/{,**} rwk,
        owner @{HOME}/.local/cache/{,**} rwk,
        owner @{HOME}/.npm/{,**} rwk,
        owner @{HOME}/.cargo/{,**} rwk,
        owner @{HOME}/.local/share/{,**} rwk,
        owner @{HOME}/.local/state/{,**} rwk,
        owner @{HOME}/.gitconfig r,
        owner @{HOME}/.config/git/{,**} r,
      ''}

        owner /tmp/{,**} rwk,
        owner /var/tmp/{,**} rwk,

        ${homePathRules}
        ${sensitiveAllows}
        ${sensitiveDenies}

        ${app.extraRules}
      }
    '';
  in {
    state = "enforce";
    profile = profileText;
  };

  generatedServicePolicies =
    lib.mapAttrs' (name: svc: lib.nameValuePair (profileNameFor name) (mkServicePolicy name svc))
    enabledServices;

  generatedAppPolicies =
    lib.mapAttrs' (name: app: lib.nameValuePair (profileNameFor name) (mkAppPolicy name app))
    enabledApps;

  generatedPolicies = generatedServicePolicies // generatedAppPolicies;

  # Parallel parser helpers across ALL enabled policies in security.apparmor.policies.
  allEnabledPolicies =
    lib.filterAttrs (_: policy: policy.state != "disable") config.security.apparmor.policies;
  policiesInState = state:
    builtins.attrNames (lib.filterAttrs (_: policy: policy.state == state) allEnabledPolicies);
  policyDirectory = config.environment.etc."apparmor.d".source;
  batchedParserCommands = operation:
    lib.concatMap (
      state:
        lib.optional (policiesInState state != []) (
          lib.concatStringsSep " " (
            [
              "${pkgs.apparmor-parser}/bin/apparmor_parser"
              operation
              "--verbose"
              "--skip-cache"
            ]
            ++ lib.optional (state == "complain") "--complain"
            ++ map (name: "${policyDirectory}/${name}") (policiesInState state)
          )
        )
    ) ["enforce" "complain"];

  # Audit assertions data.
  allPathAttachments = builtins.concatMap attachmentsForApp (builtins.attrValues enabledApps);
  allServiceUnits = map (svc: svc.unit) (builtins.attrValues enabledServices);
  nixdotsPolicies =
    lib.filterAttrs (name: _: lib.hasPrefix "nixdots-" name) config.security.apparmor.policies;

  containsForbiddenPolicyPattern = text:
    lib.any (
      rawLine: let
        line = lib.strings.trim rawLine;
      in
        !(lib.hasPrefix "#" line)
        && (
          builtins.match ".*flags=\\([^)]*attach_disconnected[[:space:]]*[,)].*" line
          != null
          || builtins.match ".*[[:space:]]([pPcCrR]?|mr)[uU]x([[:space:],].*|$)" line != null
        )
    ) (lib.splitString "\n" text);

  appAssertions =
    lib.mapAttrsToList (name: app: {
      assertion =
        (
          app.attachMode
          != "path"
          || (
            (app.attachmentPackage != null || app.package != null)
            && aaLib.validRelativePath app.executable
            && lib.all aaLib.validRelativePath app.extraAttachments
          )
        )
        && lib.all aaLib.validHomePath app.homePaths
        && !(lib.any (aaLib.homePathHasUndeclaredSensitiveAccess app) app.homePaths)
        && lib.all aaLib.validSystemBusPeer app.systemBusPeers
        && (app.extraRules == "" || app.extraRulesRationale != "")
        && (
          (app.sensitiveAccess == [] && !(lib.elem "developer-exec" app.capabilities))
          || app.elevatedAccessRationale != ""
        )
        && (app.disconnectedMode == "none" || app.disconnectedModeRationale != "");
      message = "Invalid, overlapping, or unexplained nixDots.apparmor application policy: ${name}";
    })
    enabledApps;

  serviceAssertions =
    lib.mapAttrsToList (name: svc: {
      assertion =
        svc.unit
        != ""
        && lib.all aaLib.validSystemBusPeer svc.systemBusPeers
        && (svc.extraRules == "" || svc.extraRulesRationale != "")
        && (svc.disconnectedMode == "none" || svc.disconnectedModeRationale != "");
      message = "Invalid or unexplained nixDots.apparmor service policy: ${name}";
    })
    enabledServices;

  statusTool = pkgs.writeShellApplication {
    name = "nixdots-aa-status";
    runtimeInputs = [
      pkgs.apparmor-bin-utils
      pkgs.coreutils
      pkgs.gawk
      pkgs.gnugrep
      pkgs.jq
      pkgs.systemd
    ];
    text = ''
      set -euo pipefail

      echo "=== Kernel AppArmor Status ==="
      if [ -r /sys/module/apparmor/parameters/enabled ]; then
        echo "apparmor.enabled: $(cat /sys/module/apparmor/parameters/enabled)"
      else
        echo "apparmor.enabled: unavailable (kernel module inactive)"
      fi

      echo "dbus.implementation: ${config.services.dbus.implementation}"
      echo "dbus.apparmor: ${config.services.dbus.apparmor}"
      ${lib.optionalString (config.services.dbus.implementation == "broker") ''
        echo "note: dbus-broker v37 does not mediate AppArmor D-Bus peer rules; non-D-Bus profiles block bus sockets directly and NixPak uses xdg-dbus-proxy."
      ''}

      echo
      echo "=== Active nixdots-* Policies (Enforce-Only Verification) ==="
      if [ ! -r /sys/module/apparmor/parameters/enabled ] || [ "$(cat /sys/module/apparmor/parameters/enabled)" != "Y" ]; then
        echo "AppArmor kernel module is inactive (e.g. no-apparmor recovery boot); skipping profile listing."
      elif [ "$(id -u)" -eq 0 ]; then
        status_json="$(aa-status --json)"
        enforce_count="$(printf '%s' "$status_json" | jq '[.profiles | to_entries[] | select(.key | startswith("nixdots-")) | select(.value == "enforce")] | length')"
        complain_count="$(printf '%s' "$status_json" | jq '[.profiles | to_entries[] | select(.key | startswith("nixdots-")) | select(.value == "complain")] | length')"
        echo "nixdots-* enforce: $enforce_count | complain: $complain_count"
        printf '%s' "$status_json" | jq -r '.profiles | to_entries[] | select(.key | startswith("nixdots-")) | "  \(.key): \(.value)"'
      else
        echo "Run with sudo for full kernel profile listing (sudo nixdots-aa-status)."
      fi

      echo
      echo "=== Grouped AppArmor Denials (profile | op | mask | name) ==="
      denials=""
      if systemctl is-active --quiet auditd.service 2>/dev/null && command -v ausearch >/dev/null 2>&1 && [ "$(id -u)" -eq 0 ]; then
        echo "(source: auditd / ausearch -m AVC -ts today)"
        denials="$(ausearch -m AVC -ts today --raw 2>/dev/null | grep 'apparmor="DENIED"' || true)"
      else
        echo "(source: journalctl -k -b)"
        denials="$(journalctl -k -b --no-pager -g 'apparmor="DENIED"' 2>/dev/null || true)"
      fi

      if [ -n "$denials" ]; then
        printf '%s\n' "$denials" \
          | awk '
              {
                prof="-"; op="-"; name="-"; mask="-"
                if (match($0, /profile="[^"]+"/))        prof = substr($0, RSTART+9, RLENGTH-10)
                if (match($0, /operation="[^"]+"/))      op   = substr($0, RSTART+11, RLENGTH-12)
                if (match($0, /name="[^"]+"/))           name = substr($0, RSTART+6, RLENGTH-7)
                if (match($0, /requested_mask="[^"]+"/)) mask = substr($0, RSTART+16, RLENGTH-17)
                counts[prof " | " op " | " mask " | " name]++
              }
              END {
                for (k in counts) printf "%6d  %s\n", counts[k], k
              }
            ' \
          | sort -rn \
          | head -n 30
      else
        echo "No AppArmor DENIED events found."
      fi
    '';
  };
in {
  imports = [
    ./services.nix
    ./profiles-cli.nix
  ];

  options.nixDots.apparmor = {
    enable =
      mkEnableOption "nix-dots selective enforce-only AppArmor confinement framework"
      // {
        default = true;
      };

    recoverySpecialisation =
      mkEnableOption "a no-apparmor systemd-boot recovery specialisation"
      // {
        default = true;
      };

    profileOverrides = mkOption {
      type = types.attrsOf (types.enum [
        "enforce"
        "disable"
      ]);
      default = {};
      description = "Per-profile override map (key = profile name without nixdots- prefix) forcing \"enforce\" or \"disable\" (never \"complain\").";
    };

    services = mkOption {
      type = types.attrsOf aaLib.serviceSubmodule;
      default = {};
      description = "Declarative enforce-only AppArmor service confinements attached via systemd AppArmorProfile=.";
    };

    applications = mkOption {
      type = types.attrsOf aaLib.applicationSubmodule;
      default = {};
      description = "Declarative enforce-only AppArmor application profiles (path-attached or named aa-exec).";
    };
  };

  config = mkMerge [
    # Base NixOS AppArmor configuration (disabled cleanly when cfg.enable = false).
    # Note: NixOS's built-in apparmor/profiles.nix already adds pkgs.apparmor-profiles.
    (mkIf cfg.enable {
      security.apparmor = {
        enable = lib.mkDefault true;
        enableCache = false;
        killUnconfinedConfinables = false;
      };
    })

    # Active confinement wiring (strictly gated on cfg.enable && config.security.apparmor.enable).
    (mkIf effectiveEnable {
      security.apparmor.policies = generatedPolicies;

      # Parallel batched apparmor_parser loading (--skip-cache, -j defaults to CPU count)
      # and per-service systemd AppArmorProfile= wiring.
      systemd.services = mkMerge [
        (mkIf (allEnabledPolicies != {}) {
          apparmor.serviceConfig = {
            ExecStart = lib.mkForce (batchedParserCommands "--add");
            ExecReload = lib.mkForce (
              batchedParserCommands "--replace"
              ++ ["${pkgs.apparmor-utils}/bin/aa-remove-unknown"]
            );
          };
        })
        (lib.mapAttrs' (
            name: svc:
              lib.nameValuePair svc.unit {
                after = ["apparmor.service"];
                requires = ["apparmor.service"];
                serviceConfig.AppArmorProfile = profileNameFor name;
              }
          )
          enabledServices)
      ];

      environment.systemPackages = [statusTool];

      assertions =
        [
          {
            assertion = lib.all (p: p.state == "enforce") (builtins.attrValues nixdotsPolicies);
            message = "Enforce-only invariant violated: every nixdots-* AppArmor policy must have state = \"enforce\" (never \"complain\").";
          }
          {
            assertion =
              !(lib.any (p: containsForbiddenPolicyPattern (p.profile or "")) (builtins.attrValues nixdotsPolicies));
            message = "Security invariant violated: generated nixdots-* AppArmor profiles must never contain bare attach_disconnected or ux/Ux transitions.";
          }
          {
            assertion =
              builtins.length allPathAttachments == builtins.length (lib.unique allPathAttachments);
            message = "Duplicate binary attachment path across enabled nixDots.apparmor application profiles.";
          }
          {
            assertion =
              builtins.length allServiceUnits == builtins.length (lib.unique allServiceUnits);
            message = "Duplicate systemd unit across enabled nixDots.apparmor service profiles.";
          }
          {
            assertion =
              lib.intersectLists (builtins.attrNames systemEnabledApps) (builtins.attrNames homeEnabledApps) == [];
            message = "Duplicate enabled application name between NixOS and Home Manager nixDots.apparmor.applications.";
          }
          {
            assertion =
              lib.intersectLists (builtins.attrNames enabledApps) (builtins.attrNames enabledServices) == [];
            message = "Profile name collision between nixDots.apparmor.applications and nixDots.apparmor.services.";
          }
          {
            assertion =
              lib.all (name: lib.elem name allKnownProfileNames) (builtins.attrNames cfg.profileOverrides);
            message = "Unknown profile name(s) in nixDots.apparmor.profileOverrides (omit the nixdots- prefix).";
          }
        ]
        ++ appAssertions
        ++ serviceAssertions;
    })

    # Clean boot-time recovery entry (guarded by !config.isSpecialisation alongside upstream no-clone.nix).
    (mkIf (cfg.recoverySpecialisation && !config.isSpecialisation) {
      specialisation.no-apparmor = {
        inheritParentConfig = true;
        configuration = {
          security.apparmor.enable = lib.mkForce false;
          nixDots.apparmor.enable = lib.mkForce false;
          boot.kernelParams = lib.mkAfter ["apparmor=0"];
        };
      };
    })
  ];
}
