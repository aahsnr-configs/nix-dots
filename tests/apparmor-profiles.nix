# Focused local test suite for nix-dots selective enforce-only AppArmor confinement.
# Evaluates invariants and compiles every built-in profile with real apparmor_parser 5.0.2
# without evaluating or building full host toplevel derivations.
#
# Usage:
#   nix eval --impure --file tests/apparmor-profiles.nix evalChecks
#   nix build --no-link --impure --file tests/apparmor-profiles.nix fastParserCheck
#   nix build --no-link --impure --file tests/apparmor-profiles.nix parserCheck
{
  flake ? builtins.getFlake (toString ../.),
  ...
}: let
  inherit (flake.inputs) nixpkgs;
  homeManager = flake.inputs.home-manager;
  inherit (nixpkgs) lib;
  system = "x86_64-linux";
  pkgs = import nixpkgs {
    inherit system;
    config.allowUnfree = true;
  };

  evalSystem = extraModules:
    import "${nixpkgs}/nixos/lib/eval-config.nix" {
      inherit system;
      modules =
        [
          homeManager.nixosModules.home-manager
          ../modules/system/security/apparmor
          ({lib, ...}: {
            nixpkgs.pkgs = pkgs;
            system.stateVersion = "27.05";
            services.clamav.updater.enable = true;
            services.dbus = {
              enable = true;
              implementation = "broker";
            };
            home-manager = {
              useGlobalPkgs = true;
              useUserPackages = true;
              users.ahsan = {
                imports = [../modules/home/apparmor];
                home = {
                  username = "ahsan";
                  homeDirectory = "/home/ahsan";
                  stateVersion = "27.05";
                };
                programs = {
                  rclone.enable = true;
                  zathura.enable = true;
                  emacs = {
                    enable = true;
                    package = pkgs.emacs-pgtk;
                  };
                };
              };
            };
            users.users.ahsan.isNormalUser = lib.mkDefault true;
            boot.loader.grub.enable = lib.mkDefault false;
            fileSystems."/" = {
              device = lib.mkDefault "nodev";
              fsType = lib.mkDefault "ext4";
            };
          })
        ]
        ++ extraModules;
    };

  failedAssertionsOf = eval:
    map (a: a.message) (builtins.filter (a: !a.assertion) eval.config.assertions);

  hasStr = needle: haystack:
    lib.hasInfix (builtins.unsafeDiscardStringContext (toString needle)) (builtins.unsafeDiscardStringContext haystack);

  defaultEval = evalSystem [];
  defaultPolicies = defaultEval.config.security.apparmor.policies;
  defaultPolicyNames = builtins.sort builtins.lessThan (builtins.attrNames defaultPolicies);

  noAppArmorCfg = defaultEval.config.specialisation.no-apparmor.configuration;

  allEnabledEval = evalSystem [
    {
      services.chrony.enable = true;
      nixDots.apparmor.services = {
        ratbagd.enable = true;
        avahi-daemon.enable = true;
        ipp-usb.enable = true;
        flatpak-repo.enable = true;
        chronyd.enable = true;
      };
      nixDots.apparmor.applications = {
        wget.enable = true;
        jq.enable = true;
        imagemagick.enable = true;
        ffmpeg.enable = true;
      };
      home-manager.users.ahsan.nixDots.apparmor.applications = {
        rclone.enable = true;
        zathura.enable = true;
      };
    }
  ];
  allPolicies = allEnabledEval.config.security.apparmor.policies;

  overrideEval = evalSystem [
    {
      nixDots.apparmor.profileOverrides = {
        p7zip = "disable";
        wget = "enforce";
      };
    }
  ];
  overridePolicies = overrideEval.config.security.apparmor.policies;

  # Negative cases — each must fail at least one assertion.
  unknownOverrideViolation = evalSystem [
    {
      nixDots.apparmor.profileOverrides.does-not-exist = "disable";
    }
  ];
  complainViolation = evalSystem [
    {
      security.apparmor.policies."nixdots-resvg".state = lib.mkForce "complain";
    }
  ];

  globHomePathViolation = evalSystem [
    {
      nixDots.apparmor.applications.bad-glob = {
        enable = true;
        attachMode = "aa-exec";
        homePaths = ["Documents/*"];
      };
    }
  ];

  sensitiveOverlapViolation = evalSystem [
    {
      nixDots.apparmor.applications.bad-sensitive = {
        enable = true;
        attachMode = "aa-exec";
        homePaths = [".ssh"];
      };
    }
  ];

  persistenceOverlapViolation = evalSystem [
    {
      nixDots.apparmor.applications.bad-persist = {
        enable = true;
        attachMode = "aa-exec";
        homePaths = ["bin"];
      };
    }
  ];

  missingExtraRationaleViolation = evalSystem [
    {
      nixDots.apparmor.applications.bad-extra = {
        enable = true;
        attachMode = "aa-exec";
        extraRules = "/tmp/foo r,";
      };
    }
  ];

  missingSensitiveRationaleViolation = evalSystem [
    {
      nixDots.apparmor.applications.bad-elevated = {
        enable = true;
        attachMode = "aa-exec";
        sensitiveAccess = ["forge-auth"];
      };
    }
  ];

  missingDisconnectedRationaleViolation = evalSystem [
    {
      nixDots.apparmor.applications.bad-disconnected = {
        enable = true;
        attachMode = "aa-exec";
        disconnectedMode = "prefixed";
      };
    }
  ];

  duplicateAttachmentViolation = evalSystem [
    {
      nixDots.apparmor.applications.dup-resvg = {
        enable = true;
        attachMode = "path";
        package = pkgs.resvg;
        executable = "bin/resvg";
      };
    }
  ];

  bareAttachDisconnectedViolation = evalSystem [
    {
      security.apparmor.policies."nixdots-manual-bad" = {
        state = "enforce";
        profile = ''
          abi <abi/5.0>,
          profile nixdots-manual-bad flags=(attach_disconnected) {
          }
        '';
      };
    }
  ];

  uxEscapeViolation = evalSystem [
    {
      security.apparmor.policies."nixdots-manual-ux" = {
        state = "enforce";
        profile = ''
          abi <abi/5.0>,
          profile nixdots-manual-ux flags=(mediate_deleted) {
            /bin/sh ux,
          }
        '';
      };
    }
  ];

  apparmorDir = allEnabledEval.config.environment.etc."apparmor.d".source;
  allPolicyNames = builtins.sort builtins.lessThan (builtins.attrNames allPolicies);

  # Lightweight real apparmor_parser 5.0.2 compiler check: compiles ALL 21 profiles
  # against real apparmor-profiles-5.0.2 + NixOS abstractions without realizing heavy
  # application closures (flatpak, clamav, zathura, emacs).
  renderedProfilesDir = pkgs.linkFarm "nixdots-rendered-profiles" (
    lib.mapAttrsToList (name: p: {
      inherit name;
      path = pkgs.writeText name (builtins.unsafeDiscardStringContext p.profile);
    })
    allPolicies
  );

  fastParserCheck =
    pkgs.runCommand "nixdots-apparmor-fast-parser-check" {
      nativeBuildInputs = [pkgs.apparmor-parser];
    } ''
      set -euo pipefail
      mkdir -p work/abstractions work/tunables "$out"
      cp -r "${pkgs.apparmor-profiles}/etc/apparmor.d/"* work/
      chmod -R u+w work

      # NixOS-only abstraction provided by nixos/modules/security/apparmor/includes.nix
      cat > work/abstractions/golang <<'EOF'
      owner @{PROC}/@{pid}/mountinfo r,
      owner @{PROC}/@{pid}/cgroup r,
      @{sys}/fs/cgroup/**/{cpu.cfs_quota_us,cpu.cfs_period_us} r,
      @{sys}/fs/cgroup/**/cpu.max r,
      EOF

      cat > work/stub-closure.inc <<'EOF'
      /nix/store/00000000000000000000000000000000-stub{,/**} r,
      /nix/store/00000000000000000000000000000000-stub/{share/**,**.node,lib/**.so*,lib64/**.so*} mr,
      EOF

      stub="$(pwd)/work/stub-closure.inc"
      for name in ${lib.concatStringsSep " " (map lib.escapeShellArg allPolicyNames)}; do
        sed -E "s|include \"/nix/store/[^\"]*-apparmor-closure-rules-[^\"]*\"|include \"$stub\"|g" \
          "${renderedProfilesDir}/$name" > "work/$name"
        echo "=== Compiling $name with apparmor_parser 5.0.2 (--skip-kernel-load --skip-cache) ==="
        apparmor_parser \
          --add \
          --skip-kernel-load \
          --skip-cache \
          --verbose \
          --Include "$(pwd)/work" \
          "work/$name"
      done
      printf '%s\n' ${lib.concatStringsSep " " (map lib.escapeShellArg allPolicyNames)} > "$out/compiled-profiles.txt"
    '';

  parserCheck =
    pkgs.runCommand "nixdots-apparmor-parser-check" {
      nativeBuildInputs = [pkgs.apparmor-parser];
    } ''
      set -euo pipefail
      mkdir -p "$out"
      for name in ${lib.concatStringsSep " " (map lib.escapeShellArg allPolicyNames)}; do
        echo "=== Compiling $name with apparmor_parser 5.0.2 (--skip-kernel-load --skip-cache) ==="
        apparmor_parser \
          --add \
          --skip-kernel-load \
          --skip-cache \
          --verbose \
          --Include "${apparmorDir}" \
          --Include "${pkgs.apparmor-profiles}/etc/apparmor.d" \
          "${apparmorDir}/$name"
      done
      printf '%s\n' ${lib.concatStringsSep " " (map lib.escapeShellArg allPolicyNames)} > "$out/compiled-profiles.txt"
    '';

  evalChecks =
    # 1. Default config passes all assertions and sets cache off.
    assert failedAssertionsOf defaultEval == [];
    assert defaultEval.config.security.apparmor.enable == true;
    assert defaultEval.config.security.apparmor.enableCache == false;
    # 2. Exact default-enabled profile set (10 profiles), all strictly enforce.
    assert defaultPolicyNames
    == [
      "nixdots-ai-agent-restricted"
      "nixdots-bwrap-offline-parser"
      "nixdots-cabextract"
      "nixdots-clamav-freshclam"
      "nixdots-file"
      "nixdots-p7zip"
      "nixdots-poppler-info"
      "nixdots-poppler-utils"
      "nixdots-resvg"
      "nixdots-unzip"
    ];
    assert lib.all (p: p.state == "enforce") (builtins.attrValues defaultPolicies);
    # 2b. Removable media (/run/media/*) & Determinate Nix daemon socket denies present.
    assert hasStr "/run/media/*/{,**} r," defaultPolicies."nixdots-unzip".profile;
    assert hasStr "deny /nix/var/determinate/{,**} rwklmx," defaultPolicies."nixdots-unzip".profile;
    assert hasStr "${defaultEval.config.nixDots.apparmor.applications.unzip.package}/{bin/unzip,bin/zipinfo}" defaultPolicies."nixdots-unzip".profile;
    assert !(hasStr "${pkgs.unzip}/bin/unzip" defaultPolicies."nixdots-unzip".profile);
    assert hasStr "deny /nix/var/determinate/{,**} rwklmx," defaultPolicies."nixdots-clamav-freshclam".profile;
    assert hasStr "${pkgs.p7zip.lib}/{lib/p7zip/7z,lib/p7zip/7za,lib/p7zip/7zr}" defaultPolicies."nixdots-p7zip".profile;
    assert hasStr "${pkgs.file}/bin/file" defaultPolicies."nixdots-file".profile;
    assert hasStr "deny /etc/shadow rwklmx," defaultPolicies."nixdots-file".profile;
    assert hasStr "deny /tmp/{,**} wklmx," defaultPolicies."nixdots-file".profile;
    assert hasStr "deny /tmp/{,**} wklmx," defaultPolicies."nixdots-poppler-info".profile;
    assert hasStr ".local/cache/yazi" defaultPolicies."nixdots-poppler-utils".profile;
    assert hasStr ".cache/.bun/bin" defaultPolicies."nixdots-ai-agent-restricted".profile;
    assert hasStr "io.systemd.Resolve rw," defaultPolicies."nixdots-clamav-freshclam".profile;
    # 2c. profileOverrides cleanly disables default profiles and enforces opt-in profiles.
    assert failedAssertionsOf overrideEval == [];
    assert !(overridePolicies ? "nixdots-p7zip");
    assert overridePolicies ? "nixdots-wget";
    assert overridePolicies."nixdots-wget".state == "enforce";
    # 3. clamav-freshclam wiring and canonical /etc/clamav/freshclam.conf store path.
    assert defaultEval.config.systemd.services.clamav-freshclam.serviceConfig.AppArmorProfile
    == "nixdots-clamav-freshclam";
    assert builtins.elem "apparmor.service" defaultEval.config.systemd.services.clamav-freshclam.requires;
    assert hasStr defaultEval.config.environment.etc."clamav/freshclam.conf".source defaultPolicies."nixdots-clamav-freshclam".profile;
    # 4. Parallel batched parser override uses --skip-cache and single enforce invocation.
    assert builtins.length defaultEval.config.systemd.services.apparmor.serviceConfig.ExecStart == 1;
    assert hasStr "--skip-cache" (builtins.head defaultEval.config.systemd.services.apparmor.serviceConfig.ExecStart);
    # 5. Disabled opt-in services emit zero AppArmorProfile bindings.
    assert (defaultEval.config.systemd.services.ratbagd.serviceConfig.AppArmorProfile or null) == null;
    assert (defaultEval.config.systemd.services.avahi-daemon.serviceConfig.AppArmorProfile or null) == null;
    assert (defaultEval.config.systemd.services.ipp-usb.serviceConfig.AppArmorProfile or null) == null;
    assert (defaultEval.config.systemd.services.flatpak-repo.serviceConfig.AppArmorProfile or null) == null;
    assert (defaultEval.config.systemd.services.chronyd.serviceConfig.AppArmorProfile or null) == null;
    # 6. Recovery specialisation disables AppArmor cleanly with zero broken unit dependencies.
    assert noAppArmorCfg.security.apparmor.enable == false;
    assert noAppArmorCfg.nixDots.apparmor.enable == false;
    assert builtins.elem "apparmor=0" noAppArmorCfg.boot.kernelParams;
    assert noAppArmorCfg.security.apparmor.policies == {};
    assert (noAppArmorCfg.systemd.services.clamav-freshclam.serviceConfig.AppArmorProfile or null) == null;
    assert !(builtins.elem "apparmor.service" (noAppArmorCfg.systemd.services.clamav-freshclam.requires or []));
    assert hasStr "${pkgs.poppler-utils}/{bin/pdftotext,bin/pdftoppm,bin/pdfimages}" defaultPolicies."nixdots-poppler-utils".profile;
    # 7. All-opt-ins-enabled config (21 profiles) passes all assertions and targets real ELF binaries & paths.
    assert failedAssertionsOf allEnabledEval == [];
    assert builtins.length allPolicyNames == 21;
    assert lib.all (p: p.state == "enforce") (builtins.attrValues allPolicies);
    assert hasStr "/bin/.rclone-wrapped" allPolicies."nixdots-rclone".profile;
    assert hasStr ".local/cache/rclone" allPolicies."nixdots-rclone".profile;
    assert hasStr ".config/rclone/{,**} rwk," allPolicies."nixdots-rclone".profile;
    assert hasStr "Cx -> fusermount3" allPolicies."nixdots-rclone".profile;
    assert hasStr "systemd/notify" allPolicies."nixdots-rclone".profile;
    assert hasStr "${pkgs.zathuraPkgs.zathura_core.bin}/bin/zathura" allPolicies."nixdots-zathura".profile;
    assert hasStr ".local/cache/zathura" allPolicies."nixdots-zathura".profile;
    assert hasStr "${pkgs.runtimeShell}" allPolicies."nixdots-zathura".profile;
    assert hasStr "emacs/server" allPolicies."nixdots-zathura".profile;
    assert hasStr "attach_disconnected.ipc" allPolicies."nixdots-ratbagd".profile;
    assert hasStr "network netlink raw," allPolicies."nixdots-ratbagd".profile;
    assert hasStr "dbus (bind) bus=system name=org.freedesktop.ratbag1," allPolicies."nixdots-ratbagd".profile;
    assert hasStr "attach_disconnected.ipc" allPolicies."nixdots-avahi-daemon".profile;
    assert hasStr "dbus (bind) bus=system name=org.freedesktop.Avahi," allPolicies."nixdots-avahi-daemon".profile;
    assert hasStr "attach_disconnected.ipc" allPolicies."nixdots-ipp-usb".profile;
    assert hasStr "attach_disconnected.ipc" allPolicies."nixdots-flatpak-repo".profile;
    assert hasStr "${pkgs.iproute2}/bin/** ixr," allPolicies."nixdots-flatpak-repo".profile;
    assert hasStr "/var/lib/ipp-usb/**" allPolicies."nixdots-ipp-usb".profile;
    assert !(hasStr "/var/ipp-usb/" allPolicies."nixdots-ipp-usb".profile);
    assert hasStr "${lib.getBin pkgs.jq}/bin/jq" allPolicies."nixdots-jq".profile;
    assert hasStr "${pkgs.imagemagick}/bin/magick" allPolicies."nixdots-imagemagick".profile;
    assert hasStr "${lib.getBin pkgs.ffmpeg}/{bin/ffmpeg,bin/ffprobe}" allPolicies."nixdots-ffmpeg".profile;
    assert allEnabledEval.config.systemd.services.chronyd.serviceConfig.AppArmorProfile == "nixdots-chronyd";
    assert hasStr "/run/systemd/notify w," allPolicies."nixdots-chronyd".profile;
    # 8. Negative invariant assertions reject every forbidden configuration.
    assert failedAssertionsOf unknownOverrideViolation != [];
    assert failedAssertionsOf complainViolation != [];
    assert failedAssertionsOf globHomePathViolation != [];
    assert failedAssertionsOf sensitiveOverlapViolation != [];
    assert failedAssertionsOf persistenceOverlapViolation != [];
    assert failedAssertionsOf missingExtraRationaleViolation != [];
    assert failedAssertionsOf missingSensitiveRationaleViolation != [];
    assert failedAssertionsOf missingDisconnectedRationaleViolation != [];
    assert failedAssertionsOf duplicateAttachmentViolation != [];
    assert failedAssertionsOf bareAttachDisconnectedViolation != [];
    assert failedAssertionsOf uxEscapeViolation != []; true;
in {
  inherit evalChecks fastParserCheck parserCheck;
}
