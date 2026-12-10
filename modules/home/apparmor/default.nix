# Home Manager selective enforce-only AppArmor declarations, `aa-run` helper,
# optional `aa-exec` wrappers, and opt-in presets for non-NixPak user apps.
# Bridged into NixOS `security.apparmor.policies` by modules/system/security/apparmor.
{
  config,
  lib,
  pkgs,
  osConfig ? null,
  ...
}: let
  cfg = config.nixDots.apparmor;
  aaLib = import ../../system/security/apparmor/lib.nix {inherit lib;};

  inherit (lib) mkOption types;

  aaRun = pkgs.writeShellApplication {
    name = "aa-run";
    runtimeInputs = [
      pkgs.apparmor-bin-utils
      pkgs.coreutils
    ];
    text = ''
      set -euo pipefail

      usage() {
        cat <<'EOF'
      Usage: aa-run <PROFILE> -- <COMMAND> [ARGS...]
             aa-run <PROFILE> <COMMAND> [ARGS...]

      Run a command directly under a named enforce-mode AppArmor profile (fail-closed).
      Automatically prefixes `nixdots-` if omitted (e.g. `ai-agent-restricted`).

      Examples:
        aa-run ai-agent-restricted -- gemini
        aa-run bwrap-offline-parser -- pdftotext untrusted.pdf -
      EOF
      }

      if [ "$#" -ge 1 ] && { [ "$1" = "-h" ] || [ "$1" = "--help" ]; }; then
        usage
        exit 0
      fi

      if [ "$#" -lt 2 ]; then
        usage >&2
        exit 2
      fi

      profile="$1"
      shift
      if [ "''${1:-}" = "--" ]; then
        shift
      fi

      if [ "$#" -eq 0 ]; then
        usage >&2
        exit 2
      fi

      if [[ "$profile" == *unconfined* ]] || [[ ! "$profile" =~ ^[A-Za-z0-9][A-Za-z0-9._-]*$ ]]; then
        echo "aa-run: refusing invalid or unconfined profile name: '$profile'." >&2
        exit 2
      fi

      case "$profile" in
        nixdots-*)
          ;;
        *)
          profile="nixdots-$profile"
          ;;
      esac

      if [ ! -r /sys/module/apparmor/parameters/enabled ] || [ "$(cat /sys/module/apparmor/parameters/enabled)" != "Y" ]; then
        echo "aa-run: AppArmor is not active in the kernel; refusing to run $profile unconfined (failing closed)." >&2
        exit 1
      fi

      exec aa-exec -p "$profile" -- "$@"
    '';
  };

  wrappedApps =
    lib.mapAttrsToList (
      name: app: let
        attachPkg =
          if app.attachmentPackage != null
          then app.attachmentPackage
          else app.package;
        cmdName = builtins.baseNameOf app.executable;
      in
        pkgs.writeShellApplication {
          name = cmdName;
          runtimeInputs = [aaRun];
          text = ''
            exec aa-run "nixdots-${name}" -- "${attachPkg}/${app.executable}" "$@"
          '';
        }
    ) (
      lib.filterAttrs (
        _: app:
          app.enable
          && app.attachMode == "aa-exec"
          && app.wrapCommand
          && (app.attachmentPackage != null || app.package != null)
          && app.executable != ""
      )
      cfg.applications
    );

  fusermount3Closure = pkgs.apparmorRulesFromClosure {
    name = "nixdots-rclone-fusermount3";
    baseRules = aaLib.closureReadRules;
  } [pkgs.fuse3];

  emacsPkg = config.programs.emacs.package or null;
  emacsFinalPkg = config.programs.emacs.finalPackage or null;
  fuseConfSource =
    if osConfig != null && lib.hasAttrByPath ["environment" "etc" "fuse.conf" "source"] osConfig
    then lib.removeSuffix "/" (toString osConfig.environment.etc."fuse.conf".source)
    else "";
in {
  options.nixDots.apparmor = {
    applications = mkOption {
      type = types.attrsOf aaLib.applicationSubmodule;
      default = {};
      description = "Home Manager enforce-only AppArmor profiles bridged into NixOS security.apparmor.policies.";
    };

    sessionReadPackages = mkOption {
      type = types.listOf types.package;
      default = [];
      description = "Extra theme/font/portal packages whose closures are granted read/mmap access to desktop-capable AppArmor profiles.";
    };
  };

  config = {
    home.packages = [aaRun] ++ wrappedApps;

    # Opt-in presets for non-NixPak Home Manager apps (flip enable = true to enforce).
    nixDots.apparmor.applications = {
      rclone = {
        enable = lib.mkDefault false;
        attachMode = "path";
        package = config.programs.rclone.package;
        # Attach to real Go ELF (bin/rclone is a makeWrapper bash script).
        executable = "bin/.rclone-wrapped";
        closurePackages = [pkgs.fuse3];
        capabilities = [
          "network"
          "fuse"
          "terminal"
          "runtime-introspection"
        ];
        sensitiveAccess = ["rclone-auth"];
        elevatedAccessRationale = "rclone requires read/write access to ~/.config/rclone/rclone.conf to refresh Google Drive OAuth2 tokens.";
        homePaths = [
          "GoogleDrive"
          ".cache/rclone"
          ".local/cache/rclone"
        ];
        extraRules = ''
          include <abstractions/golang>

          # systemd user service Type=notify readiness socket (rclone-gdrive.service).
          owner @{run}/user/[0-9]*/systemd/notify rw,

          # Isolate setuid fusermount3 into a dedicated child profile so rclone itself
          # never holds capability sys_admin or mount permissions.
          /run/wrappers/bin/fusermount3 Cx -> fusermount3,

          profile fusermount3 flags=(mediate_deleted) {
            include <abstractions/base>
            include "${fusermount3Closure}"

            capability sys_admin,
            capability dac_read_search,

            /run/wrappers/bin/fusermount3 mr,
            ${pkgs.fuse3}/bin/fusermount3 ixr,
            /dev/fuse rw,
            /etc/fuse.conf r,
            ${lib.optionalString (fuseConfSource != "") "${fuseConfSource} r,\n"}            /etc/mtab r,
            @{PROC}/@{pid}/mounts r,
            owner @{HOME}/GoogleDrive/ r,
            mount fstype=fuse.rclone -> @{HOME}/GoogleDrive/,
            umount @{HOME}/GoogleDrive/,
          }
        '';
        extraRulesRationale = "Adds abstractions/golang, rclone-gdrive.service sd_notify socket access, and a least-privilege Cx child profile for setuid /run/wrappers/bin/fusermount3.";
      };

      zathura = {
        enable = lib.mkDefault false;
        attachMode = "path";
        package = config.programs.zathura.package;
        # Attach to real ELF binary (pkgs.zathura/bin/zathura is a makeWrapper script).
        attachmentPackage = pkgs.zathuraPkgs.zathura_core.bin;
        executable = "bin/zathura";
        closurePackages =
          [pkgs.file]
          ++ lib.optional (emacsFinalPkg != null) emacsFinalPkg
          ++ lib.optional (emacsPkg != null) emacsPkg;
        executionPackages = [pkgs.file];
        capabilities = [
          "desktop"
          "wayland"
          "gpu"
          "fonts"
          "portal"
          "session-bus"
          "user-files-read"
        ];
        homePaths = [
          ".config/zathura"
          ".local/share/zathura"
          ".cache/zathura"
          ".local/cache/zathura"
        ];
        extraRules = ''
          # SyncTeX inverse search -> emacsclient socket (wrapper runs via runtimeShell).
          owner @{run}/user/[0-9]*/emacs/server rw,
          ${pkgs.runtimeShell} ixr,
          ${lib.optionalString (emacsFinalPkg != null) ''
            ${emacsFinalPkg}/bin/{emacsclient,.emacsclient-wrapped} ixr,
          ''}
          ${lib.optionalString (emacsPkg != null) ''
            ${emacsPkg}/bin/emacsclient ixr,
          ''}
        '';
        extraRulesRationale = "Allows SyncTeX inverse search from zathura to Emacs server socket via emacsclient without granting network or secret access.";
      };
    };
  };
}
