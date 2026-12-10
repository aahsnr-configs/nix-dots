# Comprehensive, desktop-safe Linux Audit (auditd 4.2.1) subsystem for nix-dots.
# Plain-English summary:
# - Records security-relevant events (root commands, credential/SSH/Nix/PAM edits, kernel modules,
#   ptrace, bpf, privileged mounts, and AppArmor denials) into `/var/log/audit/audit.log`.
# - Caps disk usage at 8 x 32 MiB (~256 MiB) and switches to `SUSPEND` (never panics/halts your PC)
#   if disk space ever runs critically low.
# - Run `sudo nixdots-audit-report today` to see a clean daily security summary.
{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.nixDots.audit;
  inherit (lib) mkEnableOption mkIf mkMerge mkOption types;

  hasSecrets = lib.attrByPath ["nixDots" "secrets" "enable"] false config;
  usePersistHostKey = lib.attrByPath ["nixDots" "secrets" "usePersistHostKey"] false config;
  hasRecoverySpec = lib.attrByPath ["nixDots" "apparmor" "recoverySpecialisation"] false config;

  hostSshDir =
    if usePersistHostKey
    then "/persist/etc/ssh"
    else "/etc/ssh";

  hostSshPrivateKeys = [
    "${hostSshDir}/ssh_host_ed25519_key"
    "${hostSshDir}/ssh_host_rsa_key"
    "${hostSshDir}/ssh_host_mldsa44_ed25519_key"
  ];

  watchFile = key: perm: path: "-a always,exit -F path=${path} -F perm=${perm} -k ${key}";
  watchDir = key: perm: path: "-a always,exit -F dir=${path} -F perm=${perm} -k ${key}";
  perArch = body: [
    "-a always,exit -F arch=b64 ${body}"
    "-a always,exit -F arch=b32 ${body}"
  ];

  # Files guaranteed present at sysinit.target on Boot #1 (note: NixOS update-users-groups
  # does not create /etc/gshadow, so it is deliberately omitted to prevent auditctl -R ENOENT).
  identityFiles = [
    "/etc/passwd"
    "/etc/shadow"
    "/etc/group"
    "/etc/sudoers"
  ];

  # Phase-2 secret paths guarded by nixDots.secrets.enable (created before sysinit.target by agenix).
  credentialFiles =
    lib.optionals hasSecrets hostSshPrivateKeys
    ++ cfg.extraCredentialFiles;

  credentialDirs =
    lib.optionals hasSecrets [
      "/run/agenix"
      "/run/agenix.d"
    ]
    ++ cfg.extraCredentialDirs;

  allWatchedPaths =
    identityFiles
    ++ credentialFiles
    ++ credentialDirs
    ++ [
      "/home/ahsan/.ssh"
      "/etc/ssh"
      "/etc/pam.d"
      "/etc/nix"
      "/nix/var/nix/profiles/system"
      "/etc/audit"
      "/var/log/audit"
    ]
    ++ lib.optionals usePersistHostKey ["/persist/etc/ssh"]
    ++ lib.optionals config.security.apparmor.enable ["/etc/apparmor.d"];

  hasWhitespace = path: builtins.match ".*[[:space:]].*" path != null;

  # First matching exit rule wins its key: keep specific credential/policy watches first.
  auditRules =
    map (watchFile "credential-access" "rwa") credentialFiles
    # Watch credential directories for modifications only (wa) so normal secret reads don't flood logs.
    ++ map (watchDir "credential-access" "wa") credentialDirs
    ++ [
      # Guaranteed created early by modules/system/secrets tmpfiles after local-fs.target.
      (watchDir "credential-access" "wa" "/home/ahsan/.ssh")
    ]
    ++ lib.optionals config.security.apparmor.enable [
      (watchDir "apparmor-policy" "wa" "/etc/apparmor.d")
    ]
    ++ [
      (watchDir "ssh-config" "wa" "/etc/ssh")
    ]
    ++ lib.optionals usePersistHostKey [
      (watchDir "ssh-config" "wa" "/persist/etc/ssh")
    ]
    ++ map (watchFile "identity" "wa") identityFiles
    ++ [
      (watchDir "identity" "wa" "/etc/pam.d")
      (watchDir "nix-trust" "wa" "/etc/nix")
      (watchFile "nix-trust" "wa" "/nix/var/nix/profiles/system")
      (watchDir "audit-config" "wa" "/etc/audit")
      (watchDir "audit-config" "wa" "/var/log/audit")
    ]
    # Place daemon exit-list filter AFTER critical file/dir watches so audit context stays
    # allocated for daemons (unlike `-a never,task`, which blinds all file watches too).
    ++ lib.optionals cfg.excludeSystemServices [
      "-a never,exit -F auid=unset"
    ]
    # Kernel module load/unload (b64 + b32) and kexec attempts (`kexec_file_load` is x86_64-only).
    ++ perArch "-S init_module,finit_module,delete_module -k kernel-module"
    ++ [
      "-a always,exit -F arch=b64 -S kexec_load,kexec_file_load -k kernel-module"
      "-a always,exit -F arch=b32 -S kexec_load -k kernel-module"
    ]
    # Privileged execution initiated from real user sessions (sudo, su, pkexec, setuid).
    ++ perArch "-S execve,execveat -F euid=0 -F auid>=1000 -F auid!=unset -k root-session"
    # High-signal privilege/tampering syscalls from user sessions.
    ++ perArch "-S ptrace -F auid>=1000 -F auid!=unset -k process-inject"
    ++ perArch "-S bpf -F auid>=1000 -F auid!=unset -k bpf-load"
    # Audit only privileged (euid=0) mounts (legacy + Linux 5.2+ mount API) so unprivileged namespaces stay quiet.
    ++ perArch "-S mount,umount2,fsmount,move_mount,open_tree,fsopen,fsconfig,mount_setattr -F euid=0 -F auid>=1000 -F auid!=unset -k mount-ops"
    ++ perArch "-S adjtimex,settimeofday,clock_settime,clock_adjtime -F auid>=1000 -F auid!=unset -k time-change"
    # Opt-in access-denial auditing (off by default to keep desktop logs quiet).
    ++ lib.optionals cfg.logAccessDenials (
      perArch "-S open,openat,openat2,creat,truncate,ftruncate -F exit=-EACCES -F auid>=1000 -F auid!=unset -k access-denied"
      ++ perArch "-S open,openat,openat2,creat,truncate,ftruncate -F exit=-EPERM -F auid>=1000 -F auid!=unset -k access-denied"
    );

  auditReportTool = pkgs.writeShellApplication {
    name = "nixdots-audit-report";
    runtimeInputs = [
      config.security.audit.package
      pkgs.coreutils
      pkgs.gawk
      pkgs.gnugrep
      pkgs.systemd
    ];
    text = ''
      set -euo pipefail

      if [ "''${1:-}" = "-h" ] || [ "''${1:-}" = "--help" ]; then
        cat <<'EOF'
      Usage: sudo nixdots-audit-report [TIMEFRAME]

      Summarize Linux Audit (auditd) health, AppArmor AVC denials, tampered-path alerts,
      root-session commands, and authentication activity.

      TIMEFRAME defaults to `today` (accepts any `ausearch -ts` value: recent, today,
      yesterday, this-week, boot, or HH:MM:SS).
      EOF
        exit 0
      fi

      if [ "$(id -u)" -ne 0 ]; then
        echo "nixdots-audit-report: run as root (sudo nixdots-audit-report [today|recent|this-week])." >&2
        exit 1
      fi

      since="''${1:-today}"

      echo "=== Audit Service & Kernel Status ==="
      printf "auditd.service:            %s\n" "$(systemctl is-active auditd.service 2>/dev/null || true)"
      printf "audit-rules-nixos.service: %s\n" "$(systemctl is-active audit-rules-nixos.service 2>/dev/null || true)"
      status_out="$(auditctl -s 2>/dev/null || true)"
      printf '%s\n' "$status_out" | grep -E '^(enabled|failure|pid|rate_limit|backlog_limit|lost|backlog) ' || printf '%s\n' "$status_out"
      rule_count="$(auditctl -l 2>/dev/null | grep -cv '^No rules$' || true)"
      printf "loaded_rules: %s\n" "$rule_count"

      echo
      echo "=== AppArmor AVC Denials (since: $since) ==="
      avc_out="$(ausearch -m AVC -ts "$since" --raw 2>/dev/null | grep 'apparmor="DENIED"' || true)"
      if [ -n "$avc_out" ]; then
        printf '%s\n' "$avc_out" \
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
        echo "No AppArmor AVC denials recorded since $since."
      fi

      echo
      echo "=== High-Signal Security Key Counts (since: $since) ==="
      for key in credential-access apparmor-policy ssh-config identity nix-trust audit-config kernel-module process-inject bpf-load mount-ops time-change access-denied; do
        hits="$(ausearch -k "$key" -ts "$since" --raw 2>/dev/null | grep -c '^type=SYSCALL' || true)"
        if [ "$hits" -gt 0 ]; then
          printf "  %-18s %s syscall event(s)\n" "$key:" "$hits"
        fi
      done | grep . || echo "No security key alerts recorded since $since."

      echo
      echo "=== Recent Root-Session Commands (since: $since, max 20) ==="
      root_cmds="$(ausearch -k root-session -ts "$since" -i 2>/dev/null | grep -E '^type=(EXECVE|PROCTITLE|SYSCALL)' | tail -n 40 || true)"
      if [ -n "$root_cmds" ]; then
        printf '%s\n' "$root_cmds"
      else
        echo "No root-session executions recorded since $since."
      fi

      echo
      echo "=== Authentication & Login Summary (since: $since) ==="
      aureport --auth --summary -ts "$since" 2>/dev/null | tail -n 15 || true
    '';
  };
in {
  options.nixDots.audit = {
    enable =
      mkEnableOption "nix-dots comprehensive desktop-safe Linux Audit (auditd) configuration"
      // {
        default = true;
      };

    immutable = mkEnableOption "lock audit rules with -e 2 until reboot (enable only after verifying rules on live hardware)";

    excludeSystemServices = mkEnableOption "append -a never,exit -F auid=unset after critical file watches to skip generic syscall auditing for background daemons without a login UID";

    logAccessDenials = mkEnableOption "audit user-session EACCES/EPERM open/create/truncate denials (off by default to keep desktop logs quiet)";

    backlogLimit = mkOption {
      type = types.ints.positive;
      default = 8192;
      description = "Kernel audit backlog limit (passed to both audit_backlog_limit= and auditctl -b).";
    };

    extraCredentialFiles = mkOption {
      type = types.listOf types.str;
      default = [];
      description = "Additional existing file paths to watch with perm=rwa under key=credential-access.";
    };

    extraCredentialDirs = mkOption {
      type = types.listOf types.str;
      default = [];
      description = "Additional existing directory paths to watch with perm=wa under key=credential-access.";
    };
  };

  config = mkMerge [
    (mkIf cfg.enable {
      security.audit = {
        enable =
          if cfg.immutable
          then "lock"
          else true;
        failureMode = "printk";
        inherit (cfg) backlogLimit;
        rateLimit = 0;
        rules = auditRules;
      };

      security.auditd = {
        enable = true;
        settings = {
          log_file = "/var/log/audit/audit.log";
          log_format = "ENRICHED";
          log_group = "root";
          write_logs = true;
          flush = "INCREMENTAL_ASYNC";
          freq = 50;
          max_log_file = 32;
          num_logs = 8;
          max_log_file_action = "ROTATE";
          space_left = "10%";
          space_left_action = "SYSLOG";
          admin_space_left = "5%";
          admin_space_left_action = "SUSPEND";
          disk_full_action = "SUSPEND";
          disk_error_action = "SUSPEND";
          name_format = "HOSTNAME";
        };
      };

      # Ensure /var/log/audit exists before sysinit.target (when audit-rules-nixos runs,
      # ahead of auditd.service's LogsDirectory=audit creation at multi-user.target).
      systemd.tmpfiles.rules = [
        "d /var/log/audit 0700 root root -"
      ];

      # Guarantee /var/log, /home, /etc/ssh, and tmpfiles dirs exist before `auditctl -R` runs.
      systemd.services.audit-rules-nixos = {
        after = [
          "local-fs.target"
          "systemd-tmpfiles-setup.service"
        ];
        unitConfig.RequiresMountsFor =
          [
            "/home"
            "/var/log"
          ]
          ++ lib.optional usePersistHostKey "/persist";
      };

      environment.systemPackages = [auditReportTool];

      assertions = [
        {
          assertion = !(lib.any hasWhitespace allWatchedPaths);
          message = "nixDots.audit: watched paths must not contain whitespace (breaks auditctl -R tokenization).";
        }
        {
          assertion = lib.all (p: lib.hasPrefix "/" p) allWatchedPaths;
          message = "nixDots.audit: every watched path must be an absolute path starting with '/'.";
        }
      ];
    })

    # Keep the boot-time recovery specialisation clean if auditd or AppArmor ever misbehaves.
    (mkIf (cfg.enable && !config.isSpecialisation && hasRecoverySpec) {
      specialisation.no-apparmor.configuration = {
        nixDots.audit.enable = lib.mkForce false;
        security.audit.enable = lib.mkForce false;
        security.auditd.enable = lib.mkForce false;
        boot.kernelParams = lib.mkAfter ["audit=0"];
      };
    })
  ];
}
