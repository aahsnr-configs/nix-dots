# Weekly NixOS flake update & rebuild timer (replaces nightly `system.autoUpgrade` when enabled).
# Plain-English summary:
# - Runs every Tuesday at 1:00 PM Asia/Dhaka via a persistent systemd timer (`/var/lib/systemd`
#   is preserved on `/persist`, so missed runs survive both suspend/sleep and full shutdown).
# - Runs `nix flake update` as the owning user (preserving `flake.lock` ownership and
#   `/run/agenix/nix-access-tokens`) and `nixos-rebuild switch` via `nix-daemon` at idle
#   CPU/IO priority so the desktop stays responsive.
# - Sends desktop notifications (start/catch-up, success, failure) directly to the user's
#   session, or queues them persistently under `/var/lib/systemd/nixos-weekly-update` until
#   login (watched by a user `.path` unit) when a missed run executes before graphical login.
{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.nixDots.weeklyUpdate;
  notifyDir = "/var/lib/systemd/nixos-weekly-update";
  pendingFile = "${notifyDir}/pending-notification";

  weeklyUpdateScript = pkgs.writeShellApplication {
    name = "nixos-weekly-update";
    runtimeInputs = [
      config.nix.package
      config.system.build.nixos-rebuild
      pkgs.coreutils
      pkgs.gnugrep
      pkgs.iproute2
      pkgs.libnotify
      pkgs.python3
      pkgs.systemd
      pkgs.util-linux
    ];
    text = ''
      set -euo pipefail

      target_user=${lib.escapeShellArg cfg.user}
      flake_path=${lib.escapeShellArg cfg.flakePath}
      host_name=${lib.escapeShellArg cfg.host}
      missed_policy=${lib.escapeShellArg cfg.missedPolicy}
      pending_file=${lib.escapeShellArg pendingFile}
      uid="$(id -u "$target_user")"
      user_home="$(getent passwd "$target_user" | cut -d: -f6)"
      bus_sock="/run/user/$uid/bus"

      notify_user() {
        local urgency="$1"
        local title="$2"
        local body="$3"

        if [ -S "$bus_sock" ] && runuser -u "$target_user" -- env \
          XDG_RUNTIME_DIR="/run/user/$uid" \
          DBUS_SESSION_BUS_ADDRESS="unix:path=$bus_sock" \
          busctl --user list --no-legend 2>/dev/null | grep -q '^org\.freedesktop\.Notifications[[:space:]]'; then
          rm -f "$pending_file"
          runuser -u "$target_user" -- env \
            XDG_RUNTIME_DIR="/run/user/$uid" \
            DBUS_SESSION_BUS_ADDRESS="unix:path=$bus_sock" \
            notify-send -a "NixOS Update" -i system-software-update -u "$urgency" "$title" "$body" || true
        else
          install -d -m 0755 -o "$target_user" -g users ${lib.escapeShellArg notifyDir}
          printf '%s\t%s\t%s\n' "$urgency" "$title" "$body" > "$pending_file"
          chown "$target_user":users "$pending_file"
          chmod 0644 "$pending_file"
        fi
      }

      # Detect catch-up runs (missed Tuesday 13:00 Asia/Dhaka while asleep or shut down).
      dow="$(TZ=Asia/Dhaka date +%u)"
      hm=$((10#$(TZ=Asia/Dhaka date +%H%M)))
      if [ "$dow" = "2" ] && [ "$hm" -ge 1300 ] && [ "$hm" -le 1305 ]; then
        notify_user normal \
          "NixOS Weekly Update" \
          "Starting scheduled Tuesday 1:00 PM update for $host_name (running at idle priority)..."
      elif [ "$missed_policy" = "notify" ]; then
        notify_user normal \
          "NixOS Weekly Update Missed" \
          "Tuesday's 1:00 PM update for $host_name was missed while asleep or powered off. Run: cd $flake_path && nix flake update && nixos-rebuild switch --sudo --flake $flake_path#$host_name"
        exit 0
      else
        notify_user normal \
          "NixOS Weekly Update (Catch-up)" \
          "Tuesday's 1:00 PM update was missed while asleep or powered off. Running nix flake update and nixos-rebuild switch for $host_name now at idle priority..."
      fi

      # Wait up to 60s for a default route after wake from sleep or fresh boot.
      net_ready=0
      for _ in $(seq 1 30); do
        if ip route show default 2>/dev/null | grep -q .; then
          net_ready=1
          break
        fi
        sleep 2
      done
      if [ "$net_ready" -ne 1 ]; then
        notify_user critical \
          "NixOS Weekly Update Failed" \
          "No network connection after waiting 60s. Run: cd $flake_path && nix flake update && nixos-rebuild switch --sudo --flake $flake_path#$host_name"
        exit 1
      fi

      repo_dir="$(readlink -f "$flake_path")"
      if [ ! -f "$repo_dir/flake.nix" ]; then
        notify_user critical \
          "NixOS Weekly Update Failed" \
          "Flake not found at $flake_path (resolved: $repo_dir)."
        exit 1
      fi

      # 0. Sync `inputs.hyprland.url` in flake.nix to the latest upstream stable release tag.
      # Fail-soft if GitHub API is temporarily unavailable/rate-limited so the weekly update still runs.
      if ! runuser -u "$target_user" -- env HOME="$user_home" \
        python3 ${../hyprland/update-release.py} --repo "$repo_dir" --no-lock-update; then
        echo "Warning: failed to check latest Hyprland release tag; keeping existing pin in flake.nix." >&2
      fi

      # 1. Update flake.lock as the repository owner so ownership and agenix GitHub tokens work cleanly.
      if ! runuser -u "$target_user" -- env HOME="$user_home" NIX_REMOTE=daemon \
        nix flake update --flake "$repo_dir"; then
        notify_user critical \
          "NixOS Weekly Update Failed" \
          "nix flake update failed for $repo_dir. Check: journalctl -u nixos-weekly-update.service"
        exit 1
      fi

      # 2. Rebuild and switch through nix-daemon (idle CPU/IO priority); `--no-write-lock-file`
      # ensures root never overwrites `flake.lock` ownership after Step 1 updated it as `target_user`.
      if ! NIX_REMOTE=daemon nixos-rebuild switch --flake "$repo_dir#$host_name" --no-write-lock-file; then
        notify_user critical \
          "NixOS Weekly Update Failed" \
          "nixos-rebuild switch failed for $host_name. Check: journalctl -u nixos-weekly-update.service"
        exit 1
      fi

      notify_user normal \
        "NixOS Weekly Update Complete" \
        "Updated flake.lock and switched $host_name cleanly."
    '';
  };

  pendingNotifyScript = pkgs.writeShellApplication {
    name = "nixos-weekly-update-notify";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.gnugrep
      pkgs.libnotify
      pkgs.systemd
    ];
    text = ''
      set -euo pipefail

      pending_file=${lib.escapeShellArg pendingFile}
      [ -r "$pending_file" ] || exit 0

      # Wait up to 20s for Noctalia's notification daemon to claim org.freedesktop.Notifications.
      for _ in $(seq 1 20); do
        if busctl --user list --no-legend 2>/dev/null | grep -q '^org\.freedesktop\.Notifications[[:space:]]'; then
          break
        fi
        sleep 1
      done

      IFS=$'\t' read -r urgency title body < "$pending_file" || exit 0
      notify-send -a "NixOS Update" -i system-software-update -u "''${urgency:-normal}" "$title" "$body"
      rm -f "$pending_file"
    '';
  };
in {
  options.nixDots.weeklyUpdate = {
    enable = lib.mkEnableOption "weekly Tuesday 1:00 PM Asia/Dhaka nix flake update + nixos-rebuild switch timer with missed-run notifications (replaces system.autoUpgrade)";

    calendar = lib.mkOption {
      type = lib.types.str;
      default = "Tue *-*-* 13:00:00 Asia/Dhaka";
      description = "systemd OnCalendar schedule for the weekly NixOS update.";
    };

    user = lib.mkOption {
      type = lib.types.str;
      default = "ahsan";
      description = "User owning the nix-dots checkout and receiving desktop notifications.";
    };

    flakePath = lib.mkOption {
      type = lib.types.str;
      default = "/home/ahsan/nix-dots";
      description = "Path (or symlink) to the local nix-dots flake checkout.";
    };

    host = lib.mkOption {
      type = lib.types.str;
      default = config.networking.hostName;
      defaultText = lib.literalExpression "config.networking.hostName";
      description = "Flake nixosConfigurations host attribute to rebuild.";
    };

    missedPolicy = lib.mkOption {
      type = lib.types.enum ["run" "notify"];
      default = "run";
      description = "Action when waking or booting after a missed Tuesday 1:00 PM window: auto-run catch-up with notification (`run`) or send a reminder notification only (`notify`).";
    };
  };

  config = lib.mkIf cfg.enable {
    # Replace nightly GitHub autoUpgrade when the weekly local flake updater is enabled.
    system.autoUpgrade.enable = lib.mkForce false;

    systemd = {
      tmpfiles.rules = [
        "d ${notifyDir} 0755 ${cfg.user} users -"
      ];

      services.nixos-weekly-update = {
        description = "Weekly NixOS flake update and rebuild (${cfg.host})";
        after = [
          "network-online.target"
          "systemd-resolved.service"
          "nix-daemon.socket"
        ];
        wants = ["network-online.target"];
        serviceConfig = {
          Type = "oneshot";
          ExecStart = lib.getExe weeklyUpdateScript;
          Nice = 19;
          CPUSchedulingPolicy = "idle";
          IOSchedulingClass = "idle";
        };
      };

      timers.nixos-weekly-update = {
        description = "Weekly NixOS flake update timer (${cfg.calendar})";
        wantedBy = ["timers.target"];
        timerConfig = {
          OnCalendar = cfg.calendar;
          AccuracySec = "1m";
          Persistent = true;
          Unit = "nixos-weekly-update.service";
        };
      };

      # Deliver any notification queued while the system booted after a missed run before login.
      user = {
        services.nixos-weekly-update-notify = {
          description = "Deliver pending NixOS weekly update desktop notification on login";
          after = [
            "graphical-session.target"
            "noctalia.service"
          ];
          wantedBy = ["graphical-session.target"];
          unitConfig.ConditionPathExists = pendingFile;
          serviceConfig = {
            Type = "oneshot";
            ExecStart = lib.getExe pendingNotifyScript;
          };
        };

        paths.nixos-weekly-update-notify = {
          description = "Watch for pending NixOS weekly update desktop notifications";
          wantedBy = ["graphical-session.target"];
          pathConfig = {
            PathExists = pendingFile;
            Unit = "nixos-weekly-update-notify.service";
          };
        };
      };
    };
  };
}
