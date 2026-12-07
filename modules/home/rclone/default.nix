# Rclone + Google Drive FUSE mount via Home Manager.
# Auth tokens stay writable in ~/.config/rclone/rclone.conf (created once via `rclone config`)
# so Google Drive OAuth2 token refresh works without exposing secrets to git or /nix/store.
{
  config,
  lib,
  pkgs,
  ...
}: let
  mountPoint = "%h/GoogleDrive";
  remoteName = "gdrive";
in {
  programs.rclone.enable = true;

  systemd.user.services.rclone-gdrive = {
    Unit = {
      Description = "Rclone FUSE mount for Google Drive (${remoteName}:)";
      # Note: user systemd instances do not have system `network-online.target`;
      # disable start-limit lockouts so offline laptop boots recover once Wi-Fi connects.
      StartLimitIntervalSec = 0;
      # Avoid crash-looping before the user runs `rclone config` for the first time.
      ConditionPathExists = "%h/.config/rclone/rclone.conf";
    };

    Service = {
      Type = "notify";
      # Ensure NixOS's setuid /run/wrappers/bin/fusermount3 is found first and cache stays
      # under ~/.local/cache/rclone even when user linger starts before graphical login.
      Environment = [
        "PATH=/run/wrappers/bin:/run/current-system/sw/bin"
        "XDG_CACHE_HOME=%h/.local/cache"
      ];
      SuccessExitStatus = "143";
      ExecStartPre = "${pkgs.coreutils}/bin/mkdir -p ${mountPoint}";
      ExecStart = lib.concatStringsSep " " [
        "${lib.getExe config.programs.rclone.package} mount"
        "--vfs-cache-mode full"
        "--vfs-cache-max-age 24h"
        "--vfs-cache-max-size 10G"
        "--vfs-read-chunk-size 64M"
        "--vfs-read-chunk-size-limit 1G"
        "--dir-cache-time 72h"
        "--poll-interval 15s"
        "--buffer-size 64M"
        "--drive-chunk-size 64M"
        "--cache-dir %h/.local/cache/rclone"
        "${remoteName}:"
        mountPoint
      ];
      ExecStop = "/run/wrappers/bin/fusermount3 -uz ${mountPoint}";
      Restart = "on-failure";
      RestartSec = "30s";
      RestartSteps = 5;
      RestartMaxDelaySec = "5m";
    };

    Install.WantedBy = ["default.target"];
  };
}
