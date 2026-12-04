# Targeted systemd service sandboxing for daemons with weak or absent upstream
# sandboxing in nixpkgs (complements existing `cups` hardening in printing/default.nix
# and AppArmor MAC profiles in security/apparmor/).
{
  config,
  lib,
  ...
}: {
  systemd.services = lib.mkMerge [
    # ratbagd (gaming mouse daemon for Piper) runs as root with no upstream sandboxing.
    (lib.mkIf config.services.ratbagd.enable {
      ratbagd.serviceConfig = {
        ProtectSystem = "strict";
        ProtectHome = true;
        PrivateTmp = true;
        ProtectKernelTunables = true;
        ProtectKernelModules = true;
        ProtectKernelLogs = true;
        ProtectControlGroups = true;
        RestrictNamespaces = true;
        RestrictAddressFamilies = [
          "AF_UNIX"
          "AF_NETLINK"
        ];
        LockPersonality = true;
        MemoryDenyWriteExecute = true;
        RestrictRealtime = true;
        SystemCallArchitectures = "native";
      };
    })

    # Custom Flathub remote bootstrap unit in modules/system/misc/default.nix.
    (lib.mkIf config.services.flatpak.enable {
      flatpak-repo.serviceConfig = {
        ProtectHome = true;
        PrivateTmp = true;
        ProtectKernelTunables = true;
        ProtectKernelModules = true;
        ProtectKernelLogs = true;
        ProtectControlGroups = true;
        RestrictRealtime = true;
        LockPersonality = true;
        SystemCallArchitectures = "native";
      };
    })

    # CPU-jitter entropy daemon: only needs /dev/random ioctls + LimitMEMLOCK.
    (lib.mkIf config.services.jitterentropy-rngd.enable {
      jitterentropy.serviceConfig = {
        ProtectSystem = "strict";
        ProtectHome = true;
        PrivateTmp = true;
        ProtectKernelModules = true;
        ProtectKernelLogs = true;
        ProtectControlGroups = true;
        RestrictAddressFamilies = ["AF_UNIX"];
        RestrictNamespaces = true;
        LockPersonality = true;
        MemoryDenyWriteExecute = true;
        RestrictRealtime = true;
        SystemCallArchitectures = "native";
      };
    })
  ];
}
