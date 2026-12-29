# Built-in enforce-only AppArmor service presets for nix-dots.
# Default enabled: deterministic single-binary services verified against locked nixpkgs.
# Opt-in presets (enable = lib.mkDefault false): toggle with one line per host.
{
  config,
  lib,
  pkgs,
  ...
}: {
  nixDots.apparmor.services = {
    # Default enabled: single C binary running as User=clamav with PrivateTmp/PrivateDevices.
    clamav-freshclam = {
      enable = lib.mkDefault config.services.clamav.updater.enable;
      unit = "clamav-freshclam";
      packageRoots = [config.services.clamav.package];
      etcReadPaths = ["clamav/freshclam.conf"];
      capabilities = [
        "network"
        "runtime-introspection"
        "tmp"
      ];
      readWritePaths = [
        "/var/lib/clamav/"
        "/var/lib/clamav/**"
        "/run/clamav/"
        "/run/clamav/**"
      ];
      disconnectedMode = "ipc";
      disconnectedModeRationale = "clamav-freshclam uses systemd PrivateTmp=yes and PrivateDevices=yes; attach_disconnected.ipc covers journald/IPC sockets without arbitrary path aliasing.";
    };

    # Opt-in: runs as root with zero upstream systemd hardening (highest-value opt-in daemon).
    ratbagd = {
      enable = lib.mkDefault false;
      unit = "ratbagd";
      packageRoots = [pkgs.libratbag];
      capabilities = [
        "system-bus"
        "runtime-introspection"
      ];
      systemBusPeers = ["org.freedesktop.ratbag1"];
      readOnlyPaths = [
        "/run/udev/data/{+hid:*,+usb:*,+input:*,c*}"
        "/sys/bus/{hid,usb}/devices/{,**}"
        "/sys/class/{hidraw,input}/{,**}"
        "/sys/devices/{,**}"
      ];
      readWritePaths = [
        "/dev/hidraw[0-9]*"
      ];
      disconnectedMode = "ipc";
      disconnectedModeRationale = "ratbagd communicates over D-Bus/journald IPC sockets; attach_disconnected.ipc prevents spurious denials on inherited sockets without host path aliasing.";
      extraRules = ''
        network netlink raw,
        network netlink dgram,
        dbus (bind) bus=system name=org.freedesktop.ratbag1,
      '';
      extraRulesRationale = "ratbagd enumerates HID/USB devices over netlink (libudev) and owns the org.freedesktop.ratbag1 system D-Bus name.";
    };

    # Opt-in: already heavily systemd-hardened in nixpkgs; adds MAC defense-in-depth.
    avahi-daemon = {
      enable = lib.mkDefault false;
      unit = "avahi-daemon";
      packageRoots = [
        pkgs.avahi
        pkgs.coreutils
      ];
      capabilities = [
        "network"
        "system-bus"
        "unix"
        "runtime-introspection"
      ];
      systemBusPeers = ["org.freedesktop.Avahi"];
      readOnlyPaths = [
        "/etc/avahi/{,**}"
      ];
      extraStoreReadPaths = [
        "/nix/store/*-avahi-daemon.conf"
      ];
      readWritePaths = [
        "/run/avahi-daemon/"
        "/run/avahi-daemon/**"
      ];
      disconnectedMode = "ipc";
      disconnectedModeRationale = "avahi-daemon runs inside a hardened systemd mount namespace (ProtectSystem/PrivateTmp); attach_disconnected.ipc covers D-Bus/journald IPC sockets safely.";
      extraRules = ''
        capability setuid,
        capability setgid,
        capability sys_chroot,
        dbus (bind) bus=system name=org.freedesktop.Avahi,
        ${pkgs.avahi}/sbin/avahi-daemon mr,
      '';
      extraRulesRationale = "Matches upstream avahi-daemon.nix CapabilityBoundingSet (CAP_SETUID, CAP_SETGID, CAP_SYS_CHROOT), binds org.freedesktop.Avahi on system D-Bus, and allows sbin/avahi-daemon entrypoint.";
    };

    # Opt-in: already heavily systemd-hardened in nixpkgs (ProtectSystem=strict, PrivateUsers=true).
    ipp-usb = {
      enable = lib.mkDefault false;
      unit = "ipp-usb";
      packageRoots = [pkgs.ipp-usb];
      capabilities = [
        "usb"
        "network"
        "tmp"
        "runtime-introspection"
      ];
      readOnlyPaths = [
        "/etc/ipp-usb/{,**}"
      ];
      readWritePaths = [
        "/var/lib/ipp-usb/"
        "/var/lib/ipp-usb/**"
        "/var/log/ipp-usb/"
        "/var/log/ipp-usb/**"
      ];
      disconnectedMode = "ipc";
      disconnectedModeRationale = "ipp-usb runs with ProtectSystem=strict and PrivateUsers=true; attach_disconnected.ipc covers journald/IPC sockets cleanly without arbitrary path aliasing.";
      extraRules = ''
        include <abstractions/golang>
      '';
      extraRulesRationale = "ipp-usb is a Go daemon reading cgroup CPU limits via abstractions/golang.";
    };

    # Opt-in: custom unit running flatpak remote-add (ostree/gpgme/polkit path triggers on fresh install).
    flatpak-repo = {
      enable = lib.mkDefault false;
      unit = "flatpak-repo";
      packageRoots = [
        pkgs.flatpak
        pkgs.gnugrep
        pkgs.iproute2
        pkgs.bash
        pkgs.coreutils
        pkgs.gnupg
      ];
      executionPackages = [
        pkgs.flatpak
        pkgs.gnugrep
        pkgs.iproute2
        pkgs.bash
        pkgs.coreutils
        pkgs.gnupg
      ];
      capabilities = [
        "network"
        "system-bus"
        "tmp"
        "runtime-introspection"
      ];
      systemBusPeers = [
        "org.freedesktop.Flatpak.SystemHelper"
        "org.freedesktop.PolicyKit1"
      ];
      readOnlyPaths = [
        "/etc/flatpak/{,**}"
      ];
      readWritePaths = [
        "/var/lib/flatpak/"
        "/var/lib/flatpak/**"
      ];
      disconnectedMode = "ipc";
      disconnectedModeRationale = "flatpak-repo talks to polkit/flatpak system D-Bus helpers and journald; attach_disconnected.ipc prevents disconnected IPC socket denials.";
      extraRules = ''
        /nix/store/*-unit-script-flatpak-repo-start/bin/flatpak-repo-start ixr,
      '';
      extraRulesRationale = "NixOS generates a separate unit-script derivation for systemd.services.flatpak-repo.script; attached via AppArmorProfile= rather than path glob.";
    };

    # Opt-in: NTS-authenticated chronyd daemon (already heavily systemd-sandboxed in chrony.nix).
    chronyd = {
      enable = lib.mkDefault false;
      unit = "chronyd";
      packageRoots = [config.services.chrony.package];
      capabilities = [
        "network"
        "unix"
        "tmp"
        "runtime-introspection"
      ];
      extraStoreReadPaths = [
        "/nix/store/*-chrony.conf"
      ];
      readWritePaths = [
        "/var/lib/chrony/"
        "/var/lib/chrony/**"
        "/run/chrony/"
        "/run/chrony/**"
        "/dev/rtc*"
        "/dev/ptp*"
        "/dev/pps*"
      ];
      disconnectedMode = "ipc";
      disconnectedModeRationale = "chronyd.service uses systemd PrivateTmp=true and PrivateMounts=true; attach_disconnected.ipc covers sd_notify/IPC sockets without arbitrary path aliasing.";
      extraRules = ''
        capability chown,
        capability dac_override,
        capability net_bind_service,
        capability setgid,
        capability setuid,
        capability sys_resource,
        capability sys_time,
        /run/systemd/notify w,
      '';
      extraRulesRationale = "Matches upstream chrony.nix CapabilityBoundingSet and Type=notify sd_notify readiness socket.";
    };
  };
}
