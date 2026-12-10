# Single-disk USB-C/NVMe rehearsal Disko layout derived from `hosts/aevora/disko.nix`.
# Preserves aevora's exact ephemeral tmpfs `/`, 2 GiB 0077 ESP, LUKS2 argon2id/aes-xts-plain64,
# dedicated LVM `vg0-usb` (swap + Btrfs root), and all 7 subvolumes while targeting strictly one
# external USB disk without colliding with internal `aevora` partition labels, LUKS mapper, or `vg0`.
{
  lib,
  usbDevice,
  ...
}: let
  btrfsMountOptions = [
    "compress=zstd:3"
    "noatime"
    "discard=async"
    "space_cache=v2"
  ];

  luksFormatArgs = [
    "--type"
    "luks2"
    "--cipher"
    "aes-xts-plain64"
    "--hash"
    "sha512"
    "--key-size"
    "512"
    "--pbkdf"
    "argon2id"
    "--use-random"
  ];

  luksSettings = {
    allowDiscards = true;
    bypassWorkqueues = true;
  };
in {
  assertions = [
    {
      assertion =
        lib.hasPrefix "/dev/disk/by-id/usb-" usbDevice
        && !(lib.hasInfix "REPLACE_WITH" usbDevice);
      message = ''
        aevora-usb refuses to evaluate against a non-USB or placeholder device (${usbDevice}).
        Pass a real `/dev/disk/by-id/usb-...` path via `nix/lib/mkHost.nix` (`mkAevoraUsb`) before installing.
      '';
    }
  ];

  disko.devices = {
    nodev."/" = {
      fsType = "tmpfs";
      mountOptions = [
        "nosuid"
        "nodev"
        "size=4G"
        "relatime"
        "mode=755"
      ];
    };

    disk.usb = {
      type = "disk";
      device = usbDevice;
      content = {
        type = "gpt";
        partitions = {
          ESP = {
            priority = 1;
            size = "2G";
            type = "EF00";
            content = {
              type = "filesystem";
              format = "vfat";
              mountpoint = "/boot";
              mountOptions = [
                "fmask=0077"
                "dmask=0077"
              ];
            };
          };
          cryptlvm = {
            size = "100%";
            content = {
              type = "luks";
              name = "cryptlvm-usb";
              askPassword = true;
              initrdUnlock = true;
              extraFormatArgs = luksFormatArgs;
              settings = luksSettings;
              content = {
                type = "lvm_pv";
                vg = "vg0-usb";
              };
            };
          };
        };
      };
    };

    lvm_vg.vg0-usb = {
      type = "lvm_vg";
      lvs = {
        swap = {
          size = "16G";
          content = {
            type = "swap";
            discardPolicy = "both";
            priority = 10;
            resumeDevice = true;
          };
        };
        root = {
          size = "100%FREE";
          content = {
            type = "btrfs";
            extraArgs = ["-f"];
            subvolumes = {
              "@home" = {
                mountpoint = "/home";
                mountOptions = btrfsMountOptions;
              };
              "@nix" = {
                mountpoint = "/nix";
                mountOptions = btrfsMountOptions;
              };
              "@persist" = {
                mountpoint = "/persist";
                mountOptions = btrfsMountOptions;
              };
              "@log" = {
                mountpoint = "/var/log";
                mountOptions = btrfsMountOptions;
              };
              "@tmp" = {
                mountpoint = "/tmp";
                mountOptions =
                  [
                    "nosuid"
                    "nodev"
                  ]
                  ++ btrfsMountOptions;
              };
              "@persist-snapshots" = {
                mountpoint = "/persist/.snapshots";
                mountOptions = btrfsMountOptions;
              };
              "@home-snapshots" = {
                mountpoint = "/home/.snapshots";
                mountOptions = btrfsMountOptions;
              };
            };
          };
        };
      };
    };
  };
}
