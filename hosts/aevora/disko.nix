{...}: let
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
  disko.devices = {
    disk = {
      primary = {
        type = "disk";
        device = "/dev/disk/by-id/nvme-Corsair_MP400_20428274000129552382_1";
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
                name = "cryptlvm";
                askPassword = true;
                initrdUnlock = true;
                extraFormatArgs = luksFormatArgs;
                settings = luksSettings;
                content = {
                  type = "lvm_pv";
                  vg = "vg0";
                };
              };
            };
          };
        };
      };

      secondary = {
        type = "disk";
        device = "/dev/disk/by-id/nvme-INTEL_SSDPEKNU512GZ_BTKA120508QF512A_1";
        content = {
          type = "gpt";
          partitions = {
            cryptlvm2 = {
              size = "100%";
              content = {
                type = "luks";
                name = "cryptlvm2";
                askPassword = true;
                initrdUnlock = true;
                extraFormatArgs = luksFormatArgs;
                settings = luksSettings;
                content = {
                  type = "lvm_pv";
                  vg = "vg0";
                };
              };
            };
          };
        };
      };
    };

    lvm_vg = {
      vg0 = {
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
                "@" = {
                  mountpoint = "/";
                  mountOptions = btrfsMountOptions;
                };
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
                "@snapshots" = {
                  mountpoint = "/.snapshots";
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
  };
}
