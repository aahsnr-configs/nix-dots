# Assisted-by: Antigravity:gemini-4-neon (2026-12-08)
# Shared ephemeral root (/) persistence via nix-community/preservation (`aevora` and `zephyrus`).
# Plain-English summary:
# - `/` lives in RAM (tmpfs) and starts fresh on every reboot so leftover files never pile up.
# - `/home`, `/nix`, and `/var/log` are permanent Btrfs subvolumes.
# - Everything listed below is stored permanently on `/persist` and mounted back into `/` at boot.
# - Host-specific daemon state directories (e.g., `/var/lib/tuned`, `/etc/lact`, `/var/lib/OpenRGB`
#   on `aevora`) are appended in each host's `hosts/<host>/preservation.nix`.
{inputs, ...}: {
  imports = [
    inputs.preservation.nixosModules.default
  ];

  preservation.enable = true;

  # Point agenix directly at /persist/etc/ssh/ssh_host_ed25519_key to avoid
  # boot-time mount ordering races with preservation.
  nixDots.secrets.usePersistHostKey = true;

  # Store SSH host keys directly in /persist/etc/ssh instead of bind-mounting /etc/ssh
  # (bind-mounting /etc/ssh would hide NixOS's generated /etc/ssh/sshd_config and break sshd).
  # Matches OpenSSH 10.6p2 defaults (RSA 4096 + Ed25519 + hybrid post-quantum ML-DSA44-Ed25519).
  services.openssh.hostKeys = [
    {
      bits = 4096;
      path = "/persist/etc/ssh/ssh_host_rsa_key";
      type = "rsa";
    }
    {
      path = "/persist/etc/ssh/ssh_host_ed25519_key";
      type = "ed25519";
    }
    {
      path = "/persist/etc/ssh/ssh_host_mldsa44_ed25519_key";
      type = "mldsa44-ed25519";
    }
  ];

  # Keep logrotate's state file inside a persisted directory (bind-mounting a single
  # status file fails with EXDEV when logrotate atomically renames its temp file).
  services.logrotate.extraArgs = [
    "-s"
    "/var/lib/logrotate/status"
  ];

  # Ensure /persist/etc/{ssh,age} exist before sshd/agenix generate host keys on first boot.
  systemd.tmpfiles.rules = [
    "d /persist/etc/ssh 0755 root root -"
    "d /persist/etc/age 0755 root root -"
  ];

  # /etc/machine-id is bind-mounted in initrd, so systemd-machine-id-commit.service
  # would fail trying to commit a transient ID.
  systemd.suppressedSystemUnits = [
    "systemd-machine-id-commit.service"
  ];

  # Avoid repeating the first-time sudo lecture after every ephemeral-root reboot.
  security.sudo.extraConfig = ''
    Defaults lecture = never
  '';

  preservation.preserveAt."/persist" = {
    commonMountOptions = [
      "x-gvfs-hide"
    ];

    files = [
      {
        file = "/etc/machine-id";
        inInitrd = true;
      }
    ];

    directories = [
      # Core identity & system state (SSH keys live directly in /persist/etc/ssh above)
      {
        directory = "/root/.local/share/nix";
        mode = "0700";
      }
      {
        directory = "/var/lib/nixos";
        inInitrd = true;
      }
      "/var/lib/systemd"
      "/var/lib/lastlog"
      "/var/lib/logrotate"
      {
        directory = "/var/lib/private";
        mode = "0700";
      }

      # Networking & Bluetooth
      {
        directory = "/etc/NetworkManager/system-connections";
        mode = "0700";
      }
      "/var/lib/NetworkManager"
      # PIA credentials fallback file (`/etc/nixdots/pia.env`, root-only; used when agenix is not enabled)
      {
        directory = "/etc/nixdots";
        mode = "0700";
      }
      {
        directory = "/var/lib/bluetooth";
        mode = "0700";
      }

      # Printing (CUPS stores its generated /etc/cups files inside /var/lib/cups;
      # do not bind-mount /etc/cups directly or it collides with NixOS's /etc/cups symlink)
      "/var/lib/cups"
      "/var/lib/ipp-usb"

      # Security, Firmware, Time & Display Manager
      {
        directory = "/var/lib/clamav";
        user = "clamav";
        group = "clamav";
        mode = "0755";
      }
      "/var/lib/fwupd"
      {
        directory = "/var/lib/chrony";
        user = "chrony";
        group = "chrony";
        mode = "0750";
      }
      "/var/lib/AccountsService"
      {
        directory = "/var/lib/noctalia-greeter";
        user = "greeter";
        group = "greeter";
        mode = "0750";
      }

      # Desktop, Flatpak, Power, Storage, Color & Audio
      {
        directory = "/var/lib/colord";
        user = "colord";
        group = "colord";
        mode = "0755";
      }
      "/var/lib/udisks2"
      "/var/lib/flatpak"
      "/var/lib/upower"
      "/var/lib/btrfs"
      "/var/lib/alsa"

      # Virtualization & Containers (QEMU/KVM + swtpm + Podman)
      "/var/lib/libvirt"
      "/var/lib/qemu"
      "/var/lib/swtpm-localca"
      "/var/lib/containers"
      "/var/lib/cni"

      # Keep system caches and /var/tmp off tmpfs RAM
      "/var/cache"
      {
        directory = "/var/tmp";
        mode = "1777";
        mountOptions = [
          "nosuid"
          "nodev"
        ];
      }
    ];
  };
}
