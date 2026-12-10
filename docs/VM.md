# VirtualBox Hardware Emulation Guide for `nix-dots`

This guide gives step-by-step instructions to emulate the bare-metal hardware of `nix-dots` (primarily `aevora`, with notes for `zephyrus`) inside **VirtualBox 7.x**, plus the minimal VM-only NixOS override needed to boot **both** the full storage/security stack **and** the **Hyprland + Noctalia** Wayland desktop inside a VM.

> **Companion doc:** See [`docs/INSTALL_RUNBOOK.md`](INSTALL_RUNBOOK.md) for the bare-metal dual-NVMe install and LUKS2 passphrase lifecycle, and [`docs/Instructions.md`](Instructions.md) for the full system handbook.

---

## 1. Bare-Metal vs. VirtualBox Hardware Emulation Map

| Subsystem in `nix-dots` | Bare-Metal (`aevora`) | VirtualBox 7.x Emulation | Guest NixOS Action |
| :--- | :--- | :--- | :--- |
| **Firmware & Boot** (`modules/system/kernel/bootloader.nix`) | UEFI + GPT + `systemd-boot` (`editor = false`) | `--chipset ich9 --firmware efi` | Works verbatim (`systemd-boot` also installs `\EFI\BOOT\BOOTX64.EFI`). |
| **TPM 2.0** (future Lanzaboote / measured boot) | Hardware fTPM / dTPM | `--tpm-type 2.0` | Exposes `/dev/tpm0` & `/dev/tpmrm0` cleanly. |
| **CPU & Kernel** (`pkgs.cachyosKernels.linuxPackages-cachyos-latest-lto-x86_64-v3`) | Intel 13th gen (`x86_64-v3` + VT-x) | `--cpu-profile "host" --paravirt-provider kvm --nested-hw-virt on` | **Required:** `--cpu-profile "host"` exposes AVX2/BMI2/FMA for `x86_64-v3`; `--nested-hw-virt on` exposes VMX/SVM for nested QEMU/KVM tests. |
| **Dual NVMe Storage** (`hosts/aevora/disko.nix`, `storage.nix`) | 2x NVMe SSDs (`/dev/disk/by-id/nvme-*`) → LUKS2 (`cryptlvm`, `cryptlvm2`) → LVM `vg0` → `16G` swap + Btrfs + `tmpfs` `/` | **VBox 7.1/7.2+:** Native PCIe `NVMe` controller (`--add pcie --controller NVMe`) with 2x VDI (`--nonrotational on --discard on`) → `/dev/nvme0n1`, `/dev/nvme1n1`.<br>**VBox 7.0 (no ExtPack):** `IntelAhci` SATA controller with 2x VDI (`--nonrotational on --discard on`) → `/dev/sda`, `/dev/sdb`. | Pass `--disk primary ... --disk secondary ...` to `disko-install`; add `ahci`/`ata_piix` to initrd if using SATA. Downsize `beesd` hash table (`64` MB) to save VM RAM. |
| **GPU & Wayland Display** (`modules/system/hardware/default.nix`, `modules/home/hypr/`) | RTX 2080 Ti (`nvidia` open driver, `HDMI-A-5` 4K@60 2x, VRR) | `--graphicscontroller vmsvga --vram 128 --accelerate-3d off` (`vmwgfx` DRM device) | Override `services.xserver.videoDrivers = mkForce ["modesetting"]`, clear `nvidia` initrd modules, set Hyprland `cursor.no_hardware_cursors = true`, `AQ_NO_ATOMIC=1`, `AQ_NO_MODIFIERS=1`, `vrr = 0`, and `Virtual-1` `1920x1080@60` scale `1.0`. |
| **Guest Additions vs. CachyOS Kernel** | N/A (`virtualbox.host` enabled on bare metal) | In-tree `vboxguest`/`vboxsf`/`vmwgfx` modules (or cached LTS kernel + Guest Additions) | Disable `virtualisation.virtualbox.host` inside the VM. Do **not** compile out-of-tree `virtualboxGuestAdditions` against the CachyOS LTO kernel (see [Step 2.2](#22-kernel--virtualbox-guest-integration-two-paths)). |
| **Audio** (`modules/system/sound/default.nix`) | PipeWire + WirePlumber | `--audio-controller hda --audio-enabled on --audio-out on --audio-in on` | Works out of the box. |
| **Network** (`modules/system/network/default.nix`) | NetworkManager + `systemd-resolved` (DNS-over-TLS) + nftables | `--nic1 nat --nic-type1 virtio` + host SSH port forward (`127.0.0.1:2222 -> 47`) | Works out of the box (NAT is also required if running on a Cyberus VirtualBox-KVM host). Add `virtio_net` / `virtio_pci` to kernel modules if needed. |
| **USB & Input** (`hosts/aevora/hardware-configuration.nix`) | xHCI USB 3.0 + HID | `--usb-xhci on --mouse usbtablet --keyboard usb` | Matches `xhci_pci` + `usbhid` in `hardware-configuration.nix` and gives seamless mouse integration. |
| **Bare-Metal-Only Daemons** (`hosts/default.nix`, `modules/system/gaming/`) | `thermald`, `scx-loader`, `lact`, `openrgb`, `xone`/`xpadneo` | No physical thermal sensors, AMD/NVIDIA GPU fan controller, or RGB SMBus | Disable `thermald`, `lact`, `openrgb`, and `scx` in the VM override so systemd boots cleanly with zero failed units. |
| **Ephemeral `/` + Secrets** (`preservation.nix`, `modules/system/secrets/`) | `tmpfs` `/` + `/persist` + `agenix` (`/persist/etc/ssh/ssh_host_ed25519_key`) | Identical in VM | Use a temporary uncommitted `initialPassword` (Phase 1) or pre-seed a test host key in `/mnt/persist/etc/ssh/` (Phase 2). Never rely on `passwd ahsan` during install. |

---

## 2. Host Prerequisites

1. **Check your VirtualBox version** (determines whether built-in NVMe is available without the Extension Pack):
   ```bash
   VBoxManage --version
   ```
   - **VirtualBox 7.1 / 7.2+:** PCIe **NVMe** is built into base open-source VirtualBox (no Extension Pack required).
   - **VirtualBox 7.0:** NVMe requires the Oracle Extension Pack; without it, use **Option B (Dual SATA AHCI SSD)** in Step 1 below.
2. **Confirm your host CPU supports `x86_64-v3` and hardware virtualization** (required by `aevora`'s `x86_64-v3` CachyOS kernel and nested KVM):
   ```bash
   egrep -c '(vmx|svm)' /proc/cpuinfo
   # Verify AVX2 + BMI2 + FMA (core x86_64-v3 flags):
   grep -m1 -oE '\b(avx2|bmi2|fma)\b' /proc/cpuinfo | sort -u
   ```
   *(If your host CPU is older than Intel Haswell / AMD Excavator and lacks `x86_64-v3`, use **Path B** in Step 2 to switch the VM kernel to `pkgs.linuxPackages`.)*
3. **Download the NixOS Minimal ISO (`x86_64-linux`)** from [nixos.org/download](https://nixos.org/download/#nixos-iso) and save it locally (e.g. `~/ISOs/nixos-minimal-x86_64-linux.iso`).
4. **If your host runs `nix-dots`'s VirtualBox-KVM backend** (`modules/system/virtualization/virtualbox.nix`), keep networking set to **NAT** (Host-Only/Bridged `vboxnetflt` adapters are disabled when `enableKvm = true`).

---

## 3. Step 1 — Create the Emulated VirtualBox VM

Save the script to `/tmp/create-nix-dots-vm.sh` and run it with `bash` (never paste `set -e` directly into an interactive Kitty/Zsh shell, or any non-zero exit will close the terminal). Verified against **VirtualBox 7.2** `VBoxManage` flags.

```bash
cat <<'EOF' > /tmp/create-nix-dots-vm.sh
#!/usr/bin/env bash
set -euo pipefail

ISO_PATH="${1:-$HOME/ISOs/nixos-minimal-x86_64-linux.iso}"
VM_NAME="${VM_NAME:-nix-dots-aevora}"
VM_DIR="$HOME/VirtualBox VMs/$VM_NAME"
# Set DISK_BUS=sata on VirtualBox 7.0 without Extension Pack; VirtualBox 7.1/7.2+ supports nvme natively.
DISK_BUS="${DISK_BUS:-nvme}"

if ! command -v VBoxManage >/dev/null 2>&1; then
  echo "Error: VBoxManage not found on PATH." >&2
  exit 1
fi

if [[ ! -f "$ISO_PATH" ]]; then
  echo "Error: NixOS ISO not found at: $ISO_PATH" >&2
  echo "Usage: bash /tmp/create-nix-dots-vm.sh /path/to/nixos-minimal-x86_64-linux.iso" >&2
  exit 1
fi

if VBoxManage showvminfo "$VM_NAME" >/dev/null 2>&1; then
  echo "Error: VM '$VM_NAME' already exists. Remove it first with:" >&2
  echo "  VBoxManage unregistervm \"$VM_NAME\" --delete" >&2
  exit 1
fi

# 1. Create and register VM
VBoxManage createvm --name "$VM_NAME" --platform-architecture x86 --ostype "Linux_64" --register

# 2. System: ICH9 + UEFI + TPM 2.0 + host CPU (x86_64-v3) + nested virtualization
#    12 GiB RAM recommended so flake evaluation + tmpfs root (4G) + unpacking never OOMs.
VBoxManage modifyvm "$VM_NAME" \
  --chipset ich9 \
  --firmware efi \
  --tpm-type 2.0 \
  --rtc-use-utc on \
  --memory 12288 \
  --cpus 4 \
  --cpu-profile "host" \
  --paravirt-provider kvm \
  --hwvirtex on \
  --nested-paging on \
  --x86-vtx-vpid on \
  --nested-hw-virt on \
  --ioapic on \
  --x86-pae on

# 3. Display: VMSVGA, 128 MB VRAM, 3D acceleration OFF by default
#    (VMSVGA 3D GPU buffer sharing can crash Quickshell/Noctalia with wl_surface.attach errors;
#    see Step 2 & Troubleshooting before enabling --accelerate-3d on.)
VBoxManage modifyvm "$VM_NAME" \
  --graphicscontroller vmsvga \
  --vram 128 \
  --accelerate-3d off

# 4. Audio (Intel HDA), USB 3.0 (xHCI), seamless tablet mouse, VirtIO NAT + SSH port forward
VBoxManage modifyvm "$VM_NAME" \
  --audio-controller hda \
  --audio-enabled on \
  --audio-out on \
  --audio-in on \
  --usb-xhci on \
  --mouse usbtablet \
  --keyboard usb \
  --nic1 nat \
  --nic-type1 virtio \
  --nat-pf1 "ssh,tcp,127.0.0.1,2222,,47" \
  --clipboard-mode bidirectional \
  --drag-and-drop bidirectional

# 5. Create two dynamically allocated VDI disks matching aevora's primary + secondary layout
#    (primary >= 45 GiB for 2 GiB ESP + 16 GiB swap LV + Btrfs pool; secondary >= 25 GiB)
mkdir -p "$VM_DIR"
VBoxManage createmedium disk --filename "$VM_DIR/primary.vdi"   --size 46080 --format VDI
VBoxManage createmedium disk --filename "$VM_DIR/secondary.vdi" --size 25600 --format VDI

# 6. Attach ISO on a SATA AHCI controller (required for reliable EFI optical boot)
VBoxManage storagectl "$VM_NAME" --name "SATA" --add sata --controller IntelAhci --portcount 3 --bootable on
VBoxManage storageattach "$VM_NAME" --storagectl "SATA" --port 2 --device 0 --type dvddrive --medium "$ISO_PATH"

if [[ "$DISK_BUS" == "nvme" ]]; then
  # Option A (VirtualBox 7.1/7.2+): Native PCIe NVMe controller -> /dev/nvme0n1 & /dev/nvme1n1
  VBoxManage storagectl "$VM_NAME" --name "NVMe" --add pcie --controller NVMe --portcount 2 --bootable on
  VBoxManage storageattach "$VM_NAME" --storagectl "NVMe" --port 0 --device 0 --type hdd \
    --medium "$VM_DIR/primary.vdi" --nonrotational on --discard on
  VBoxManage storageattach "$VM_NAME" --storagectl "NVMe" --port 1 --device 0 --type hdd \
    --medium "$VM_DIR/secondary.vdi" --nonrotational on --discard on
else
  # Option B (VirtualBox 7.0 without Extension Pack): Dual SATA AHCI SSDs -> /dev/sda & /dev/sdb
  VBoxManage storageattach "$VM_NAME" --storagectl "SATA" --port 0 --device 0 --type hdd \
    --medium "$VM_DIR/primary.vdi" --nonrotational on --discard on
  VBoxManage storageattach "$VM_NAME" --storagectl "SATA" --port 1 --device 0 --type hdd \
    --medium "$VM_DIR/secondary.vdi" --nonrotational on --discard on

  # Optional: Pin deterministic ATA VPD serial/model numbers so /dev/disk/by-id/ata-* stays stable
  VBoxManage setextradata "$VM_NAME" "VBoxInternal/Devices/ahci/0/Config/Port0/ModelNumber"  "VBOX_AEVORA_PRIMARY"
  VBoxManage setextradata "$VM_NAME" "VBoxInternal/Devices/ahci/0/Config/Port0/SerialNumber" "AEVORA00000000000001"
  VBoxManage setextradata "$VM_NAME" "VBoxInternal/Devices/ahci/0/Config/Port1/ModelNumber"  "VBOX_AEVORA_SECOND"
  VBoxManage setextradata "$VM_NAME" "VBoxInternal/Devices/ahci/0/Config/Port1/SerialNumber" "AEVORA00000000000002"
fi

echo "VM '$VM_NAME' created successfully (DISK_BUS=$DISK_BUS, ISO=$ISO_PATH)."
EOF

# Run with your downloaded NixOS Minimal ISO path:
bash /tmp/create-nix-dots-vm.sh ~/ISOs/nixos-minimal-x86_64-linux.iso
```

### Equivalent VirtualBox GUI Settings (Quick Check)

If you prefer creating the VM in the VirtualBox GUI instead of the script:
- **System → Motherboard:** `12288 MB` RAM, Chipset `ICH9`, Pointing Device `USB Tablet`, TPM `v2.0`, check **Enable EFI (special OSes only)** and **Hardware Clock in UTC Time**.
- **System → Processor:** `4` CPUs, check **Enable PAE/NX** and **Enable Nested VT-x/AMD-V**. *(Note: `--cpu-profile "host"` must still be applied via `VBoxManage modifyvm`.)*
- **Display → Screen:** `128 MB` VRAM, Graphics Controller `VMSVGA`, **3D Acceleration unchecked** initially.
- **Storage:** Add an **NVMe** controller (2 ports, attach `primary.vdi` `45 GiB` + `secondary.vdi` `25 GiB`, check **Solid-state Drive** on both) and a **SATA** optical drive with the NixOS Minimal ISO.
- **Audio:** `Intel HD Audio`, enable Audio Output + Input.
- **Network:** Adapter 1 `NAT` → Advanced → Adapter Type `Paravirtualized Network (virtio-net)` → Port Forwarding `127.0.0.1:2222 → 47`.
- **USB:** Select **USB 3.0 (xHCI) Controller**.

---

## 4. Step 2 — Choose Your NixOS Test Mode & VM Hardware Override

You have two ways to test `nix-dots` inside the VM:

### Mode 1: Unmodified `aevora` (TTY-Only Storage, Kernel & Preservation Verification)
- Requires **zero code changes** to `nix-dots` (except setting a temporary login password if `nixDots.secrets.enable = false`).
- Boot `aevora` with `--disk primary` / `--disk secondary` overrides in Step 3.
- Because `aevora` loads bare-metal NVIDIA drivers, the GUI greeter will fail to start; switch to a TTY (`Right Ctrl + F2`) to verify Disko, LUKS2, LVM, Btrfs, ZRAM, Snapper, `beesd`, `preservation`, AppArmor, and `auditd`.

### Mode 2: Full Desktop + Hyprland + Noctalia VM (`aevora-vm` Temporary Override)
To run **Noctalia Greeter, Hyprland, Noctalia Shell, Stylix, terminals, Emacs/Nvim, and Antigravity** interactively inside VirtualBox, create a **temporary, uncommitted** VM host override (do **not** commit throwaway VM passwords or override `hosts/aevora/hardware-configuration.nix`).

#### 2.1 Why Each Override Is Needed
- **GPU (`vmwgfx` instead of RTX 2080 Ti):** Setting `services.xserver.videoDrivers = lib.mkForce ["modesetting"]` automatically disables the NVIDIA Wayland env vars (`GBM_BACKEND`, `__GLX_VENDOR_LIBRARY_NAME`, `LIBVA_DRIVER_NAME`) because [`modules/home/hypr/env.nix`](../modules/home/hypr/env.nix) checks `builtins.elem "nvidia" osConfig.services.xserver.videoDrivers`.
- **Hyprland (Aquamarine) on `vmwgfx`:**
  - `cursor.no_hardware_cursors = true` fixes the **invisible cursor** caused by `vmwgfx` rejecting DRM hardware cursor plane commits. *(Note: legacy `WLR_NO_HARDWARE_CURSORS=1` and `WLR_RENDERER_ALLOW_SOFTWARE=1` are ignored by modern Aquamarine-based Hyprland.)*
  - `AQ_NO_ATOMIC=1` and `AQ_NO_MODIFIERS=1` prevent `vmwgfx` atomic page-flip hangs.
  - Do **not** set `LIBGL_ALWAYS_SOFTWARE=1` globally in Hyprland's environment — it causes Aquamarine to fail EGL device matching against `/dev/dri/card0` (`no matching devices found`). Let Mesa pick `kms_swrast` automatically when 3D acceleration is off.
- **Noctalia / Monitor Scaling:** Overrides `aevora`'s 4K `HDMI-A-5` 2x rule to `Virtual-1` `1920x1080@60` scale `1.0` and disables VRR (`vrr = 0`).

#### 2.2 Kernel & VirtualBox Guest Integration (Two Paths)
> **Important (`nixpkgs` `virtualbox-guest.nix` caveat):** Enabling `virtualisation.virtualbox.guest.enable = true` always pulls `config.boot.kernelPackages.virtualboxGuestAdditions` into `environment.systemPackages` (even when `use3rdPartyModules = false`), which attempts to compile out-of-tree VirtualBox kernel modules against `config.boot.kernelPackages`. On the CachyOS LTO kernel (Linux 7.x), out-of-tree VirtualBox module compilation frequently fails.

Pick **one** of these two paths in your VM override:
- **Path A (Recommended — Keep CachyOS LTO `x86_64-v3` kernel):** Keep `virtualisation.virtualbox.guest.enable = false` and load the **in-tree** Linux kernel modules (`vboxguest`, `vboxsf`, `vmwgfx`) directly. Zero out-of-tree module builds, exact bare-metal kernel fidelity.
- **Path B (Full Guest Additions — clipboard/auto-resize/shared folders):** Override `boot.kernelPackages = lib.mkForce pkgs.linuxPackages;` (cached standard NixOS kernel) and enable `virtualisation.virtualbox.guest = { enable = true; use3rdPartyModules = false; };`.

#### 2.3 Temporary `aevora-vm` Override Module

Add a temporary `aevora-vm` entry to `hosts/default.nix` (or in a separate git branch / local copy on the live ISO) by extending `aevora` with the following module:

```nix
# Temporary VirtualBox hardware-emulation override for `aevora` (do not commit throwaway passwords).
{
  lib,
  pkgs,
  ...
}: {
  # 1. Storage, network & VM guest drivers (in-tree Linux modules: no out-of-tree compile breakage)
  boot = {
    initrd = {
      availableKernelModules = [
        "nvme"
        "ahci"
        "ata_piix"
        "xhci_pci"
        "usbhid"
        "sd_mod"
        "sr_mod"
        "virtio_pci"
        "virtio_net"
      ];
      # Remove bare-metal NVIDIA early KMS modules from initrd.
      kernelModules = lib.mkForce [];
    };
    # Path A (CachyOS LTO kernel): load in-tree vboxguest + vboxsf + vmwgfx directly.
    # Change "kvm-intel" to "kvm-amd" if your host CPU is AMD.
    kernelModules = lib.mkForce [
      "kvm-intel"
      "vmwgfx"
      "vboxguest"
      "vboxsf"
    ];
    # Uncomment the next 2 lines ONLY for Path B (standard cached kernel + full VBoxClient clipboard/resize):
    # kernelPackages = lib.mkForce pkgs.linuxPackages;
  };

  # Uncomment ONLY for Path B (standard kernel):
  # virtualisation.virtualbox.guest = {
  #   enable = true;
  #   use3rdPartyModules = false;
  # };

  # 2. Replace bare-metal RTX 2080 Ti with Mesa/VMSVGA modesetting
  #    (Automatically disables NVIDIA Wayland env vars in modules/home/hypr/env.nix.)
  services.xserver.videoDrivers = lib.mkForce ["modesetting"];
  hardware.nvidia = {
    modesetting.enable = lib.mkForce false;
    powerManagement.enable = lib.mkForce false;
    nvidiaSettings = lib.mkForce false;
  };

  # 3. Disable bare-metal-only daemons & nested VirtualBox host service inside the guest
  virtualisation.virtualbox.host.enable = lib.mkForce false;
  services = {
    thermald.enable = lib.mkForce false;
    # Save ~448 MiB RAM inside the VM while keeping beesd deduplication testable.
    beesd.filesystems.root.hashTableSizeMB = lib.mkForce 64;
  };
  nixDots.gaming = {
    scx.enable = lib.mkForce false;
    lact.enable = lib.mkForce false;
    peripherals.openRgb = lib.mkForce false;
  };

  # 4. Ephemeral-root login for Phase 1 VM testing (when nixDots.secrets.enable = false).
  #    Remove this block if testing Phase 2 agenix with a pre-seeded host key in /persist/etc/ssh/.
  users.users.ahsan.initialPassword = "vmtest";

  # 5. Hyprland (Aquamarine) + Noctalia fixes for VirtualBox VMSVGA (`vmwgfx`)
  home-manager.users.ahsan = {
    wayland.windowManager.hyprland.settings = {
      env = [
        {_args = ["AQ_NO_ATOMIC" "1"];}
        {_args = ["AQ_NO_MODIFIERS" "1"];}
      ];
      monitor = lib.mkForce [
        {
          output = "Virtual-1";
          mode = "1920x1080@60";
          position = "0x0";
          scale = 1.0;
        }
        {
          output = "";
          mode = "preferred";
          position = "auto";
          scale = "auto";
        }
      ];
      config = {
        cursor.no_hardware_cursors = true;
        misc.vrr = lib.mkForce 0;
        # Optional: disable heavy blur/shadows for smoother CPU rendering on VMSVGA.
        decoration = {
          blur.enabled = lib.mkForce false;
          shadow.enabled = lib.mkForce false;
        };
      };
    };
  };
}
```

> **Testing `zephyrus` instead of `aevora`:** Attach a single `50 GiB` VDI disk (`SATA` or `NVMe`), pass `--disk primary /dev/nvme0n1` (or `/dev/sda`) to `disko-install` with [`hosts/zephyrus/disko.nix`](../hosts/zephyrus/disko.nix), set `hardware.nvidia.powerManagement.finegrained = lib.mkForce false;`, and apply sections `1–5` above (keep the `beesd` hash-table downsize and `nixDots.gaming.scx.enable = lib.mkForce false`, since both `beesd` and `nixDots.gaming` are enabled on `zephyrus`; `lact` and `peripherals.openRgb` are already disabled on `zephyrus`).

---

## 5. Step 3 — Boot the NixOS Live ISO & Install via `disko-install`

1. **Start the VM:**
   ```bash
   VBoxManage startvm "nix-dots-aevora"
   ```
   Boot into the **NixOS Minimal ISO** shell.
2. **(Optional, recommended) Connect via SSH from your host** so you can copy-paste commands and `scp` your local uncommitted `aevora-vm` flake:
   - Inside the VM console:
     ```bash
     passwd # set a temporary live-ISO password (e.g. "nixos")
     ```
   - On your host terminal:
     ```bash
     ssh -p 2222 nixos@127.0.0.1
     ```
3. **Verify the virtual hardware visible inside the live ISO:**
   ```bash
   # Check both virtual disks (NVMe: nvme0n1 & nvme1n1; SATA: sda & sdb)
   lsblk -o NAME,SIZE,ROTA,DISC-MAX,MODEL,TYPE

   # Verify UEFI mode, TPM 2.0, and x86_64-v3 CPU flags
   ls /sys/firmware/efi/efivars | head -n 3
   ls -la /dev/tpmrm0
   grep -m1 -oE '\b(avx2|bmi2|fma|vmx|svm)\b' /proc/cpuinfo | sort -u
   ```
   Confirm `ROTA=0` (SSD emulation) and non-zero `DISC-MAX` (TRIM/discard active) on both disks.
4. **Stage your flake on the live ISO** (skip if installing unmodified `github:aahsnr-configs/nix-dots#aevora`):
   - From your host:
     ```bash
     scp -P 2222 -r /home/ahsan/Git/configs/nix-dots nixos@127.0.0.1:/tmp/nix-dots
     ```
5. **Run `disko-install` with `--disk` overrides:**
   - **If using Option A (NVMe — `/dev/nvme0n1` & `/dev/nvme1n1`):**
     ```bash
     sudo nix --extra-experimental-features "nix-command flakes" \
       --option accept-flake-config true \
       run 'github:nix-community/disko/latest#disko-install' -- \
       --write-efi-boot-entries \
       --flake '/tmp/nix-dots#aevora-vm' \
       --disk primary /dev/nvme0n1 \
       --disk secondary /dev/nvme1n1
     ```
   - **If using Option B (SATA AHCI — `/dev/sda` & `/dev/sdb`):** Replace `/dev/nvme0n1` and `/dev/nvme1n1` with `/dev/sda` and `/dev/sdb`.
   - Enter the **exact same LUKS2 passphrase** when prompted for `primary` and `secondary` so `systemd-cryptsetup` unlocks both drives from a single prompt on every boot.
6. **If testing Phase 2 (`nixDots.secrets.enable = true`):** Mount the disks and pre-seed your test host key at `/mnt/persist/etc/ssh/ssh_host_ed25519_key` (`chmod 600`) before powering off.
7. **Power off the VM, detach the ISO, and boot the installed system:**
   ```bash
   # Inside VM:
   sudo poweroff
   ```
   ```bash
   # On host — eject the live ISO and start the installed NixOS VM:
   VBoxManage storageattach "nix-dots-aevora" --storagectl "SATA" --port 2 --device 0 --type dvddrive --medium emptydrive
   VBoxManage startvm "nix-dots-aevora"
   ```

---

## 6. Step 4 — Verification Checklist Inside the Running VM

At boot:
1. Confirm `systemd-boot` loads and **only prompts once** for your LUKS2 passphrase (unlocking both `cryptlvm` and `cryptlvm2` via the kernel keyring).
2. Log in via **Noctalia Greeter** (Mode 2) or TTY `Right Ctrl + F2` (Mode 1).
3. Run the full hardware & configuration verification checks:

```bash
# 1. Kernel, x86_64-v3, nested KVM, and TPM 2.0
uname -r
ls -la /dev/kvm /dev/tpmrm0

# 2. Dual LUKS2 -> LVM vg0 -> 16G swap + Btrfs pool + ephemeral tmpfs /
lsblk -f
findmnt /
findmnt -t btrfs

# 3. ZRAM (priority 100) + encrypted swap LV (priority 10)
swapon --show
sysctl vm.swappiness vm.page-cluster

# 4. Storage maintenance: Snapper, beesd, No-CoW (+C) dirs, preservation
sudo snapper list-configs
systemctl status beesd@root.service --no-pager
lsattr -d /var/lib/libvirt/images /var/lib/containers /home/ahsan/.local/share/containers
ls -la /persist/etc/ssh

# 5. Security stack: AppArmor, auditd, nftables firewall, failed systemd units
sudo aa-status | head -n 15
sudo auditctl -s
systemctl --failed

# 6. Audio (PipeWire) & Display/Hyprland (Mode 2)
wpctl status
hyprctl monitors
hyprctl getoption cursor:no_hardware_cursors
glxinfo -B

# 7. Antigravity plugins & environment propagation (CLI + GUI systemd user env)
echo "AGY_FAST_AUTO_UPDATE=$AGY_FAST_AUTO_UPDATE RTK_TELEMETRY_DISABLED=$RTK_TELEMETRY_DISABLED"
systemctl --user show-environment | grep -E 'AGY_FAST_AUTO_UPDATE|RTK_TELEMETRY_DISABLED'
ls -la ~/.gemini/config/plugins/
```

4. **Test ephemeral root persistence:** Create a throwaway file `sudo touch /tmp-ephemeral-test` and a persisted file `touch ~/persist-test`, then `sudo reboot`. After rebooting, `/tmp-ephemeral-test` must be **gone** while `~/persist-test` and `/persist/etc/ssh/` remain intact.

---

## 7. Troubleshooting

| Symptom | Root Cause | Fix |
| :--- | :--- | :--- |
| **Mouse cursor invisible inside Hyprland** (visible in greeter/TTY) | `vmwgfx` rejects DRM hardware cursor plane commits. | Confirm `wayland.windowManager.hyprland.settings.config.cursor.no_hardware_cursors = true;` (`hyprctl getoption cursor:no_hardware_cursors` must report `1`). Do not use legacy `WLR_NO_HARDWARE_CURSORS`. |
| **Black screen or frozen frames in Hyprland** | `vmwgfx` atomic modesetting page-flip hang or forced global `LIBGL_ALWAYS_SOFTWARE=1`. | Ensure `AQ_NO_ATOMIC=1` and `AQ_NO_MODIFIERS=1` are set, `--accelerate-3d off`, and **remove** any global `LIBGL_ALWAYS_SOFTWARE=1` from Hyprland env. |
| **Noctalia Shell / Greeter crashes with `wl_surface.attach` errors** | VirtualBox `VMSVGA` 3D GPU buffer sharing breaks Quickshell/Qt Wayland surfaces. | Disable 3D acceleration (`VBoxManage modifyvm ... --accelerate-3d off`). If testing with 3D enabled, scope `LIBGL_ALWAYS_SOFTWARE=1` strictly to Quickshell/Qt clients, never globally to Aquamarine. |
| **Kernel panic / illegal instruction booting CachyOS kernel** | VirtualBox's default generic CPU profile hides `x86_64-v3` (AVX2/BMI2/FMA). | Apply `VBoxManage modifyvm "nix-dots-aevora" --cpu-profile "host"` (or switch the VM override to `boot.kernelPackages = lib.mkForce pkgs.linuxPackages;` on pre-Haswell hosts). |
| **`virtualboxGuestAdditions` fails to build** | Out-of-tree VirtualBox guest modules fail against the CachyOS LTO kernel. | Use **Path A** (in-tree `vboxguest`/`vboxsf`/`vmwgfx`, `virtualisation.virtualbox.guest.enable = false`) or **Path B** (`pkgs.linuxPackages` + `use3rdPartyModules = false`). |
| **VM drops into UEFI Interactive Shell after reboot** | VirtualBox EFI NVRAM sometimes drops custom boot entries across power cycles. | At the `Shell>` prompt run `FS0:\EFI\BOOT\BOOTX64.EFI`. Once booted, confirm `sudo bootctl status` shows `\EFI\BOOT\BOOTX64.EFI` present (re-run `sudo bootctl install` if missing). |
| **Locked out on reboot after running `passwd ahsan`** | `/` is ephemeral `tmpfs`, so `/etc/shadow` resets every boot. | Use `users.users.ahsan.initialPassword` (Phase 1 throwaway VM) or enable `nixDots.secrets.enable = true` with `/persist/etc/ssh/ssh_host_ed25519_key` (Phase 2). |
| **VirtualBox NVMe controller fails to create** | Running VirtualBox 7.0 without the Oracle Extension Pack. | Switch `DISK_BUS="sata"` in Step 1 (dual SATA AHCI SSDs with `--nonrotational on --discard on`) or upgrade to VirtualBox 7.1/7.2+. |

---

## 8. Sources & References

- [Oracle VirtualBox 7.2 User Manual — Virtual Storage](https://docs.oracle.com/en/virtualization/virtualbox/7.2/user/storage.html) *(confirms built-in base NVMe controller and EFI boot requirement)*
- [Oracle VirtualBox 7.2 User Manual — `VBoxManage` Reference](https://docs.oracle.com/en/virtualization/virtualbox/7.2/user/vboxmanage.html)
- [Oracle VirtualBox User Manual — Advanced Topics (ATA VPD Serial/Model)](https://docs.oracle.com/en/virtualization/virtualbox/7.0/user/AdvancedTopics.html)
- [NixOS `virtualbox-guest.nix` module (`use3rdPartyModules` & `VBoxClient` user services)](https://raw.githubusercontent.com/NixOS/nixpkgs/nixos-26.05/nixos/modules/virtualisation/virtualbox-guest.nix)
- [Hyprland + `vmwgfx` invisible cursor & `AQ_NO_ATOMIC` root cause](https://github.com/omacom/omarchy/issues/7918)
- [Aquamarine/Hyprland software rendering & `WLR_*` deprecation findings](https://github.com/ya-luotao/msb-omarchy/blob/main/docs/findings.md)
- [VirtualBox `VMSVGA` + Quickshell/Wayland caveats](https://omarchylinux.org/run/what-breaks-in-a-vm)
