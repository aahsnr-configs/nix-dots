# `nix-dots` — Extended Verification Guide (Online Cache & Target Hardware)

Step-by-step instructions for heavy verification tasks that require **high-bandwidth online binary caches** (headless toolchains, closure cache audits, optional local full host builds) or **real target hardware** (external USB SSD rehearsal / bare metal).

> **Related docs:**
> - [`docs/TESTING.md`](TESTING.md) — Everyday local pure checks, `nixos-rebuild test`/`specialisation` ladder, and recovery.
> - [`docs/Instructions.md`](Instructions.md) — Full repository, security, secrets, and operations handbook.
> - [`docs/INSTALL_RUNBOOK.md`](INSTALL_RUNBOOK.md) — Bare-metal Disko install steps (`aevora` & `zephyrus`).

---

## 0. Shared Prerequisites (Non-NixOS Host / Online Cache Setup)

Before running any command below from a non-NixOS Linux host (Fedora / Bazzite / Halcyon) or NixOS Live ISO:

1. **Ensure new files are visible to Nix flakes** (never stage plaintext private keys or `.env` files):
   ```bash
   git status --short
   git add -N <new-files>
   ```
2. **Export `NIX_CONFIG` with all 6 active upstream substituters** (matching [`modules/system/nix/default.nix`](../modules/system/nix/default.nix)) so Nix downloads pre-built packages instead of compiling the CachyOS kernel, Emacs, Nixvim, Hyprland, or Qt6 from source:
   ```bash
   export NIX_CONFIG='
   extra-substituters = https://cache.nixos.org https://install.determinate.systems https://nix-community.cachix.org https://nixpkgs-unfree.cachix.org https://cache.numtide.com https://cache.lantian.pub/lantian
   extra-trusted-public-keys = cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY= nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs= nixpkgs-unfree.cachix.org-1:hqvoInulhbV4nJ9yJOEr+4wxhDV4xq2d1DK7S6Nj6rs= cache.flakehub.com-3:hJuILl5sVK4iKm86JzgdXW12Y2Hwd5G07qKtHTOcDCM= niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g= lantian:WVGO7vsRMSEN+h7Lp7kv6SAmrkEXgUGbbXm7jMDjBuQ=
   '
   ```
3. **Always run from the repo root** (`/home/ahsan/Git/configs/nix-dots` or its physical path `/var/home/ahsan/Git/configs/nix-dots`).

---

## 1. Heavy Headless Toolchain Checks (Requires Online Cache)

Defined in [`nix/checks/artifacts/toolchains.nix`](../nix/checks/artifacts/toolchains.nix). Each builds the real `aevora` toolchain derivation and executes a headless functional smoke test inside the Nix build sandbox (`texlive-compile` downloads ~1.9 GiB and is best run on a fast connection).

```bash
# 1. Custom Emacs 31 + upstream Git Elisp + ar-emacs-config (LSP_USE_PLISTS=true)
nix build --no-link --print-build-logs .#checks.x86_64-linux.emacs-batch-load

# 2. Declarative Nixvim headless startup & Lua runtime check
nix build --no-link --print-build-logs .#checks.x86_64-linux.nixvim-headless

# 3. Custom Nixpkgs + CTAN tlnet TeX Live real pdflatex/xelatex/lualatex/latexmk compile
nix build --no-link --print-build-logs .#checks.x86_64-linux.texlive-compile
```

### What Passes
- `emacs-batch-load`: `early-init.el` + `init.el` + `(require 'org)` load cleanly under `emacs --batch` (`EMACS_BATCH_OK`).
- `nixvim-headless`: `nvim --headless` initializes cleanly with zero Lua startup errors (`NIXVIM_HEADLESS_OK`).
- `texlive-compile`: `pdflatex`, `latexmk`, `epstopdf`/`repstopdf`, `xelatex`, and `lualatex` compile and validate cleanly (`TEXLIVE_COMPILE_OK`).

---

## 2. Closure Audit, CachyOS Kernel Guard & Local Full Host Toplevel Builds

### Step A — Check Upstream Cache Hits & Unfree License Firewall First
Run [`nix/cache/closure-audit.py`](../nix/cache/closure-audit.py) before any heavy build so you never accidentally burn hours compiling `linux-cachyos` from source:

```bash
nix run .#closure-audit -- aevora --fail-on-kernel-miss --partition-out /tmp/aevora-audit.json
nix run .#closure-audit -- zephyrus --fail-on-kernel-miss --partition-out /tmp/zephyrus-audit.json
```
- Add `--empty-store` to calculate the exact upstream-delta against an empty throwaway store.
- Exit code `3` means `cache.lantian.pub/lantian` does not currently have your locked `linux-cachyos` derivation — wait for cache propagation or bump `nix-cachyos-kernel`.
- **Unfree rule:** Anything under `custom_unfree` (`nvidia-open`, Steam, Brave, Obsidian, Zoom, Antigravity, ONLYOFFICE, TickTick, VS Code, unfree VS Code extensions, HPLIP) must **only** be uploaded to a private cache (`niks3`/R2, FlakeHub Cache, LAN Harmonia, or USB `file://`), never to a public Cachix cache.

### Step B — Optional: Local Full Toplevel Build (High Disk Usage — 60+ GiB Free Recommended)
Only run locally if you explicitly want full host closures in your local `/nix/store` (or wait until building on the target NixOS host / Live ISO):

```bash
# Always run Step A (--fail-on-kernel-miss) first!
nix build --print-build-logs --out-link result-aevora \
  .#nixosConfigurations.aevora.config.system.build.toplevel

nix build --print-build-logs --out-link result-zephyrus \
  .#nixosConfigurations.zephyrus.config.system.build.toplevel

nix build --no-link --print-build-logs \
  .#nixosConfigurations.aevora.config.system.build.diskoScript

# Optional: inspect closure size & dependency tree, then remove GC root symlinks
nix run nixpkgs#nix-tree -- ./result-aevora
rm -f result-aevora result-zephyrus
```

---

## 3. Real Target Hardware Verification (External USB SSD & Bare Metal)

Non-NixOS host checks cannot exercise the CachyOS kernel, GPU drivers, firmware, LUKS initrd unlock, or live AppArmor kernel hooks — those can only be verified on real target hardware (or VirtualBox per [`docs/VM.md`](VM.md)).

### Step A — Zero-Risk Pre-Wipe Rehearsal on an External USB-C / NVMe SSD (`lib.mkAevoraUsb`)
[`nix/lib/aevora-usb-disko.nix`](../nix/lib/aevora-usb-disko.nix) mirrors `aevora`'s exact `tmpfs /`, LUKS2 (`argon2id`/`aes-xts-plain64`), LVM (`vg0-usb` so it never collides with an internal `vg0`), 7 Btrfs subvolumes, `preservation`, and gaming stack on **one external USB disk**, while:
- **Refusing at eval time** any device path that does not start with `/dev/disk/by-id/usb-` or still contains `REPLACE_WITH`.
- Setting `boot.loader.efi.canTouchEfiVariables = false` (your motherboard's existing EFI boot entries remain untouched).
- Adding `xhci_pci`, `usb_storage`, and `uas` to initrd kernel modules.

1. Plug in a spare external USB-C / NVMe SSD (`128 GB+`) and inspect its persistent ID:
   ```bash
   ls -l /dev/disk/by-id/usb-*
   ```
2. Verify evaluation against your exact USB device path (replace `<YOUR-USB-ID>`):
   ```bash
   REPO_REAL="$(realpath .)"
   nix eval --impure --no-write-lock-file --raw --expr "
     let f = builtins.getFlake \"path:${REPO_REAL}\";
     in (f.lib.mkAevoraUsb {
       usbDevice = \"/dev/disk/by-id/usb-<YOUR-USB-ID>\";
     }).config.system.build.toplevel.drvPath
   "
   ```
3. Boot a NixOS Live USB and install strictly to that external SSD following [`docs/INSTALL_RUNBOOK.md`](INSTALL_RUNBOOK.md).
4. Reboot, press your motherboard's one-time boot menu key (`F11` / `F12`), and boot from the external USB SSD.

### Step B — Bare-Metal Hardware & Runtime Checklist (After Booting USB SSD or Real Install)
Run these checks directly inside booted NixOS (`aevora` or `zephyrus`):

```bash
# 1. Boot, kernel, and systemd health (must print 0 failed units)
uname -r                                   # verify linux-cachyos-latest-lto-x86_64-v3
systemctl --failed

# 2. Ephemeral tmpfs / & Btrfs persistence (aevora & zephyrus)
findmnt / /persist /home /nix /var/log
sudo snapper list-configs
systemctl status beesd@root.service
sudo find / -xdev -type f | sort           # inspect any unexpected state written to ephemeral /

# 3. Live kernel AppArmor (0 complain profiles), auditd, firewall, DNS, Chrony NTS, SSH :47
sudo nixdots-aa-status
pdftotext ~/.ssh/config - 2>&1 | head -n 3 # expected: Permission denied
sudo nixdots-audit-report today
sudo nft list ruleset | head -n 30
resolvectl status
chronyc -N authdata
ss -tlnp | grep ':47'

# 4. NVIDIA GPU, Wayland compositor, Hyprland plugins, Noctalia & Brave Secret Portal
nvidia-smi
hyprctl configerrors
hyprctl plugins list
systemctl --user status noctalia.service
jq '.os_crypt.portal.prev_init_success' ~/.config/BraveSoftware/Brave-Browser/"Local State"

# 5. Gaming stack (aevora & zephyrus; lactd & openrgb are enabled on aevora only)
ls -l /dev/ntsync
gamemoded -t
scxctl get
systemctl status scx_loader input-remapper
# On aevora only:
systemctl status lactd openrgb

# 6. Recovery boot entry check (do once before relying on the install)
# Reboot -> select `no-apparmor` in systemd-boot -> confirm clean boot with AppArmor + auditd off -> reboot back to default
```

### Step C — Optional Post-Install LAN / Tailscale Binary Cache (`aevora` → `zephyrus`)
Once `aevora` is installed on bare metal, you can opt into [`modules/system/nix/cache-server.nix`](../modules/system/nix/cache-server.nix) so `aevora` serves signed packages (`services.harmonia.cache`) and acts as an SSH remote builder for `zephyrus` with zero cloud cost and full private unfree-package safety:

1. Generate the signing key pair once on `aevora`:
   ```bash
   sudo mkdir -p /persist/etc/nix
   sudo nix-store --generate-binary-cache-key aevora-cache-1 \
     /persist/etc/nix/cache-priv-key.pem \
     /persist/etc/nix/cache-pub-key.pem
   sudo chmod 600 /persist/etc/nix/cache-priv-key.pem
   cat /persist/etc/nix/cache-pub-key.pem
   ```
2. Enable `nixDots.nixCacheServer` for `aevora` in [`nix/lib/mkHost.nix`](../nix/lib/mkHost.nix) (or [`hosts/default.nix`](../hosts/default.nix)):
   ```nix
   nixDots.nixCacheServer = {
     enable = true;
     bindAddress = "<aevora-tailscale-or-lan-ip>";
     port = 5000;
     openFirewall = false; # keep false when binding strictly to Tailscale or reverse proxy
     remoteBuilder = {
       enable = true;
       authorizedKeys = ["ssh-ed25519 AAAA... nix-builder@zephyrus"];
     };
   };
   ```
3. Add `http://<aevora-ip>:5000` and the contents of `cache-pub-key.pem` to `zephyrus`'s `nix.settings.extra-substituters` / `extra-trusted-public-keys`.
