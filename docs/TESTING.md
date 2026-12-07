# `nix-dots` — Simple & Safe Testing Guide (No VM Needed)

A plain-English handbook for testing changes to `aevora` and `zephyrus` safely on real hardware—without breaking your system and without needing a virtual machine.

> **Before you start:** Native `nixos-rebuild` commands (`test`, `boot`, `specialisation`) require you to already be booted into NixOS (either on your main drives or on an external USB SSD). If you are still on Fedora/another Linux OS, jump to **[Section 7: Testing Before Installing NixOS](#7-testing-before-you-install-nixos-no-vm)** first. For full step-by-step instructions covering `sudo` loopback Disko, heavy online toolchain builds, desktop smoke labs, GitHub Actions CI, Hetzner burst builds, full offline USB seeding, and bare-metal checks, see [`docs/EXTENDED_VERIFICATION.md`](EXTENDED_VERIFICATION.md).

---

## 1. The Safe Testing Ladder (Quick Cheat Sheet)

Instead of running `switch` right away, walk up this ladder from **zero risk** to **permanent**:

| Step | Command | Changes running PC? | Survives reboot? | Plain-English meaning |
| :--- | :--- | :---: | :---: | :--- |
| **1. Check files** | `nix eval` / linters (see [Section 7](#7-testing-before-you-install-nixos-no-vm)) | No | No | Checks syntax, rules, and AppArmor profiles in seconds. |
| **2. Dry build** | `nixos-rebuild dry-build --flake .#<host>` | No | No | Checks if Nix can evaluate everything and shows what it *would* download or compile. |
| **3. Build only** | `nixos-rebuild build --flake .#<host>` | No | No | Builds the whole new system into `./result` without touching your running PC. |
| **4. Dry activate** | `sudo nixos-rebuild dry-activate --flake .#<host>` | No | No | Prints which background services *would* stop, start, or restart—without doing it yet. |
| **5. Live test** | `sudo nixos-rebuild test --flake .#<host>` | **Yes** | **No** | Turns the new config on **right now**, but does **not** add it to the boot menu. If anything breaks, just reboot and you are instantly back to normal. |
| **6. Next boot** | `sudo nixos-rebuild boot --flake .#<host>` | No | **Yes** | Adds the new system as the next boot choice without disturbing what you are doing now. Best for kernel, NVIDIA, and boot updates. |
| **7. Make permanent** | `sudo nixos-rebuild switch --flake .#<host>` | **Yes** | **Yes** | Turns it on right now **and** makes it the default on future reboots (`test` + `boot` combined). |

Replace `<host>` with `aevora` or `zephyrus`.

> **Always stage new files first:** Nix flakes ignore untracked files. Run `git add <new-files>` (never stage private keys or `.env` files) before any `nixos-rebuild` command.

---

## 2. Protect Your Data Before Risky Tests (`aevora`)

NixOS rollbacks undo system files (`/nix` and `/etc`), **not** personal files or app databases saved on `@home` or `/persist` (for example, an upgraded app changing its settings format, or Antigravity's writable JSON files).

Before any big update or risky test on `aevora`, take two 1-second Btrfs snapshots:

```bash
sudo snapper -c home create -d "before-test"
sudo snapper -c persist create -d "before-test"
```

If a test messes up app data, you can compare or undo it later (see [Section 8: Recovery](#8-recovery--rollback-when-something-breaks)).

---

## 3. Workflow A: Everyday Changes (Using `test`)

Use this for apps, dotfiles, Home Manager configs, Zsh/Emacs/Nvim, Hyprland/Noctalia tweaks, firewall rules, SSH config, or AppArmor profile edits.

### Step 1 — Run fast checks first
```bash
git status --short
git add <changed-or-new-files>
nix-instantiate --parse <changed-file.nix>
```

### Step 2 — Build and see what changed
```bash
nixos-rebuild build --flake .#aevora
# Optional: see exact package upgrades/removals if `nvd` is installed
nvd diff /run/current-system ./result
```

### Step 3 — Preview service restarts
```bash
sudo nixos-rebuild dry-activate --flake .#aevora
```
Read the list. Make sure no unexpected critical service is being stopped.

### Step 4 — Turn it on temporarily (`test`)
```bash
sudo nixos-rebuild test --flake .#aevora
```
- Your new settings, services, firewall rules, AppArmor profiles, and Home Manager files are now live.
- **If it breaks your screen, network, or login:** just reboot. Because `test` never wrote a boot entry, your PC automatically boots straight back into your previous working setup.

### Step 5 — Verify, then make it permanent
Run the quick checks in [Section 6](#6-quick-verification-checklist-after-a-test). Once happy:
```bash
sudo nixos-rebuild switch --flake .#aevora
rm -f result
```

> **What `test` cannot test:** New kernels (CachyOS updates), NVIDIA kernel drivers, boot/initrd settings, LUKS unlock, or `tmpfs /` wipe behavior. For those, use **Workflow B** below.

---

## 4. Workflow B: Risky & Boot-Level Changes (Using `specialisation`)

### What is a `specialisation` in plain English?
A **specialisation** is a **second, isolated boot option** built inside the same NixOS generation. It copies your entire normal setup and applies only your experimental tweaks on top.

- Your **normal default boot entry stays 100% untouched**.
- You get a separate menu item at startup (e.g., `NixOS (experiment)`) to try out the risky change on real hardware.
- If it crashes, hangs, or breaks graphics/security, just reboot and pick your normal entry.

`nix-dots` already uses this pattern for emergency recovery: `specialisation.no-apparmor` in [`modules/system/security/apparmor/default.nix`](../modules/system/security/apparmor/default.nix) and [`modules/system/security/auditd.nix`](../modules/system/security/auditd.nix) creates a boot entry with AppArmor and `auditd` turned completely off.

### When to use a `specialisation`
- Testing a new kernel, NVIDIA driver, or boot flag.
- Turning on opt-in AppArmor profiles (`ratbagd`, `ffmpeg`, `imagemagick`, `rclone`, `zathura`) or `nixDots.audit.immutable = true`.
- Trying a different `sched_ext` gaming scheduler (`scx_bpfland`, `scx_rusty`) or compositor setting.
- Testing anything that might stop your PC from booting cleanly.

### Step 1 — Add a temporary `experiment` specialisation
In [`hosts/default.nix`](../hosts/default.nix) inside the target host block (e.g., `aevora`), add a temporary block wrapped in `lib.mkIf (!config.isSpecialisation)` (this guard stops Nix from nesting specialisations forever):

```nix
({
  config,
  lib,
  ...
}:
  lib.mkIf (!config.isSpecialisation) {
    specialisation.experiment = {
      inheritParentConfig = true;
      configuration = {
        # Put ONLY the risky changes you want to test here. Examples:
        nixDots.apparmor.profileOverrides = {
          ratbagd = "enforce";
          ffmpeg = "enforce";
        };
        nixDots.audit.immutable = true;
        # nixDots.gaming.scx.scheduler = lib.mkForce "scx_bpfland";
      };
    };
  })
```

### Step 2 — Stage the boot entry (without touching your live session)
```bash
sudo nixos-rebuild boot --flake .#aevora
```
This builds both your untouched normal system and the `experiment` entry, then adds both to the `systemd-boot` menu.

### Step 3 — Try it out
- **For kernel / driver / boot / AppArmor / `auditd` changes (needs reboot):**
  1. Reboot your PC.
  2. In the `systemd-boot` menu, pick the entry labeled **`experiment`**.
  3. Log in and run the checks in [Section 6](#6-quick-verification-checklist-after-a-test).
  4. If anything goes wrong, reboot and pick your normal default entry.
- **For userspace / service-only changes (no reboot needed):**
  ```bash
  sudo nixos-rebuild test --flake .#aevora --specialisation experiment
  ```
  (Rebooting returns you to your normal system.)

### Step 4 — Promote or delete
- **If the test passed:** Move the tested options into your normal host/module config, **delete** the temporary `specialisation.experiment` block, and run `sudo nixos-rebuild switch --flake .#aevora`.
- **If the test failed:** Delete the `specialisation.experiment` block and run `sudo nixos-rebuild boot --flake .#aevora` to clean up the boot menu.

> **Keep temporary specialisations short-lived:** Every specialisation makes Nix evaluate and build an extra system copy on every rebuild, and adds another entry per generation in `/boot`. Keep only permanent rescue entries like `no-apparmor`.

---

## 5. Workflow C: Testing Impermanence (`aevora` Only)

On `aevora`, `/` lives in RAM (`tmpfs`) and is **wiped clean on every reboot**. Anything important must live in `@home` or be listed in [`hosts/aevora/preservation.nix`](../hosts/aevora/preservation.nix).

After enabling a new service or testing a new feature, check what was written to the wiped `/` root **before** you reboot:

```bash
# List regular files currently sitting on ephemeral tmpfs /
sudo find / -xdev -type f | sort
```

- **Ignore** normal generated files (like `/etc/*` symlinks, `/tmp`, `/run`).
- **Look for** new state under `/var/lib/<new-service>` or `/etc/<mutable-state>` that your app expects to remember after a reboot.
- If a service needs that folder to survive reboots, add it to [`hosts/aevora/preservation.nix`](../hosts/aevora/preservation.nix), rebuild, **reboot**, and verify the service still works cleanly on the fresh root.

---

## 6. Quick Verification Checklist (After a Test)

Run whichever sections match what you changed:

```bash
# 1. General health (should print 0 failed units)
systemctl --failed

# 2. Storage & impermanence (aevora)
findmnt / /persist /home /nix /var/log
sudo snapper list-configs
systemctl status beesd@root.service

# 3. Security: AppArmor (must show 0 complain profiles), auditd, firewall, DNS, NTS time, SSH port 47
sudo nixdots-aa-status
sudo nixdots-audit-report today
sudo nft list ruleset | head -n 30
resolvectl status
chronyc -N authdata
ss -tlnp | grep ':47'

# 4. Sandboxes (both should deny access to ~/.ssh)
bwrap-run -- ls -la ~/.ssh /run/agenix
pdftotext ~/.ssh/config - 2>&1 | head -n 3

# 5. Secrets & Git (once Phase 2 agenix is enabled)
ls -la /run/agenix ~/.ssh/id_ed25519_aahsnr_*
echo "$SSH_AUTH_SOCK" && ssh-add -l

# 6. Desktop & Brave GPU / Secret Portal
jq '.os_crypt.portal.prev_init_success' ~/.config/BraveSoftware/Brave-Browser/"Local State"

# 7. Gaming stack (aevora only)
ls -l /dev/ntsync
gamemoded -t
scxctl get
systemctl status scx_loader lactd input-remapper openrgb
```

---

## 7. Testing Before You Install NixOS (Zero-VM 6-Pillar Platform)

If you are still on Fedora/Halcyon/Bazzite (or another Linux OS) and have not installed NixOS on your internal drives yet, `nix-dots` ships a complete **6-Pillar Zero-VM Verification, Simulation & Distribution Platform** under [`nix/`](../nix/checks/default.nix) that runs locally offline and in GitHub Actions CI without ever launching a VM.

### Step 1 — Fast pure checks & formal contract provers (Pillars 1 & 2, runs in seconds)
Stage new files first (`git add -N <files>`), then run:
```bash
# Evaluate every NixOS host, check, devShell, and app without building full host closures
nix flake check --no-build

# Pillar 1: Formal Nix graph & contract provers (impermanence/preservation, Phase 2 agenix, cross-host invariants)
nix build --no-link \
  .#checks.x86_64-linux.contract-preservation \
  .#checks.x86_64-linux.contract-phase2-agenix \
  .#checks.x86_64-linux.contract-system-invariants \
  .#checks.x86_64-linux.contract-upstream-packages \
  .#checks.x86_64-linux.eval-agent-home \
  .#checks.x86_64-linux.eval-apparmor \
  .#checks.x86_64-linux.eval-security-hardening \
  .#checks.x86_64-linux.eval-gaming

# Pillar 2: Real config & policy compilers (AppArmor parser, Hyprland Lua VM, systemd security, OpenSSH, Chrony, nftables LKL, udevadm verify, Disko, JSON/NixPak, Shell scripts, Nix lint)
nix build --no-link \
  .#checks.x86_64-linux.apparmor-fast-parser \
  .#checks.x86_64-linux.hyprland-lua-runtime \
  .#checks.x86_64-linux.systemd-hardening-scores \
  .#checks.x86_64-linux.openssh-config \
  .#checks.x86_64-linux.chrony-config \
  .#checks.x86_64-linux.nftables-aevora \
  .#checks.x86_64-linux.nftables-zephyrus \
  .#checks.x86_64-linux.udev-verify \
  .#checks.x86_64-linux.disko-script-audit \
  .#checks.x86_64-linux.desktop-and-json-integrity \
  .#checks.x86_64-linux.shell-scripts \
  .#checks.x86_64-linux.nix-lint

# Heavy headless toolchain smoke checks (built automatically in CI; runnable individually locally)
# .#checks.x86_64-linux.emacs-batch-load
# .#checks.x86_64-linux.nixvim-headless
# .#checks.x86_64-linux.texlive-compile

# Optional: enter the verification devShell (alejandra, statix, deadnix, shellcheck, jq, nvd, ssh-audit, luac)
nix develop
```

Legacy scoped test commands also remain supported for quick ad-hoc checks:
```bash
nix-instantiate --parse <changed-file.nix>
alejandra <changed-file.nix>
statix check <changed-file.nix>
deadnix --fail <changed-file.nix>
nix eval --impure --file tests/agent-home-modules.nix
nix eval --impure --file tests/apparmor-profiles.nix evalChecks
nix build --no-link --impure --file tests/apparmor-profiles.nix fastParserCheck
nix eval --impure --file tests/security-hardening.nix evalChecks
nix eval --impure --file tests/gaming.nix evalChecks
```

### Step 2 — Run the Zero-VM Behavioral Linux Labs (Pillar 3)
Labs 6–8 (firewall, DoT, PIA) are listed after the table and detailed in [EXTENDED_VERIFICATION.md](EXTENDED_VERIFICATION.md#labs-6-8-firewall-dot--pia-behavioural-labs-zero-vm).

Each lab executes real binaries inside isolated Linux namespaces or loopback images—zero VMs, zero host mutations:

| Lab | Command | Root? | What it proves |
| :--- | :--- | :---: | :--- |
| **1. HM Activation & Antigravity** | `nix run .#lab-hm-activation -- --mode fast` *(or `--mode full`)* | No | Runs real Home Manager `activate` twice in a scratch `$HOME` + isolated `dbus-run-session`: proves idempotency, `0600` JSON deep-merge, `*.hm-bak` plugin cleanup, zero broken symlinks, and Node 24 `node:sqlite`. |
| **2. Sandboxes (`bwrap` / NixPak)** | `nix run .#lab-sandboxes` *(add `--include-nixpak` for full GUI wrappers)* | No | Runs real `bwrap-run` against fake `~/.ssh`/`~/.config/gh`/`~/.gemini` canaries, `--clearenv`, read-only PWD, `--pasta` loopback isolation, and AppArmor fail-closed checks. |
| **3. Isolated OpenSSH (`:47`)** | `nix run .#lab-netns-sshd` | No | Boots real OpenSSH 10.6p2 inside `unshare -Urn` on `127.0.0.1:47` using `aevora`'s exact `sshd_config`, audits with `ssh-audit` (0 critical failures), and proves root & password auth are rejected. |
| **4. Dual-LUKS2 / LVM / Btrfs Disko** | `sudo nix run .#lab-disko-loopback` | **Yes** | Runs `aevora`'s exact dual-NVMe Disko layout (LUKS2 `cryptlvm` + `cryptlvm2` → LVM `vg0` → `16G` swap + 7 Btrfs subvolumes) on sparse loopback images, tests unmount → remount (catching `nix-community/disko#1263`), and runs `systemd-tmpfiles` `+C` No-CoW checks. Also runs automatically in CI. |
| **5. Desktop / Hyprland Smoke** | `nix run .#lab-desktop-smoke -- --headless` *(or `--nested`)* | No | Verifies Hyprland, `hy3` / `scrolloverview` plugin `.so` `ldd` linkage, Noctalia v5 (`noctalia/config.toml` + `palettes/stylix.json`), and (in `--nested` mode) live `hyprctl configerrors` + `hyprctl plugins list` inside virtual `kwin_wayland`. |
| **6. Firewall (netns)** | `nix run .#lab-firewall-netns` | No | Loads the rendered `aevora`/`zephyrus`/killswitch nftables rulesets in an `unshare -Urn` namespace and probes real traffic: default-drop, SSH `:47` rate limit, guest-bridge SSH deny, IPv6/ICMP policy, killswitch reject. |
| **7. DoT (real systemd-resolved)** | `nix run .#lab-dot-resolved` | No | Runs host `systemd-resolved` against a local DoT fixture: strict DoT answers, fail-closed when DoT is down, wrong-SNI rejected, opportunistic fallback. |
| **8. PIA profile renderer** | `nix run .#lab-pia-wg-render` | No | Renders WireGuard/OpenVPN NetworkManager keyfiles from API fixtures (modes, DoT off, IPv6 blackhole, credentials handling, failure paths) and validates them with libnm. |

### Step 3 — Cache Intelligence, Online CI & Burst Builds (Pillars 4 & 5)
```bash
# Audit upstream cache misses, CachyOS kernel cache hits, and enforce the Unfree License Firewall
nix run .#closure-audit -- aevora --fail-on-kernel-miss --partition-out audit-aevora.json

# Generate PR closure diff (nvd) + hardening summary
nix run .#pr-telemetry -- --audit-aevora audit-aevora.json --out summary.md

# Optional ephemeral Hetzner Cloud burst builder (requires HCLOUD_TOKEN) for heavy full-closure builds
HCLOUD_TOKEN=... nix run .#hetzner-burst -- --host aevora --location fsn1
```
GitHub Actions ([`.github/workflows/ci.yml`](../.github/workflows/ci.yml)) automatically runs the fast check matrix (`gate-fast`), the real loopback storage lab (`lab-storage`), PR telemetry (`pr-telemetry`), and full closure builds (`closure-build-and-cache`) on pushes to `master` or manual dispatch.

### Step 4 — Air-Gapped Offline Seed & Zero-Network Proof (Pillar 6)
Build a self-contained, cryptographically signed `file://` binary cache + flake input archive on an external drive or local directory, then prove it works inside a zero-network namespace (`unshare -Urn`):
```bash
# Layer 1 (install mode): signed zstd binary cache + flake inputs + use-offline-cache.sh helper
nix run .#offline-seed -- --dest /mnt/nix-dots-cache --mode install --target aevora

# Layer 2 (dev-offline mode): also extracts & caches every Fixed-Output Derivation (FOD) for offline edits
nix run .#offline-seed -- --dest /mnt/nix-dots-cache --mode dev-offline --target all

# Fast local check seed (skips downloading unused macOS/aarch64 flake inputs)
nix run .#offline-seed -- --offline --dest /tmp/nixdots-cache --mode install --target checks

# Prove air-gapped evaluation inside a zero-network namespace (0 external network interfaces)
nix run .#lab-offline-proof -- /tmp/nixdots-cache
```

### Step 5 — Full real-hardware rehearsal on an external USB-C / NVMe SSD (`lib.mkAevoraUsb`)
Containers share your current host kernel, so on Fedora/Halcyon they cannot test the CachyOS kernel, NVIDIA RTX 2080 Ti drivers, Wayland portals, or AppArmor kernel hooks. `nix-dots` ships a built-in safe USB rehearsal factory ([`nix/lib/aevora-usb-disko.nix`](../nix/lib/aevora-usb-disko.nix) exposed as `self.lib.mkAevoraUsb`) that **refuses at evaluation time** any device path that does not start with `/dev/disk/by-id/usb-` and sets `boot.loader.efi.canTouchEfiVariables = false` so your motherboard's EFI entries stay untouched:
1. Plug in a spare external USB-C/NVMe SSD (128 GB+ is plenty) and find its `/dev/disk/by-id/usb-...` path.
2. Build or install using `lib.mkAevoraUsb { usbDevice = "/dev/disk/by-id/usb-<your-ssd>"; }` (which mirrors `aevora`'s exact ephemeral `tmpfs` `/`, LUKS2 → LVM `vg0` → 7 Btrfs subvolumes, `preservation`, gaming stack, and USB initrd modules `xhci_pci`, `usb_storage`, `uas`).
3. Follow [`docs/INSTALL_RUNBOOK.md`](INSTALL_RUNBOOK.md) targeting only that external SSD.
4. Reboot, press your BIOS boot menu key (`F11`/`F12`), and boot from the external SSD.
5. You are now running real NixOS on your real CPU, RTX 2080 Ti, 4K monitor, Wi-Fi, Bluetooth, and printer—and can run **Workflows A, B, C, and Section 6** above before ever wiping your internal drives.

---

## 8. Recovery & Rollback (When Something Breaks)

| What went wrong | How to recover in 30 seconds |
| :--- | :--- |
| **`nixos-rebuild test` broke your live session** | Just reboot. No boot entry was saved, so you automatically boot back into your previous working generation. |
| **`switch` or `boot` broke startup / login / Hyprland** | Reboot → in the `systemd-boot` menu, pick the previous numbered generation (`aevora` keeps 30, `zephyrus` keeps 15). Once logged in, run `sudo nixos-rebuild switch --rollback`. |
| **AppArmor or `auditd` blocked boot or a critical service** | Reboot → in `systemd-boot`, pick **`no-apparmor`**. This boots cleanly with AppArmor and `auditd` completely disabled so you can fix the config and rebuild. |
| **A `specialisation.experiment` boot entry failed** | Reboot → pick your normal default entry in `systemd-boot`, then remove the `experiment` block. |
| **A test corrupted files in `@home` or `/persist` (`aevora`)** | List snapshots with `sudo snapper -c home list` (or `-c persist`), inspect changes with `sudo snapper -c home status <pre>..0`, and restore individual files from `/.snapshots/` or revert with `sudo snapper -c home undochange <pre>..0`. |
