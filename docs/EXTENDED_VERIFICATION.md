# `nix-dots` — Extended Verification Guide (`sudo`, Online Cache & Target Hardware)

Step-by-step instructions for every zero-VM verification task that requires **`sudo`/root privileges**, **high-bandwidth online binary caches** (or GitHub Actions / Hetzner burst), or **real target hardware** (external USB SSD / bare metal).

> **Verification status snapshot:**
> - **Already verified locally (`PASS`):** `closure-audit --fail-on-kernel-miss` (`aevora` & `zephyrus`, both CachyOS kernel cache `HIT`), `pr-telemetry`, `devShells.default` + `flake-checker` + `nix-fast-build` (21/22 checks including `emacs-batch-load` & `nixvim-headless`), `lab-desktop-smoke --headless` (Hyprland 0.57.0 + `hy3` + `scrolloverview` + Noctalia 5.6.0), `hetzner-burst --help`, `offline-seed` (`checks` + Layer 2 FOD extraction/copy), and `lab-offline-proof` (`unshare -Urn`).
> - **Remaining for user / CI / target hardware:** `lab-disko-loopback` (`sudo`), `texlive-compile` (~1.9 GiB download), `lab-desktop-smoke --nested` (requires `kwin_wayland`), `lab-hm-activation --mode full` & `lab-sandboxes --include-nixpak`, full host `toplevel` builds (CI / `hetzner-burst` / local), full host USB seed, and bare-metal / USB SSD hardware checks.

> **Related docs:**
> - [`docs/TESTING.md`](TESTING.md) — Everyday local offline checks, `nixos-rebuild test`/`specialisation` ladder, and recovery.
> - [`docs/Instructions.md`](Instructions.md) — Full repository, security, secrets, CI, and operations handbook.
> - [`docs/INSTALL_RUNBOOK.md`](INSTALL_RUNBOOK.md) — Bare-metal dual-NVMe Disko install steps.

---

## 0. Shared Prerequisites (Non-NixOS Host / Online Cache Setup)

Before running any command below from a non-NixOS Linux host (Fedora / Bazzite / Halcyon) or NixOS Live ISO:

1. **Ensure new files are visible to Nix flakes** (never stage plaintext private keys or `.env` files):
   ```bash
   git status --short
   git add -N <new-files>
   ```
2. **Export `NIX_CONFIG` with all 7 active upstream substituters** (matches [`modules/system/nix/default.nix`](../modules/system/nix/default.nix) and [`.github/workflows/ci.yml`](../.github/workflows/ci.yml)) so Nix downloads pre-built packages instead of compiling the CachyOS kernel, Emacs, Nixvim, Hyprland, or Qt6 from source:
   ```bash
   export NIX_CONFIG='
   extra-substituters = https://cache.nixos.org https://install.determinate.systems https://nix-community.cachix.org https://nixpkgs-unfree.cachix.org https://yazi.cachix.org https://cache.numtide.com https://cache.lantian.pub/lantian
   extra-trusted-public-keys = cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY= nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs= nixpkgs-unfree.cachix.org-1:hqvoInulhbV4nJ9yJOEr+4wxhDV4xq2d1DK7S6Nj6rs= cache.flakehub.com-3:hJuILl5sVK4iKm86JzgdXW12Y2Hwd5G07qKtHTOcDCM= yazi.cachix.org-1:Dcdz63NZKfvUCbDGngQDAZq6kOroIrFoyO064uvLh8k= niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g= lantian:WVGO7vsRMSEN+h7Lp7kv6SAmrkEXgUGbbXm7jMDjBuQ=
   '
   ```
3. **Always run from the repo root** (`/home/ahsan/Git/configs/nix-dots` or its physical path `/var/home/ahsan/Git/configs/nix-dots`; all `nix/` scripts normalize symlinks via `realpath`).

---

## 1. Lab 4: Dual-LUKS2 / LVM `vg0` / 7-Subvolume Btrfs Storage Lab (Requires `sudo`)

Tests `aevora`'s real [`hosts/aevora/disko.nix`](../hosts/aevora/disko.nix) layout against two temporary sparse loopback files (`4 GiB` + `2 GiB`) using [`nix/labs/disko-loopback.sh`](../nix/labs/disko-loopback.sh) and [`nix/lib/mkDiskoLoopback.nix`](../nix/lib/mkDiskoLoopback.nix) — zero VMs and zero writes to real disks.

### Safety Requirements
- **Run only ONE instance at a time:** Both instances target `/dev/mapper/cryptlvm`, `/dev/mapper/cryptlvm2`, and LVM volume group `vg0`. The script enforces a non-blocking `flock` lock (`/tmp/nixdots-lab-disko-loopback.lock`) so concurrent launches fail fast instead of racing.
- **Host collision guard:** The script aborts immediately if your host already has `/dev/mapper/cryptlvm`, `/dev/mapper/cryptlvm2`, or an active `vg0` volume group.
- **Mounted strictly under `$TMPDIR`:** Sets `disko.rootMountPoint` to a fresh `/tmp/nixdots-lab-disko.XXXXXX/mnt` directory so `/mnt` on your host is never touched.

### Run Command
```bash
sudo env "PATH=$PATH" "NIX_CONFIG=$NIX_CONFIG" "$(command -v nix)" run .#lab-disko-loopback
```

### What It Verifies
1. **Phase A (`destroy,format,mount`):** GPT partitioning, `vfat` ESP (`fmask=0077,dmask=0077`), dual LUKS2 containers (`cryptlvm` + `cryptlvm2`, `argon2id`, `aes-xts-plain64`), LVM `vg0` spanning both encrypted PVs (`swap` + `root` LVs), `tmpfs /`, and all 7 Btrfs subvolumes (`@home`, `@nix`, `@persist`, `@log`, `@tmp`, `@persist-snapshots`, `@home-snapshots`) with `compress=zstd:3`, `noatime`, and `nosuid,nodev` on `@tmp`.
2. **Phase B (unmount → close → remount):** Unmounts everything, deactivates `vg0`, closes both LUKS containers, then runs Disko's `mountScript` alone to catch multi-LUKS remount regressions (`nix-community/disko#1263`).
3. **Phase C (`systemd-tmpfiles`):** Runs `systemd-tmpfiles --root="$MNT" --create` against the live Btrfs tree and verifies nested Btrfs subvolumes (`v`) and `+C` No-CoW attributes via `lsattr -d`.
4. **Automatic teardown:** `EXIT` trap unmounts `$MNT`, disables test swap, deactivates `vg0`, closes `cryptlvm`/`cryptlvm2`, detaches loop devices, and removes the temp directory.

### Expected Output
Ends with:
```text
LAB_DISKO_LOOPBACK_OK
```

### Manual Cleanup (Only If Killed With `SIGKILL` Mid-Run)
```bash
# Inspect any leftover mount/loop devices first
findmnt | grep nixdots-lab-disko || true
losetup -a | grep nixdots-lab-disko || true

# Clean up in reverse order (only if your host does NOT use vg0/cryptlvm!)
sudo umount -R /tmp/nixdots-lab-disko.*/mnt 2>/dev/null || true
sudo swapoff /dev/vg0/swap 2>/dev/null || true
sudo vgchange -an vg0 2>/dev/null || true
sudo cryptsetup close cryptlvm 2>/dev/null || true
sudo cryptsetup close cryptlvm2 2>/dev/null || true
# Detach specific leftover loop devices shown by `losetup -a`:
# sudo losetup -d /dev/loopX /dev/loopY
```

> **CI alternative:** This exact lab runs automatically on every PR and push in [`.github/workflows/ci.yml`](../.github/workflows/ci.yml) (`lab-storage` job).

---

## 2. Heavy Headless Toolchain Checks (Requires Online Cache)

Defined in [`nix/checks/artifacts/toolchains.nix`](../nix/checks/artifacts/toolchains.nix). Each builds the real `aevora` toolchain derivation and executes a headless functional smoke test inside the Nix build sandbox. (`emacs-batch-load` and `nixvim-headless` are already verified locally; `texlive-compile` downloads ~1.9 GiB and is best run on a fast connection or GitHub Actions CI.)

```bash
# 1. Custom Emacs 31 + upstream Git Elisp + ar-emacs-config (LSP_USE_PLISTS=true)
nix build --no-link --print-build-logs .#checks.x86_64-linux.emacs-batch-load

# 2. Declarative Nixvim headless startup & Lua runtime check
nix build --no-link --print-build-logs .#checks.x86_64-linux.nixvim-headless

# 3. Custom Nixpkgs + CTAN tlnet TeX Live real pdflatex PDF compile
nix build --no-link --print-build-logs .#checks.x86_64-linux.texlive-compile
```

### What Passes
- `emacs-batch-load`: `early-init.el` + `init.el` + `(require 'org)` load cleanly under `emacs --batch` (`EMACS_BATCH_OK`).
- `nixvim-headless`: `nvim --headless` initializes cleanly with zero Lua startup errors (`NIXVIM_HEADLESS_OK`).
- `texlive-compile`: `pdflatex -interaction=nonstopmode -halt-on-error` produces a non-empty `smoke.pdf` using `amsmath` + `hyperref`.

---

## 3. Lab 5: Desktop, Hyprland Plugins & Noctalia v5 Smoke Lab (Requires Online Cache)

Defined in [`nix/labs/desktop-smoke.sh`](../nix/labs/desktop-smoke.sh). Builds `aevora`'s real `Hyprland`, configured plugins (`hy3`, `hyprland-scroll-overview` / `scrolloverview`), `hyprland.lua`, and Noctalia v5 shell. (`--headless` is already verified locally; `--nested` requires `kwin_wayland` + `/dev/dri/renderD*`.)

### Mode B — Headless (No GPU Required; Works Over SSH / CI)
```bash
nix run .#lab-desktop-smoke -- --headless
```
- Confirms `hy3.so` and `scrolloverview.so` exist and have zero unresolved shared libraries (`ldd`).
- Builds `programs.noctalia.package` and validates generated `noctalia/config.toml` (Python `tomllib`) and `noctalia/palettes/stylix.json` (`jq empty`).
- Expected output: `LAB_DESKTOP_SMOKE_OK (mode=headless)`.

### Mode A — Nested Virtual Wayland Compositor (Local Linux Desktop With GPU Render Node)
Requires readable/writable `/dev/dri/renderD*` and `kwin_wayland` installed on your host (e.g., KDE / Bazzite / Halcyon):
```bash
nix run .#lab-desktop-smoke -- --nested --screenshot /tmp/nixdots-hypr.png
```
- Launches headless `kwin_wayland --virtual --no-lockscreen` (`1920x1080`).
- Starts real `Hyprland` nested (`AQ_BACKEND=wayland`) with `aevora`'s `hyprland.lua` + `no_hardware_cursors = true`.
- Asserts empty `hyprctl configerrors`, asserts both `hy3` and `scrolloverview` are loaded in `hyprctl plugins list`, and captures a `grim` PNG screenshot to `/tmp/nixdots-hypr.png`.
- Expected output: `LAB_DESKTOP_SMOKE_OK (mode=nested)`.

---

## Labs 6–8: Firewall, DoT & PIA Behavioural Labs (Zero VM)

All three run unprivileged (`unshare --user --map-root-user …`) and need no sudo, no network and no VM. They render the **real** module output via `nix eval --offline` (only `modules/system/network`, `printing`, `secrets`, `openssh`, `virtualization/qemu.nix` and the Podman forward rules are evaluated, so each run takes seconds). Run them from the repo root; when launched from an agent sandbox use a runner that permits `unshare`.

### Lab 6: `nix run .#lab-firewall-netns` ([`nix/labs/firewall-netns.sh`](../nix/labs/firewall-netns.sh))
Loads the aevora, zephyrus and aevora+PIA-killswitch rulesets **verbatim** into a private "host" netns and wires veth peers for **LAN**, **WAN** (including `9.9.9.9` and off-tunnel `10.0.0.243`), libvirt **`virbr0`**, **`podman0`** and a VPN link (**`proton0`**). Asserts: LAN reaches SSH `:47` (v4 + IPv6 ULA) and mDNS `udp/5353` while WAN is silently dropped; `virbr0`/`podman0` guests and commercial VPN peers (`proton0`) cannot reach host SSH or mDNS, while `virbr0` gets DNS/DHCP and NAT forwarding; lateral `virbr0`↔`podman0` inter-bridge forwarding and LAN↔WAN forwarding are dropped; ICMP echo unanswered; per-IP SSH rate limit (`ssh_ratelimit_v4` bounded set populated via `update`, other sources unaffected); aevora egress `:53`/`:853` guard (rejects physical/LAN `:53`, forwarded VM/container `:53`, unpinned DoT `tcp/853`, and off-tunnel DoQ `udp/853`, allows `lo`, `virbr0`, VPN ifaces and pinned DoT `9.9.9.9:853/tcp`); zephyrus has no guard; the killswitch rejects non-tunnel host and forwarded egress (TCP reset on TCP, IPv6 included), rejects `udp/1337` before `@pia_endpoints_v4` is populated and to non-allowlisted WAN IPs after, rejects unpinned DoT `:853` and off-tunnel PIA DNS (`10.0.0.243`), while tunnel, LAN, allowlisted `@pia_endpoints_v4` `udp/1337`, `meta skgid 612`, and pinned DoT (`9.9.9.9:853`) stay open. `nft log` does not emit in a non-init netns (verify log lines live).

### Lab 7: `nix run .#lab-dot-resolved` ([`nix/labs/dot-resolved.sh`](../nix/labs/dot-resolved.sh))
Runs the host's real `systemd-resolved` (needs `/usr/lib/systemd/systemd-resolved` or `RESOLVED_BIN_OVERRIDE`, plus a `/etc/subuid` range for `unshare --map-auto`) with the rendered aevora/zephyrus `resolved.conf` against a local fixture impersonating Quad9/Cloudflare (addresses on `lo`, throw-away CA, SNI-matching certificate). Asserts: `DNSSEC=false` (upstream DoT validates); strict mode resolves over DoT; the `vpn-dns-fanout` NM dispatcher creates/removes `0644` `/run/systemd/resolved.conf.d/90-vpn-no-global-routing.conf` (`Domains=`) on `wgpia0` `up`/`down` and OpenVPN `vpn-up`/`vpn-down` (ignoring `eth0 up`), and `systemd-resolved` reloads cleanly via `SIGHUP` and resumes DoT resolution after disconnect; strict **fails closed** when only plaintext DNS exists; strict **rejects a wrong-SNI certificate**; opportunistic mode falls back to plaintext and prefers DoT when available. The `connection-vpn-dot` per-link exemption needs NetworkManager and cannot run here — check live with `resolvectl status wgpia0`.

### Lab 8: `nix run .#lab-pia-wg-render` ([`nix/labs/pia-wg-render.sh`](../nix/labs/pia-wg-render.sh))
Runs `pia-refresh` against fixture JSON (no network) and asserts the generated profiles: `0600`, WireGuard endpoint/keepalive/`allowed-ips = 0.0.0.0/0;::/0;`, dummy ULA address for the IPv6 blackhole, `dns-over-tls=0`, `autoconnect=false`, primary+secondary PIA DNS with `dns-search=~.;`, OpenVPN remote/cipher/auth/`ignore-auto-dns=false`, `GLib.KeyFile`-escaped credentials (spaces + backslashes), deterministic UUIDs, no temp files left, OpenVPN fallback rendering on token failure, rejection of non-`OK` or malformed `addKey` replies, empty/single-quote passwords, unknown regions, and missing credentials. When PyGObject/`libnm` is available it also validates both profiles with NetworkManager's own parser ([`nix/labs/nm-keyfile-verify.py`](../nix/labs/nm-keyfile-verify.py)).

---

## 4. Full-Closure Behavioral Labs (Requires Online Cache)

Run the full-closure modes of Labs 1 and 2 after upstream binaries are cached:

```bash
# Lab 1 (full): Builds & activates the complete host Home Manager activationPackage twice in a fake $HOME
nix run .#lab-hm-activation -- --mode full --host aevora
nix run .#lab-hm-activation -- --mode full --host zephyrus

# Lab 2 (with NixPak): Also builds all 12 NixPak GUI wrappers and verifies 0 hardcoded .ssh / /run/agenix binds
nix run .#lab-sandboxes -- --include-nixpak
```

Expected outputs:
- `LAB_HM_ACTIVATION_OK (mode=full, host=aevora)` / `LAB_HM_ACTIVATION_OK (mode=full, host=zephyrus)`
- `LAB_SANDBOXES_OK (include_nixpak=1)`

---

## 5. Closure Audit, CachyOS Kernel Guard & Full Host Toplevel Builds (Online / CI)

### Step A — Check Upstream Cache Hits & Unfree License Firewall First
Run [`nix/cache/closure-audit.py`](../nix/cache/closure-audit.py) before any heavy build so you never accidentally burn hours compiling `linux-cachyos` from source:

```bash
nix run .#closure-audit -- aevora --fail-on-kernel-miss --partition-out /tmp/aevora-audit.json
nix run .#closure-audit -- zephyrus --fail-on-kernel-miss --partition-out /tmp/zephyrus-audit.json

# Optional: render a Markdown summary table
nix run .#pr-telemetry -- \
  --audit-aevora /tmp/aevora-audit.json \
  --audit-zephyrus /tmp/zephyrus-audit.json \
  --out /tmp/telemetry.md
cat /tmp/telemetry.md
```
- Add `--empty-store` to calculate the exact upstream-delta against an empty throwaway store.
- Exit code `3` means `cache.lantian.pub/lantian` does not currently have your locked `linux-cachyos` derivation — wait for cache propagation, bump `nix-cachyos-kernel`, or use Hetzner burst (Section 6).
- **Unfree rule:** Anything under `custom_unfree` (`nvidia-open`, Steam, Brave, Obsidian, Zoom, Antigravity, ONLYOFFICE, TickTick, HPLIP plugin) must **only** be uploaded to a private cache (`niks3`/R2, FlakeHub Cache, LAN Harmonia, or USB `file://`), never to a public Cachix cache.

### Step B — Preferred: Build Full Host Closures in GitHub Actions CI
[`.github/workflows/ci.yml`](../.github/workflows/ci.yml) runs the complete 4-stage pipeline (`gate-fast` → `lab-storage` → `pr-telemetry` → `closure-build-and-cache` with 75–129 GiB compressed Btrfs `/nix` via `wimpysworld/nothing-but-nix@main`):

- **Triggers for Stage 4 (`closure-build-and-cache`):**
  1. Push to `master`, **or**
  2. Add the `build-full` label to any PR, **or**
  3. Trigger manually via GitHub UI (**Actions → Zero-VM Verification & Closure CI → Run workflow**, `build_full_closures = true`) or `gh`:
     ```bash
     gh workflow run ci.yml -f build_full_closures=true -f fail_on_kernel_miss=true
     ```
- **Optional private binary cache push** (see [`docs/Instructions.md`](Instructions.md#one-time-github-repository-settings-for-ci-auto-merge--private-binary-caches)):
  - **`niks3` + Cloudflare R2 / S3:** Configure repo Variable `NIKS3_SERVER_URL` and Secret `NIKS3_AUTH_TOKEN`.
  - **FlakeHub Cache:** Configure repo Variable `FLAKEHUB_CACHE_ENABLED=true` and FlakeHub OIDC.

### Step C — Optional: Local Full Toplevel Build (High Disk Usage — 60+ GiB Free Recommended)
Only run locally if you explicitly want full host closures in your local `/nix/store` (e.g., before exporting a full offline USB seed in Section 7):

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

## 6. Ephemeral Hetzner Cloud Burst Builder (`hetzner-burst`, Requires `HCLOUD_TOKEN`)

Defined in [`nix/infra/hetzner-burst/burst-build.sh`](../nix/infra/hetzner-burst/burst-build.sh). Useful when you want fast remote `x86_64` compilation (e.g., kernel cache miss or large custom builds) without paying for a 24/7 server.

### Run Command
```bash
# Never commit HCLOUD_TOKEN to Git!
export HCLOUD_TOKEN="<your-hetzner-cloud-api-token>"

# Build aevora toplevel on an ephemeral cpx42 (8 vCPU / 16 GB RAM) in Falkenstein
nix run .#hetzner-burst -- --host aevora --location fsn1

# Build zephyrus, or pick a larger server type (e.g. cx43, cpx52, ccx33)
nix run .#hetzner-burst -- --host zephyrus --server-type cx43 --location nbg1

# Optional: push built outputs directly to your private niks3/R2 cache before teardown
NIKS3_SERVER_URL="https://cache.example.com" \
NIKS3_AUTH_TOKEN="<your-niks3-token>" \
  nix run .#hetzner-burst -- --host aevora --server-type cpx52 --push-niks3
```

### What It Does & Orphan Safety
- Generates an ephemeral Ed25519 SSH key, provisions a server labeled `nix-dots-ephemeral=true`, bootstraps Determinate Nix, writes all 7 upstream substituters to `/etc/nix/nix.custom.conf`, dispatches `nix build --max-jobs 0 --builders ssh-ng://...` with `builders-use-substitutes = true`, and deletes both the server and SSH key in an `EXIT` trap (`HETZNER_BURST_OK`).
- If your local terminal or network dies mid-build, sweep any leftover servers immediately:
  ```bash
  HCLOUD_TOKEN="<token>" nix run .#hetzner-burst -- --sweep-orphans
  ```

---

## 7. Full Air-Gapped Offline USB Seed (Requires Online Cache First)

Defined in [`nix/cache/offline-seed.py`](../nix/cache/offline-seed.py) and [`nix/cache/offline-proof.sh`](../nix/cache/offline-proof.sh). Run this while online to populate a cryptographically signed `file://` binary cache on an external drive (64–128 GB+ recommended for full host closures):

```bash
DEST="/mnt/usb/nix-dots-cache"

# Layer 1 (install mode): signed zstd cache of full aevora closure + diskoScript + evaluated flake inputs
nix run .#offline-seed -- \
  --skip-cross-arch-archive \
  --dest "$DEST" \
  --mode install \
  --target aevora

# Layer 2 (dev-offline mode): ALSO extracts & caches every Fixed-Output Derivation (FOD)
# so you can edit .nix files and rebuild 100% air-gapped later
nix run .#offline-seed -- \
  --skip-cross-arch-archive \
  --dest "$DEST" \
  --mode dev-offline \
  --target all

# Verify zero-network air-gapped eval & build inside `unshare -Urn` (0 external network interfaces)
nix run .#lab-offline-proof -- "$DEST"
```

### Using the Seed on a NixOS Live ISO / Air-Gapped Machine
`offline-seed` generates `"$DEST/use-offline-cache.sh"` pre-configured with `substituters` and your generated `trusted-public-keys`:
```bash
"$DEST/use-offline-cache.sh" nix build --offline --no-link \
  .#nixosConfigurations.aevora.config.system.build.toplevel
```

> **Security note:** Keep `"$DEST/keys/nix-dots-local.sec"` (`0600`) strictly private on your build host or offline key drive; only `"$DEST/keys/nix-dots-local.pub"` is needed on target machines.

---

## 8. Real Target Hardware Verification (External USB SSD & Bare Metal)

Non-VM software labs share your current host kernel (Fedora/Halcyon), so **kernel, GPU, firmware, LUKS initrd unlock, and live LSM behavior** can only be verified on real target hardware.

### Step A — Zero-Risk Pre-Wipe Rehearsal on an External USB-C / NVMe SSD (`lib.mkAevoraUsb`)
[`nix/lib/aevora-usb-disko.nix`](../nix/lib/aevora-usb-disko.nix) mirrors `aevora`'s exact `tmpfs /`, LUKS2 (`argon2id`/`aes-xts-plain64`), LVM `vg0`, 7 Btrfs subvolumes, `preservation`, and gaming stack on **one external USB disk**, while:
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
   nix eval --impure --raw --expr "
     let f = builtins.getFlake \"path:${REPO_REAL}\";
     in (f.lib.mkAevoraUsb {
       usbDevice = \"/dev/disk/by-id/usb-<YOUR-USB-ID>\";
     }).config.system.build.toplevel.drvPath
   "
   ```
3. Boot a NixOS Live USB, attach your private binary cache (or offline USB seed from Section 7), and install strictly to that external SSD following [`docs/INSTALL_RUNBOOK.md`](INSTALL_RUNBOOK.md).
4. Reboot, press your motherboard's one-time boot menu key (`F11` / `F12`), and boot from the external USB SSD.

### Step B — Bare-Metal Hardware & Runtime Checklist (After Booting USB SSD or Real Install)
Run these checks directly inside booted NixOS (`aevora` or `zephyrus`):

```bash
# 1. Boot, kernel, and systemd health (must print 0 failed units)
uname -r                                   # verify linux-cachyos-latest-lto-x86_64-v3
systemctl --failed

# 2. Ephemeral tmpfs / & Btrfs persistence (aevora)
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

# 5. Gaming stack (aevora only)
ls -l /dev/ntsync
gamemoded -t
scxctl get
systemctl status scx_loader lactd input-remapper openrgb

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
