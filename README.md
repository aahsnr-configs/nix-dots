# nix-dots

My NixOS and Home Manager flake for two `x86_64-linux` machines (`aevora` and `zephyrus`, user `ahsan`).

## Machines

| Host | Hardware | Disk layout | Notes |
| :--- | :--- | :--- | :--- |
| `aevora` | Intel 13th-gen, RTX 2080 Ti | 2x NVMe -> LUKS2 -> LVM `vg0` (16 GiB swap + Btrfs) + 4 GiB `tmpfs` `/` | 4K@60 at `2.0x` (`HDMI-A-1`), `tuned-ppd`, strict DoT/DNS egress rules, LACT + OpenRGB, `max-jobs = 2` |
| `zephyrus` | ROG Zephyrus G14 GA401 (AMD + RTX 3050 Ti) | 1x NVMe -> LUKS2 -> LVM `vg0` (16 GiB swap + Btrfs) + 4 GiB `tmpfs` `/` | `2560x1440` `auto` scale (`eDP-1`), `power-profiles-daemon`, Optimus iGPU-first rules, AC-only `beesd` & upgrades, `max-jobs = 1` |

## What I run

- **Desktop:** Hyprland (tracks upstream git `main` from `github:hyprwm/Hyprland` with `https://hyprland.cachix.org` binary caching, updated via `nix flake update`, never installed from `nixpkgs`; 6 persistent `papyrus` workspaces with unified 185 ms animations and per-event smooth Bezier curves; `papyrus` unified C++ plugin with 37% width-capped centered shrinking tabbed group bars, nested depth width/color step-down, and per-tab Stylix accents, `papyrus-tree` hy3-parity recursive tree/tab/overview, and Niri-inspired `leftscroll`; `hyprswhkd` 1-1 `baskerville/sxhkd` v0.6.3 parity plugin + unprivileged companion `hyprswhkd` CLI/signal proxy; unified `modules/home/hypr/binds.nix`; monitor-centered sign-in popups for Brave/Zen/Schizofox and website file-chooser dialogs; plus `pyprland` with compositor-native focus guard) with Noctalia Shell v5 (top bar with 6 abstract geometric workspace icons, macOS-style `global-menu`, compact `system-monitor`, host-balanced QoL capsules, and 25 flake-pinned community plugins — `agy`, `calculator`, `containers`, `crashes`, `default-apps`, `desktop-launcher`, `drive-health`, `eyecare`, `file-search`, `git_companion`, `home-drawer`, `global-menu`, `nix-monitor`, `nix-search`, `printers`, `todoist-manager`, `syncthing`, `system-monitor`, `tailscale`, `todoist`, `topgrade-wrapper`, `vpn-manager`, `vscode`, `web-launcher`, `web-search` — alongside official plugins and local `nixdots/keybinds` on `Super + /`; bottom dock with launcher button), Noctalia Greeter, and slim-toolbar Luciole (600×800 floating, height-clamped on smaller screens). Frosted glass blur across bar, dock, panels, lockscreen, greeter, and browsers (native chrome-only blur in Zen Browser; subtle opacity blur with video-site opaque exemptions in Brave and Schizofox); Stylix (`velvet-chrome`) for colors, Stylix-recolored Papirus icons/folders (with detached dark symbolic icons, preserving brand app logos), and exact `10.5 pt` (`14.0 px`) GTK/dconf `JetBrainsMono Nerd Font` alignment across Noctalia bar, dock, launcher, Settings, and Luciole.
- **System & storage:** `nix-cachyos-kernel` LTO (`x86_64-v3`), Disko-managed LUKS2/LVM/Btrfs with ephemeral `tmpfs` root via `preservation`, plus Snapper and `beesd`.
- **Security:** Enforcing AppArmor (`<abi/5.0>`), NixPak for GUI apps, Bubblewrap wrappers for CLI tools, `auditd`, `nftables` + DoT, ClamAV, and `agenix` for secrets.
- **Dev & VM tools:** `emacs-igc-pgtk` (with `emacs-jupyter`), NvChad v2.5 Nixvim IDE (real NvChad UI v3.0 + Base46 v3.0 with Stylix theme, Blink, Telescope, NvimTree, Trouble, Aerial, Grug-Far, Overseer, Diffview, LazyGit, Flash, Dropbar, Harpoon, 17 native LSPs incl. Web/TS & `harper_ls`, Nix [`nixd` flake/NixOS/HM/Nixvim options, `alejandra`, `statix`, `deadnix`, `manix`, `nix repl`], Python [`basedpyright`, `ruff`, `venv-selector`, `dap-python`, `pytest`, `iron` REPL, `neogen`], Bash [`bashls`, `shellcheck`, `shfmt`, `bats`, `iron` REPL, auto-`chmod +x`], LaTeX [`VimTeX` Wayland `zathura_simple` + `lualatex`, `texlab`, `harper_ls`, `tex-fmt`, `bibtex-tidy`, `luasnip-latex-snippets`, `blink-cmp-latex`, `nabla`], Markdown & writing [`render-markdown`, `bullets`, `img-clip`, `otter`, `twilight`, `blink-cmp-spell`/`blink-emoji`, `pandoc`], DAP, Neotest, plus integrated QoL: Snacks bigfile/scroll/input, Tiny Inline Diagnostics, Illuminate, Rainbow Delimiters, Yanky, TreeSJ, Cloak, Dial, Guess-Indent, Zen Mode, Smart Splits), VS Code, CTAN-pinned TeX Live, Antigravity + Kilo Code CLI + shared `mcp-nixos` + pinned skills, QEMU/KVM, and rootless Podman/Distrobox. VirtualBox is left off by default to avoid local rebuilds.

## Repo layout

- [`flake.nix`](flake.nix) / [`flake.lock`](flake.lock): inputs, caches, hosts, checks, dev shell, helper apps
- [`hosts/`](hosts/): per-machine configs, Disko specs, hardware configs, and `preservation` lists
- [`modules/system/`](modules/system/): shared NixOS modules (kernel, storage, networking, security, gaming, `agenix`, greeter)
- [`modules/home/`](modules/home/): Home Manager modules (`hypr`, `noctalia`, `emacs`, `nvim`, `vscode`, `texlive`, `antigravity`, `herdr`, `kilocode`, `mcp`, `skills`, `nixpak`, `bwrap`, `git`, `scripts`)
- [`pkgs/`](pkgs/) & [`overlays/`](overlays/): pinned overrides (`brave`, `brave-origin`, `vscode`) and update script
- [`nix/`](nix/) & [`tests/`](tests/): host builder (`nix/lib/mkHost.nix`), checks (`nix/checks/`), cache audit (`nix/cache/`), eval tests
- [`secrets.nix`](secrets.nix): `agenix` recipient keys

## Fresh install (NixOS 25.11+ Live ISO)

Boot the Graphical or Minimal ISO in UEFI mode with Secure Boot off. Back up anything you care about first; Disko wipes the target NVMe drives.

### 1. Network and root shell

On the graphical ISO, close Calamares and open a terminal. On the minimal ISO, bring up Ethernet or run `nmtui` for Wi-Fi. Then check UEFI/network and switch to root:

```bash
[ -d /sys/firmware/efi/efivars ] && echo "UEFI OK" || echo "ERROR: reboot in UEFI mode"
ping -c 1 cache.nixos.org
sudo -i
```

If GitHub rate-limits you on a shared IP (`403`), auth once with `gh`:

```bash
nix-shell -p gh --run 'gh auth login -h github.com -p https -w'
export NIX_CONFIG="access-tokens = github.com=$(nix-shell -p gh --run 'gh auth token')"
```

### 2. Clone the repo and check disk IDs

```bash
git clone https://github.com/aahsnr-configs/nix-dots.git /tmp/nix-dots
cd /tmp/nix-dots
ls -1 /dev/disk/by-id/nvme-*_1
```

Make sure the printed `/dev/disk/by-id/nvme-..._1` paths match [`hosts/aevora/disko.nix`](hosts/aevora/disko.nix) or [`hosts/zephyrus/disko.nix`](hosts/zephyrus/disko.nix) before continuing.

### 3. Partition and mount with Disko

Run the command for your machine. On `aevora`, enter the same LUKS passphrase for both drives so initrd only asks once.

`aevora`:

```bash
nix --extra-experimental-features "nix-command flakes" run --no-write-lock-file .#disko -- \
  --mode destroy,format,mount ./hosts/aevora/disko.nix
```

`zephyrus`:

```bash
nix --extra-experimental-features "nix-command flakes" run --no-write-lock-file .#disko -- \
  --mode destroy,format,mount ./hosts/zephyrus/disko.nix
```

### 4. Temporary login password (Phase 1)

Since `/` is `tmpfs` and the repo starts with `nixDots.secrets.enable = false`, drop a temporary yescrypt hash under `/persist` (skip this step if you are [reinstalling with existing `agenix` secrets](#reinstalling-with-existing-agenix-secrets)):

```bash
install -d -m 0700 /mnt/persist/passwords
mkpasswd -m yescrypt > /mnt/persist/passwords/ahsan
chmod 600 /mnt/persist/passwords/ahsan
test -s /mnt/persist/passwords/ahsan && echo "Password hash saved"
```

Then add this line right before the closing `}` of `/tmp/nix-dots/hosts/<host>/configuration.nix`:

```nix
  users.users.ahsan.hashedPasswordFile = "/persist/passwords/ahsan";
```

### 5. Install NixOS

`TMPDIR=/mnt/tmp` keeps large builds off the 4 GiB `tmpfs` root, and the extra flags wire up all binary caches (`cache.numtide.com?priority=50` stays below `cache.nixos.org`).

`aevora`:

```bash
rm -f /root/.cache/nix/binary-cache-v*.sqlite*
chmod 1777 /mnt/tmp
TMPDIR=/mnt/tmp nixos-install --root /mnt --no-root-passwd --no-channel-copy --no-write-lock-file \
  --flake /tmp/nix-dots#aevora \
  --option max-jobs 2 \
  --option cores 4 \
  --option narinfo-cache-positive-ttl 3600 \
  --option extra-substituters "https://install.determinate.systems https://nix-community.cachix.org https://nixpkgs-unfree.cachix.org https://cache.numtide.com?priority=50 https://cache.lantian.pub/lantian?priority=60 https://hyprland.cachix.org https://noctalia.cachix.org" \
  --option extra-trusted-public-keys "cache.flakehub.com-3:hJuILl5sVK4iKm86JzgdXW12Y2Hwd5G07qKtHTOcDCM= nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs= nixpkgs-unfree.cachix.org-1:hqvoInulhbV4nJ9yJOEr+4wxhDV4xq2d1DK7S6Nj6rs= niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g= lantian:WVGO7vsRMSEN+h7Lp7kv6SAmrkEXgUGbbXm7jMDjBuQ= hyprland.cachix.org-1:a7pgxzMz7+chwVL3/pzj6jIBMioiJM7ypFP8PwtkuGc= noctalia.cachix.org-1:pCOR47nnMEo5thcxNDtzWpOxNFQsBRglJzxWPp3dkU4="
```

`zephyrus`:

```bash
rm -f /root/.cache/nix/binary-cache-v*.sqlite*
chmod 1777 /mnt/tmp
TMPDIR=/mnt/tmp nixos-install --root /mnt --no-root-passwd --no-channel-copy --no-write-lock-file \
  --flake /tmp/nix-dots#zephyrus \
  --option max-jobs 1 \
  --option cores 4 \
  --option narinfo-cache-positive-ttl 3600 \
  --option extra-substituters "https://install.determinate.systems https://nix-community.cachix.org https://nixpkgs-unfree.cachix.org https://cache.numtide.com?priority=50 https://cache.lantian.pub/lantian?priority=60 https://hyprland.cachix.org https://noctalia.cachix.org" \
  --option extra-trusted-public-keys "cache.flakehub.com-3:hJuILl5sVK4iKm86JzgdXW12Y2Hwd5G07qKtHTOcDCM= nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs= nixpkgs-unfree.cachix.org-1:hqvoInulhbV4nJ9yJOEr+4wxhDV4xq2d1DK7S6Nj6rs= niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g= lantian:WVGO7vsRMSEN+h7Lp7kv6SAmrkEXgUGbbXm7jMDjBuQ= hyprland.cachix.org-1:a7pgxzMz7+chwVL3/pzj6jIBMioiJM7ypFP8PwtkuGc= noctalia.cachix.org-1:pCOR47nnMEo5thcxNDtzWpOxNFQsBRglJzxWPp3dkU4="
```

### 6. Copy the flake over and reboot

```bash
install -d -m 0700 -o 1000 -g 100 /mnt/home/ahsan
cp -a /tmp/nix-dots /mnt/home/ahsan/nix-dots
chown -R 1000:100 /mnt/home/ahsan/nix-dots
umount -R /mnt
reboot
```

Pull the USB stick, unlock LUKS2, and log in as `ahsan` at the greeter.

## First boot

Run [`post-install-setup`](modules/home/scripts/bash/post-install-setup) (already on `PATH`) before the 04:00 `nixos-upgrade` timer kicks in:

```bash
post-install-setup --dry-run   # preview only
post-install-setup             # interactive (supports --import-keys /path/to/keys)
```

It moves `~/nix-dots` into `~/Git/configs/nix-dots` (with a `~/nix-dots` symlink), sets up `~/.ssh/id_ed25519_agenix_admin` and the host SSH key in [`secrets.nix`](secrets.nix), imports or generates the 5 GitHub SSH keys into [`modules/home/git/default.nix`](modules/home/git/default.nix) (backing up plaintext copies to `~/ssh-key-backup/`), encrypts the 6 required secrets plus any of the 7 optional ones (`--skip-optional-secrets` skips the prompts), flips `nixDots.secrets.enable = true`, sets up `asusd.ron` on `zephyrus` and the `libvirt` default network, rebuilds the system, verifies `/run/agenix/ahsan-password` before removing `/persist/passwords`, and pushes to `aahsnr-configs/nix-dots` (`--no-push` leaves that to you).

If you forked this repo, change `system.autoUpgrade.flake` in [`modules/system/nix/default.nix`](modules/system/nix/default.nix) or turn `system.autoUpgrade.enable` off.

### Upload GitHub SSH authentication & signing keys

`nix-dots` uses SSH commit and tag signing (`gpg.format = "ssh"`), so no GPG keys are needed. After `post-install-setup` completes, run [`gh-upload-ssh-keys`](modules/home/scripts/bash/gh-upload-ssh-keys) (already on `PATH`) to sign into each of the 5 GitHub accounts via `gh`, idempotently upload each `~/.ssh/id_ed25519_aahsnr_<account>.pub` as both an **Authentication** and **Signing** key, and verify SSH auth:

```bash
gh-upload-ssh-keys --dry-run                          # preview without uploading
gh-upload-ssh-keys                                    # all 5 accounts
gh-upload-ssh-keys --account personal --account work  # specific accounts only
```

## Rebuilds & checks

Rebuild from any directory using `--sudo` (so evaluation, downloads, and builds run via `nix-daemon` at idle CPU/IO priority instead of running as root at normal priority):

```bash
nixos-rebuild switch --sudo                                              # current host via /etc/nixos/flake.nix (writes flake.lock)
nixos-rebuild switch --sudo --flake ~/nix-dots#aevora                    # or ~/nix-dots#zephyrus (direct path, writes flake.lock)
nixos-rebuild switch --sudo --flake nix-dots#aevora --no-write-lock-file # via flake registry (cannot create/update flake.lock)
```

Checks and maintenance apps (from `~/Git/configs/nix-dots`, or replace `.` with `nix-dots`):

```bash
nix flake check --no-build --no-write-lock-file
nix build --no-link --no-write-lock-file .#checks.x86_64-linux.shell-scripts
nix run .#test-papyrus-visual
nix run .#test-hyprswhkd-runtime
nix run .#closure-audit -- --host zephyrus
nix run .#update-upstream-packages -- --status
nix run .#update-texlive-packages -- --check
```

If a cache ever throws a 404 on a garbage-collected `.nar.zst`, clear the local narinfo sqlite cache and retry:

```bash
rm -f ~/.cache/nix/binary-cache-v*.sqlite* && sudo rm -f /root/.cache/nix/binary-cache-v*.sqlite*
```

## Reinstalling with existing `agenix` secrets

If `secrets/*.age` are already committed with `nixDots.secrets.enable = true` and you still have your backed-up `/persist/etc/ssh/ssh_host_ed25519_key`:

1. Run steps 1–3 above and skip step 4.
2. Put the host key back under `/mnt/persist`:
   ```bash
   install -d -m 0755 /mnt/persist/etc/ssh
   install -m 0600 -o root -g root /path/to/ssh_host_ed25519_key /mnt/persist/etc/ssh/ssh_host_ed25519_key
   ssh-keygen -y -f /mnt/persist/etc/ssh/ssh_host_ed25519_key > /mnt/persist/etc/ssh/ssh_host_ed25519_key.pub
   chmod 644 /mnt/persist/etc/ssh/ssh_host_ed25519_key.pub
   ```
3. Run steps 5–6. `agenix` decrypts `secrets/ahsan-password.age` on boot.
