# `nix-dots` Top-to-Bottom Audit & Review Report

**Date:** December 5, 2026  
**Scope:** Entire `nix-dots` repository (`168` Nix files, GitHub workflows, tests, and documentation; Fish scripts under `modules/home/scripts/bin/*.fish` skipped as requested).  
**Method:** 4 specialized domain Auditors followed by 4 independent Reviewers/Validators who verified every finding directly against your locked flake store sources (`nixpkgs 27.05`, `home-manager 26.11`, `stylix 26.11`, CachyOS kernel `7.3.7`, NVIDIA `620.73.04`, OpenSSH `10.6p2`, Hyprland `0.57.0`, Noctalia `5.6.0`, Yazi `26.9.1`, Lazygit `0.66.3`, Emacs `31.1`, Neovim `0.12.6`, OpenRGB `1.1`, AppArmor `5.0.2`, `audit 4.2.1`).

---

## 1. Executive Verdict — Direct Answers to Your Two Questions

### Question 1: Are AppArmor, `auditd`, and NixPak (`bwrap`) complete other than live testing and flicking switches?

**Now: YES.** All three subsystems are structurally complete, verified against real parsers and Nix evaluations, and ready for live testing on your machine.

**Before this audit: NO.** All three had subtle runtime bugs or security holes that would have shown up once booted:
- **AppArmor** was missing several real NixOS runtime paths (your custom `~/.local/cache` directory instead of `~/.cache`, `systemd-resolved`'s `io.systemd.Resolve` socket + NSS libraries, system fontconfig/GPU driver paths, `attach_disconnected.ipc` on systemd-sandboxed services, `runtimeShell` for Zathura SyncTeX, and `~/.cache/.bun/bin` in the `user-persistence` deny list).
- **`auditd`** would have spammed `/var/log/audit/audit.log` on every normal user FUSE/Bubblewrap/NixPak launch (`mount-ops` was missing `-F euid=0`) and on normal secret reads (`credentialDirs` used `rwa` instead of `wa`).
- **NixPak (`bwrap`)** was exposing the entire portal `/doc` folder across apps instead of isolating `/doc/by-app/<appId>`, lacked basic desktop environment variables (`LANG`, `XDG_DATA_DIRS`, `XCURSOR_THEME`/`SIZE`, Qt theme vars, `/etc/passwd`, `/sys/class/drm`, `/dev/nvidia-caps`), broke ONLYOFFICE's portals and X11 fallback inside its FHS wrapper, allowed `obsidian-offline` to accidentally connect to online Obsidian's `SingletonSocket`, and omitted screen-share/camera/inhibit/Secret portals on Ferdium. `bwrap-run` also lacked read-only `/etc/fonts`.

All of those gaps have been **fixed and validated** (including compiling all **21** AppArmor profiles with real `apparmor_parser 5.0.2`). What remains is purely **live testing** on real hardware and deciding which **optional switches** you want to flip afterward (listed in [Section 6](#6-remaining-manual-steps-optional-switches--known-trade-offs)).

---

### Question 2: As `nix-dots` stands right now, will I be able to use my system normally and without issues?

**YES — after 2 short manual steps below.**

Before our fixes in this audit, your config would **not** have evaluated cleanly or behaved normally out of the box:
- **Both `aevora` and `zephyrus` would have failed Nix evaluation** because Stylix collided with your custom `square_hud` Plymouth boot splash (and on `aevora`, Stylix also collided with MangoHud's `background_alpha`).
- **On `aevora`, ephemeral `/` (`preservation`) would have broken SSH and CUPS** by bind-mounting over `/etc/ssh` (hiding NixOS's `sshd_config`) and `/etc/cups`, while `@home` would have shadowed `agenix`'s SSH/Atuin key symlinks.
- **Inside your desktop session**, Noctalia Shell's templates would have silently overwritten Home Manager config symlinks, Git would have failed every commit/push until Phase 2 secrets were created, Tmux would have eaten `Ctrl-a` everywhere in your shell, and Yazi/Lazygit had outdated config keys for the locked versions.

Every one of those blockers is now **fixed**, and both `aevora` and `zephyrus` evaluate with **0 failed NixOS assertions and 0 failed Home Manager assertions**.

#### 2 Required Manual Steps Before Rebuilding / First Boot

1. **Stage untracked Nix modules in Git before running `nixos-rebuild` (both hosts):**  
   Nix flakes completely ignore untracked (`??`) files in a Git repo. Right now, `hosts/aevora/preservation.nix`, `modules/system/gaming/`, `modules/system/secrets/`, `modules/system/security/{apparmor/,auditd.nix,systemd-hardening.nix}`, `modules/home/{apparmor/,bwrap/,gaming/,ghostty/,nixpak/}`, `secrets.nix`, and `tests/` are untracked. Run:
   ```bash
   git add hosts/aevora/preservation.nix \
     modules/system/gaming modules/system/secrets \
     modules/system/security/apparmor modules/system/security/auditd.nix modules/system/security/systemd-hardening.nix \
     modules/home/apparmor modules/home/bwrap modules/home/gaming modules/home/ghostty modules/home/nixpak \
     secrets.nix tests docs/REPORT.md
   git status --short   # double-check no plaintext keys, .env, or personal scratch notes (notes.md, apparmor/) are staged
   ```
2. **Give `ahsan` a bootable password on `aevora`'s ephemeral `/` (fresh install / Boot #1):**  
   Because `/` on `aevora` is a fresh RAM disk (`tmpfs`) on every boot, running `passwd ahsan` during live-ISO installation only writes to RAM and disappears on reboot. Before your first boot on `aevora`, do **one** of:
   - **Recommended (Phase 2):** Populate [`secrets.nix`](../secrets.nix), encrypt `secrets/ahsan-password.age`, set `nixDots.secrets.enable = true`, and copy your matching host private key to `/mnt/persist/etc/ssh/ssh_host_ed25519_key`.
   - **Temporary Boot #1 / VM test:** Temporarily set `users.users.ahsan.initialHashedPassword` (from `mkpasswd -m yescrypt`) in a local uncommitted override before installing.

---

## 2. Audit Scope & Architecture Summary

- **Hosts audited:**
  - **`aevora`** (Desktop — Intel 13th gen + RTX 2080 Ti, dual-NVMe LUKS2 → LVM → Btrfs + ephemeral `tmpfs` `/` via `preservation`, Bazzite-inspired gaming stack enabled).
  - **`zephyrus`** (Laptop — ASUS ROG Zephyrus GA401 AMD + NVIDIA Optimus, persistent root, gaming stack off by default).
- **Review process:** Each of the 4 Auditors inspected its slice of the codebase end-to-end, and a separate independent Reviewer/Validator checked every proposed finding against actual NixOS / Home Manager / upstream source files in `/nix/store`. **9 false positives** were caught and rejected before any code was touched ([Section 4](#4-false-positives-caught--ruled-out-by-independent-reviewers)).
- **Skipped as requested:** Fish scripts under `modules/home/scripts/bin/*.fish`.

---

## 3. All Confirmed Issues Found & Fixed

### 3.1 Core NixOS, Boot, Hosts, Hardware, Gaming & CI

| Severity | File | What Was Wrong (Plain English) | How We Fixed It |
| :--- | :--- | :--- | :--- |
| **Critical** | [`modules/system/stylix/default.nix`](../modules/system/stylix/default.nix) | Stylix automatically sets `boot.plymouth.theme = "stylix"`, colliding with `boot.plymouth.theme = "square_hud"` in [`modules/system/kernel/bootloader.nix`](../modules/system/kernel/bootloader.nix) and stopping **both hosts** from evaluating. | Set `stylix.targets.plymouth.enable = false;` so your `square_hud` splash stays active without conflicts. |
| **Critical** | [`modules/home/gaming/default.nix`](../modules/home/gaming/default.nix) | `programs.mangohud.settings.background_alpha = 0.4;` collided with Stylix's MangoHud target on `aevora`, breaking evaluation. | Wrapped it in `lib.mkForce 0.4;`. |
| **Critical** | [`hosts/aevora/preservation.nix`](../hosts/aevora/preservation.nix) | Preserving the entire `/etc/ssh` and `/etc/cups` folders shadowed NixOS's generated `sshd_config` and CUPS config on ephemeral `/`. Also missing persistent dirs for `colord`, `udisks2`, `lastlog`, and `logrotate` status. | Removed `/etc/ssh` and `/etc/cups` from `preservation`; pointed `services.openssh.hostKeys` directly at `/persist/etc/ssh/` (all 3 OpenSSH 10.6p2 keys: RSA 4096, Ed25519, ML-DSA44-Ed25519) with a tmpfiles rule; persisted `/var/lib/{colord,udisks2,lastlog,logrotate}` and routed `logrotate` status to `/var/lib/logrotate/status`. |
| **Critical** | [`modules/system/secrets/default.nix`](../modules/system/secrets/default.nix) | Setting custom `age.secrets.*.path = "/home/ahsan/..."` runs early in boot, so on `aevora` mounting `@home` afterward would cover up the decrypted SSH and Atuin key symlinks. | Kept default `/run/agenix/<name>` paths and added `L+` `systemd.tmpfiles.rules` owned by `ahsan:users` so symlinks are created cleanly after `@home` mounts. |
| **High** | [`modules/system/kernel/hardening.nix`](../modules/system/kernel/hardening.nix) | Setting `"kernel.ftrace_enabled" = false` fails with `-EOPNOTSUPP` on Linux 7.3 (breaking `systemd-sysctl.service`) and conflicts with `scx_lavd` BPF trampolines. | Removed `"kernel.ftrace_enabled"` from `boot.kernel.sysctl`. |
| **High** | [`modules/system/printing/default.nix`](../modules/system/printing/default.nix) | Setting `browsing = false` alone does **not** disable `cups-browsed.service` (the remote-printer attack surface). | Added `browsed.enable = false;` under `services.printing`. |
| **High** | [`modules/system/portal/default.nix`](../modules/system/portal/default.nix) | Neither `hyprland` nor `gtk` implements the XDG `Secret` portal, so Brave/Electron v12 cookie encryption could fail to reach GNOME Keyring. | Explicitly routed `"org.freedesktop.impl.portal.Secret" = ["gnome-keyring"];`. |
| **High** | [`modules/system/misc/default.nix`](../modules/system/misc/default.nix) | Prebuilt binaries downloaded by `uv`, `pixi`, `asdf`, or language servers crash with "No such file or directory" on NixOS without `nix-ld`. Also set a conflicting global `EDITOR = "nvim"`. | Enabled `programs.nix-ld` (with `stdenv.cc.cc.lib`, `zlib`, `openssl`) and removed the duplicate `EDITOR` variable. |
| **High** | [`modules/system/users/default.nix`](../modules/system/users/default.nix) | `ahsan` was in the `input`, `audio`, and `video` groups. Being in `input` lets **any** program running as your user act as a keylogger on `/dev/input/event*`; modern systemd `uaccess` already grants safe seat access to gamepads, sound, and displays. | Removed `input`, `audio`, and `video` from `users.users.ahsan.extraGroups`. |
| **High** | [`modules/system/gaming/default.nix`](../modules/system/gaming/default.nix) | OpenRGB's SDK server (`--server`) listened on all network interfaces by default instead of localhost only; Gamescope WSI was wired manually instead of using NixOS's built-in option. | Pinned `openrgb.service` to `--server-host 127.0.0.1` and enabled `programs.gamescope.enableWsi = true;`. |
| **Medium** | [`hosts/aevora/storage.nix`](../hosts/aevora/storage.nix) | `/var/lib/libvirt/images` used `d` instead of `v` (Btrfs subvolume), `/var/lib/containers` had a no-op `v` rule, and `+C` (No-CoW) was applied to `/var/log`, `/var/cache`, and `/var/tmp` (which disables Btrfs checksums and zstd compression on logs/caches for no gain). | Changed `/var/lib/libvirt/images` to `v` (subvolume + `+C`), removed the no-op `v` and unnecessary `+C` rules on `/var/log`, `/var/cache`, and `/var/tmp`, and grouped attribute sets cleanly. |
| **Medium** | [`modules/system/hardware/default.nix`](../modules/system/hardware/default.nix) | `hardware.graphics.extraPackages` included redundant/mismatched `egl-wayland` and `libvdpau-va-gl` (NVIDIA's NixOS module handles Wayland EGL itself). | Removed those two packages. |
| **Medium** | [`modules/system/fonts/default.nix`](../modules/system/fonts/default.nix) | Duplicated `defaultFonts` and font packages already managed by Stylix. | Kept only extra fonts not managed by Stylix and let Stylix own `defaultFonts`. |
| **Medium** | [`modules/system/nix/default.nix`](../modules/system/nix/default.nix) | Applied `nixpkgs-wayland.overlay` globally even though Hyprland comes from its own flake and `nixpkgs 27.05` already has newer Wayland packages. | Removed `nixpkgs-wayland.overlay` from `nixpkgs.overlays`. |
| **Medium** | [`hosts/default.nix`](../hosts/default.nix) | Home Manager had no `backupFileExtension`, so any existing non-symlink file in `$HOME` would abort a rebuild instead of safely backing up. | Added `backupFileExtension = "hm-bak";`. |
| **Low** | [`.github/workflows/upstream-packages-update.yml`](../.github/workflows/upstream-packages-update.yml) & [`.gitignore`](../.gitignore) | Workflow referenced `secrets.CACHIX_AUTH_TOKEN` directly inside a step `if:` expression; `.gitignore` did not ignore `__pycache__/` or `*.pyc`. | Passed `CACHIX_AUTH_TOKEN` via job `env:` and gated `if:` on `env.CACHIX_AUTH_TOKEN`; added Python bytecode ignores to `.gitignore`. |

---

### 3.2 AppArmor, `auditd`, Bubblewrap (`bwrap-run`) & NixPak Sandboxing

| Severity | File | What Was Wrong (Plain English) | How We Fixed It |
| :--- | :--- | :--- | :--- |
| **High** | [`modules/home/nixpak/modules/desktop-base.nix`](../modules/home/nixpak/modules/desktop-base.nix) | Mounted the entire `$XDG_RUNTIME_DIR/doc` portal tree into every sandboxed app (letting one sandboxed app see files granted to another); missed `Settings.ReadOne`, `/etc/{passwd,group,nsswitch.conf}`, `/sys/class/drm`, `/dev/nvidia-caps`, and essential desktop env vars (`LANG`, `TZDIR`, `NIXOS_XDG_OPEN_USE_PORTAL`, `XDG_DATA_DIRS`, `XCURSOR_PATH`/`THEME`/`SIZE`, `QT_QPA_PLATFORMTHEME`, `QT_STYLE_OVERRIDE`). | Changed mount to per-app `/doc/by-app/${appId}` → `/doc`; added missing read-only files, `/dev/nvidia-caps`, and desktop env vars matching Stylix (`Bibata-Modern-Ice`, size `14`). |
| **High** | [`modules/home/nixpak/apps/obsidian.nix`](../modules/home/nixpak/apps/obsidian.nix) | `obsidian-offline` shared the same `appId` and host `~/.config/obsidian` folder as online `obsidian`, so launching `obsidian-offline` while `obsidian` was running could open a window inside the **online** Electron process via `SingletonSocket`. | Gave `obsidian-offline` its own isolated `appId` (`md.obsidian.ObsidianOffline`) and omitted the shared host `~/.config/obsidian` bind. |
| **High** | [`modules/home/nixpak/apps/productivity.nix`](../modules/home/nixpak/apps/productivity.nix) | ONLYOFFICE runs inside `buildFHSEnv` (an inner Bubblewrap layer), which hid `/.flatpak-info` (breaking file portals) and lacked X11/XWayland socket access; AppFlowy missed `mimeTypes`. | Overrode ONLYOFFICE's `buildFHSEnv` to bind `/.flatpak-info` and X11/Wayland sockets cleanly; added AppFlowy desktop MIME types. |
| **High** | [`modules/home/nixpak/apps/electron.nix`](../modules/home/nixpak/apps/electron.nix) | Ferdium lacked `screenCast`, `camera`, `inhibit`, and `secret` portals plus Wayland/WebRTC/SecretPortal flags (breaking video calls and encrypted credentials). | Enabled all 4 portal groups and passed Wayland/WebRTC/SecretPortal Electron flags. |
| **High** | [`modules/system/security/apparmor/default.nix`](../modules/system/security/apparmor/default.nix) | Profiles lacked `systemd-resolved`'s `io.systemd.Resolve` socket and NSS module paths for DNS, lacked system fontconfig & GPU driver store paths (and crashed headless evals when `hardware.graphics.enable = false`), used `~/.cache` instead of your actual `~/.local/cache`, had trailing slashes in `etcReadRuleFor`, and duplicated `security.apparmor.packages`. | Added `nssModuleRules` + `io.systemd.Resolve rw,` to `network`; added guarded `fontconfig.confPackages` and `hardware.graphics` roots; switched to `.local/cache/` + `/run/opengl-driver{,-32}` + `etcReadRuleFor`; removed duplicate `apparmor-profiles` entry. |
| **High** | [`modules/system/security/apparmor/lib.nix`](../modules/system/security/apparmor/lib.nix) & [`modules/home/nixpak/default.nix`](../modules/home/nixpak/default.nix) | `~/.cache/.bun/bin` is on your `PATH` (`modules/home/default.nix`), so leaving it out of AppArmor's `user-persistence` deny list was a persistence bypass. Likewise, Obsidian's default `excludeDirs` only hid `~/Git`, leaving `~/bin` and `~/go` writable. | Added `.cache/.bun/bin` to `user-persistence` in AppArmor and updated Obsidian's default `excludeDirs` to `["Git" "bin" "go"]` (in both `nixpak/default.nix` and `obsidian-home-bwrap.nix`). |
| **High** | [`modules/system/security/auditd.nix`](../modules/system/security/auditd.nix) | `mount-ops` logged every unprivileged user `mount` syscall (flooding logs whenever Bubblewrap, NixPak, or `rclone` runs), and watching `/run/agenix` directories with `rwa` logged benign reads. | Scoped `mount-ops` to `-F euid=0` and changed `credentialDirs` watches from `rwa` to `wa`. |
| **Medium** | [`modules/system/security/apparmor/profiles-cli.nix`](../modules/system/security/apparmor/profiles-cli.nix) & [`services.nix`](../modules/system/security/apparmor/services.nix) | `poppler-info` missed `/tmp` & `/var/tmp` write denies; Yazi preview helpers (`poppler-utils`, `resvg`, `unzip`, `p7zip`, `imagemagick`, `ffmpeg`) missed `.local/cache/yazi`; 4 hardened services (`ratbagd`, `avahi-daemon`, `ipp-usb`, `flatpak-repo`) needed `disconnectedMode = "ipc"` for systemd mount namespaces. | Added `/tmp` denies, `.local/cache/yazi` access, and `disconnectedMode = "ipc"` with explicit rationales. |
| **Medium** | [`modules/home/apparmor/default.nix`](../modules/home/apparmor/default.nix) | `rclone` and `zathura` profiles missed `.local/cache/{rclone,zathura}`, `rclone`'s `fusermount3` child needed resolved `fuse.conf`, and `zathura` SyncTeX needed `emacsFinalPkg`, `pkgs.runtimeShell`, and `.emacsclient-wrapped`. | Wired `osConfig ? null`, updated cache dirs, resolved `fuse.conf`, and added the exact SyncTeX exec paths. |
| **Medium** | [`modules/home/bwrap/default.nix`](../modules/home/bwrap/default.nix) | `bwrap-run` omitted `/etc/fonts` and `/etc/static/fonts`, causing font-rendering tools inside CLI sandboxes to fail or fall back badly. | Added `--ro-bind-try /etc/fonts` and `/etc/static/fonts`. |
| **Low** | [`modules/home/nixpak/modules/portal-groups.nix`](../modules/home/nixpak/modules/portal-groups.nix), [`desktop-integration.nix`](../modules/home/nixpak/modules/desktop-integration.nix), [`xdg-storage.nix`](../modules/home/nixpak/modules/xdg-storage.nix), [`chromium-browser.nix`](../modules/home/nixpak/modules/chromium-browser.nix), [`apps/zoom.nix`](../modules/home/nixpak/apps/zoom.nix), [`apps/media.nix`](../modules/home/nixpak/apps/media.nix) | Minor portal & UX gaps: missing `Documents.GetMountPoint`, Chromium hardware video decode/encode + MPRIS names, read-only `qt5ct`, `/dev/video{2,3}` on Zoom, and `Desktop`/`/run/media`/`~/Tmp` read-only mounts on `mpv`/`imv`. | Added all missing rules, flags, and read-only media mounts. |

---

### 3.3 Desktop Shell (Noctalia), Hyprland, Shell, Git, Tmux & User Services

| Severity | File | What Was Wrong (Plain English) | How We Fixed It |
| :--- | :--- | :--- | :--- |
| **Critical** | [`modules/home/noctalia/shell.nix`](../modules/home/noctalia/shell.nix) & [`modules/home/hypr/autostart.nix`](../modules/home/hypr/autostart.nix) | Noctalia had built-in and community templates unrestricted (which overwrites Home Manager symlinks in `~/.config`!), was started manually from Hyprland instead of as a managed systemd user service, lacked `pkgs.libnotify` for `notify-send`, had misaligned idle timeouts, pinned invalid app IDs, and missed the `"noctalia/notes"` plugin. `autostart.nix` also ran insecure `xhost`. | Restricted Noctalia templates strictly to `builtin_ids = ["luciole"]` with `enable_community_templates = false`; enabled `systemd.enable = true`; added `pkgs.libnotify`; fixed idle timeouts (`lock = 600s`, `lock-and-suspend = 1800s`), dock pins (`brave`, `kitty`, `dev.noctalia.luciole`, + `steam` on `aevora`), and `"noctalia/notes"`; removed `noctalia` and `xhost` from `autostart.nix`. |
| **Critical** | [`modules/home/git/default.nix`](../modules/home/git/default.nix) | Every repo under `~/Git/*` unconditionally pointed `core.sshCommand` and `user.signingkey` at SSH keys that do **not exist yet** in Phase 1 (`nixDots.secrets.enable = false`), breaking every `git commit` and `git push`. | Gated `core.sshCommand` on `nixDots.secrets.enable` and `gpgsign`/`signingkey` on `secretsEnabled && acc.publicKey != ""`. Phase 1 works out of the box; Phase 2 turns signing and per-account keys on automatically. |
| **High** | [`modules/home/tmux/default.nix`](../modules/home/tmux/default.nix) | Used `bind-key -n C-a send-prefix` (the `-n` flag intercepts `Ctrl-a` without a prefix everywhere, breaking jump-to-start-of-line in Zsh/Emacs!) and had a bare `new-session` line instead of Home Manager's `newSession = true`. | Set `prefix = "C-a"`, `newSession = true`, `focusEvents = true`, and fixed the binding to `bind -N "..." C-a send-prefix` (press `Ctrl-a` twice to send a literal `Ctrl-a`). |
| **High** | [`modules/home/hypr/binds.nix`](../modules/home/hypr/binds.nix), [`unified-dispatch.nix`](../modules/home/hypr/unified-dispatch.nix), [`rules.nix`](../modules/home/hypr/rules.nix), [`monitor.nix`](../modules/home/hypr/monitor.nix) | All 6 Hyprland submaps lacked `"reset"` (leaving you trapped in a submap); `catchall` used `release = true`; closing the lid disabled the laptop screen even with no external monitor connected; `unified-dispatch` didn't handle `hy3` layouts; window rule order made `center-floating` override specific rules; `HDMI-A-5` 4K@60@2x applied to `zephyrus` too. | Added `"reset"` to all submaps, fixed `catchall`, guarded lid close with `#hl.get_monitors() > 1`, added `hy3` `move_focus`/`move_window` support, moved generic floating rules above overrides, dropped stale `google_signin_browser_popups`, and scoped `HDMI-A-5` to `aevora`. |
| **Medium** | [`modules/home/default.nix`](../modules/home/default.nix), [`modules/home/emacs/default.nix`](../modules/home/emacs/default.nix), [`modules/home/zsh/default.nix`](../modules/home/zsh/default.nix) | `EDITOR` fought across 3 places (`misc/default.nix`, `home/default.nix`, `zsh/default.nix`); duplicate `./cliphist` ran alongside Noctalia's built-in clipboard manager; Zsh `KEYTIMEOUT=1` (10ms) broke multi-byte escape sequences and vi-mode chords. | Unified `EDITOR`/`VISUAL` cleanly via `services.emacs.defaultEditor = true`; removed conflicting Zsh/HM env vars; disabled duplicate `./cliphist`; raised `KEYTIMEOUT` to `20` (200ms). |
| **Medium** | [`modules/home/fzf/default.nix`](../modules/home/fzf/default.nix), [`fd-find/default.nix`](../modules/home/fd-find/default.nix), [`bat/default.nix`](../modules/home/bat/default.nix), [`xdg/default.nix`](../modules/home/xdg/default.nix) | `fzf` called X11 `xclip` (broken on Wayland) and both `fzf` & `fd` passed `--no-ignore` (flooding searches with `node_modules`/`target`/`.git`); `bat` had `show-all = true` (printing control symbols on every file); `xdg` had a typo (`XDG_PROJECTS_DIR`) and wrong MIME types (`image/svg`, `audio/mp3`, `video/avi`, `video/mkv`). | Switched `fzf` to `wl-copy`; removed `--no-ignore`; set `bat` `color = "auto"` and dropped `show-all`; fixed all XDG directory & standard MIME types (plus `webp`/`avif`/`webm`/`ogg`). |
| **Medium** | [`modules/home/rclone/default.nix`](../modules/home/rclone/default.nix), [`udiskie/default.nix`](../modules/home/udiskie/default.nix), [`schizofox/default.nix`](../modules/home/schizofox/default.nix), [`kitty/default.nix`](../modules/home/kitty/default.nix), [`atuin/default.nix`](../modules/home/atuin/default.nix), [`topgrade/default.nix`](../modules/home/topgrade/default.nix) | `rclone` referenced system-only `network-online.target` in a user unit (invalid in `systemd --user`) with no restart burst limit; `udiskie` needed SNI tray enabled; `schizofox.security.sandbox` broke Firefox on NixOS; Kitty socket path used `/tmp` instead of `$XDG_RUNTIME_DIR`; Atuin ran network update checks; Topgrade tried to self-update Nix-managed tools. | Removed invalid `network-online.target` and added `StartLimitIntervalSec = 120; StartLimitBurst = 5;` on `rclone`; enabled `xsession.preferStatusNotifierItems`; disabled broken Schizofox inner sandbox; moved Kitty socket to `${XDG_RUNTIME_DIR}/kitty`; disabled `atuin` update checks and 10 Nix-managed Topgrade steps. |

---

### 3.4 Editors (Emacs, Neovim/Nixvim), Yazi, Lazygit & Dev Tools

| Severity | File | What Was Wrong (Plain English) | How We Fixed It |
| :--- | :--- | :--- | :--- |
| **High** | [`modules/home/yazi/settings.nix`](../modules/home/yazi/settings.nix), [`keymap.nix`](../modules/home/yazi/keymap.nix), [`default.nix`](../modules/home/yazi/default.nix) | Used pre-26.9 Yazi keys (`micro_workers`/`macro_workers`, `id = "git"`, `log`, `%0`/`%1` placeholders, missing `nsxiv`/`libreoffice` apps, wrong `archive` plugin args, broken `z i` & `help` `/` binds, outdated `.` shortcut). | Migrated cleanly to Yazi `26.9.1` (`file_workers`/`plugin_workers`/`fetch_workers`/`preload_workers`/`process_workers`, `%s`/`%s1`, `imv`/`onlyoffice-desktopeditors`, fixed `archive` args & keybinds, pointed `.` to `~/Git/configs/nix-dots`). |
| **High** | [`modules/home/lazygit/default.nix`](../modules/home/lazygit/default.nix) | Used removed/outdated Lazygit options (`git.branches.*`, `*-alt` keys, unquoted `{{filename}}` shell templates, hardcoded store path for `nvim`, conflicting `<c-o>`, `P`, `S`, `o`, `T` bindings). | Migrated to Lazygit `0.66.3` (`os.editPreset = "nvim"`, `os.open`, `os.openLink`), removed nonexistent keys, quoted all template placeholders (`| quote`), and resolved all key conflicts. |
| **Medium** | [`modules/home/emacs/config/{early-init,llm,tools,lang,vc-projects}.nix`](../modules/home/emacs/config/llm.nix) | `early-init` didn't set `inhibit-default-init t`; Emacs daemon couldn't see `GEMINI_API_KEY` if started before shell login; `gptel-magit` `:commands` broke eager autoloading; `nix-mode` defaulted formatter to `nixfmt` instead of `alejandra`; `persp-auto-save-fname` was misspelled. | Set `inhibit-default-init t`; added a direct `/run/agenix/gemini-api-key` read fallback in `llm.nix`; removed `:commands` on `gptel-magit`; set `nix-nixfmt-bin` to `"alejandra"`; fixed `persp-auto-save-fname`. |
| **Medium** | [`modules/home/nvim/{default,plugins,keymaps}.nix`](../modules/home/nvim/default.nix) | Nixvim instantiated a separate `nixpkgs` copy (extra eval/RAM cost); `mini.ai` next/last mappings clashed with built-in motions; `]c`/`[c` broke Vim diff mode. | Enabled `nixpkgs.useGlobalPackages = true`; remapped `mini.ai` to `aN`/`iN`/`aL`/`iL`; diff-guarded `]c`/`[c`. |
| **Low** | [`modules/home/python/default.nix`](../modules/home/python/default.nix), [`direnv/default.nix`](../modules/home/direnv/default.nix), [`fd-find/default.nix`](../modules/home/fd-find/default.nix), [`imv/default.nix`](../modules/home/imv/default.nix), [`tldr/default.nix`](../modules/home/tldr/default.nix) | Duplicate `pandas`/`requests` in Python; `_:` instead of repo-standard `{...}:` in 4 modules. | Removed duplicates and standardized `{...}:`. |

---

### 3.5 Tests & Documentation Sync

- Updated [`tests/gaming.nix`](../tests/gaming.nix) (imports real `modules/system/users`, checks `gamescope.enableWsi` and OpenRGB `127.0.0.1`), [`tests/security-hardening.nix`](../tests/security-hardening.nix) (imports real `modules/system/portal`, checks `browsed.enable == false`, `Secret` portal, removed `ftrace_enabled`, `mount-ops` `euid=0`, `agenix` `perm=wa`), and [`tests/apparmor-profiles.nix`](../tests/apparmor-profiles.nix) (verifies all new AppArmor rules across all 21 profiles).
- Fixed [`docs/INSTALL_RUNBOOK.md`](INSTALL_RUNBOOK.md) so it no longer tells you to run `passwd ahsan` inside ephemeral `tmpfs` (which would have locked you out on reboot) and updated the `lsattr -d` verification paths.
- Synced [`docs/Instructions.md`](Instructions.md) with every single change (including fixing wrong `SPC o l` → `SPC o a` Emacs keybinds and removing outdated Catppuccin references where Stylix Flamingo Haze is actually used).

---

## 4. False Positives Caught & Ruled Out by Independent Reviewers

Our independent Reviewer/Validator pass verified these **9 items** against locked upstream sources and **intentionally kept them untouched**:

1. **`greetd` GNOME Keyring PAM (`modules/system/security`):** Did **not** add `security.pam.services.greetd.enableGnomeKeyring = true` because `/etc/pam.d/greetd` delegates to `login` (which already loads `pam_gnome_keyring.so`), and Noctalia's greeter sets `useDefaultRules = false`.
2. **`services.openssh.settings.UseDns`:** Kept exact casing `UseDns` — renaming it to `UseDNS` causes a NixOS duplicate-key assertion error.
3. **Yazi `bizarre_retry = 5`:** Confirmed still a valid, active option in locked `yazi@26.9.1`.
4. **Mpv `osc = "no"`:** Confirmed required by `mpvScripts.thumbnail` so thumbnails don't clash with the default OSC.
5. **Kitty `tab_activity_symbol = "\" ● \""`:** Intentional Kitty whitespace quoting syntax.
6. **Hyprland window rules `"Library"` / `"Save As"`:** Confirmed Hyprland `0.57.0` uses `re2::RE2::FullMatch`, so exact titles match cleanly without regex anchors.
7. **NixPak `/etc/machine-id`:** Intentionally **not** bound into `desktop-base.nix` because exposing the real host machine ID allows cross-app hardware fingerprinting.
8. **Emacs `EnvironmentFile=/run/agenix/gemini-api-key`:** Rejected because `gemini-api-key.age` stores a raw single-line API key (not `KEY=VALUE` format); instead, `llm.nix` reads the file directly in Elisp.
9. **Preserving `/var/lib/logrotate.status` as a single file:** Rejected because bind-mounting a single file breaks atomic `rename()` with `EXDEV`; instead, we persisted the `/var/lib/logrotate` directory and passed `-s /var/lib/logrotate/status`.

---

## 5. Plain-English Inline Documentation Added

We added clear, beginner-friendly comments near the settings across **100+ Nix files** (including [`flake.nix`](../flake.nix), [`hosts/default.nix`](../hosts/default.nix), [`hosts/aevora/`](../hosts/aevora/disko.nix), all core `modules/system/*` modules, AppArmor, `auditd`, gaming, NixPak, Bubblewrap, Noctalia, Hyprland, Git, Tmux, shell tools, Yazi, Lazygit, Emacs, and Neovim). Each file now starts with a plain-English summary of what it does and explains non-obvious options right beside the code.

---

## 6. Remaining Manual Steps, Optional Switches & Known Trade-Offs

### Required Before Rebuilding / Rebooting
- **Stage untracked modules (`git add ...`)** as shown in [Section 1](#2-required-manual-steps-before-rebuilding--first-boot). Do **not** blindly run `git add .` if you want to keep your personal scratch notes (`apparmor/apparmor.md` and `notes.md`) untracked.
- **Complete Phase 2 `agenix` setup** (follow [Section 3 of `docs/Instructions.md`](Instructions.md#3-impermanence--agenix-secrets-activation-phase-2)) to populate [`secrets.nix`](../secrets.nix), encrypt `secrets/*.age` (especially `ahsan-password.age` for `aevora`), fill in non-secret GitHub `.pub` keys in [`modules/home/git/default.nix`](../modules/home/git/default.nix), and flip `nixDots.secrets.enable = true`.

### Optional Switches (Flick After Live Testing)
- **AppArmor opt-in profiles (11 ready-to-enforce presets):** Enable individually in [`hosts/default.nix`](../hosts/default.nix) via `nixDots.apparmor.profileOverrides.<name> = "enforce";` or `nixDots.apparmor.services.<name>.enable = true` (`ratbagd`, `avahi-daemon`, `ipp-usb`, `flatpak-repo`, `chronyd`) / `applications.<name>.enable = true` (`wget`, `jq`, `imagemagick`, `ffmpeg`, and Home Manager `rclone`, `zathura`).
- **`auditd` production tuning:** After verifying `sudo nixdots-audit-report` looks clean on live hardware, optionally set `nixDots.audit.immutable = true` (locks audit rules until reboot) and/or `nixDots.audit.excludeSystemServices = true` (drops daemon syscall audit overhead).
- **NixPak toggles:** `nixDots.sandbox.brave.hostLoopback = false` (if you don't need Brave to reach local dev servers on `127.0.0.1`), `nixDots.sandbox.onlyoffice.network = true` (if you want ONLYOFFICE online), or edit `nixDots.sandbox.obsidian.excludeDirs`.
- **Gaming toggles (`aevora`):** `nixDots.gaming.gamescopeSession.enable = true` (Steam Big Picture login session) or `nixDots.gaming.sunshine.enable = true` (Moonlight streaming).

### Known Trade-Offs & Deferred Items (Informational)
- **Deferred security phases:** **Lanzaboote** (UEFI Secure Boot — requires BIOS Setup Mode + `sbctl` key enrollment + testing NVIDIA/CachyOS kernel signing) and **USBGuard** (requires recording your real USB device IDs first so you don't lock out your keyboard/mouse) remain intentionally deferred.
- **D-Bus AppArmor mediation:** Locked `dbus-broker` v37 does not mediate AppArmor D-Bus peer rules (`services.dbus.apparmor` stays `"disabled"`). Profiles already emit `abi <abi/5.0>` so D-Bus peer rules activate cleanly if upstream adds support or you switch to `dbus-daemon`.
- **Unused flake inputs:** Several inputs in [`flake.nix`](../flake.nix) (`catppuccin`, `chaotic`, `devshell`, `flake-utils`, `nix-gaming`, `nix-vscode-extensions`, `nur`, `nixpkgs-wayland`) are currently unused. We left them untouched so your `flake.lock` isn't unexpectedly rewritten; you can prune them whenever you next run `nix flake update`.
- **Release version skew:** `nixpkgs` is pinned on unstable (`27.05` pre) while `home-manager` and `stylix` track `26.11`. Both hosts currently evaluate cleanly with 0 warnings/failures, though keeping them aligned during future `nix flake update` runs is good practice.

---

## 7. Automated Validation Results & Post-Rebuild Live Checklist

### Local Validation Results (All Passing)

| Check | Command | Result |
| :--- | :--- | :--- |
| **Nix syntax (entire repo)** | `nix-instantiate --parse` across all `168` `.nix` files | **PASS** (`168/168`) |
| **Formatting** | `alejandra --check` across all `123` changed/new `.nix` files | **PASS** (`123/123`) |
| **Dead code** | `deadnix --fail` across all `123` changed/new `.nix` files | **PASS** (`0` issues) |
| **Static lint** | `statix check .` (ignoring repo-standard `{...}:` W10 & generated `hardware-configuration.nix`) | **PASS** (`0` warnings) |
| **Agent Home Modules test** | `nix eval --impure --file tests/agent-home-modules.nix` | **PASS** (`true`) |
| **Gaming stack test** | `nix eval --impure --file tests/gaming.nix evalChecks` | **PASS** (`true`) |
| **Security hardening & `auditd` test** | `nix eval --impure --file tests/security-hardening.nix evalChecks` | **PASS** (`true`) |
| **AppArmor eval invariants (21 profiles)** | `nix eval --impure --file tests/apparmor-profiles.nix evalChecks` | **PASS** (`true`) |
| **Real AppArmor 5.0.2 compiler check** | `nix build --no-link --impure --file tests/apparmor-profiles.nix fastParserCheck` | **PASS** (`21/21` profiles compiled) |
| **Full scoped host eval (`aevora`)** | NixOS + Home Manager assertions, Plymouth, MangoHud, OpenSSH `hostKeys`, OpenRGB `127.0.0.1`, Gamescope WSI, Noctalia C++ schema, Yazi, Lazygit, Tmux, Git, Hyprland Lua, Emacs, Nixvim, `rclone`, all `13` NixPak derivations | **PASS** (`0` NixOS failed assertions, `0` HM failed assertions) |
| **Full scoped host eval (`zephyrus`)** | NixOS + Home Manager assertions, Plymouth, gaming-off defaults, Nixvim, Hyprland, all `13` NixPak derivations | **PASS** (`0` NixOS failed assertions, `0` HM failed assertions) |
| **Phase 2 `agenix` tmpfiles eval** | `nixDots.secrets.enable = true` (with `atuinKey` + `geminiApiKey`) | **PASS** (all secrets in `/run/agenix/<name>` + `6` `L+` tmpfiles symlinks) |

### Post-Rebuild Live Verification Checklist (Run After Booting)

```bash
# 1. Confirm zero failed systemd units (especially sysctl, apparmor, auditd, openrgb, scx_loader)
systemctl --failed
systemctl --user --failed

# 2. Verify AppArmor (0 complain profiles) and auditd (0 lost events, no mount-ops flood)
sudo nixdots-aa-status
sudo nixdots-audit-report today

# 3. Verify printing (cups-browsed disabled), Secret portal, and SSH host keys
systemctl is-active cups-browsed.service || echo "cups-browsed disabled (good)"
systemctl --user status xdg-desktop-portal xdg-desktop-portal-hyprland xdg-desktop-portal-gtk
ss -tlnp | grep -E ':47|:6742'   # SSH on :47; OpenRGB on 127.0.0.1:6742 (aevora)

# 4. Verify sandboxes: CLI bwrap, Brave Secret Portal v12, ONLYOFFICE, and Obsidian isolation
bwrap-run -- ls -la ~/.ssh /run/agenix   # expected: No such file or directory
jq '.os_crypt.portal.prev_init_success' ~/.config/BraveSoftware/Brave-Browser/"Local State"

# 5. Verify gaming stack (aevora only)
ls -l /dev/ntsync && gamemoded -t && scxctl get

# 6. Verify daily desktop tools
git -C ~/Git/configs/nix-dots status
tmux -V && yazi --version && lazygit --version
```
