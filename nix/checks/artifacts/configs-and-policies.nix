# Pillar 2: Sandboxed Config Compilers, Kernel Validators & Sandbox Integrity Checks.
# Covers: OpenSSH 10.6p2 `sshd -t`, Chrony NTS config validation, NixOS built-in nftables (LKL),
# udev rule verification (`udevadm verify`), Disko `diskoScriptNoDeps` syntax + layout audit,
# JSON config schemas, and NixPak unwrapped-binary leak audit.
{
  pkgs,
  aevoraCfg,
  zephyrusCfg,
}: let
  inherit (pkgs) lib;
  aevoraHm = aevoraCfg.home-manager.users.ahsan;

  # Extract `.text`-backed JSON configs from Home Manager without pulling heavy builders
  # like Stylix's Haskell `palette-generator` (GHC) into the fast gate.
  hmJsonFiles = lib.filterAttrs (
    name: f:
      lib.hasSuffix ".json" name
      && ((f.text or null) != null)
  ) (aevoraHm.xdg.configFile // aevoraHm.home.file);

  jsonFarm = pkgs.linkFarm "nixdots-hm-json-configs" (
    lib.mapAttrsToList (name: f: {
      name = builtins.replaceStrings ["/"] ["__"] name;
      path = pkgs.writeText "json-check" (builtins.unsafeDiscardStringContext f.text);
    })
    hmJsonFiles
  );

  # Verify NixPak sandboxed packages do not collide with unwrapped binaries in home.packages.
  hmPkgNames = map (p: p.pname or p.name or "") aevoraHm.home.packages;
  forbiddenUnwrappedWhenSandboxed = [
    "brave"
    "brave-origin"
    "obsidian"
    "zoom-us"
    "ferdium"
    "ticktick"
    "appflowy"
    "onlyoffice-desktopeditors"
    "blender"
    "transmission_4-qt"
    "mpv"
    "imv"
  ];
  leakedUnwrapped = builtins.filter (n: builtins.elem n hmPkgNames) forbiddenUnwrappedWhenSandboxed;
  mpvSandboxed = lib.hasPrefix "nixpak-" (aevoraHm.programs.mpv.package.name or "");
  imvSandboxed = lib.hasPrefix "nixpak-" (aevoraHm.programs.imv.package.name or "");

  aevoraUdevRules = pkgs.writeText "aevora-99-local.rules" (
    builtins.unsafeDiscardStringContext (aevoraCfg.services.udev.extraRules or "")
  );
  zephyrusUdevRules = pkgs.writeText "zephyrus-99-local.rules" (
    builtins.unsafeDiscardStringContext (zephyrusCfg.services.udev.extraRules or "")
  );

  sshdConfigSrc = aevoraCfg.environment.etc."ssh/sshd_config".source;

  # Preserve string context on ExecStart so the generated `/nix/store/...-chrony.conf`
  # is included in the sandbox closure for real `chronyd -p` parsing.
  chronyExecStart = aevoraCfg.systemd.services.chronyd.serviceConfig.ExecStart;

  # Extract NixOS's real `nftables-rules` derivation (which compiles & validates the
  # full firewall ruleset inside Linux Kernel Library via `checkRuleset = true`).
  nftablesRulesDrv = hostCfg:
    builtins.head (
      builtins.filter
      (d: lib.isDerivation d && lib.hasInfix "nftables-rules" (d.name or ""))
      hostCfg.systemd.services.nftables.serviceConfig.ExecStart
    );
in {
  openssh-config =
    pkgs.runCommandLocal "check-openssh-config" {
      nativeBuildInputs = [pkgs.openssh pkgs.gnugrep];
    } ''
      set -euo pipefail
      ssh-keygen -q -t ed25519 -N "" -f "$TMPDIR/host_ed25519_key"
      ssh-keygen -q -t rsa -b 2048 -N "" -f "$TMPDIR/host_rsa_key"

      # Strip HostKey/PidFile paths that point to /persist or /run
      grep -vE '^\s*(HostKey|PidFile)\b' "${sshdConfigSrc}" > "$TMPDIR/sshd_config"

      sshd -t \
        -f "$TMPDIR/sshd_config" \
        -o "HostKey=$TMPDIR/host_ed25519_key" \
        -o "HostKey=$TMPDIR/host_rsa_key" \
        -o "PidFile=none"

      # Assert critical security directives rendered cleanly
      grep -qE '^Port 47$' "$TMPDIR/sshd_config"
      grep -qE '^PermitRootLogin no$' "$TMPDIR/sshd_config"
      grep -qE '^PasswordAuthentication no$' "$TMPDIR/sshd_config"
      grep -qE '^AllowUsers ahsan$' "$TMPDIR/sshd_config"
      grep -qE '^AllowTcpForwarding no$' "$TMPDIR/sshd_config"
      grep -qE '^X11Forwarding no$' "$TMPDIR/sshd_config"

      echo "OPENSSH_CONFIG_OK" > "$out"
    '';

  chrony-config =
    pkgs.runCommandLocal "check-chrony-config" {
      nativeBuildInputs = [pkgs.chrony pkgs.gnugrep pkgs.gawk];
    } ''
      set -euo pipefail
      exec_line='${chronyExecStart}'
      conf_path="$(awk '{for (i=1; i<=NF; i++) if ($i == "-f") { print $(i+1); exit }}' <<< "$exec_line")"
      test -n "$conf_path"
      test -r "$conf_path"
      chronyd -p -f "$conf_path" > "$TMPDIR/chrony.parsed"
      grep -qiE '\bnts\b' "$conf_path"
      grep -qE '^\s*minsources\s+2\b' "$conf_path"
      echo "CHRONY_CONFIG_OK ($conf_path)" > "$out"
    '';

  # Built-in NixOS nftables sandbox validator (runs real `nft -c` inside Linux Kernel Library!).
  nftables-aevora = nftablesRulesDrv aevoraCfg;
  nftables-zephyrus = nftablesRulesDrv zephyrusCfg;

  # Validate udev extraRules syntax (ntsync, kyber/bfq I/O schedulers, NVIDIA, SANE, VirtualBox)
  # with real `udevadm verify` without realizing heavy runtime package closures.
  udev-verify =
    pkgs.runCommandLocal "check-udev-verify" {
      nativeBuildInputs = [pkgs.systemd pkgs.gnugrep];
    } ''
      set -euo pipefail
      mkdir -p "$TMPDIR/aevora" "$TMPDIR/zephyrus"
      cp "${aevoraUdevRules}" "$TMPDIR/aevora/99-local.rules"
      cp "${zephyrusUdevRules}" "$TMPDIR/zephyrus/99-local.rules"

      udevadm verify --resolve-names=late --no-style "$TMPDIR/aevora/99-local.rules"
      udevadm verify --resolve-names=late --no-style "$TMPDIR/zephyrus/99-local.rules"

      grep -qF 'KERNEL=="ntsync"' "$TMPDIR/aevora/99-local.rules"
      grep -qF 'ATTR{queue/scheduler}="kyber"' "$TMPDIR/aevora/99-local.rules"
      grep -qF 'ATTR{queue/scheduler}="bfq"' "$TMPDIR/aevora/99-local.rules"

      grep -qF 'KERNEL=="ntsync"' "$TMPDIR/zephyrus/99-local.rules"
      grep -qF 'ATTR{queue/scheduler}="kyber"' "$TMPDIR/zephyrus/99-local.rules"
      grep -qF 'ATTR{queue/scheduler}="bfq"' "$TMPDIR/zephyrus/99-local.rules"

      echo "UDEV_VERIFY_OK (aevora + zephyrus)" > "$out"
    '';

  # Disko generated script syntax & layout audit (fast, does not pull runtime closure).
  disko-script-audit =
    pkgs.runCommandLocal "check-disko-script-audit" {
      nativeBuildInputs = [pkgs.gnugrep];
    } ''
      set -euo pipefail
      aevora_script="${aevoraCfg.system.build.diskoScriptNoDeps}"
      bash -n "$aevora_script"
      # Verify both LUKS2 containers, LVM vg0, /boot 0077 masks, and all 7 Btrfs subvolumes appear in aevora's script
      for needle in cryptlvm cryptlvm2 vg0 fmask=0077 dmask=0077 @home @nix @persist @log @tmp @persist-snapshots @home-snapshots argon2id aes-xts-plain64; do
        grep -qF "$needle" "$aevora_script" || {
          echo "ERROR: expected '$needle' in generated aevora diskoScriptNoDeps script" >&2
          exit 1
        }
      done

      zephyrus_script="${zephyrusCfg.system.build.diskoScriptNoDeps}"
      bash -n "$zephyrus_script"
      # Verify single LUKS2 container, LVM vg0, /boot 0077 masks, and all 7 Btrfs subvolumes appear in zephyrus's script
      for needle in cryptlvm vg0 fmask=0077 dmask=0077 @home @nix @persist @log @tmp @persist-snapshots @home-snapshots argon2id aes-xts-plain64; do
        grep -qF "$needle" "$zephyrus_script" || {
          echo "ERROR: expected '$needle' in generated zephyrus diskoScriptNoDeps script" >&2
          exit 1
        }
      done
      if grep -qF "cryptlvm2" "$zephyrus_script"; then
        echo "ERROR: unexpected 'cryptlvm2' in single-NVMe zephyrus diskoScriptNoDeps script" >&2
        exit 1
      fi

      echo "DISKO_SCRIPT_AUDIT_OK (aevora + zephyrus)" > "$out"
    '';

  # JSON schema check + NixPak unwrapped-binary leak auditor.
  desktop-and-json-integrity = assert lib.assertMsg (leakedUnwrapped == [])
  "Unwrapped binaries leaked into aevora home.packages while nixDots.sandbox.enable = true: ${builtins.toJSON leakedUnwrapped}";
  assert lib.assertMsg mpvSandboxed
  "Expected programs.mpv.package to be NixPak-wrapped on aevora, got: ${aevoraHm.programs.mpv.package.name or ""}";
  assert lib.assertMsg imvSandboxed
  "Expected programs.imv.package to be NixPak-wrapped on aevora, got: ${aevoraHm.programs.imv.package.name or ""}";
    pkgs.runCommandLocal "check-desktop-and-json-integrity" {
      nativeBuildInputs = [pkgs.jq];
    } ''
      set -euo pipefail
      count=0
      for f in "${jsonFarm}"/*; do
        [ -e "$f" ] || continue
        jq empty "$f"
        count=$((count + 1))
      done
      while IFS= read -r -d "" f; do
        case "$f" in
          */custom-multiserver/multi-server.json) continue ;;
        esac
        jq empty "$f"
        count=$((count + 1))
      done < <(find "${../../../modules}" "${../../../hosts}" -type f -name '*.json' -print0)
      echo "JSON_AND_NIXPAK_INTEGRITY_OK (validated $count JSON files, 0 unwrapped leaks)" > "$out"
    '';
}
