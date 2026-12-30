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
  zephyrusHm = zephyrusCfg.home-manager.users.ahsan;

  # Extract `.text`-backed and lightweight `.source`-backed (`formats.json.generate` `value`
  # and Stylix `palette.json` `jsonData`) JSON configs from Home Manager without pulling heavy
  # builders like Stylix's Haskell `palette-generator` (GHC) into the fast gate.
  extractJsonText = f: let
    srcAttrs =
      if (f.source or null) != null && lib.isDerivation f.source
      then (f.source.drvAttrs or {})
      else {};
  in
    if (f.text or null) != null
    then builtins.unsafeDiscardStringContext f.text
    else if (srcAttrs ? value) && builtins.isString srcAttrs.value
    then builtins.unsafeDiscardStringContext srcAttrs.value
    else if (srcAttrs ? jsonData) && builtins.isString srcAttrs.jsonData
    then builtins.unsafeDiscardStringContext srcAttrs.jsonData
    else null;

  hmJsonEntriesFor = hostName: hm: let
    allJson = lib.filterAttrs (name: _: lib.hasSuffix ".json" name) (hm.xdg.configFile // hm.home.file);
    extracted = lib.mapAttrs (_: extractJsonText) allJson;
    nonNull = lib.filterAttrs (_: text: text != null) extracted;
  in
    lib.mapAttrsToList (name: text: {
      name = "${hostName}__" + builtins.replaceStrings ["/"] ["__"] (lib.removePrefix "/" name);
      path = pkgs.writeText "json-check" text;
    })
    nonNull;

  jsonFarm = pkgs.linkFarm "nixdots-hm-json-configs" (
    (hmJsonEntriesFor "aevora" aevoraHm)
    ++ (hmJsonEntriesFor "zephyrus" zephyrusHm)
  );

  # Verify NixPak sandboxed packages do not collide with unwrapped binaries in home.packages
  # or environment.systemPackages on either host.
  pkgNamesOf = list: map (p: p.pname or p.name or "") list;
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
    "transmission"
    "mpv"
    "imv"
  ];
  findLeaked = list: let
    names = pkgNamesOf list;
  in
    builtins.filter (n: builtins.elem n names) forbiddenUnwrappedWhenSandboxed;

  aevoraLeakedHm = findLeaked aevoraHm.home.packages;
  zephyrusLeakedHm = findLeaked zephyrusHm.home.packages;
  aevoraLeakedSys = findLeaked aevoraCfg.environment.systemPackages;
  zephyrusLeakedSys = findLeaked zephyrusCfg.environment.systemPackages;

  aevoraMpvSandboxed = lib.hasPrefix "nixpak-" (aevoraHm.programs.mpv.package.name or "");
  aevoraImvSandboxed = lib.hasPrefix "nixpak-" (aevoraHm.programs.imv.package.name or "");
  zephyrusMpvSandboxed = lib.hasPrefix "nixpak-" (zephyrusHm.programs.mpv.package.name or "");
  zephyrusImvSandboxed = lib.hasPrefix "nixpak-" (zephyrusHm.programs.imv.package.name or "");

  aevoraUdevRules = pkgs.writeText "aevora-99-local.rules" (
    builtins.unsafeDiscardStringContext (aevoraCfg.services.udev.extraRules or "")
  );
  zephyrusUdevRules = pkgs.writeText "zephyrus-99-local.rules" (
    builtins.unsafeDiscardStringContext (zephyrusCfg.services.udev.extraRules or "")
  );
  ntsyncRulesPkg = hostName: cfg: let
    matches = builtins.filter (p: (p.name or "") == "70-ntsync.rules") cfg.services.udev.packages;
  in
    assert lib.assertMsg (matches != [])
    "[${hostName}] Expected 70-ntsync.rules in services.udev.packages (must run before 73-seat-late.rules)";
      builtins.head matches;
  aevoraNtsyncPkg = ntsyncRulesPkg "aevora" aevoraCfg;
  zephyrusNtsyncPkg = ntsyncRulesPkg "zephyrus" zephyrusCfg;

  aevoraSshdConfigSrc = aevoraCfg.environment.etc."ssh/sshd_config".source;
  zephyrusSshdConfigSrc = zephyrusCfg.environment.etc."ssh/sshd_config".source;

  # Preserve string context on ExecStart so the generated `/nix/store/...-chrony.conf`
  # is included in the sandbox closure for real `chronyd -p` parsing.
  aevoraChronyExecStart = aevoraCfg.systemd.services.chronyd.serviceConfig.ExecStart;
  zephyrusChronyExecStart = zephyrusCfg.systemd.services.chronyd.serviceConfig.ExecStart;

  # Trigger NixOS's real `nftables-rules` derivation (which compiles & validates the
  # full firewall ruleset inside Linux Kernel Library via `checkRuleset = true`).
  # `ExecStart` entries may be derivations or strings carrying Nix string context.
  checkNftables = hostName: hostCfg: let
    execEntries =
      builtins.filter (
        entry:
          (lib.isDerivation entry && lib.hasInfix "nftables-rules" (entry.name or ""))
          || (builtins.isString entry && lib.hasInfix "nftables-rules" entry)
      )
      hostCfg.systemd.services.nftables.serviceConfig.ExecStart;
    rulesRef = builtins.head execEntries;
  in
    if lib.isDerivation rulesRef
    then rulesRef
    else
      pkgs.runCommandLocal "check-nftables-${hostName}" {} ''
        rules_cmd=${lib.escapeShellArg rulesRef}
        rules_file="''${rules_cmd##* -f }"
        test -s "$rules_file" || {
          echo "ERROR: [${hostName}] nftables rules file missing or empty: $rules_file" >&2
          exit 1
        }
        printf 'OK: %s nftables ruleset validated (%s)\n' ${lib.escapeShellArg hostName} "$rules_file" > "$out"
      '';
in {
  openssh-config =
    pkgs.runCommandLocal "check-openssh-config" {
      nativeBuildInputs = [pkgs.openssh pkgs.gnugrep];
    } ''
      set -euo pipefail
      ssh-keygen -q -t ed25519 -N "" -f "$TMPDIR/host_ed25519_key"
      ssh-keygen -q -t rsa -b 2048 -N "" -f "$TMPDIR/host_rsa_key"

      check_sshd() {
        local host="$1"
        local src="$2"
        local cfg="$TMPDIR/sshd_config_$host"

        # Strip HostKey/PidFile paths that point to /persist or /run
        grep -vE '^\s*(HostKey|PidFile)\b' "$src" > "$cfg"

        sshd -t \
          -f "$cfg" \
          -o "HostKey=$TMPDIR/host_ed25519_key" \
          -o "HostKey=$TMPDIR/host_rsa_key" \
          -o "PidFile=none"

        # Assert critical security directives rendered cleanly
        grep -qE '^Port 47$' "$cfg"
        grep -qE '^PermitRootLogin no$' "$cfg"
        grep -qE '^PasswordAuthentication no$' "$cfg"
        grep -qE '^AllowUsers ahsan$' "$cfg"
        grep -qE '^AllowTcpForwarding no$' "$cfg"
        grep -qE '^X11Forwarding no$' "$cfg"
      }

      check_sshd aevora "${aevoraSshdConfigSrc}"
      check_sshd zephyrus "${zephyrusSshdConfigSrc}"
      grep -qE '^ListenAddress 127\.0\.0\.1:47$' "$TMPDIR/sshd_config_zephyrus"

      echo "OPENSSH_CONFIG_OK (aevora + zephyrus)" > "$out"
    '';

  chrony-config =
    pkgs.runCommandLocal "check-chrony-config" {
      nativeBuildInputs = [pkgs.chrony pkgs.gnugrep pkgs.gawk];
    } ''
      set -euo pipefail
      check_chrony() {
        local host="$1"
        local exec_line="$2"
        local conf_path
        conf_path="$(awk '{for (i=1; i<=NF; i++) if ($i == "-f") { print $(i+1); exit }}' <<< "$exec_line")"
        test -n "$conf_path"
        test -r "$conf_path"
        chronyd -p -f "$conf_path" > "$TMPDIR/chrony_$host.parsed"
        grep -qiE '\bnts\b' "$conf_path"
        grep -qE '^\s*minsources\s+2\b' "$conf_path"
      }

      check_chrony aevora '${aevoraChronyExecStart}'
      check_chrony zephyrus '${zephyrusChronyExecStart}'
      echo "CHRONY_CONFIG_OK (aevora + zephyrus)" > "$out"
    '';

  # Validate generated Home Manager `topgrade.toml` against the pinned `topgrade` binary's
  # strict serde schema (catches removed keys like v18 `no_self_update` and deprecated step names
  # even though `topgrade --dry-run` exits 0 on config parse errors).
  topgrade-config =
    pkgs.runCommandLocal "check-topgrade-config" {
      nativeBuildInputs = [pkgs.topgrade];
    } ''
      set -euo pipefail
      export HOME="$TMPDIR/home"
      export XDG_DATA_HOME="$TMPDIR/data"
      mkdir -p "$HOME" "$XDG_DATA_HOME"

      check_topgrade() {
        local host="$1"
        local cfg="$2"
        local output
        output="$(topgrade --config "$cfg" --dry-run --no-ask-retry --only custom_commands 2>&1)"
        if [ -n "$output" ]; then
          echo "ERROR: [$host] topgrade rejected or warned on generated config ($cfg):" >&2
          printf '%s\n' "$output" >&2
          exit 1
        fi
      }

      check_topgrade aevora "${aevoraHm.xdg.configFile."topgrade.toml".source}"
      check_topgrade zephyrus "${zephyrusHm.xdg.configFile."topgrade.toml".source}"
      echo "TOPGRADE_CONFIG_OK (aevora + zephyrus: $(topgrade --version))" > "$out"
    '';

  # Built-in NixOS nftables sandbox validator (runs real `nft -c` inside Linux Kernel Library!).
  nftables-aevora = checkNftables "aevora" aevoraCfg;
  nftables-zephyrus = checkNftables "zephyrus" zephyrusCfg;

  # Validate udev 70-ntsync.rules (pre-73-seat-late uaccess) and extraRules (kyber/bfq I/O schedulers,
  # NVIDIA, SANE, VirtualBox) with real `udevadm verify` without realizing heavy runtime closures.
  udev-verify =
    pkgs.runCommandLocal "check-udev-verify" {
      nativeBuildInputs = [pkgs.systemd pkgs.gnugrep];
    } ''
      set -euo pipefail
      mkdir -p "$TMPDIR/aevora" "$TMPDIR/zephyrus"
      cp "${aevoraNtsyncPkg}/etc/udev/rules.d/70-ntsync.rules" "$TMPDIR/aevora/70-ntsync.rules"
      cp "${zephyrusNtsyncPkg}/etc/udev/rules.d/70-ntsync.rules" "$TMPDIR/zephyrus/70-ntsync.rules"
      cp "${aevoraUdevRules}" "$TMPDIR/aevora/99-local.rules"
      cp "${zephyrusUdevRules}" "$TMPDIR/zephyrus/99-local.rules"

      for host in aevora zephyrus; do
        udevadm verify --resolve-names=late --no-style \
          "$TMPDIR/$host/70-ntsync.rules" \
          "$TMPDIR/$host/99-local.rules"

        grep -qF 'KERNEL=="ntsync", MODE="0660", TAG+="uaccess"' "$TMPDIR/$host/70-ntsync.rules"
        if grep -qF 'KERNEL=="ntsync"' "$TMPDIR/$host/99-local.rules"; then
          echo "ERROR: $host ntsync rule must live in 70-ntsync.rules, not 99-local.rules" >&2
          exit 1
        fi
        grep -qF 'ATTR{queue/scheduler}="kyber"' "$TMPDIR/$host/99-local.rules"
        grep -qF 'ATTR{queue/scheduler}="bfq"' "$TMPDIR/$host/99-local.rules"
      done

      echo "UDEV_VERIFY_OK (aevora + zephyrus: 70-ntsync.rules + 99-local.rules)" > "$out"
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

  # JSON schema check + NixPak unwrapped-binary leak auditor (both hosts, home + system packages).
  desktop-and-json-integrity =
    assert lib.assertMsg (aevoraLeakedHm == [])
    "Unwrapped binaries leaked into aevora home.packages while nixDots.sandbox.enable = true: ${builtins.toJSON aevoraLeakedHm}";
    assert lib.assertMsg (zephyrusLeakedHm == [])
    "Unwrapped binaries leaked into zephyrus home.packages while nixDots.sandbox.enable = true: ${builtins.toJSON zephyrusLeakedHm}";
    assert lib.assertMsg (aevoraLeakedSys == [])
    "Unwrapped binaries leaked into aevora environment.systemPackages while nixDots.sandbox.enable = true: ${builtins.toJSON aevoraLeakedSys}";
    assert lib.assertMsg (zephyrusLeakedSys == [])
    "Unwrapped binaries leaked into zephyrus environment.systemPackages while nixDots.sandbox.enable = true: ${builtins.toJSON zephyrusLeakedSys}";
    assert lib.assertMsg aevoraMpvSandboxed
    "Expected programs.mpv.package to be NixPak-wrapped on aevora, got: ${aevoraHm.programs.mpv.package.name or ""}";
    assert lib.assertMsg aevoraImvSandboxed
    "Expected programs.imv.package to be NixPak-wrapped on aevora, got: ${aevoraHm.programs.imv.package.name or ""}";
    assert lib.assertMsg zephyrusMpvSandboxed
    "Expected programs.mpv.package to be NixPak-wrapped on zephyrus, got: ${zephyrusHm.programs.mpv.package.name or ""}";
    assert lib.assertMsg zephyrusImvSandboxed
    "Expected programs.imv.package to be NixPak-wrapped on zephyrus, got: ${zephyrusHm.programs.imv.package.name or ""}";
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
          jq empty "$f"
          count=$((count + 1))
        done < <(find "${../../../modules}" "${../../../hosts}" "${../../../pkgs}" -type f -name '*.json' -print0)
        echo "JSON_AND_NIXPAK_INTEGRITY_OK (validated $count JSON files across aevora + zephyrus + repo, 0 unwrapped leaks)" > "$out"
      '';
}
