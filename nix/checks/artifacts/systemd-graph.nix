# Pillar 2: Lightweight Systemd Unit Syntax & Hardening Exposure-Score Verifier.
# Renders the exact systemd unit files from `aevora` and `zephyrus` (without realizing heavy
# runtime closures) and validates them offline with `systemd-analyze security --offline=yes`
# against strict numeric exposure-score ceilings.
{
  pkgs,
  aevoraCfg,
  zephyrusCfg,
}: let
  # Render unit texts without dragging heavy runtime binary closures into the fast check.
  # Fail loudly if any expected audited unit is missing or lacks rendered text.
  extractUnits = hostName: cfg: names:
    pkgs.linkFarm "nixdots-systemd-units-${hostName}" (
      map (
        name: let
          unit = cfg.systemd.units.${name} or null;
        in
          if unit != null && (unit.text or null) != null
          then {
            inherit name;
            path = pkgs.writeText "${hostName}-${name}" (builtins.unsafeDiscardStringContext unit.text);
          }
          else throw "[${hostName}] Expected systemd unit '${name}' with rendered text in systemd-graph audit"
      )
      names
    );

  aevoraAuditedUnitNames = [
    "ratbagd.service"
    "cups.service"
    "flatpak-repo.service"
    "jitterentropy.service"
    "audit-rules-nixos.service"
    "sshd.service"
    "chronyd.service"
    "beesd@root.service"
    "scx_loader.service"
    "lactd.service"
    "openrgb.service"
    "input-remapper.service"
  ];

  zephyrusAuditedUnitNames = [
    "ratbagd.service"
    "cups.service"
    "flatpak-repo.service"
    "jitterentropy.service"
    "audit-rules-nixos.service"
    "sshd.service"
    "chronyd.service"
    "beesd@root.service"
    "scx_loader.service"
    "input-remapper.service"
  ];

  expectedTotalUnits = builtins.length aevoraAuditedUnitNames + builtins.length zephyrusAuditedUnitNames;

  aevoraUnitsDir = extractUnits "aevora" aevoraCfg aevoraAuditedUnitNames;
  zephyrusUnitsDir = extractUnits "zephyrus" zephyrusCfg zephyrusAuditedUnitNames;
in
  pkgs.runCommandLocal "check-systemd-hardening-scores" {
    nativeBuildInputs = [pkgs.systemd pkgs.gawk];
  } ''
    set -euo pipefail
    mkdir -p "$out" "$TMPDIR/units" "$TMPDIR/run"
    export XDG_RUNTIME_DIR="$TMPDIR/run"
    total_scored=0

    audit_host() {
      local host="$1"
      local dir="$2"
      echo "=== Systemd offline security audit: $host ===" | tee -a "$out/report.txt"
      for f in "$dir"/*.service; do
        [ -e "$f" ] || continue
        unit="$(basename "$f")"
        # Basic INI/section sanity
        grep -q '^\[Unit\]\|^\[Service\]' "$f" || {
          echo "ERROR: $host/$unit missing [Unit]/[Service] header" >&2
          exit 1
        }
        # NixOS override units (e.g. ratbagd, scx_loader) inherit ExecStart from upstream package units;
        # inject a placeholder ExecStart so systemd-analyze can score the rendered hardening directives.
        work_unit="$TMPDIR/units/$host-$unit"
        cp "$f" "$work_unit"
        chmod u+w "$work_unit"
        if ! grep -q '^ExecStart=' "$work_unit"; then
          printf '\n[Service]\nExecStart=/bin/true\n' >> "$work_unit"
        fi
        # Compute real offline exposure score via systemd-analyze (`--user` uses XDG_RUNTIME_DIR inside Nix sandbox)
        summary="$(systemd-analyze --user security --offline=yes --no-pager "$work_unit" 2>&1 || true)"
        overall="$(grep -E 'Overall exposure level' <<< "$summary" | tail -n 1 || true)"
        if [ -z "$overall" ]; then
          echo "ERROR: systemd-analyze failed to score $host/$unit" >&2
          printf '%s\n' "$summary" >&2
          exit 1
        fi
        score="$(awk '{for (i=1; i<=NF; i++) if ($i ~ /^[0-9]+\.[0-9]+$/) { print $i; exit }}' <<< "$overall")"
        printf '%s\n' "$summary" > "$out/$host-$unit.txt"
        printf '%s/%s: %s (%s)\n' "$host" "$unit" "$score" "$overall" | tee -a "$out/report.txt"

        # Enforce numeric exposure-score regression ceilings on hardened units
        max_score=""
        case "$unit" in
          chronyd.service) max_score="4.0" ;;
          ratbagd.service|jitterentropy.service) max_score="6.5" ;;
          cups.service|flatpak-repo.service) max_score="8.0" ;;
        esac
        if [ -n "$max_score" ]; then
          if ! awk -v s="$score" -v m="$max_score" 'BEGIN { exit !(s <= m) }'; then
            echo "ERROR: $host/$unit exposure score $score exceeded ceiling $max_score" >&2
            exit 1
          fi
        fi

        total_scored=$((total_scored + 1))
      done
    }

    audit_host "aevora" "${aevoraUnitsDir}"
    audit_host "zephyrus" "${zephyrusUnitsDir}"

    if [ "$total_scored" -ne "${toString expectedTotalUnits}" ]; then
      echo "ERROR: expected ${toString expectedTotalUnits} scored units, got $total_scored" >&2
      exit 1
    fi

    # Verify hardened directives from modules/system/security/systemd-hardening.nix actually rendered.
    for pair in \
      "${aevoraUnitsDir}/ratbagd.service:ProtectSystem=strict" \
      "${aevoraUnitsDir}/ratbagd.service:ProtectHome=true" \
      "${aevoraUnitsDir}/ratbagd.service:MemoryDenyWriteExecute=true" \
      "${aevoraUnitsDir}/jitterentropy.service:ProtectSystem=strict" \
      "${aevoraUnitsDir}/jitterentropy.service:RestrictNamespaces=true" \
      "${aevoraUnitsDir}/flatpak-repo.service:ProtectHome=true" \
      "${aevoraUnitsDir}/flatpak-repo.service:SystemCallArchitectures=native" \
      "${aevoraUnitsDir}/audit-rules-nixos.service:local-fs.target"; do
      file="''${pair%%:*}"
      needle="''${pair#*:}"
      if [ ! -e "$file" ]; then
        echo "ERROR: expected audited unit file $file is missing" >&2
        exit 1
      fi
      grep -qF "$needle" "$file" || {
        echo "ERROR: expected '$needle' in $file" >&2
        exit 1
      }
    done

    echo "SYSTEMD_HARDENING_AUDIT_OK" | tee -a "$out/report.txt"
  ''
