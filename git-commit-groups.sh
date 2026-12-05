#!/usr/bin/env bash
# Commit the current nix-dots working tree in logical groups.
# Generated 2026-12-06 for repo: ~/Git/configs/nix-dots (branch: master)
#
# Usage:
#   git-commit-groups.sh [--dry-run] [--no-push]
#
# Intentionally excluded untracked root files:
#   - 7z-backup.sh (personal local backup script, pre-dates prior commits)
#   - git-commit-groups.sh (this helper script)
set -euo pipefail

DRY_RUN=0
PUSH=1
for arg in "$@"; do
  case "$arg" in
    --dry-run) DRY_RUN=1 ;;
    --no-push) PUSH=0 ;;
    -h|--help) sed -n '2,6p' "$0"; exit 0 ;;
    *) echo "Unknown argument: $arg" >&2; exit 2 ;;
  esac
done

REPO="${REPO:-$HOME/Git/configs/nix-dots}"
cd "$REPO"

top="$(git rev-parse --show-toplevel)"
if [[ "$(basename "$top")" != "nix-dots" ]]; then
  echo "error: not inside the nix-dots repo ($top)" >&2
  exit 1
fi

if [[ $DRY_RUN -eq 0 ]] && ! git diff --cached --quiet; then
  echo "error: index already has staged changes; run 'git reset' first" >&2
  exit 1
fi

commit_group() {
  local msg="$1"; shift
  local paths=("$@")
  echo "==> $msg (${#paths[@]} paths)"
  if [[ $DRY_RUN -eq 1 ]]; then
    printf '    %s\n' "${paths[@]}"
    return
  fi
  git add -A -- "${paths[@]}"
  if git diff --cached --quiet; then
    echo "    (nothing to commit, skipping)"
    return
  fi
  git commit -m "$msg"
}

# 1. Kernel network sysctls (default source-route + IPv6 privacy) and protocol blacklists
commit_group "feat(kernel): enforce IPv6 privacy addresses, default source-route blocks, and extra protocol blacklists" \
  modules/system/kernel/hardening.nix

# 2. OpenSSH 9.8+/10.x hardening and remoteBuilder AllowGroups fix
commit_group "fix(openssh): harden sshd defaults and add AllowGroups for nix-builder" \
  modules/system/openssh/default.nix \
  modules/system/nix/cache-server.nix

# 3. NetworkManager privacy defaults (incl. zephyrus Wi-Fi), upstream DNSSEC delegation, and VPN DNS fan-out dispatcher
commit_group "feat(network): suppress VPN/DoT DNS fan-out, disable local DNSSEC, and harden NM privacy defaults" \
  modules/system/network/default.nix \
  modules/system/network/vpn-dns-fanout-dispatcher.sh \
  nix/lib/mkHost.nix

# 4. Firewall egress DoT/DoQ pinning (output + forward), bounded sets/rpfilter logs, VPN/LAN denies, scoped Avahi mDNS, and inter-bridge isolation
commit_group "feat(firewall): pin egress DoT/DoQ, bound sets and rpfilter logs, scope Avahi mDNS, and isolate bridges" \
  modules/system/network/firewall.nix \
  modules/system/printing/default.nix \
  modules/system/virtualization/podman.nix \
  modules/system/virtualization/qemu.nix

# 5. PIA VPN hardening (CA commit pin, skgid 612, conditional net_admin, polkit allowlist), dynamic killswitch set, KeyFile escaping, and desktop notifications
commit_group "feat(vpn): harden PIA service and killswitch with dynamic endpoint allowlist and notifications" \
  modules/system/network/vpn-pia.nix \
  modules/system/network/pia-refresh.sh \
  modules/system/network/pia-connect.sh \
  modules/system/network/pia-disconnect.sh

# 6. Zero-VM behavioural labs, invariant contracts, and security hardening unit tests
commit_group "test(security): cover kernel, OpenSSH, Avahi, firewall DoT/DoQ, DNS fan-out, and PIA hardening" \
  nix/checks/contracts/system-invariants.nix \
  nix/labs/render-rulesets.nix \
  nix/labs/firewall-netns.sh \
  nix/labs/dot-resolved.sh \
  nix/labs/pia-wg-render.sh \
  tests/security-hardening.nix

# 7. Sync handbooks and extended verification documentation
commit_group "docs: sync Instructions and EXTENDED_VERIFICATION for kernel, network, OpenSSH, Avahi, and PIA hardening" \
  docs/Instructions.md \
  docs/EXTENDED_VERIFICATION.md

# 8. Agent response-style guidance and TODO updates
commit_group "chore(docs): add response style guidance to AGENTS.md and update TODO items" \
  AGENTS.md \
  TODO.md

[[ $DRY_RUN -eq 1 ]] && exit 0

echo
git status --short
if [[ $PUSH -eq 1 ]]; then
  git push origin HEAD
fi
