#!/usr/bin/env bash
# Commit the current nix-dots working tree in logical groups.
# Generated 2026-12-09 for repo: ~/Git/configs/nix-dots (branch: master)
#
# Usage:
#   git-commit-groups.sh [--dry-run] [--no-push]
#
# Intentionally excluded files:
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
  git commit -m "$msg" -m "Assisted-by: Antigravity:gemini-4-neon"
}

# 1. Shared Btrfs storage maintenance and preservation modules + aevora refactor
commit_group "feat(storage): share btrfs and preservation" \
  modules/system/storage/btrfs.nix \
  modules/system/storage/preservation.nix \
  hosts/aevora/storage.nix \
  hosts/aevora/preservation.nix \
  hosts/aevora/configuration.nix

# 2. zephyrus host parity: single-NVMe Disko, storage/preservation, Optimus-tuned gaming, flake/mkHost wiring
commit_group "feat(zephyrus): align storage, disko, and gaming" \
  flake.nix \
  nix/lib/mkHost.nix \
  hosts/zephyrus/disko.nix \
  hosts/zephyrus/storage.nix \
  hosts/zephyrus/preservation.nix \
  hosts/zephyrus/hardware-configuration.nix \
  hosts/zephyrus/configuration.nix \
  modules/home/gaming/default.nix

# 3. Extend pure contract provers, artifact checks, variants, and gaming test for zephyrus parity
commit_group "test(checks): add zephyrus parity coverage" \
  nix/lib/variants.nix \
  nix/checks/default.nix \
  nix/checks/contracts/preservation.nix \
  nix/checks/contracts/phase2-agenix.nix \
  nix/checks/contracts/system-invariants.nix \
  nix/checks/artifacts/configs-and-policies.nix \
  nix/checks/artifacts/systemd-graph.nix \
  tests/gaming.nix

# 4. Regenerate upstream TeX Live lockfile to schemaVersion 2
commit_group "fix(texlive): update lock.json to schema v2" \
  modules/home/texlive/upstream/lock.json

# 5. Remove python313 from shared system packages
commit_group "chore(pkgs): drop python313 from system pkgs" \
  modules/system/pkgs/default.nix

# 6. Sync docs/Instructions.md, AGENTS.md, TODO.md, and remove skills.md
commit_group "docs: sync host parity and clean up notes" \
  AGENTS.md \
  docs/Instructions.md \
  TODO.md \
  skills.md

[[ $DRY_RUN -eq 1 ]] && exit 0

echo
git status --short
if [[ $PUSH -eq 1 ]]; then
  git push origin HEAD
fi
