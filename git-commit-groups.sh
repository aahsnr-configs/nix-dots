#!/usr/bin/env bash
# Commit the current nix-dots working tree in logical groups.
# Generated 2026-12-08 for repo: ~/Git/configs/nix-dots (branch: master)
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
  git commit -m "$msg"
}

# 1. Single-list upstream tracker (`pkgs/manifest.nix` + `pkgs/lock.json` + `pkgs/update.py`), overlay, flake wiring & contract check
commit_group "refactor(pkgs): replace pkgs/by-name with single-list manifest.nix, lock.json, and pkgs/update.py" \
  pkgs/manifest.nix \
  pkgs/lock.json \
  pkgs/lib.nix \
  pkgs/default.nix \
  pkgs/update.py \
  pkgs/by-name/brave/package.nix \
  pkgs/by-name/brave-origin/package.nix \
  scripts/update-upstream-packages.py \
  overlays/default.nix \
  flake.nix \
  nix/checks/contracts/upstream-packages.nix

# 2. Scheduled & manifest-triggered GitHub Actions updater workflow with auto-merge fallback
commit_group "ci(pkgs): trigger upstream updates on manifest changes with auto-merge" \
  .github/workflows/upstream-packages-update.yml

# 3. TeX Live upstream tracker fixes (archive-first tlpdb, tar extraction, texlua/perl overrides, git customSources)
commit_group "fix(texlive): harden archive-first tlpdb updates, extraction, and script overrides" \
  modules/home/texlive/upstream/builder.nix \
  modules/home/texlive/upstream/overrides.nix \
  modules/home/texlive/upstream/update.py

# 4. Simplified VS Code module (native programs.vscode, flake-first extensions, targeted keybindings & contract check)
commit_group "refactor(vscode): simplify module, use flake-first extensions, and fix keybindings" \
  modules/home/vscode/default.nix \
  modules/home/vscode/extensions.nix \
  modules/home/vscode/settings.nix \
  modules/home/vscode/keybindings.nix \
  modules/home/vscode/default-unbinds.nix \
  modules/home/vscode/defaults-linux.json \
  modules/home/vscode/extension-unbinds.nix \
  nix/checks/contracts/vscode-home-eval.nix

# 5. Documentation synced with single-list pkgs tracker, TeX Live CLI, and simplified VS Code module
commit_group "docs: sync pkgs/README.md and docs/Instructions.md" \
  pkgs/README.md \
  docs/Instructions.md

[[ $DRY_RUN -eq 1 ]] && exit 0

echo
git status --short
if [[ $PUSH -eq 1 ]]; then
  git push origin HEAD
fi
