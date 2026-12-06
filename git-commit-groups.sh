#!/usr/bin/env bash
# Commit the current nix-dots working tree in logical groups.
# Generated 2026-12-06 for repo: ~/Git/configs/nix-dots (branch: master)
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

# 1. Declarative VS Code Home Manager module, extensions, and settings (replacing usersettings.nix)
commit_group "feat(vscode): add declarative VS Code module, extensions, and settings" \
  modules/home/default.nix \
  modules/home/vscode/default.nix \
  modules/home/vscode/extensions.nix \
  modules/home/vscode/settings.nix \
  modules/home/vscode/usersettings.nix

# 2. Clean-slate VS Code & extension unbinds plus Spacemacs/Doom + Vim keymap
commit_group "feat(vscode): add clean-slate default/extension unbinds and Spacemacs + Vim keymap" \
  modules/home/vscode/defaults-linux.json \
  modules/home/vscode/default-unbinds.nix \
  modules/home/vscode/extension-unbinds.nix \
  modules/home/vscode/keybindings.nix

# 3. Pure Home Manager evaluation contract suite for the VS Code module
commit_group "test(vscode): add Home Manager evaluation contract suite for VS Code module" \
  nix/checks/contracts/vscode-home-eval.nix \
  nix/checks/default.nix

# 4. Sync Instructions handbook for VS Code and update TODO items
commit_group "docs: document VS Code Home Manager module and update TODO items" \
  docs/Instructions.md \
  TODO.md

[[ $DRY_RUN -eq 1 ]] && exit 0

echo
git status --short
if [[ $PUSH -eq 1 ]]; then
  git push origin HEAD
fi
