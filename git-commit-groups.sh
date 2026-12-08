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
  git commit -m "$msg" -m "Assisted-by: Antigravity:gemini-4-neon"
}

# 1. TeX Live module & upstream CTAN tracker hardening (GPG verification, lock/builder/override fixes, patch-scripts.sed)
commit_group "fix(texlive): harden upstream tracker and build" \
  flake.nix \
  modules/home/texlive/default.nix \
  modules/home/texlive/upstream/builder.nix \
  modules/home/texlive/upstream/manifest.nix \
  modules/home/texlive/upstream/overrides.nix \
  modules/home/texlive/upstream/patch-scripts.sed \
  modules/home/texlive/upstream/update.py

# 2. Antigravity module audit fixes, NixPak Brave export, OpenCode AGENTS.md decoupling & agent contract/lab checks
commit_group "fix(antigravity): harden auth, plugins, opencode" \
  modules/home/antigravity/app.nix \
  modules/home/antigravity/auth.nix \
  modules/home/antigravity/cli.nix \
  modules/home/antigravity/default.nix \
  modules/home/antigravity/plugins.nix \
  modules/home/nixpak/default.nix \
  modules/home/opencode/AGENTS.md \
  modules/home/opencode/default.nix \
  nix/checks/contracts/agent-home-eval.nix \
  nix/labs/hm-activation.sh

# 3. Emacs Home Manager module & Elisp config audit fixes (doom-snippets .nosearch, 0 byte-compile warnings, runtime fixes)
commit_group "fix(emacs): resolve config, load-path, lint bugs" \
  modules/home/emacs/default.nix \
  modules/home/emacs/packages.nix \
  modules/home/emacs/config/ar-macros.el \
  modules/home/emacs/config/completion-config.el \
  modules/home/emacs/config/core-config.el \
  modules/home/emacs/config/dev-config.el \
  modules/home/emacs/config/early-init.el \
  modules/home/emacs/config/editor-config.el \
  modules/home/emacs/config/init.el \
  modules/home/emacs/config/keybinds-config.el \
  modules/home/emacs/config/lang-config.el \
  modules/home/emacs/config/llm-config.el \
  modules/home/emacs/config/org-config.el \
  modules/home/emacs/config/tools-config.el \
  modules/home/emacs/config/ui-config.el \
  modules/home/emacs/config/vc-projects-config.el

# 4. Artifact checks updated for TeX Live compile verification and Emacs nix-lint coverage
commit_group "test(checks): expand texlive and emacs coverage" \
  nix/checks/artifacts/toolchains.nix

# 5. Documentation and TODO updates synced with TeX Live, Antigravity, and module reviews
commit_group "docs: sync Instructions.md, rtk docs, and TODO" \
  docs/Instructions.md \
  docs/rtk+agy-fast+billion-context.md \
  TODO.md

[[ $DRY_RUN -eq 1 ]] && exit 0

echo
git status --short
if [[ $PUSH -eq 1 ]]; then
  git push origin HEAD
fi
