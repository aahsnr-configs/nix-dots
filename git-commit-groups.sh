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

# 1. Flake input pins and lockfile (agent-skills, SHA-pinned skill repos incl. ponytail-skills)
commit_group "chore(flake): update skill inputs and pin ponytail-skills" \
  flake.nix \
  flake.lock

# 2. Declarative strict-allowlist Agent Skills and OpenCode v2 Home Manager modules
commit_group "feat(skills): add declarative allowlisted skills and OpenCode v2 modules" \
  modules/home/default.nix \
  modules/home/skills/default.nix \
  modules/home/skills/approved.nix \
  modules/home/skills/local/README.md \
  modules/home/opencode/default.nix

# 3. Remove legacy vendored repo-local .agents/skills copies (replaced by declarative bundle)
commit_group "chore(skills): remove vendored repo-local .agents/skills directory" \
  .agents/skills

# 4. Antigravity plugin stack scoping (disable context-mode by default, scope lean-ctx MCP-only,
#    add rtk/lean-ctx/billion-context configs, and plain-English concise AGENTS.md)
commit_group "feat(antigravity): scope plugin stack, add bili config, and tighten AGENTS.md" \
  modules/home/antigravity/AGENTS.md \
  modules/home/antigravity/app.nix \
  modules/home/antigravity/default.nix \
  modules/home/antigravity/plugins.nix

# 5. VS Code: symlink Nix-packaged agy CLI for Google.google-antigravity extension
commit_group "feat(vscode): symlink Nix-packaged agy CLI and update contract check" \
  modules/home/vscode/default.nix \
  nix/checks/contracts/vscode-home-eval.nix

# 6. Contract evaluation suites, Nix lint paths, and CI workflow wiring
commit_group "test(agents): add skills contract suite, update agent checks, and wire CI" \
  nix/checks/contracts/agent-home-eval.nix \
  nix/checks/contracts/skills-home-eval.nix \
  nix/checks/default.nix \
  nix/checks/artifacts/toolchains.nix \
  .github/workflows/ci.yml

# 7. Core docs synced for declarative skills, OpenCode, and updated Antigravity stack
commit_group "docs: sync Instructions, AGENTS.md, and antigravity-skills guide" \
  AGENTS.md \
  docs/Instructions.md \
  docs/antigravity-skills.md

# 8. Reference notes, architecture diagram, skills comparison, and RTK sample plugin
commit_group "docs: add Antigravity plugin notes, RTK reference bundle, and skills comparison" \
  docs/.agents/plugins/rtk \
  docs/antigravity-plugins-architecture.png \
  docs/how_to_make_them_equal_or_measure_the_exact_gap.md \
  docs/plugins.md \
  skills.md

[[ $DRY_RUN -eq 1 ]] && exit 0

echo
git status --short
if [[ $PUSH -eq 1 ]]; then
  git push origin HEAD
fi
