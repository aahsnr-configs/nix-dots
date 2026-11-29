#!/usr/bin/env bash
set -Eeuo pipefail

die() {
  printf 'error: %s\n' "$*" >&2
  exit 1
}

confirm() {
  local answer
  read -r -p "$1 [y/N] " answer
  [[ "$answer" == [yY] || "$answer" == [yY][eE][sS] ]]
}

stage_paths() {
  local path
  local -a pending=()
  for path in "$@"; do
    if ! git diff --quiet -- "$path" || [[ -n $(git ls-files --others --exclude-standard -- "$path") ]]; then
      pending+=("$path")
    fi
  done
  if ((${#pending[@]})); then
    git add -A -- "${pending[@]}"
  fi
}

stage_hunks() {
  local path
  for path in "$@"; do
    if ! git diff --quiet -- "$path"; then
      printf '\nSelect only the hunks for this phase in %s.\n' "$path"
      git add -p -- "$path"
    fi
  done
}

commits_created=0

stage_desktop() {
  stage_paths \
    modules/home/caelestia/default.nix \
    modules/home/hypr \
    modules/home/hyprland \
    modules/home/hyprpaper \
    modules/home/niri \
    modules/home/scripts/bin/wsaction.fish \
    modules/home/scripts/default.nix \
    modules/system/default.nix \
    modules/system/hyprland \
    modules/system/portal/default.nix \
    modules/system/services/default.nix \
    modules/system/services/disable-lid.nix \
    modules/system/systemd/default.nix
  stage_hunks flake.nix modules/home/default.nix modules/home/misc/notes.md modules/home/scripts/final-scripts.md
}

stage_zsh() {
  stage_paths modules/home/zsh/default.nix modules/home/catppuccin/default.nix
  stage_hunks modules/home/default.nix
}

stage_applications() {
  stage_paths \
    modules/home/atuin \
    modules/home/bat \
    modules/home/cava \
    modules/home/direnv \
    modules/home/fastfetch \
    modules/home/fd-find \
    modules/home/fzf \
    modules/home/imv \
    modules/home/kitty \
    modules/home/tldr \
    modules/home/tmux \
    modules/home/yazi \
    modules/home/zathura \
    modules/home/eza/default.nix \
    modules/home/nvim/default.nix \
    modules/home/pay-respects/default.nix \
    modules/home/starship \
    modules/home/zoxide/default.nix
  stage_hunks \
    modules/home/default.nix \
    modules/home/dev/default.nix \
    modules/system/greeter/default.nix
}

stage_local_packages() {
  stage_paths \
    overlays \
    pkgs \
    modules/home/pkgs/default.nix \
    modules/system/pkgs/default.nix \
    modules/system/nix/default.nix
  stage_hunks flake.nix
}

stage_docs() {
  stage_paths \
    AGENTS.md \
    .agents/skills/nix-language/SKILL.md \
    .agents/skills/nix-language/agents/openai.yaml \
    .agents/skills/nixos-repo/SKILL.md \
    .agents/skills/nixos-repo/agents/openai.yaml \
    TODO.md \
    docs/apparmor.html
}

stage_unused_apps() {
  stage_paths \
    modules/home/anyrun \
    modules/home/brave \
    modules/home/fish \
    modules/home/foot \
    modules/home/gammastep
  stage_hunks modules/home/default.nix flake.nix modules/system/misc/default.nix
}

stage_assets() {
  if ! git diff --quiet -- assets/; then
    git add -u -- assets/
  fi
}

stage_helper() {
  git add -- git-phases.sh
}

run_phase() {
  local title=$1 subject=$2 body=$3 stage_function=$4

  printf '\n=== %s ===\n\n%s\n\n%s\n' "$title" "$subject" "$body"
  confirm 'Stage this phase?' || return 0
  "$stage_function"

  if git diff --cached --quiet; then
    printf 'No changes staged for this phase; skipping.\n'
    return 0
  fi

  printf '\nReview staged paths and summary:\n'
  git diff --cached --name-status
  git diff --cached --stat
  confirm 'Commit this phase with the description above?' || {
    printf 'Leaving staged changes in the index. Use git reset to unstage them without discarding edits.\n'
    exit 0
  }
  git commit -m "$subject" -m "$body"
  commits_created=$((commits_created + 1))
}

[[ -t 0 ]] || die 'Run this script in an interactive terminal.'
command -v git >/dev/null || die 'git is required.'
git rev-parse --show-toplevel >/dev/null 2>&1 || die 'Run this from inside the nix-dots repository.'
cd "$(git rev-parse --show-toplevel)"

if ! git diff --cached --quiet; then
  printf 'The index already contains staged paths:\n' >&2
  git diff --cached --name-status >&2
  die 'Review these entries, then run git reset to unstage them without discarding worktree edits before rerunning this script.'
fi

git_dir=$(git rev-parse --absolute-git-dir)
[[ -w "$git_dir" ]] || die "Git directory is not writable: $git_dir"
git symbolic-ref -q HEAD >/dev/null || die 'A branch must be checked out before creating phase commits.'

printf '%s\n' \
  'This script stages and commits one phase at a time, then offers one push.' \
  'Git signing and SSH settings are left intact; failures stop the script without bypassing them.' \
  'modules/system/users/default.nix is deliberately left unstaged for a separate sensitive review.'

run_phase \
  '1. Hyprland and compositor setup' \
  'feat(desktop): port Hyprland setup to Home Manager' \
  'Port the Hyprland and Pyprland desktop configuration into Nix modules and wire the required inputs. Update desktop launch, keybind, monitor, and rule integration, and remove the superseded Niri and Caelestia setup.' \
  stage_desktop

run_phase \
  '2. Zsh migration' \
  'feat(shell): migrate the Home Manager shell to Zsh' \
  'Port the user Zsh configuration into Home Manager, enable the required Zsh integrations, and remove the imported Fish shell configuration while retaining unrelated Fish utility scripts.' \
  stage_zsh

run_phase \
  '3. Home Manager application modules' \
  'feat(home): configure applications with native Nix modules' \
  'Update the Atuin, Bat, Cava, Direnv, Fastfetch, fd, fzf, imv, Kitty, tealdeer, tmux, Yazi, Zathura, and Starship configurations. Keep application settings in Nix and update related package, theme, and shell integration wiring.' \
  stage_applications

run_phase \
  '4. Local package cleanup' \
  'chore(packages): remove root overlays and package directories' \
  'Remove the repository-root overlays/ and pkgs/ directories and clean up references to those local packages. Keep package definitions that remain under the system and Home Manager module trees.' \
  stage_local_packages

run_phase \
  '5. Repository guidance' \
  'docs: refresh repository workflow guidance' \
  'Update the repository instructions and Nix skills to describe the current module layout, scoped validation rules, ignored flake.lock policy, and Nix argument style.' \
  stage_docs

run_phase \
  '6. Remove unused application modules' \
  'chore(home): remove unused application modules' \
  'Remove the AnyRun, Brave, Fish, Foot, and Gammastep Home Manager module directories and their module references. Drop AnyRun input and cache references and remove stale Foot settings while preserving unrelated browser references.' \
  stage_unused_apps

run_phase \
  '7. Asset cleanup' \
  'chore(assets): remove legacy artwork files' \
  'Remove the 122 deleted files under assets/ as a distinct artwork cleanup phase.' \
  stage_assets

run_phase \
  '8. Git helper script' \
  'chore(git): add interactive phased commit helper' \
  'Add an interactive helper that stages and commits the repository changes in reviewable phases, preserves configured commit signing, and asks before pushing.' \
  stage_helper

printf '\nRemaining worktree status:\n'
git status --short
if (( commits_created == 0 )); then
  printf 'No phase commits were created; no push attempted.\n'
elif confirm 'Push the commits now using the configured Git/SSH setup?'; then
  git push
else
  printf 'Commits remain local. Push later with git push.\n'
fi
