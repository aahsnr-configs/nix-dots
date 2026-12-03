# Post-Update & Setup Instructions

Manual steps you may need to perform after the Emacs module setup and audit fixes.

## 1. GitHub Settings for Weekly Auto-Merging Emacs Updates

The workflow [`.github/workflows/emacs-packages-update.yml`](.github/workflows/emacs-packages-update.yml) runs every Sunday at 23:00 UTC (Monday 05:00 Asia/Dhaka) and can also be triggered manually.

1. **Enable Auto-Merge on the repository**:
   - Go to **Settings -> General -> Pull Requests** and enable **Allow auto-merge**.
2. **Allow GitHub Actions to create pull requests**:
   - Go to **Settings -> Actions -> General -> Workflow permissions** and enable **Allow GitHub Actions to create and approve pull requests**.
3. **If `main` has branch protection requiring status checks or approvals**:
   - PRs created with the default `GITHUB_TOKEN` do not trigger `on: pull_request` checks.
   - Create a fine-grained Personal Access Token (or GitHub App token) scoped to this repository with:
     - **Contents**: Read and write
     - **Pull requests**: Read and write
   - Add it under **Settings -> Secrets and variables -> Actions -> New repository secret** as `AUTO_MERGE_TOKEN`.
   - If `main` has no required checks, you can skip this step—the workflow automatically falls back to `GITHUB_TOKEN`.
4. **Test the workflow manually (optional)**:
   - Open **Actions -> Update upstream Emacs packages -> Run workflow**.

## 2. Rebuild Your NixOS Configuration

Live system switches are intentionally not run automatically. First stage any newly created files so Nix flakes can see them (`git add` or `git add -N`), then apply the changes on your target host:

```bash
# Make sure new untracked files under modules/home/emacs/ are tracked by Git
git add modules/home/emacs/ .github/workflows/emacs-packages-update.yml

# On aevora
sudo nixos-rebuild switch --flake .#aevora

# On zephyrus
sudo nixos-rebuild switch --flake .#zephyrus
```

Restart the Emacs user daemon after switching so it picks up the new `emacs-pgtk` 31.1 binary, `LSP_USE_PLISTS=true`, and compiled `ar-emacs-config`:

```bash
systemctl --user restart emacs
```

## 3. Emacs First-Run & Gemini / ACP Authentication

- **`agent-shell` (`SPC o a p` / `SPC o a g` / `SPC o a a`)**:
  - `SPC o a p` opens the interactive ACP agent picker with `gemini-cli` preselected.
  - If `GEMINI_API_KEY` is exported in your environment, `agent-shell` authenticates with it automatically; otherwise it falls back to interactive OAuth login (`:login t`).
  - Run `gemini` once in a terminal if you prefer OAuth login over an API key.
- **`gptel` (`SPC o l ...`)**:
  - Export `GEMINI_API_KEY` in your shell/environment (or add an entry for `generativelanguage.googleapis.com` in `~/.authinfo.gpg`).
- **Clean up legacy non-Nix Emacs state (if migrating from Bazzite / Elpaca)**:
  - Pure-Elisp packages are now built in `/nix/store`. If you have leftover mutable state from Bazzite (`~/.local/share/emacs/elpaca` or an old `~/.emacs.d`), back it up or remove it so it does not shadow the Nix-managed `~/.config/emacs`.

## 4. Managing Upstream Emacs Packages Manually

You can run the updater from any directory inside this repository (it automatically resolves the repo root and uses lightweight `emacs-nox`):

```bash
# Update all upstream packages in modules/home/emacs/upstream/lock.json
nix run .#update-emacs-packages

# Dry-run check (exits 1 if updates are available, writes nothing)
nix run .#update-emacs-packages -- --check

# Update only specific packages
nix run .#update-emacs-packages -- --package magit --package gptel
```

To add a new pure-Elisp package:
1. Add its name to `packages` in [`modules/home/emacs/upstream/manifest.nix`](modules/home/emacs/upstream/manifest.nix) (and add entries to `customRecipes`, `extraRequires`, or `extraFiles` if needed).
2. Run `nix run .#update-emacs-packages`.
3. Commit the updated `manifest.nix` and `lock.json`.

## 5. Re-enabling Legacy Doom Emacs (`modules/home/doom/`)

[`modules/home/doom/`](modules/home/doom/default.nix) was kept intact, while the unused `nix-doom-emacs-unstraightened` flake input was pruned from `flake.nix` and `flake.lock`. If you ever decide to import `modules/home/doom` again in `modules/home/default.nix`, re-add the input to `flake.nix` and run `nix flake lock`:

```nix
nix-doom-emacs-unstraightened = {
  url = "github:marienz/nix-doom-emacs-unstraightened";
  inputs.nixpkgs.follows = "nixpkgs";
};
```
