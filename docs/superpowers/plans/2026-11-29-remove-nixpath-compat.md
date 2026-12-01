# Remove NIX_PATH Compatibility and Unneeded shell.nix

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:executing-plans to implement this plan task-by-task.

**Goal:** Remove the system `nix.nixPath` compatibility mapping and delete the unneeded root `shell.nix`.

**Architecture:** The user no longer needs `shell.nix`; delete it instead of migrating its legacy `<nixpkgs>` import. Remove the NixOS `nix.nixPath` mapping and update local skill guidance; preserve registry pinning.

**Tech Stack:** Nix, NixOS modules, flakes.

**Spec:** User-approved decision in this session to remove the supported-but-legacy `<nixpkgs>` compatibility path and delete its unneeded caller.

## Global Constraints

- Do not run full NixOS host evaluation/build or a system switch.
- Do not run Statix.
- Preserve all existing worktree changes.
- Keep `flake.lock` ignored; do not force-add it.
- Add no dependencies or unrelated cleanup.

## Review Focus

- `nix.registry` and its pinning behavior must remain unchanged.
- No active module, script, or local skill guidance may continue to require `shell.nix`, `<nixpkgs>`, or `nix.nixPath`.
- Root `AGENTS.md` must not claim that `modules/system/users/default.nix` sets the old literal initial password, which was removed in the prior approved audit.
- The previous full `shell.nix` evaluation failed on its pre-existing `vimPlugins.null-ls-nvim` reference (`has been removed: upstream deleted repository`); deleting this unused file removes that broken path without changing unrelated package configuration.

---

### Task 1: Remove unused shell and NIX_PATH mapping

**Files:**

- Modify: `modules/system/nix/default.nix:27-29`
- Delete: `shell.nix`
- Modify: `AGENTS.md:18,25`
- Modify: `.agents/skills/nixos-repo/SKILL.md:34`
- Modify: `.agents/skills/nix-language/SKILL.md:16`

**Interfaces:**

- No current runtime consumer requires `shell.nix`; re-check references before deleting it.

- [x] Search for all `shell.nix`, `<nixpkgs>`, and `nix.nixPath` references; verify the file has no remaining active consumers.
- [x] Delete the unused root `shell.nix`.
- [x] Remove the `nix.nixPath` mapping and its legacy-channel comments from `modules/system/nix/default.nix`; leave `nix.registry` unchanged.
- [x] Remove the now-unused `config` module argument from `modules/system/nix/default.nix`.
- [x] Update root `AGENTS.md` and both local skill guides to remove obsolete `shell.nix` instructions and the stale initial-password claim.
- [x] Parse `modules/system/nix/default.nix`; verify no active runtime references to `shell.nix`, `<nixpkgs>`, or `nix.nixPath`; run Alejandra check on changed Nix files and `git diff --check`.
- [x] Read-only review of the scoped working-tree diff; reviewer reported no findings.
