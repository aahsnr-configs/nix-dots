# Rename Host To Aevora Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Rename the primary host identity to `aevora` in non-HTML, repository-owned, non-ignored files and paths.

**Architecture:** Update the host output and configured hostname in `hosts/default.nix`, move its generated hardware configuration into `hosts/aevora/`, then update all matching documentation and guidance. Leave `flake.nix` and all hardware values unchanged; its host output import is dynamic.

**Tech Stack:** NixOS flake, Nix, Markdown, Git.

**Spec:** `docs/superpowers/specs/2026-11-30-rename-host-to-aevora.md`

## Global Constraints

- Preserve all existing dirty-worktree edits; work in the existing checkout.
- Preserve generated hardware values, UUIDs, boot settings, and `zephyrus`.
- Do not modify any HTML file. One generic mention remains in `docs/nixos-research.html:542`; exclude HTML contents from the zero-reference check.
- Do not run a full host evaluation/build or activate/switch the system.
- Do not run Statix.
- No commit is authorized.
- No case-insensitive occurrence of the previous host identity may remain in non-HTML, non-ignored repository content or non-ignored paths.

## Review Focus

- Mixed-case occurrences in tracked and non-ignored untracked non-HTML text: case-insensitive content scans must return no matches.
- Mixed-case occurrences in tracked and non-ignored untracked paths: path scans must return no matches.
- Host output, hostname, and hardware import must all use the new identity: parse the host module and assert the destination path exists.
- Generated hardware contents and machine-specific values must not change: review the rename diff for content changes.
- The other host must remain unchanged: inspect the diff to ensure no `zephyrus` hardware or configuration values changed.

---

### Task 1: Rename the host identity in non-HTML files

**Files:**
- Modify: `hosts/default.nix`
- Move: existing primary-host hardware configuration to `hosts/aevora/hardware-configuration.nix` without editing its contents
- Modify: `AGENTS.md`
- Modify: `.agents/skills/nixos-repo/SKILL.md`

**Interfaces:**
- Produces the NixOS output `nixosConfigurations.aevora`.
- Produces configured hostname `aevora`.
- Imports `./aevora/hardware-configuration.nix`.

- [x] **Step 1: Move the generated hardware configuration**

Move the existing primary-host hardware file into `hosts/aevora/hardware-configuration.nix`. Preserve its contents byte-for-byte.

- [x] **Step 2: Update the host definition**

In `hosts/default.nix`, rename the host output, comment, `networking.hostName`, and hardware import path to `aevora`. Do not change the `zephyrus` definition or shared settings.

- [x] **Step 3: Update all repository text references**

Update the host list in `AGENTS.md` and the host layout in `.agents/skills/nixos-repo/SKILL.md`. Do not edit HTML files. Search tracked and non-ignored untracked non-HTML files, plus all paths, case-insensitively; require zero remaining matches outside HTML contents.

- [x] **Step 4: Run focused validation**

Run:

```bash
nix-instantiate --parse hosts/default.nix >/dev/null
nix-instantiate --parse hosts/aevora/hardware-configuration.nix >/dev/null
alejandra --check hosts/default.nix
git diff --check
```

Also confirm `hosts/aevora/hardware-configuration.nix` exists, the old host directory is absent, non-HTML content/path scans return zero matches, and the diff contains no hardware-content or `zephyrus` changes. Do not reformat the generated hardware file; its contents must remain byte-for-byte unchanged. The known HTML mention is explicitly excluded by the user and remains.
