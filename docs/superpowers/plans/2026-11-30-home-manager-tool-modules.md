# Home Manager Tool Modules Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Add active, separate Home Manager modules for asdf, Pixi, and uv.

**Architecture:** Use `home.packages` for asdf-vm and Pixi because the pinned Home Manager has no native modules for them. Use native `programs.uv.enable` for uv. Add the asdf shims path to `home.sessionPath`, keep shell completions in the existing zsh module, and move Pixi/uv package ownership out of that module.

**Tech Stack:** Nix, Home Manager, pinned Nixpkgs packages.

**Spec:** `docs/superpowers/specs/2026-11-30-home-manager-tool-modules.md`

## Global Constraints

- Preserve existing dirty worktree changes and ignored `flake.lock`.
- Do not run full NixOS host evaluation/build, system activation/switch, or Statix.
- Add no dependencies and do not configure tool versions or managed environments.
- Keep existing zsh completion hooks.
- Do not commit.

## Review Focus

- asdf shims must be prepended to PATH and honor `ASDF_DATA_DIR`; assert the session-path expression.
- Each new module must be imported by `modules/home/default.nix`; assert all three imports and files.
- `programs.uv.enable` must use the pinned native HM module and not duplicate the uv package in zsh; assert option and package ownership.
- Pixi package ownership moves from zsh without removing its completion hook; assert package removal and hook retention.
- The generated hardware/system configuration is out of scope; use only a focused Home Manager configuration evaluation, not a host evaluation.

---

### Task 1: Add asdf, Pixi, and uv Home Manager modules

**Files:**
- Create: `modules/home/asdf/default.nix`
- Create: `modules/home/pixi/default.nix`
- Create: `modules/home/uv/default.nix`
- Modify: `modules/home/default.nix`
- Modify: `modules/home/zsh/default.nix`
- Test: ignored `.superpowers/sdd/2026-11-30-home-manager-tool-modules/test-tools.sh`

**Interfaces:**
- `modules/home/default.nix` imports each module directory.
- The asdf module installs `pkgs.asdf-vm` and prepends `"''${ASDF_DATA_DIR:-$HOME/.asdf}/shims"` to `home.sessionPath`.
- The Pixi module installs `pkgs.pixi`.
- The uv module sets `programs.uv.enable = true`; keep all other uv options at their defaults.

- [x] **Step 1: Write the failing focused assertion**

Create an ignored assertion script checking all three module files/imports, the asdf shims path, Pixi/uv package ownership, and retention of the existing uv/Pixi zsh completion hooks.

- [x] **Step 2: Run it and confirm RED**

Run: `bash .superpowers/sdd/2026-11-30-home-manager-tool-modules/test-tools.sh`

Expected: FAIL because the three module files/imports do not exist and Pixi/uv remain owned by zsh.

- [x] **Step 3: Implement the modules and update package ownership**

Create the three focused module files, add them to the active import list, and remove only `pixi` and `uv` from the zsh `home.packages` list.

- [x] **Step 4: Run focused checks**

Run the assertion script; parse all changed Nix files with `nix-instantiate --parse`; run `alejandra --check` on changed Nix files and `git diff --check`.

- [x] **Step 5: Evaluate the three modules with the pinned Home Manager**

Use a minimal `homeManagerConfiguration` containing only these three modules and basic user options. Assert uv is enabled, the package set contains asdf-vm/Pixi/uv exactly once, and the asdf shims path is present. Do not evaluate either full NixOS host.
