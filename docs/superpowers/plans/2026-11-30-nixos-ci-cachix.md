# NixOS Build and Cachix CI Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Build both NixOS host closures in GitHub Actions and publish trusted main-branch builds to Cachix without deploying or activating them.

**Architecture:** Track the flake lockfile and add one SHA-pinned workflow. Pull requests build with read-only cache access; trusted pushes can write to Cachix only when repository cache settings exist.

**Tech Stack:** Nix flakes, GitHub Actions, Cachix.

**Spec:** `docs/superpowers/specs/2026-11-30-antigravity-llm-agents-ci-design.md`

## Global Constraints

- Build `aevora` and `zephyrus` only.
- Keep action references pinned to reviewed full commit SHAs.
- Grant only `contents: read`.
- Never run `nixos-rebuild switch`, `home-manager switch`, SSH deployment, or remote activation in CI.
- Pull-request builds must not receive Cachix write credentials.
- Require `CACHIX_CACHE_NAME` and `CACHIX_AUTH_TOKEN` only for upload; do not embed their values.
- Generate the lockfile after all requested flake inputs have been added.

## Review Focus

- Fork pull requests cannot access the Cachix write token; test trigger-specific cache conditions.
- Missing Cachix settings do not fail a normal build; test the upload guard.
- Both host closures are built; assert both exact flake attribute paths.
- The workflow has no deployment or activation command; scan for forbidden commands.
- The lockfile is no longer ignored and is produced by Nix; verify `git check-ignore` and `nix flake metadata`.

---

### Task 1: Add the lockfile and pin flake inputs

**Files:**
- Modify: `.gitignore`
- Modify: `flake.nix` (inputs are added by the agent-ecosystem plan)
- Create: `flake.lock`

**Interfaces:**
- Use the complete input set from `flake.nix`, including Antigravity, llm-agents, and plugin sources.
- Preserve the repo's existing lockfile policy change only because the user explicitly approved tracking `flake.lock`.

- [x] **Step 1: Add a lockfile-policy check**

Confirm `.gitignore` currently ignores `flake.lock`; the check must fail when that rule exists.

- [x] **Step 2: Remove the ignore rule and create the lockfile**

Remove only the `flake.lock` entry, then run `nix flake lock`.

- [x] **Step 3: Verify lock coverage**

Run `nix flake metadata --json` and `git check-ignore flake.lock`.
Expected: metadata succeeds and `git check-ignore` returns no match.

### Task 2: Add the build/cache workflow

**Files:**
- Create: `.github/workflows/nixos-build.yml`
- Test: `tests/test_nixos_workflow.py`

**Interfaces:**
- Workflow triggers: pull requests into `main`, pushes to `main`.
- Build outputs: `.#nixosConfigurations.aevora.config.system.build.toplevel` and `.#nixosConfigurations.zephyrus.config.system.build.toplevel`.
- Cachix settings: repository variable `CACHIX_CACHE_NAME`, secret `CACHIX_AUTH_TOKEN`.
- Pin `actions/checkout@3d3c42e5aac5ba805825da76410c181273ba90b1`, `cachix/install-nix-action@3dc140bfc76c49fbd4dd958429132e3746bcb086`, and `cachix/cachix-action@38b082610b782e7e93e209c35fd730d399dee866`.

- [x] **Step 1: Write the failing workflow contract test**

Assert the workflow has the required triggers, minimal permissions, three pinned actions, both host outputs, a push-only authenticated cache step, and no activation/deployment command.

- [x] **Step 2: Run the test and confirm it fails**

Run: `python3 tests/test_nixos_workflow.py`
Expected: failure because the workflow does not exist.

- [x] **Step 3: Add the SHA-pinned build workflow**

Set up Nix, configure PR cache access as read-only, configure write access only on a trusted `push` to `main` when both cache name and token exist, then build both closures. Do not add deployment steps.

- [x] **Step 4: Run the workflow contract test**

Run: `python3 tests/test_nixos_workflow.py`
Expected: all assertions pass.

### Task 3: Validate the CI artifact

**Files:**
- Check: `.github/workflows/nixos-build.yml`
- Check: `.gitignore`
- Check: `flake.lock`

- [x] **Step 1: Run available YAML/action validation**

Run `actionlint .github/workflows/nixos-build.yml` if installed. Expected: no diagnostics.

- [x] **Step 2: Run lock and contract checks**

Run `nix flake metadata --json`, confirm `git check-ignore flake.lock` prints no match, and run `python3 tests/test_nixos_workflow.py`. Do not run a full system build locally.

- [x] **Step 3: Review the workflow diff**

Confirm no activation, deployment, or secret-bearing output is present. Do not commit, push, or configure remote GitHub/Cachix accounts.
