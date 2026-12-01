# Antigravity and LLM Agents Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Manage Antigravity, requested LLM-agent packages, and supported plugins declaratively through shared Home Manager.

**Architecture:** Add the upstream flakes and lockable plugin sources, then expose application packages and plugin trees through two focused Home Manager modules. Generate only the small plugin manifests needed for Caveman, RTK, and PDFVision; leave global MCP configuration untouched.

**Tech Stack:** Nix flakes, NixOS/Home Manager, Antigravity plugin manifests, MCP stdio.

**Spec:** `docs/superpowers/specs/2026-11-30-antigravity-llm-agents-ci-design.md`

## Global Constraints

- Target `x86_64-linux`.
- Use `pkgs.stdenv.hostPlatform.system`.
- Use Antigravity's FHS GUI outputs; do not wrap all plugin/MCP tools in FHS.
- Keep `llm-agents.nix` on its own Nixpkgs pin.
- Keep plugin files Nix-managed and read-only; disable agy-fast self-updates.
- Do not overwrite `~/.gemini/config/mcp_config.json`.
- Do not run a full host evaluation/build or activate a generation.

## Review Focus

- Every requested flake package attribute exists for `x86_64-linux`; test the exact ten package names.
- Plugin links expose a root manifest and supported component directories; assert all six plugin roots are configured.
- Caveman's rule and skill paths match upstream's Antigravity CLI bundle; assert the exact targets.
- RTK rule comes from the installed package's `libexec/rtk/hooks/antigravity/rules.md`; assert this source path.
- agy-fast cannot attempt a self-update against the Nix store; assert `AGY_FAST_AUTO_UPDATE = "off"`.

---

### Task 1: Add flake sources and Home Manager imports

**Files:**
- Modify: `flake.nix`
- Modify: `modules/home/default.nix`
- Create: `modules/home/antigravity/default.nix`
- Create: `modules/home/llm-agents/default.nix`
- Test: `tests/agent-home-modules.nix`

**Interfaces:**
- Inputs: `antigravity-nix`, `llm-agents-nix`, and non-flake sources `ponytail`, `caveman`, `superpowers`, `agy-fast`.
- Modules receive the existing `inputs` argument through `home-manager.extraSpecialArgs`.
- Antigravity module installs `google-antigravity`, `google-antigravity-ide`, and `google-antigravity-cli`.
- LLM module installs `kilocode-cli`, `opencode2`, `oh-my-opencode`, `t3code-desktop`, `zcode`, `plannotator`, `nono`, `skills`, `pdfvision`, and `rtk`.

- [x] **Step 1: Write the failing module contract test**

Assert that the Antigravity module returns the three Antigravity package outputs and that the LLM module returns the ten exact package outputs, using sentinel package values in a small Nix fixture.

- [x] **Step 2: Run the test and confirm it fails**

Run: `nix-instantiate --eval --strict tests/agent-home-modules.nix`
Expected: failure because the new module files do not exist.

- [x] **Step 3: Add the inputs and focused modules**

Add the four upstream flake/source inputs, pass them through existing `extraSpecialArgs`, import `./antigravity` and `./llm-agents`, and select package outputs using `pkgs.stdenv.hostPlatform.system`.

- [x] **Step 4: Run the contract test**

Run: `nix-instantiate --eval --strict tests/agent-home-modules.nix`
Expected: `true`.

### Task 2: Add Antigravity plugin and MCP files

**Files:**
- Create: `modules/home/antigravity/plugins.nix`
- Modify: `modules/home/antigravity/default.nix`
- Modify: `tests/agent-home-modules.nix`

**Interfaces:**
- `plugins.nix` consumes `inputs`, `pkgs`, and the `llm-agents-nix` package outputs.
- Plugin roots are `ponytail`, `caveman`, `superpowers`, `agy-fast`, `rtk`, and `pdfvision` under `.gemini/config/plugins/`.

- [x] **Step 1: Extend the failing contract test**

Assert the six plugin roots, Caveman's `plugin.json`, `skills`, and `rules/AGENTS.md`, RTK's upstream rule source, PDFVision's stdio MCP command, and absence of a managed global `mcp_config.json`.

- [x] **Step 2: Run the test and confirm plugin assertions fail**

Run: `nix-instantiate --eval --strict tests/agent-home-modules.nix`
Expected: failure for missing plugin entries.

- [x] **Step 3: Define plugin files declaratively**

Use upstream sources for Ponytail and Superpowers; link Caveman's skills and activation rule with a Nix-generated manifest; use the RTK package hook rule; define PDFVision's `mcpServers.pdfvision` command as `${pdfvision}/bin/pdfvision` with `args = [ "mcp" ]`; link agy-fast's source tree and set `AGY_FAST_AUTO_UPDATE = "off"`.

- [x] **Step 4: Run the module contract test**

Run: `nix-instantiate --eval --strict tests/agent-home-modules.nix`
Expected: `true`, including the invariant that `.gemini/config/mcp_config.json` is not Home-Manager-managed.

### Task 3: Focused validation

**Files:**
- Check: `flake.nix`
- Check: `modules/home/default.nix`
- Check: `modules/home/antigravity/`
- Check: `modules/home/llm-agents/`
- Check: `tests/agent-home-modules.nix`

- [x] **Step 1: Parse changed Nix expressions**

Run `nix-instantiate --parse` on each changed `.nix` file. Expected: every command exits zero.

- [x] **Step 2: Run the contract test and inspect the focused diff**

Run the test from Task 2 and inspect `git diff --check` plus the listed files. Do not build or activate host closures.
