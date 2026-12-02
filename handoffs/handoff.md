# Handoff: Antigravity `plugins.nix` Setup

## Goal

Implement `modules/home/antigravity/plugins.nix` (imported from `modules/home/antigravity/default.nix`) to manage Antigravity plugins and selected skills declaratively via Home Manager under `~/.gemini/config/plugins/<name>/`.

## Current State (Done)

- `modules/home/antigravity/default.nix` is created and verified (`nix-instantiate --parse`, `nix eval --impure`, `alejandra --check`, `statix check`, and `deadnix --fail` all pass).
  - Installs `google-antigravity`, `google-antigravity-ide`, and `google-antigravity-cli` from `inputs.antigravity-nix.packages.${pkgs.stdenv.hostPlatform.system}`.
- `flake.nix` and `flake.lock` already pin `antigravity-nix`, `agy-fast`, `caveman`, `ponytail`, `superpowers`, and `llm-agents-nix` (`rtk`, `pdfvision`).
- `modules/home/default.nix` already imports `./antigravity`, and `hosts/default.nix` already passes `inputs` via `extraSpecialArgs`.
- `tests/agent-home-modules.nix` currently fails on `plugins.nix` because `modules/home/antigravity/plugins.nix` has not been created yet.

## Proposed Design

1. **Plugin target & guardrails**
   - Install plugins under `.gemini/config/plugins/<name>/` via `home.file`.
   - Do **not** manage `.gemini/config/mcp_config.json` directly—each MCP-bearing plugin ships its own `mcp_config.json` inside its plugin directory.
   - Set `home.sessionVariables.AGY_FAST_AUTO_UPDATE = "off";` so Nix-managed `agy-fast` does not attempt to self-update read-only `/nix/store` symlinks.

2. **Tool / MCP plugins (wire directly)**
   - **`agy-fast`** (`inputs.agy-fast`): Symlink `inputs.agy-fast` to `.gemini/config/plugins/agy-fast`.
   - **`rtk`** (`inputs.llm-agents-nix.packages.${system}.rtk`): Generate `plugin.json` and symlink `${rtk}/libexec/rtk/hooks/antigravity/rules.md` to `rules/AGENTS.md`.
   - **`pdfvision`** (`inputs.llm-agents-nix.packages.${system}.pdfvision`): Generate `plugin.json` and `mcp_config.json` running `${pdfvision}/bin/pdfvision` with `args = ["mcp"]`.

3. **Skill packs (`ponytail`, `caveman`, `superpowers`) — selective allowlist**
   - Per `TODO.md` (line 13): _only add select skills from `caveman`, `ponytail`, and `superpowers`_.
   - Use a small Nix helper (`mkSkillPlugin`) with explicit per-plugin `skills = [ ... ]` allowlists and `includeRules = false` by default (opt-in for always-on `rules/AGENTS.md` to avoid context bloat and `caveman` vs. `ponytail` style conflicts).
   - Generate `plugin.json` and symlink only allowlisted `skills/<skill>` subdirectories.
   - _Note on `Kyure-A/agent-skills-nix`_: Only worth adding if syncing the same allowlisted skills across multiple agents (Antigravity + OpenCode + KiloCode); for Antigravity-only, a small Nix helper in `plugins.nix` is simpler with zero extra flake inputs.

## Open Decisions & Next Steps

1. Inspect the locked `inputs.{ponytail,caveman,superpowers}` directories to list every available skill and choose the exact skills (and whether to enable always-on `rules/AGENTS.md`) for each.
2. Decide whether to update `tests/agent-home-modules.nix` to assert the selective-skill layout (the existing test expects whole-repo symlinks for `ponytail`/`superpowers` and the full `skills/` directory for `caveman`).
3. Create `modules/home/antigravity/plugins.nix`, add `imports = [ ./plugins.nix ];` to `modules/home/antigravity/default.nix`, and update `tests/agent-home-modules.nix`.
4. Validate with `nix eval --impure -f tests/agent-home-modules.nix`, `nix-instantiate --parse`, `alejandra --check`, `statix check`, and `deadnix --fail`.

---

---

---

> How would you setup plugins.nix? Just explain me the proposal

▸ Thought for 25s

Here is how I would structure  
modules/home/antigravity/plugins.nix, reconciling what is  
already expected in tests/agent-home-modules.nix with your  
TODO.md constraint (only add select skills from caveman,  
ponytail, and superpowers).
──────

1. Core Principles

• Install into ~/.gemini/config/plugins/<name>/ via home.file
(Antigravity's native plugin discovery path).
• Never manage ~/.gemini/config/mcp_config.json directly—each
MCP-bearing plugin ships its own mcp_config.json inside its  
plugin folder so manual/marketplace MCP entries aren't  
clobbered.
• Disable self-updates for Nix-managed plugins: set home.  
sessionVariables.AGY_FAST_AUTO_UPDATE = "off"; so agy-fast  
doesn't try to mutate read-only /nix/store symlinks.  
────── 2. Two Categories of Plugins in plugins.nix

A. Tool / MCP Plugins (wire whole plugin or package hook)

These don't have bloated skill packs; they provide tools,  
rules, or MCP servers:

• agy-fast (inputs.agy-fast): Symlink the input directly to .
gemini/config/plugins/agy-fast (already in native Antigravity
plugin layout).
• rtk (inputs.llm-agents-nix.packages.${system}.rtk): Generate
plugin.json and symlink
${rtk}/libexec/rtk/hooks/antigravity/rules.md → rules/AGENTS.
md.
• pdfvision (inputs.llm-agents-nix.packages.${system}.  
pdfvision): Generate plugin.json and mcp_config.json invoking
${pdfvision}/bin/pdfvision with args = ["mcp"].

B. Skill Packs (ponytail, caveman, superpowers) — Selective  
Allowlist

Right now, tests/agent-home-modules.nix assumes whole-repo  
symlinks for ponytail and superpowers and the full skills/  
directory for caveman. That loads every skill and always-on  
rule (which bloats context and can make caveman and ponytail  
style rules fight each other).

Instead, I would use a small helper (mkSkillPlugin) driven by
an explicit allowlist at the top of plugins.nix:

    selected = {
      ponytail = {
        skills = [ "ponytail" "ponytail-review" ]; # pick exact
        skills you want
        includeRules = false;                      # opt-in for
        always-on AGENTS.md
      };
      caveman = {
        skills = [ ... ];
        includeRules = false;
      };
      superpowers = {
        skills = [ ... ];
        includeRules = false;
      };
    };

For each entry, the helper would:

1. Generate .gemini/config/plugins/<name>/plugin.json with  
   builtins.toJSON.
2. Map each listed skill to .  
   gemini/config/plugins/<name>/skills/<skill>.source =  
   "${src}/<skillsSubdir>/<skill>".
3. Only symlink rules/AGENTS.md (or agents/ / assets/) if you
   explicitly opt in, preventing silent always-on prompt  
   overrides.  
   ──────
4. Wiring & Verification

• Import: Add imports = [ ./plugins.nix ]; to
modules/home/antigravity/default.nix.
• **Update tests/agent-home-modules.nix**: Update the  
assertions for ponytail, caveman, and superpowers to verify  
that only the allowlisted skills are present (and that agy-  
fast, rtk, pdfvision, AGY_FAST_AUTO_UPDATE = "off", and no  
global mcp_config.json still hold).
• Note on Kyure-A/agent-skills-nix (from your TODO.md):  
• If these skills are only for Antigravity, a ~25-line Nix
helper in plugins.nix is simpler and adds zero new flake  
inputs (since ponytail, caveman, superpowers, and agy-fast
are already pinned in flake.nix).  
• If you want the same allowlisted skills synced across  
Antigravity + OpenCode + KiloCode from one place, then  
agent-skills-nix becomes worth adding.

──────
Decisions Needed Before Implementing

1. Do you want selective skills via the Nix allowlist  
   (recommended, requires updating tests/agent-home-modules.nix)
   or the whole-plugin layout already asserted by tests/agent-  
   home-modules.nix?
2. Which specific skills (and whether to enable always-on  
   AGENTS.md rules) do you want from ponytail, caveman, and  
   superpowers? (I can inspect the locked flake inputs to list  
   every available skill in each repo first.)

> /model
> ⎿ Model set to Gemini 4 Hydrogen (Medium)

> /model
> ⎿ Model set to Gemini 4 Neon (Medium)
> ────────────────────────────────────────────────────────────
> Write a handoff so that I can tackle the plugin.nix related
> stuff later on.

○ Thought for 13.6s (Project continuation rules require postin...)
● Used McpAgy-memoryMemoryBoardPost (ctrl+o to expand)
Saved the handoff to the project blackboard under key handoff-
antigravity-plugins
(~/.gemini/agy-memory/boards/cli_repo_nix-dots_c8c7763641bf63b
8a360/entries/handoff-antigravity-plugins.md) so future  
sessions in this repo will automatically pick it up at  
startup.
