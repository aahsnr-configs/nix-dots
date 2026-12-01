# Global and Project Agent Instructions Implementation Plan

> **For agentic workers:** Use native inline execution; modify only the global and repository-root `AGENTS.md` files named below.

**Goal:** Reduce repeated wording in both `AGENTS.md` files while preserving every policy and project constraint.

**Architecture:** Compact both instruction files, retaining their unique guidance and adding the approved Bash/Exa/Context7 defaults. Do not change MCP configuration or other project files.

**Tech Stack:** Markdown.

**Spec:** `docs/superpowers/specs/2026-11-30-agent-tool-approvals-design.md`

## Global Constraints

- Preserve every existing global and project rule semantically.
- Routine bounded, non-sensitive Bash may proceed without repeated prompts.
- Data loss, privileged/security-sensitive changes, and external side effects retain explicit approval.
- Exa/Context7 use requires an explicit request, manual connection, and per-call MCP approval.
- Do not grant blanket MCP authorization or use “Allow always.”

## Review Focus

- Bash defaults must not imply permission for unspecified data loss or live-system changes.
- MCP wording must preserve named-server, manual-connection, and per-call approval gates.
- Exa/Context7 must not be used when disconnected or not explicitly requested.
- Global-only protections and repository-specific NixOS/validation guidance must remain.
- Existing host names and hardware/security constraints must remain unchanged.

---

### Task 1: Compact global OpenCode instructions

**Files:**
- Modify: `~/.config/opencode/AGENTS.md`

**Interfaces:**
- Consumes: the approved design in `docs/superpowers/specs/2026-11-30-agent-tool-approvals-design.md`
- Produces: concise global rules for tools, Bash/data safety, MCP, and subagents

- [x] Merge repeated global policy wording while preserving every rule; retain routine Bash defaults and mandatory explicit MCP authorization.

### Task 2: Compact NixOS project instructions

**Files:**
- Modify: `AGENTS.md`

**Interfaces:**
- Consumes: global instructions from Task 1 and this repository's existing NixOS guidance
- Produces: concise local guidance retaining host/module layout, edit constraints, and validation rules

- [x] Merge repeated wording without losing host, module, security, flake-lock, destructive-script, or validation guidance; retain the approved Bash and Exa/Context7 rules.

### Task 3: Verify content preservation and diffs

**Files:**
- Verify: `~/.config/opencode/AGENTS.md`
- Verify: `AGENTS.md`

- [x] Check both files for all required policy topics and run `git diff --check -- AGENTS.md`; inspect the global file's final content and count before/after words.
