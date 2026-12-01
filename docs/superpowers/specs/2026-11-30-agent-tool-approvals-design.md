# Global and Project Agent Instructions Design

## Intent

Make routine local shell work low-friction and reduce repeated wording in both
global OpenCode and project NixOS instructions without dropping any constraints.

## Goals

- Allow bounded, non-sensitive local Bash without repeated prompts.
- Preserve explicit approval for data loss, privileged/security-sensitive
  changes, and external side effects.
- Preserve all existing global and project-specific guidance while merging
  duplicate wording.
- Prefer Exa and Context7 only when explicitly requested and connected; retain
  manual connection and per-call MCP approval.

## Non-goals

- Do not modify MCP configuration or grant blanket/“always allow” MCP authority.
- Do not remove any existing global OpenCode or NixOS project constraints.

## Approaches

1. **Unrestricted Bash and standing MCP approval:** rejected; it conflicts with
   mandatory authorization rules and risks data loss or external actions.
2. **Compact both AGENTS files (chosen):** merge duplicated prose while
   preserving each file's unique rules, safe Bash defaults, and all MCP gates.

## Constraints

Only `~/.config/opencode/AGENTS.md` and this repository's root `AGENTS.md` are
in scope. Preserve all existing content semantically. Higher-priority
instructions continue to take precedence.
