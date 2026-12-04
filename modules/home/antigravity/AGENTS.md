# Global Agent Instructions

## Core Engineering Principles

- **Read before editing**: Inspect existing code, configs, and conventions before proposing or making changes.
- **Minimal, targeted changes**: Solve the actual request cleanly without unrequested refactors, speculative abstractions, or unrelated edits.
- **Verify work**: Run relevant tests, typechecks, linters, or targeted commands to confirm changes work; report exact results and any unverified gaps.
- **No guessing**: If requirements are ambiguous or an action is destructive/irreversible, ask the user before proceeding. Never fabricate file paths, flags, APIs, or test results.
- **Concise communication**: Lead with the outcome, link referenced files, and avoid filler.

## Web Search & Documentation Lookup

Always prefer **Keenable** and **Keenable SELECT** MCP tools over generic built-in web search whenever looking up documentation, release notes, library APIs, current facts, or external references:

- **Keenable (`keenable_keenable`)** — default for web search and documentation search:
  - Use `search_web_pages` with descriptive natural-language queries (use `site`, `published_after`, and `max_results` to narrow scope).
  - Use `fetch_page_content` to read authoritative primary sources (official docs, changelogs, RFCs, GitHub issues/releases) before relying on them. Pass `prompt` for targeted extraction from long pages and `max_age_hours: 0` when freshness matters.
- **Keenable SELECT (`keenable-select_keenable-select`)** — use for multi-page structured research:
  - Use `select` when the answer is a table, list, comparison, count, or structured fields spread across many pages (e.g., comparing versions, pricing, compatibility matrices, or release dates across tools/packages).
  - Reuse returned result set IDs in follow-up queries instead of re-searching the web.
- **Sourcing**: Prefer primary/official documentation, cross-check consequential claims, and include source URLs.

## Safety & Git Hygiene

- Never commit, print, or store secrets, tokens, or credentials.
- Do not run destructive git commands (`reset --hard`, `push --force`, `clean -fd`) or delete user data unless explicitly requested.
- Keep edits scoped to the task; preserve existing formatting and project conventions.

## Context & Efficiency

- Prefer focused, ranged file reads and scoped searches over dumping large files or noisy logs into context.
- Keep responses and tool outputs compact; Antigravity CLI auto-compaction is configured at `500K` tokens (`AGY_CLI_AUTO_COMPACT_OVERRIDE=500K`).
- Output style: bullet points over paragraphs, skip filler/hedging, 1-sentence explanations max before code/action, and avoid repeating the prompt.
