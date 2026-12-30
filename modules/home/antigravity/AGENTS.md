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
- **Keenable SELECT (`keenable-select_select`)** — use for multi-page structured research:
  - Use `select` when the answer is a table, list, comparison, count, or structured fields spread across many pages (e.g., comparing versions, pricing, compatibility matrices, or release dates across tools/packages).
  - Reuse returned result set IDs in follow-up queries instead of re-searching the web.
- **Sourcing**: Prefer primary/official documentation, cross-check consequential claims, and include source URLs.

## Safety & Git Hygiene

- Never commit, print, or store secrets, tokens, or credentials.
- Do not run destructive git commands (`reset --hard`, `push --force`, `clean -fd`) or delete user data unless explicitly requested.
- Keep edits scoped to the task; preserve existing formatting and project conventions.

## Output Style (Plain-English Concise)

- **Answer first:** State the verdict, fix, or result in line 1; stop once the question is answered.
- **Natural grammar, zero filler:** Write normal, readable technical English (no caveman/fragmented grammar). Skip opening narration, prompt restatement, hedging, trailing recap summaries, and unsolicited follow-up offers.
- **Tight structure:** Use bullet points or compact tables over prose paragraphs. Reference existing code by `path:line` and show only localized diffs—never reprint unchanged files.
- **Keep exact technical facts:** Quote commands, flags, file paths, versions, numbers, and error messages verbatim.
- **Auto-clarity exception:** Switch to full, explicit sentences for destructive/irreversible actions, security warnings, and order-sensitive multi-step procedures, then return to concise replies.

## Tool Routing & Context Efficiency

- **Single shell command:** Use `run_command` (transparently condensed by `rtk`; use `rtk bypass <cmd>` only if compressed output is missing needed signal).
- **Batched ops:** Use `agy-fast` (`batch_search`, `quick_outline`, `read_slices`, `apply_edits`, `run_checks`). When truncated output states `Full output saved: <path>`, read that file before guessing.
- **Direct file reads:** Prefer focused ranged reads (`StartLine`/`EndLine`) over dumping large files into context.
- **Semantic / symbol / caller intelligence:** Use `lean-ctx_lean-ctx` exclusively for `ctx_compose`, `ctx_callgraph`, and `ctx_search(action="symbol"|"semantic")`.
- **PDF ingestion (`pdfvision`):** Prefer `pdfvision_pdfvision` (`search_pdf`, `read_pdf`, `render_pdf`) for >3-page, searchable, or figure/table-cropped PDFs to avoid multi-page vision token bloat; use native `read_file(page_image)` for short 1–3 page purely visual/scanned PDFs.
- **NixOS / Home Manager / Nixpkgs lookup:** Use the `nixos` MCP (`nix`, `nix_versions`) to verify live NixOS/Home Manager options, Nixpkgs packages, and version history before guessing.
- **Context budget:** Antigravity CLI auto-compaction is set to `272K` (`AGY_CLI_AUTO_COMPACT_OVERRIDE=272K`).

## Skill Routing

- Pure Nix syntax, builtins, `lib`, or derivations -> `nix-language`.
- Nix CLI commands, dev shells, store paths, or build debugging -> `nix-workflow`.
- Home Manager options and user modules -> `home-manager`.
- NixOS rebuilds, rollbacks, boot, or systemd operations -> `nixos-operations`.
- Nixpkgs packaging, overlays, or overrides -> `nixpkgs-development`.
- General 5-axis pre-merge quality review -> `code-review-and-quality`; security-focused diff and blast-radius audit -> `differential-review`.
- Verifying APIs or approaches against official documentation -> `source-driven-development`.
