No configuration can guarantee zero issues, because two of the problems are upstream bugs: rtk's permission mismatch ([#4916](https://github.com/rtk-ai/rtk/issues/4916)) and the bili continuation-token bug (billion-context #6963). Each can be worked around, though. Here is the setup I'd use, assuming you stay with agy-fast and rtk (cave-tools would replace both).

## Layout

The tools don't compete for hook points. agy-fast registers only a `SessionStart` hook, so rtk's `PreToolUse` hook on `run_command` is free. bili sits on the model connection. Only the permission, prompt and context interactions below need handling.

## 1. billion-context: fix the window and the threshold

For the #6963 workaround, put this in `~/.config/billion-context/billion-context.json`:

```json
{
  "providers": {
    "https://daily-cloudcode-pa.googleapis.com": {
      "protocol": "google",
      "models": {
        "gemini-pro-orchestrator": { "context": 1048576 },
        "gemini-flash-worker-agy": { "context": 1048576 },
        "gemini-4-neon-high": { "context": 1048576 }
      }
    }
  },
  "autoUpdate": false,
  "advisoryCheck": false,
  "compress": { "maxContextLimit": "10%" }
}
```

- **Model list:** add every `model=` ID that shows up in `bili.log`. The IDs in the issue are exact, and I'm not sure wildcards work.
- **Window:** setting the real 1M window stops bili from clamping output to 4096, which is what led to the HTTP 400 errors in #6963.
- **Threshold:** `compress.maxContextLimit` expects a normalized ratio (`0.1`) or percent string (`"10%"`), not a raw token count (`100000` silently disables folding). `"10%"` folds at ~105K tokens on a `1048576` window instead of 75% of 1M, covering Google's reported silent truncation near 128K if it is still happening. Confirm in `/acp`.
- **Fallback:** if you still see "continuation token" 400s, set `compress.injectNudge` to `false`. I haven't verified how much that helps.
- **Launching:** run `bili start` once so the port stays 8787 (lane-spawned proxies use 18787), then `bili antigravity`. I couldn't confirm whether #6963 is fixed in the latest bili, so check your version against the issue.

## 2. rtk: keep the hook, mirror your permission rules

Install with `rtk init -g --agent antigravity`. Agy checks permissions after the rewrite, so for every `command(X)` rule in `~/.gemini/antigravity-cli/settings.json`, add an `rtk` twin:

```json
"allow": ["command(git status)", "command(rtk git status)"],
"ask":   ["command(git push*)",  "command(rtk git push*)"],
"deny":  ["command(git reset --hard*)", "command(rtk git reset --hard*)"]
```

- **Don't allow `command(rtk *)`:** that would allow everything.
- **Use the agy CLI directly:** agy's ACP server ignores rtk's rewrite, so editors that go through ACP get no savings.
- **Check it works:** run a real turn, then `rtk gain`.
- **Skip `rtk-proxy`:** it would be a second proxy on the same traffic as bili.

## 3. agy-fast: pin it and bridge the gaps

```bash
export AGY_FAST_AUTO_UPDATE=off   # default is auto, every 4h
export AGY_FAST_SPILL=1           # keep full outputs on disk
```

agy-fast's `run_checks` and `apply_edits` bypass the `command(...)` permission rules and rtk, as far as I can tell from the docs. If you rely on your deny rules, add `mcp(<server>/run_checks)` to `ask` and check the actual server name in agy. That costs you some prompts.

Add a small `rules/AGENTS.local.md` (agy-fast preserves it across updates) so the model knows how the tools fit together:

```markdown
---
trigger: always_on
---

- Single shell commands: run_command (rtk-wrapped). Builds/tests: run_checks.
- If a result says "Full output saved: <path>", read that file before assuming content.
- If a summary or "unchanged" stub lacks detail you need, call decompress/search_context.
```

## 4. Prompt size

rtk's `rules/AGENTS.md` and agy-fast's roughly 6KB one both load every session. Set rtk's `awareness.level` to its lowest level, since the hook does the rewriting anyway. I haven't checked the allowed values, so look at `rtk config`.

## 5. Add one layer at a time

1. Install agy-fast, run a few turns.
2. Add the rtk hook and permission twins, then confirm `rtk gain` moves.
3. Add bili and check `/acp` plus `curl -s localhost:8787/__bili/stats`. `unrecognizedPaths` should be empty, otherwise nothing is being compressed.

## What stays outside your control

- Google's flaky prompt cache on Gemini 4 and the undocumented `CLOUD_CODE_URL` hook bili depends on.
- All three tools are young and change often.
