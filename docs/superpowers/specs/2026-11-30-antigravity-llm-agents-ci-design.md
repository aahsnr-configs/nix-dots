# Antigravity, LLM agents, and NixOS build CI

**Status:** Implementation requested; proceed using the user's stated build/cache-only boundary.

## Intent

Manage Google Antigravity and the requested LLM agent tools declaratively in Home Manager, and add CI that builds both NixOS host closures and publishes trusted builds to Cachix. CI must not deploy or activate either machine.

## Goals

- Install Antigravity App, IDE, and CLI from `jacopone/antigravity-nix`.
- Install `kilocode-cli`, `opencode2`, `oh-my-opencode`, `t3code-desktop`, `zcode`, `plannotator`, `nono`, `skills`, `pdfvision`, and `rtk` from `numtide/llm-agents.nix`.
- Make Ponytail, Caveman, Superpowers, RTK rules, PDFVision MCP, and agy-fast available through Antigravity's global plugin discovery.
- Preserve unrelated existing Antigravity configuration; avoid replacing the user's global MCP config.
- Track a lockfile and build both `aevora` and `zephyrus` in GitHub Actions.
- Publish only trusted main-branch builds to Cachix; pull requests get no write credentials.

## Non-goals

- No remote activation, SSH deployment, system switch, or privileged live-system change.
- No hard-coded Google, Cachix, or MCP credentials.
- No FHS wrapper around every plugin or MCP process.
- No Yazi flake input: the existing Home Manager Yazi module is already imported.
- No local full-host evaluation or closure build.

## Approaches

1. **Declarative Home Manager packages and plugin trees — chosen.** Use flake outputs and locked non-flake plugin sources. Link supported plugin directories read-only; generate small plugin bundles only where an upstream repo lacks Antigravity's manifest/layout. This preserves reproducibility and avoids installer-side mutation.
2. **Run upstream installers during activation.** This most closely follows each project's interactive install path, but mutates `~/.gemini`, can overwrite existing settings, and is not reproducible.
3. **Repackage every app and plugin independently.** This would duplicate upstream Nix packaging and adds maintenance without a clear benefit.

## Design

- Add `antigravity-nix` and `llm-agents.nix` flake inputs. Keep the latter on its own pinned Nixpkgs revision as upstream recommends for compatibility and cache reuse.
- Add non-flake inputs for Ponytail, Caveman, Superpowers, and agy-fast. Their lock entries pin the source trees.
- Add separate active Home Manager modules for Antigravity and llm-agents. Use the package outputs for `pkgs.stdenv.hostPlatform.system`.
- Use upstream FHS GUI variants for Antigravity App and IDE because the upstream binaries expect FHS paths. The CLI and Nix-packaged plugin/MCP runtimes do not need a blanket FHS environment.
- Place plugins under `~/.gemini/config/plugins/`, the documented global plugin path. Ponytail and Superpowers use their upstream plugin trees. Build Caveman's Antigravity manifest/rules/skills tree from its source. Build RTK and PDFVision plugin manifests declaratively; RTK uses the rule shipped with the llm-agents RTK package, and PDFVision uses a local stdio MCP entry.
- Link agy-fast as a Nix-store plugin and disable its self-updater so it cannot mutate Nix-managed files. Its MCP and lifecycle hook run with the system-provided Node.js runtime.
- Do not manage `~/.gemini/config/mcp_config.json`; plugin-local MCP manifests avoid clobbering unknown existing servers.
- Remove the `flake.lock` ignore rule under the user's earlier explicit approval, then generate and track the lockfile.
- Add a SHA-pinned GitHub Actions workflow for pull requests and pushes to `main`. It builds both host `system.build.toplevel` outputs. Cachix is read-only for pull requests and write-enabled only for trusted main pushes when the cache name and token are configured. The workflow never activates a host.

## Constraints and limits

- Google-plan sign-in uses Antigravity's browser OAuth flow; no special NixOS entitlement or system service is required. Actual sign-in cannot be validated without running the desktop/CLI and authenticating.
- Cachix uploads need repository variable `CACHIX_CACHE_NAME` and secret `CACHIX_AUTH_TOKEN`. The host still needs the cache URL and public signing key before it can substitute from that cache; those account-specific values are not available here.
- Upstream plugin loading, MCP startup, and OAuth remain runtime checks for the user after local Home Manager activation.
- Focused local validation is limited to parsing changed Nix, checking generated JSON/YAML, and lock metadata. Do not build or switch full host closures locally.
