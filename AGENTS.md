# Project instructions

## Repository
- NixOS/Home Manager configuration for `x86_64-linux`; `flake.nix` imports `hosts/`, and `hosts/default.nix` defines `aevora` and `zephyrus`. Both share `modules/system/` and Home Manager user `ahsan`; each host has generated hardware settings with its own disk UUIDs and boot devices.
- System modules live in `modules/system/`; Home Manager modules in `modules/home/`. Read relevant local docs before changing Emacs, Doom, Yazi, or scripts.

## Changes
- For NixOS/Home Manager work, automatically read `.agents/skills/nixos-repo/SKILL.md`; for Nix expressions, flakes, packages, or modules, also read `.agents/skills/nix-language/SKILL.md`.
- Check `hosts/default.nix` and the relevant `default.nix` import list before treating a module as active. Keep changes in the existing module structure.
- Put NixOS modules under `modules/system/` and Home Manager modules under `modules/home/`. Fish scripts in `modules/home/scripts/bin/` are read and packaged by `modules/home/scripts/default.nix`; keep their packaged runtime dependencies there in sync with script commands.
- For host-specific work, edit only the intended host and preserve the other host's generated hardware settings. Change `hosts/*/hardware-configuration.nix` only when intentionally updating that machine; never copy host-specific storage values or credentials.
- Add flake inputs only when needed. Keep `flake.lock` ignored; do not remove its ignore rule or force-add it.
- Use `stdenv.hostPlatform.system`, not the replaced `system` attribute. Keep unused module arguments as `{...}:`, not `_:`.
- Treat user, networking, SSH, kernel, security, storage, and boot changes as access/boot-sensitive. Do not apply a system switch unless explicitly requested.
- Do not run bundled destructive scripts (for example, `nuke-nvim`) merely to inspect or validate configuration.

## Shell, sensitive data, and MCP
- Run routine, bounded, non-sensitive local Bash work without asking, including inspection, search, in-scope edits, formatting, tests, and focused validation.
- Get explicit approval before deleting user data or irreversibly overwriting existing data; broad task scope is not blanket approval for unspecified data loss. Also ask before privileged live-system changes, security-sensitive changes, external-account changes, messages, orders, paid compute, deployment, or pushes. If effects are unclear, stop and ask.
- Do not read/search/ingest credentials, `.env` files, private keys, tokens, private databases, or sensitive runtime data without an explicit request. Never expose secrets.
- Use MCP only when the current user names the server and requests a specific operation; the user connects it outside the agent and approves every call. Never use “Allow always” or run MCP calls in background tasks.
- For explicitly requested web/documentation research, prefer Exa for web search and Context7 for documentation. If either is disconnected, stop and ask the user to connect it; do not silently switch providers.

## Validation
- There is no repository test suite or GitHub Actions workflow. Do not run full host evaluations or builds.
- For Nix changes, check changed expressions with `nix-instantiate --parse`; use scoped module evaluation when feasible and available `nil`, `alejandra`, `statix`, and `deadnix`. Format only changed Nix files with `alejandra`; ignore Statix's suggestion to replace `{...}:` with `_:`.
- For Fish changes, run `fish -n <file>` when available; the packaged-script wrapper also syntax-checks scripts. Never evaluate or build either host's full toplevel derivation.
- `initial_setup.sh` runs privileged `sudo nixos-rebuild switch --upgrade` for `zephyrus`; it changes the live system and upgrades inputs, so it is an operator command, not validation.
