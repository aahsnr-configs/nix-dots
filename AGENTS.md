# nix-dots — Antigravity CLI Instructions

NixOS + Home Manager flake (`x86_64-linux`) for hosts `aevora` and `zephyrus` (shared user `ahsan`).

## Repository Map

- `flake.nix` / `flake.lock` — Flake inputs (tracked lockfile) and `nixosConfigurations` entry point.
- `hosts/default.nix` — Authoritative host definitions (`aevora`, `zephyrus`) and per-host overrides.
- `hosts/<host>/hardware-configuration.nix` — Generated machine-specific disk UUIDs and boot config.
- `modules/system/` — Shared NixOS modules (`modules/system/default.nix` is the active import list).
- `modules/home/` — Shared Home Manager modules (`modules/home/default.nix` is the active import list).
- `modules/home/scripts/` — Fish scripts in `bin/` packaged by `default.nix` (keep runtime deps in sync).
- `tests/` — Focused checks (`test_nixos_workflow.py`, `agent-home-modules.nix`).
- `.github/workflows/nixos-build.yml` — CI workflow building both host toplevel closures.

## Skills (Load On Demand)

Workspace skills under `.agents/skills/` are auto-discovered; load the relevant `SKILL.md` before non-trivial edits:
- `nixos-repo` — Any NixOS or Home Manager configuration work in this repo.
- `nix-language` — Any Nix expression, module, overlay, or evaluation work.
- `nix-flakes` / `nix-language-packaging` / `nix-flake-recursive-bump-input-versions` — Flake structure, `*2nix` packaging, or input bumps.

## Editing Conventions

- **Verify active imports first**: Check `hosts/default.nix`, `modules/system/default.nix`, and `modules/home/default.nix` before assuming a module is enabled.
- **Keep module boundaries clean**: NixOS options go in `modules/system/`; user options go in `modules/home/`. Read local `prompt.md`/docs before modifying Emacs, Doom, Nvim, Yazi, or scripts.
- **Isolate host hardware**: Edit only the target host. Touch `hosts/*/hardware-configuration.nix` only when intentionally updating that machine; never copy disk UUIDs, LUKS devices, or credentials between hosts.
- **Flake hygiene**: Add inputs to `flake.nix` only when needed; update `flake.lock` intentionally when inputs change.
- **Nix style**: Use `stdenv.hostPlatform.system` (not legacy `system`). Keep unused module arguments as `{...}:` rather than `_:`.

## Safety & Guardrails

- **No live system mutations**: Treat users, networking, SSH, kernel, security, storage, and boot as access/boot-sensitive. Never run `nixos-rebuild switch`, `home-manager switch`, or `initial_setup.sh` unless explicitly requested.
- **No destructive scripts**: Never run bundled destructive scripts (e.g., `nuke-nvim`) during inspection or validation.
- **No secret ingestion**: Never read, print, or commit `.env` files, private keys, tokens, or credentials without explicit user direction.

## Validation

Leave full host toplevel builds to CI (`.github/workflows/nixos-build.yml`). Locally, run only focused checks on changed files:
- **Nix syntax & eval**: `nix-instantiate --parse <file>` and scoped `nix eval` where feasible (never evaluate or build full host toplevel derivations locally).
- **Formatting & linting**: Format only changed Nix files with `alejandra`; run `statix` and `deadnix` when available (ignore Statix's `{...}:` → `_:` warning).
- **Fish scripts**: `fish -n <file>` when available.
- **Repo tests**: `python3 tests/test_nixos_workflow.py` for CI workflow changes.
