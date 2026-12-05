# nix-dots — Antigravity CLI Instructions

NixOS + Home Manager flake (`x86_64-linux`) for hosts `aevora` and `zephyrus` (shared user `ahsan`).

## Repository Map

- `flake.nix` / `flake.lock` — Flake inputs (tracked lockfile) and `nixosConfigurations` entry point.
- `hosts/default.nix` — Authoritative host definitions (`aevora`, `zephyrus`) and per-host overrides.
- `hosts/<host>/hardware-configuration.nix` — Generated machine-specific disk UUIDs and boot config.
- `modules/system/` — Shared NixOS modules (`modules/system/default.nix` is the active import list).
- `modules/home/` — Shared Home Manager modules (`modules/home/default.nix` is the active import list).
- `modules/home/scripts/` — Custom CLI scripts: Bash (`git-setup` in `bash/`, via `pkgs.writeShellApplication`) and Python 3 (`python/*.py`, compiled + wrapped with runtime CLI deps in `default.nix`).
- `docs/Instructions.md` — Authoritative setup, operations, sandboxing, secrets, and maintenance handbook for `nix-dots`.
- `tests/` — Focused checks (`agent-home-modules.nix`).

## Skills (Load On Demand)

Workspace skills under `.agents/skills/` are auto-discovered; load the relevant `SKILL.md` before non-trivial edits:
- `nixos-repo` — Any NixOS or Home Manager configuration work in this repo.
- `nix-language` — Any Nix expression, module, overlay, or evaluation work.
- `nix-flakes` / `nix-language-packaging` / `nix-flake-recursive-bump-input-versions` — Flake structure, `*2nix` packaging, or input bumps.

## Editing Conventions

- **Verify active imports first**: Check `hosts/default.nix`, `modules/system/default.nix`, and `modules/home/default.nix` before assuming a module is enabled.
- **Keep module boundaries clean**: NixOS options go in `modules/system/`; user options go in `modules/home/`. Read local `prompt.md`/docs before modifying Emacs, Doom, Nvim, Yazi, or scripts.
- **Isolate host hardware**: Edit only the target host. Touch `hosts/*/hardware-configuration.nix` only when intentionally updating that machine; never copy disk UUIDs, LUKS devices, or credentials between hosts.
- **Flake hygiene**: Add inputs to `flake.nix` only when needed; avoid unintended `flake.lock` churn during read-only evaluations (`--no-write-lock-file` when inspecting).
- **Nix style**: Use `stdenv.hostPlatform.system` (not legacy `system`). Keep unused module arguments as `{...}:` rather than `_:`.
- **Keep `docs/Instructions.md` in sync**: Whenever you add, remove, or change hosts, modules, packages, secrets, sandboxing rules, scripts, workflows, or manual setup/verification steps, always update `docs/Instructions.md` in the same task so it stays accurate and complete (and verify all relative file links still resolve).

## Safety & Guardrails

- **No live system mutations**: Treat users, networking, SSH, kernel, security, storage, and boot as access/boot-sensitive. Never run `nixos-rebuild switch`, `home-manager switch`, or `initial_setup.sh` unless explicitly requested.
- **No destructive scripts**: Never run destructive/bootstrap scripts (`initial_setup.sh`, `git-setup`) during inspection or validation.
- **No secret ingestion**: Never read, print, or commit `.env` files, private keys, tokens, or credentials without explicit user direction.

## Validation

Run focused local checks on changed files (leave full host builds to live-ISO / VirtualBox testing):
- **Nix syntax & eval**: `nix-instantiate --parse <file>` and scoped `nix eval` where feasible (never evaluate or build full host toplevel derivations locally).
- **Formatting & linting**: Format only changed Nix files with `alejandra`; run `statix` and `deadnix` when available (ignore Statix's `{...}:` → `_:` warning).
- **Emacs tests**: Do not assert or depend on Stylix in Emacs tests (keep Stylix theming in `modules/home/emacs/`).
- **Bash scripts**: `bash -n <file>` and `shellcheck <file>` when available.

## Response Style

- Keep replies clear, concise, and short without dropping technical substance, file links, exact check results, or unverified gaps.
- Lead with the direct answer, use tight bullet points or compact tables over prose, and skip filler or restating the prompt.
