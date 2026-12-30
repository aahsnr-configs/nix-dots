# nix-dots — Antigravity CLI Instructions

NixOS + Home Manager flake (`x86_64-linux`) for hosts `aevora` and `zephyrus` (shared user `ahsan`).

## Repository Map

- `flake.nix` / `flake.lock` — Flake inputs (tracked lockfile) and `nixosConfigurations` entry point.
- `hosts/default.nix` — Authoritative host definitions (`aevora`, `zephyrus`) wired via `nix/lib/mkHost.nix`.
- `hosts/<host>/configuration.nix` — Host-specific NixOS configuration (`tuned-ppd`, strict DoT/egress DNS guard, LACT + OpenRGB on `aevora`; `power-profiles-daemon`, Optimus DRM rules, roaming network/SSH posture, AC-gated `beesd`/`nixos-upgrade` on `zephyrus`). Both hosts share Disko LUKS2/LVM/Btrfs + ephemeral `tmpfs` `/` via `modules/system/storage/{btrfs,preservation}.nix` (dual-NVMe on `aevora`, single-NVMe on `zephyrus`) and `nixDots.gaming`.
- `hosts/<host>/hardware-configuration.nix` — Generated machine-specific disk UUIDs and boot config.
- `modules/system/` — Shared NixOS modules (`modules/system/default.nix` is the active import list).
- `modules/home/` — Shared Home Manager modules (`modules/home/default.nix` is the active import list).
- `modules/home/scripts/` — Custom CLI scripts: Bash (`git-setup` in `bash/`, via `pkgs.writeShellApplication`) and Python 3 (`python/*.py`, compiled + wrapped with runtime CLI deps in `default.nix`).
- `nix/` — Host factory (`nix/lib/`), pure Nix checks (`nix/checks/{contracts,artifacts}/`, 31 fast + 3 heavy checks), and closure cache audit (`nix/cache/`).
- `pkgs/` & `overlays/` — Upstream package override manifest (`pkgs/manifest.nix`), lockfile (`pkgs/lock.json`), library/updater (`pkgs/{lib.nix,update.py}`), and `overlays/default.nix`.
- `README.md` — Fresh install, first-boot setup, rebuild, checks, and `agenix` reinstallation guide for `nix-dots`.
- `tests/` — Focused legacy eval/parser test suites (`agent-home-modules.nix`, `apparmor-profiles.nix`, `gaming.nix`, `security-hardening.nix`).

## Skills (Load On Demand)

Global approved skills are managed declaratively in `modules/home/skills/approved.nix` (deployed to `~/.agents/skills`, wired to Antigravity and Kilo Code CLI):
- `nix-language` — Pure Nix expressions, builtins, `lib`, and derivations.
- `nix-workflow` — Nix CLI commands, dev shells, store paths, and build debugging.
- `home-manager` — Home Manager options, user dotfiles, and HM modules.
- `nixos-operations` — NixOS rebuilds, generations, rollbacks, boot, and services.
- `nixpkgs-development` — Nixpkgs packaging, overlays, and overrides.
- `source-driven-development` — Verifying APIs and configs against primary upstream documentation.
- `code-review-and-quality` — Five-axis pre-merge code quality review.
- `differential-review` — Security-focused diff and blast-radius audit.

## Editing Conventions

- **Verify active imports first**: Check `hosts/default.nix`, `modules/system/default.nix`, and `modules/home/default.nix` before assuming a module is enabled.
- **Keep module boundaries clean**: NixOS options go in `modules/system/`; user options go in `modules/home/`. Read local `prompt.md`/docs before modifying Emacs, Yazi, or scripts.
- **Isolate host hardware**: Edit only the target host. Touch `hosts/*/hardware-configuration.nix` only when intentionally updating that machine; never copy disk UUIDs, LUKS devices, or credentials between hosts.
- **Flake hygiene**: Add inputs to `flake.nix` only when needed; avoid unintended `flake.lock` churn during read-only evaluations (`--no-write-lock-file` when inspecting).
- **Nix style**: Use `stdenv.hostPlatform.system` (not legacy `system`). Keep unused module arguments as `{...}:` rather than `_:`.
- **Keep docs in sync**: Whenever you add, remove, or change hosts, modules, packages, secrets, sandboxing rules, scripts, or manual setup/verification steps, always update `README.md` (and `AGENTS.md` / `pkgs/README.md` where relevant) in the same task so documentation stays accurate and all relative file links resolve.

## Safety & Guardrails

- **No live system mutations**: Treat users, networking, SSH, kernel, security, storage, and boot as access/boot-sensitive. Never run `nixos-rebuild switch` or `home-manager switch` unless explicitly requested.
- **No destructive scripts**: Never run destructive/bootstrap scripts (`git-setup`, `7z-backup.sh`) during inspection or validation.
- **No secret ingestion**: Never read, print, or commit `.env` files, private keys, tokens, or credentials without explicit user direction.

## Validation

Run focused local checks on changed files (leave full host builds to live-ISO / VirtualBox testing):
- **Flake & pure checks**: `nix flake check --no-build --no-write-lock-file` and `nix build --no-link --no-write-lock-file .#checks.x86_64-linux.<check>` (31 fast + 3 heavy checks in `nix/checks/default.nix`; never build full host toplevel derivations locally).
- **No local config-validator builds**: Do not run `nix build` on Home Manager config-file validator derivations (such as `noctalia/config.toml` or `luciole/config.toml` `checkConfig` derivations that pull large runtime closures); run only the format check (`alejandra --check`) and pure `--no-build` / `nix eval` checks.
- **Nix syntax & eval**: `nix-instantiate --parse <file>` and scoped `nix eval --no-write-lock-file` where feasible.
- **Formatting & linting**: Format only changed Nix files with `alejandra`; run `statix` and `deadnix` when available (ignore Statix's `{...}:` → `_:` warning).
- **Emacs tests**: Do not assert or depend on Stylix in Emacs tests (keep Stylix theming in `modules/home/emacs/`).
- **Bash scripts**: `bash -n <file>` and `shellcheck <file>` when available.

## Response Style

- Keep replies clear, concise, and short without dropping technical substance, file links, exact check results, or unverified gaps.
- Lead with the direct answer, use tight bullet points or compact tables over prose, and skip filler or restating the prompt.
- **No walkthrough artifacts**: Never create or update `walkthrough.md` (or similar post-task walkthrough artifacts); summarize completed changes, file links, and check results concisely in chat.

## Nix Skill Usage

Always read and follow the relevant Nix skill (`SKILL.md`) before planning, writing, reviewing, or debugging Nix code:
- **Pure Nix syntax, builtins, `lib`, scoping, or laziness**: load `nix-language`.
- **Nix CLI commands, flakes, dev shells, store queries, or build debugging**: load `nix-flakes-and-workflow` (or `nix-workflow` on NixOS hosts).
- **Home Manager options, user modules, or dotfiles**: load `home-and-darwin` (or `home-manager` on NixOS hosts).
- **NixOS host config, modules, secrets, boot, storage, or systemd**: load `nixos-system` (or `nixos-operations` on NixOS hosts).
- **Nixpkgs derivations, overlays, overrides, or packaging**: load `nixpkgs-packaging` (or `nixpkgs-development` on NixOS hosts).
