---
name: nixos-repo
description: >-
  Repository-specific NixOS, Home Manager, flake, and CI workflow for nix-dots
  (hosts aevora and zephyrus). Use when editing, diagnosing, porting, reviewing,
  or validating system or user modules in this repository.
---

# nix-dots Repository Workflow

Follow the root `AGENTS.md` for repository guardrails and load `nix-language` for Nix evaluation and module-system semantics.

## Configuration Map

- `flake.nix` / `flake.lock` — Flake inputs (tracked lockfile) and `nixosConfigurations` entry point.
- `hosts/default.nix` — Authoritative host definitions (`aevora` and `zephyrus`, both `x86_64-linux`) and per-host overrides. Each host imports its own generated `hosts/<host>/hardware-configuration.nix`.
- `modules/system/default.nix` and `modules/home/default.nix` — Authoritative shared import lists. Check them before treating any module as active.
- `modules/home/hypr/` — Shared Hyprland user config; session integration is enabled in `modules/system/`.
- `modules/home/scripts/` — Fish scripts in `bin/` packaged by `default.nix`; keep wrapper runtime inputs aligned with script commands.
- `tests/` — Focused checks (`test_nixos_workflow.py`, `agent-home-modules.nix`).
- `.github/workflows/nixos-build.yml` — CI workflow that builds both host toplevel closures.

## Home Manager Application Ports

When porting an application configuration to `modules/home/`:

1. **Source of truth**: When the user provides `~/.config` files, derive settings solely from those files; do not pull in older drafts unless asked.
2. **Verify options against the locked flake**: Prefer native Home Manager options, but confirm option names, types, and package attributes against the locked Home Manager and Nixpkgs revisions rather than trusting online docs alone.
3. **Express config in Nix**: Write native Nix option values instead of feeding raw files back with `builtins.readFile`, `builtins.fromTOML`, or `xdg.configFile.<name>.source`. When no native option exists, generate the file from Nix values via `xdg.configFile.<name>.text` or `extraConfig` (file paths remain appropriate for non-config assets and executable plugins).
4. **Verify generated output**: Confirm settings reach the rendered config files with scoped module evaluation—not just syntax parsing—and compare against the source config where practical.

## Safety & Validation

- **Host isolation**: Keep storage, LUKS, boot, and hardware edits scoped to the target host. Never copy UUIDs or hardware settings between `aevora` and `zephyrus`.
- **Lockfile**: `flake.lock` is tracked for reproducible CI builds. Update it intentionally when `flake.nix` inputs change.
- **No live switches or destructive scripts**: Never run `nixos-rebuild switch`, `home-manager switch`, `initial_setup.sh` (runs `sudo nixos-rebuild switch --upgrade` for `zephyrus`), or destructive scripts like `nuke-nvim` during validation.
- **Focused local checks only**: Never evaluate or build full host toplevel derivations locally; leave full toplevel builds to `.github/workflows/nixos-build.yml`. Run:
  - `nix-instantiate --parse <file>` and scoped `nix eval` for changed Nix expressions/modules.
  - `alejandra` (on changed Nix files only), `statix` (ignoring `{...}:` → `_:`), and `deadnix` when available.
  - `fish -n <file>` for Fish scripts.
  - `python3 tests/test_nixos_workflow.py` when editing CI workflows.
- **VM tests**: Only add NixOS VM tests when integration behavior is explicitly requested (requires QEMU; none are defined today).

## References

- [NixOS manual: writing modules](https://nixos.org/manual/nixos/unstable/#sec-writing-modules)
- [NixOS module options](https://search.nixos.org/options)
- [Nix flake reference](https://nix.dev/manual/nix/latest/command-ref/new-cli/nix3-flake)
- [Home Manager as a NixOS module](https://home-manager.dev/manual/26.11/nix-flakes/nixos.html)
- [Home Manager module tests](https://home-manager.dev/manual/26.11/contributing/tests.html)
