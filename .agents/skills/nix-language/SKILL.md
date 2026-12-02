---
name: nix-language
description: >-
  Nix language semantics, module-system rules, overlays, and scoped evaluation
  practices. Use when reading, writing, reviewing, evaluating, or debugging Nix
  expressions, flakes, packages, overlays, or NixOS and Home Manager modules.
---

# Nix Language & Module Semantics

Load `nixos-repo` alongside this skill for repository host layout, import lists, and safety rules.

## Core Rules

- **Verify module arguments at the call site**: The module system injects `lib`, `config`, `options`, and `pkgs`. Flake arguments like `inputs` or `self` are not implicit—confirm they are passed via `specialArgs`, `home-manager.extraSpecialArgs`, or standalone Home Manager `extraSpecialArgs`.
- **Check options against locked inputs**: Verify Home Manager options and `pkgs` attributes against the revisions locked in `flake.lock` for the target `stdenv.hostPlatform.system` rather than assuming online docs match.
- **Separate expression evaluation from module imports**: `import ./file.nix` evaluates an arbitrary Nix expression; `imports = [ ./file.nix ];` extends the static module graph. Never make `imports` depend on `config`.
- **Respect module merging**: NixOS and Home Manager merge options by type and priority. Use `lib.mkIf` for conditionals and priority overrides (`lib.mkDefault`, `lib.mkForce`) only when needed; avoid ad hoc attribute-set merging that bypasses the module system.
- **Verify flake outputs**: Ensure every `outputs` argument maps to a declared input (not an unintended indirect registry lookup) and exposes the expected attribute for the target system.
- **Match local style and tooling**: Use `stdenv.hostPlatform.system` (not legacy `system`) and `{...}:` for unused module args. Format changed Nix files with `alejandra` and check with `statix`/`deadnix` when available. Do not assume a dev shell exists.
- **Keep evaluation, realization, and activation distinct**:
  - `nix-instantiate --parse <file>` checks syntax.
  - `nix eval` evaluates a scoped expression without building.
  - `nix flake check --no-build` checks flake output shapes without realizing derivations.
  - `nix build --no-link` realizes a derivation without activating it (leave full host toplevel builds to CI).
  - None of these prove runtime behavior; never use a system switch as validation.

## References

- [Nix language manual](https://nix.dev/manual/nix/latest/language) and [language basics](https://nix.dev/tutorials/nix-language)
- [Flake reference](https://nix.dev/manual/nix/latest/command-ref/new-cli/nix3-flake) and [`nix flake check`](https://nix.dev/manual/nix/latest/command-ref/new-cli/nix3-flake-check)
- [NixOS modules](https://wiki.nixos.org/wiki/NixOS_modules) and [Nix language vs. module system](https://wiki.nixos.org/wiki/The_Nix_Language_versus_the_NixOS_Module_System)
