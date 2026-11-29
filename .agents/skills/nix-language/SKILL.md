---
name: nix-language
description: Use automatically for tasks that read, write, review, evaluate, or debug Nix expressions, flakes, nixpkgs packages, overlays, or NixOS and Home Manager modules.
---

# Nix language and module work

Use this skill for Nix syntax and evaluation semantics. For this repository's host layout and safety rules, also read `../nixos-repo/SKILL.md`.

## Work carefully with Nix

- Check module arguments at the call site. The module system supplies standard arguments such as `lib`, `config`, and `options` (and `pkgs` in NixOS and Home Manager configurations). Flake-specific arguments such as `inputs` or `self` are not implicit: verify they are passed at the correct boundary, using NixOS `specialArgs`, `home-manager.extraSpecialArgs` when Home Manager is nested in NixOS, or standalone Home Manager's `extraSpecialArgs`.
- Before using a Home Manager option, verify that it is declared by the Home Manager revision selected by this flake. Read the corresponding module source or evaluate the option against that input; current online docs may describe a different revision. Also verify package attributes exist in the selected `pkgs` for the target system.
- Keep Nix expressions distinct from module-system behavior. `import ./file.nix` evaluates an arbitrary Nix expression; a module's `imports = [ ./file.nix ];` adds a module to the static module graph. Do not make `imports` depend on `config` values.
- NixOS and Home Manager options are merged by the module system according to each option's type and definition priorities. Use `lib.mkIf` for conditional option definitions and use priority overrides only when needed; do not replace module merging with ad hoc attribute-set merging without checking the caller.
- Follow the surrounding file's syntax and formatting. Use the existing `alejandra`, `statix`, and `deadnix` tools when available; avoid adding a formatter or dependencies. The repository's `shell.nix` imports `<nixpkgs>`, so `nix-shell` requires a configured Nixpkgs channel. Do not assume that a flake dev shell exists.
- When changing a flake, verify every `outputs` argument resolves to the intended flake input and that each referenced output exists for the selected system. Nix allows an output argument without a matching `inputs` declaration as an indirect registry input; confirm that this is intentional and resolvable instead of assuming it is an error or relying on an undocumented registry entry.
- Keep evaluation, realization, and activation separate. `nix eval` evaluates a selected value; `nix flake check --no-build` evaluates flake outputs and checks output shape without building derivations; `nix build --no-link` realizes a derivation without installing or switching it. None of these proves that a generated application config behaves correctly at runtime. Never use a system switch as validation.
- For NixOS system changes, evaluate each affected host. For shared changes, check both host outputs. Consult the repository skill for exact commands and current baseline issues.

## References

- [Nix language manual](https://nix.dev/manual/nix/latest/language) and [language basics](https://nix.dev/tutorials/nix-language)
- [Flake reference](https://nix.dev/manual/nix/latest/command-ref/new-cli/nix3-flake) and [`nix flake check`](https://nix.dev/manual/nix/latest/command-ref/new-cli/nix3-flake-check)
- [NixOS modules](https://wiki.nixos.org/wiki/NixOS_modules) and [Nix language versus the module system](https://wiki.nixos.org/wiki/The_Nix_Language_versus_the_NixOS_Module_System)
- [Codex skills and automatic discovery](https://developers.openai.com/codex/skills)
