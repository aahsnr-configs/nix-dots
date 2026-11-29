---
name: nixos-repo
description: Use automatically for any NixOS, Home Manager, flake build, or system configuration task in this nix-dots repository, including edits, diagnosis, review, and CI validation.
---

# nix-dots repository workflow

Read the root `AGENTS.md` and the `nix-language` skill for shared rules. Use this skill for repository-specific structure, validation, and safety.

## Configuration map

- `flake.nix` exposes `nixosConfigurations`; `hosts/default.nix` defines `workstation` and `zephyrus`, both `x86_64-linux`.
- The host configurations share `modules/system/` and Home Manager for user `ahsan`. Each host imports a separate generated `hosts/<host>/hardware-configuration.nix` with machine-specific storage and boot values.
- `modules/system/default.nix` and `modules/home/default.nix` are the authoritative shared import lists. Check them before editing or describing a module as active.
- `modules/home/hypr/` configures Hyprland for both hosts. The shared system module enables Hyprland's session integration.
- Fish programs under `modules/home/scripts/bin/` are packaged by `modules/home/scripts/default.nix`; keep each wrapper's runtime inputs aligned with its commands.
- Root `AGENTS.md` records current evaluation caveats and local validation commands. Recheck those against the source before relying on them; update the notes when they change.

## Home Manager application ports

- When a user provides `~/.config` files for a port, use those files as the only source of the application's settings. Do not reuse settings from an existing module or an older Home Manager draft unless the user asks.
- Prefer the application's native Home Manager options, but first confirm the option names and types in the Home Manager module source selected by this flake and confirm each package exists in the selected `pkgs` for the target system. Treat online docs and search results as supporting references, not proof that an option is available in this configuration.
- For a Nix-native port, express configuration as Nix option values. Do not use `builtins.readFile`, `builtins.fromTOML`, or `xdg.configFile.source` to feed the original app config file back to the application. If no native program option exists, generate the config from Nix values with `xdg.configFile.<name>.text` or the module's `extraConfig`. Paths remain appropriate for non-config assets and executable plugin code.
- Validate that settings reach the generated application files, not only that the Nix parses or the module evaluates. Compare generated output with the supplied source config where practical. Use scoped module evaluations when feasible; do not run full host evaluations or builds, as specified in the root `AGENTS.md`.

## Safe changes and validation

- Keep host-specific storage, boot, and hardware changes scoped to the intended host. Do not copy UUIDs or hardware settings between hosts.
- `.gitignore` excludes `flake.lock`. Preserve that policy unless the user asks to change it; if CI needs reproducible dependencies, make the lockfile policy explicit before relying on an ignored local lockfile.
- `initial_setup.sh` performs a privileged `nixos-rebuild switch --upgrade` for `zephyrus`. It changes the live system and is not a test command. Do not switch or activate a generation unless the user explicitly asks.
- There is no existing test suite or GitHub Actions workflow. Do not run full host toplevel evaluations or builds. Use scoped module evaluation, `nix-instantiate --parse`, and focused formatting or lint checks for changed files, following root `AGENTS.md`.
- NixOS VM tests are for requested integration behavior, not a default substitute for system evaluation/builds; they need a QEMU test environment. This repository currently defines no VM tests.
- Never run `nixos-rebuild switch`, `home-manager switch`, or cleanup/destructive config scripts for build validation.
- If using `shell.nix` for the tools listed in root `AGENTS.md`, first confirm a `<nixpkgs>` channel is configured; `shell.nix` imports that legacy channel path.

## Documentation

- [NixOS manual: writing modules](https://nixos.org/manual/nixos/unstable/#sec-writing-modules)
- [NixOS module options](https://search.nixos.org/options)
- [NixOS integration testing with virtual machines](https://nixos.org/guides/integration-testing-using-virtual-machines.html)
- [Nix flake reference](https://nix.dev/manual/nix/latest/command-ref/new-cli/nix3-flake)
- [Home Manager as a NixOS module](https://home-manager.dev/manual/unstable/nix-flakes/nixos.html)
- [Home Manager module tests](https://home-manager.dev/manual/unstable/contributing/tests.html)
- [Codex repository skills](https://developers.openai.com/codex/skills)
