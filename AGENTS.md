# Project instructions

## What this repository contains

This is Ahsanur Rahman's NixOS and Home Manager configuration for `x86_64-linux`. `flake.nix` imports `hosts/`, which defines two systems: `workstation` and `zephyrus`. They share the modules under `modules/system/` and the Home Manager user `ahsan`; each host has a generated hardware configuration with its own disk UUIDs and boot devices.

`modules/system/` contains the shared NixOS settings. `modules/home/` contains Home Manager settings and application configurations. Emacs, Doom, Yazi, and script directories also contain their own guides, notes, and prompts; read the relevant local docs before changing those configs.

## Making changes

- Automatically read and follow `.agents/skills/nixos-repo/SKILL.md` for any task involving this repository's NixOS or Home Manager configuration, and `.agents/skills/nix-language/SKILL.md` for any task involving Nix expressions, flakes, packages, or modules. These skills are meant to be used without the user naming them.
- Keep edits within the existing Nix module structure. Check `hosts/default.nix` and the relevant `default.nix` import list before assuming a module is active; an unimported file does not affect either host.
- For host-specific changes, edit the intended host module and preserve the other host's hardware settings. The `hosts/*/hardware-configuration.nix` files are generated and contain machine-specific storage details; change them only when intentionally updating that machine's hardware configuration.
- NixOS modules go under `modules/system/`; Home Manager options and application config go under `modules/home/`. Fish scripts in `modules/home/scripts/bin/` are read and packaged by `modules/home/scripts/default.nix`; keep packaged runtime dependencies there in sync with script requirements.
- Add or update flake inputs in `flake.nix` only when required. Keep `flake.lock` in `.gitignore`; do not remove the ignore rule or force-add the lockfile.
- Keep unused module argument signatures as `{...}:` to match repository style. Do not replace them with `_:`, even when Statix suggests it.
- Treat these settings as machine and security sensitive: `modules/system/users/default.nix` sets initial passwords to `changeme`; networking, SSH, kernel, security, storage, and boot changes can affect access or bootability. Do not copy credentials or machine-specific values between hosts. Do not apply a system switch unless explicitly requested.
- Some bundled scripts perform destructive actions (for example `nuke-nvim` removes Neovim state). Do not run configuration scripts just to inspect or validate a change.

## Validation

There is no repository test suite or GitHub Actions workflow. Do not run full NixOS host evaluations or builds for this repository.

For Nix changes, verify only the changed expressions and affected modules. Use `nix-instantiate --parse`, scoped module evaluation when feasible, and the tools in `shell.nix` (`nil`, `alejandra`, `statix`, and `deadnix`). Format only changed Nix files with `alejandra`. Ignore Statix's suggestion to replace `{...}:` with `_:`; keep `{...}:`. For Fish changes, use `fish -n <file>` when Fish is available (the package wrapper also syntax-checks packaged scripts). Do not evaluate or build either host's full toplevel derivation.

`initial_setup.sh` runs `sudo nixos-rebuild switch` for `zephyrus` with `--upgrade`; it changes the live system and upgrades inputs. It is an operator command, not a validation command.
