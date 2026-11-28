# Project instructions

## What this repository contains

This is Ahsanur Rahman's NixOS and Home Manager configuration for `x86_64-linux`. `flake.nix` imports `hosts/`, which defines two systems: `workstation` and `zephyrus`. They share the modules under `modules/system/` and the Home Manager user `ahsan`; each host has a generated hardware configuration with its own disk UUIDs and boot devices.

`modules/system/` contains the shared NixOS settings. `modules/home/` contains Home Manager settings and application configurations. The imported desktop setup is Niri with DankMaterialShell and danksearch; the separate Hyprland configuration is currently not imported. `pkgs/` and `overlays/` hold local package and overlay definitions. `assets/` contains wallpapers and other desktop artwork. Emacs, Doom, Niri, Yazi, and script directories also contain their own guides, notes, and prompts; read the relevant local docs before changing those configs.

## Making changes

- Keep edits within the existing Nix module structure. Check `hosts/default.nix` and the relevant `default.nix` import list before assuming a module is active; an unimported file does not affect either host.
- For host-specific changes, edit the intended host module and preserve the other host's hardware settings. The `hosts/*/hardware-configuration.nix` files are generated and contain machine-specific storage details; change them only when intentionally updating that machine's hardware configuration.
- NixOS modules go under `modules/system/`; Home Manager options and application config go under `modules/home/`. Fish scripts in `modules/home/scripts/bin/` are read and packaged by `modules/home/scripts/default.nix`; keep packaged runtime dependencies there in sync with script requirements.
- Add or update flake inputs in `flake.nix` only when required. `.gitignore` excludes `flake.lock`; respect that existing policy rather than force-adding it.
- Treat these settings as machine and security sensitive: `modules/system/users/default.nix` sets initial passwords to `changeme`; networking, SSH, kernel, security, storage, and boot changes can affect access or bootability. Do not copy credentials or machine-specific values between hosts. Do not apply a system switch unless explicitly requested.
- `modules/home/niri/dms.nix` includes an optional theme watcher/rebuild helper. Its rebuild script runs `git add -A` in the configured flake directory before switching Home Manager. Do not enable or trigger that helper as part of validation, and preserve the user's Git index and working tree.
- Some bundled scripts perform destructive actions (for example `nuke-nvim` removes Neovim state). Do not run configuration scripts just to inspect or validate a change.

## Validation

There is no repository test suite or GitHub Actions workflow. GitHub-hosted `ubuntu-latest` runners can test these NixOS configurations by evaluating or building their toplevel derivations; this does not install or activate NixOS. A full build may be large because the Home Manager profile includes many desktop applications, and it needs access to the flake inputs and Nix binary caches.

Before relying on CI, address the current evaluation blockers found by source inspection: `flake.nix` requires a `pyprland` output argument that is not declared as a flake input, and the active `modules/home/niri/niri.nix` references `${system}` without defining or receiving `system`. Also, `.gitignore` excludes `flake.lock`; CI needs a committed lock file if input versions should be reproducible. The local `nix eval` check could not reach the Nix daemon in this environment, so the configurations have not yet been successfully evaluated or built.

For Nix changes, evaluate the affected host without switching it:

```sh
nix eval --raw .#nixosConfigurations.workstation.config.system.build.toplevel.drvPath
nix eval --raw .#nixosConfigurations.zephyrus.config.system.build.toplevel.drvPath
```

Run the evaluation for each host affected by a shared module. To build a host without activating it (including in GitHub Actions after fixing the blockers above), use `nix build --no-link .#nixosConfigurations.<host>.config.system.build.toplevel`. `shell.nix` provides an isolated Nix editing shell with `nil`, `alejandra`, `statix`, and `deadnix`; use `nix-shell` to enter it. Format only the changed Nix files with `alejandra`, and run `statix check` or `deadnix` when relevant tools are available. For Fish changes, use `fish -n <file>` (the package wrapper also syntax-checks packaged scripts).

`initial_setup.sh` runs `sudo nixos-rebuild switch` for `zephyrus` with `--upgrade`; it changes the live system and upgrades inputs. It is an operator command, not a validation command.
