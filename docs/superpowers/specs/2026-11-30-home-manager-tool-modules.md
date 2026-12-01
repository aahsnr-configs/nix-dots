# Home Manager tool modules

**Status:** Implementation requested by the user (m04625/m04626).

## Goal

Manage asdf, Pixi, and uv through separate active Home Manager modules under `modules/home/`.

## Design

- Add `modules/home/asdf/default.nix` to install `pkgs.asdf-vm` and prepend the default asdf shims directory to `home.sessionPath`, respecting `ASDF_DATA_DIR`.
- Add `modules/home/pixi/default.nix` to install `pkgs.pixi`.
- Add `modules/home/uv/default.nix` using the existing native Home Manager option `programs.uv.enable = true`.
- Import all three directories from `modules/home/default.nix`.
- Remove `pixi` and `uv` from the zsh module’s `home.packages`; keep existing shell-completion setup there.

## Research

- Extranix master options dataset, last updated November 29, 2026: `programs.uv` options exist; no `programs.asdf` or `programs.pixi` options were listed.
- The flake-selected Home Manager revision is `5f5abf5eb8de62d954232f3797b5bf4505656b91`. It contains `modules/programs/uv.nix`; that option defaults to disabled, uses `pkgs.uv`, and defaults settings/tool/python lists empty. Enabling it alone does not request tool or Python installations.
- The flake-selected Nixpkgs provides `asdf-vm` 0.20.2, `pixi` 0.84.2, and `uv` 0.13.9.
- Upstream references: [asdf getting started](https://asdf-vm.com/guide/getting-started.html), [Pixi installation](https://pixi.sh/latest/installation/), and [uv installation](https://docs.astral.sh/uv/getting-started/installation/).

## Constraints

- Keep one tool per module folder and use the existing Home Manager import list.
- Do not add dependencies or configure tool versions, plugins, Python versions, or Pixi environments.
- Preserve the existing zsh completion hooks.
- Do not run a full host evaluation/build or activate/switch the system.
