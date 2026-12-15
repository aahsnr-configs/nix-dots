---
trigger: always_on
description: "Prohibit creating, modifying, updating, staging, or committing flake.lock in this repository."
---

# Never Create or Commit `flake.lock`

- **Strictly Forbidden**: Never create, write, modify, update, stage (`git add` / `git add -f`), or commit `flake.lock` in this repository. `flake.lock` must never be committed or pushed to GitHub.
- **Mandatory Nix Flags**: Always pass `--no-write-lock-file` to every `nix` CLI invocation (`nix flake check`, `nix build`, `nix eval`, `nix develop`, `nix run`, `nixos-rebuild`, `nixos-install`).
- **Forbidden Commands**: Never run `nix flake lock`, `nix flake update`, or any command that creates or updates `flake.lock`.
- **Cleanup Guard**: If any tool or subprocess creates `flake.lock` in the working tree as a side effect, remove it immediately (unless it is already tracked and the user explicitly kept it) and never stage or commit it.
