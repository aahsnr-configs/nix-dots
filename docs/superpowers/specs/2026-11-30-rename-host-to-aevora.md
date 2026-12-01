# Rename Host To Aevora

**Status:** Approved by the user (m03268); HTML files are excluded per m03439.

## Goal

Replace the existing primary host identity with `aevora` throughout non-HTML, repository-owned, non-ignored content and paths.

## Scope

- Rename the NixOS configuration attribute and configured hostname to `aevora`.
- Move the existing host hardware configuration into `hosts/aevora/hardware-configuration.nix` without changing its contents.
- Update non-HTML repository documentation and guidance.
- Ensure no case-insensitive references to the previous host identity remain in non-HTML, non-ignored repository content or non-ignored paths.

## Constraints

- Preserve the existing dirty worktree and all unrelated edits.
- Preserve generated hardware values, UUIDs, boot settings, and the `zephyrus` host.
- Do not modify any HTML file. One existing generic mention remains in `docs/nixos-research.html:542` and is outside the rename check.
- Do not activate or switch the system; the configured hostname change takes effect only on a future activation.
- References outside this repository are out of scope.
