# `path:` Flakerefs Under a Symlinked Directory

Background and verification history for the symlinked-parent `path:` flakeref caveat in [SKILL.md](../SKILL.md).

- **Introduced by:** [NixOS/nix#9497](https://github.com/NixOS/nix/pull/9497), "Move restricted/pure-eval access control out of the evaluator and into the accessor" (Nix 2.20).
- **Fixed for `nix-env` only:** [NixOS/nix#10247](https://github.com/NixOS/nix/issues/10247) (Nix 2.20.6).
- **Fixed for bare paths only:** [NixOS/nix#12286](https://github.com/NixOS/nix/pull/12286) (Nix 2.27.0) resolves symlinks in `parsePathFlakeRefWithFragment`, so `nix build /tmp/x#a` works, while `path:` URLs, `path:` inputs, and `builtins.getFlake` still go through `PosixSourceAccessor::assertNoSymlinks`.
- **Related open issues:** [NixOS/nix#11567](https://github.com/NixOS/nix/issues/11567), [NixOS/nix#5831](https://github.com/NixOS/nix/issues/5831), [NixOS/nix#9253](https://github.com/NixOS/nix/issues/9253).
- **Last verified:** 2026-11-16 on Nix 2.34.9 (`aarch64-darwin`) via [check-symlinked-parent-path-flakeref.sh](../scripts/check-symlinked-parent-path-flakeref.sh), which reported `still-broken` (`error: path '//private/var/…/link' is a symlink`).
- **Re-verify:** Run [check-symlinked-parent-path-flakeref.sh](../scripts/check-symlinked-parent-path-flakeref.sh). Exit `0` = `still-broken`, `1` = `fixed` (update `SKILL.md` with the first fixed Nix version), `2` = inconclusive.
