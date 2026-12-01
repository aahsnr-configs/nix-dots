# Changes

## NixOS system-module audit

- Removed obsolete initrd options that caused NixOS evaluation failures.
- Removed broken, unused `optimized` and GCC 15 `overlay` modules.
- Removed obsolete ASUS user-service configuration and unused module arguments.
- Disabled deprecated global PipeWire JACK integration and unused
  `networkd-dispatcher`.
- Removed duplicate `killall` package entry.
- Removed Podman's `--all` auto-prune flag to avoid pruning every unused image.
- Replaced the VirtualBox placeholder group member with the configured user.
- Disabled the optional Fangfrisch feed until a real customer ID can be
  provisioned securely.
- Removed inline initial passwords and disabled SSH password authentication.
- Left kernel-image protection and kernel-module locking unchanged, as requested.
- Formatted the changed Nix module files with Alejandra.
