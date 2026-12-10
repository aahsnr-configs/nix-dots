# Explicit allowlist $HOME bwrap wrapper for Obsidian.
#
# Obsidian lets users open/create vaults in approved directories under ~/,
# while community plugins execute unsandboxed Node.js code. Instead of mounting
# $HOME wholesale or using a denylist that exposes new top-level directories
# (e.g., ~/ssh-key-backup or ~/private), this wrapper leaves $HOME as a private
# tmpfs and bind-mounts ONLY the explicit non-dot directories listed in allowDirs.
# Accepts `baseBwrap` so it composes cleanly on top of `primeEnvBwrap` on hybrid Optimus hosts.
# Assisted-by: Antigravity:gemini-4-argon (2026-12-11)
{
  pkgs,
  baseBwrap ? pkgs.bubblewrap,
  allowDirs ? ["Documents" "Notes" "Obsidian" "Pictures" "Downloads"],
}:
pkgs.writers.writePython3Bin "bwrap"
{
  flakeIgnore = ["E501"];
}
''
  import os
  import sys

  REAL_BWRAP = "${baseBwrap}/bin/bwrap"
  ALLOW_DIRS = [${pkgs.lib.concatMapStringsSep ", " builtins.toJSON allowDirs}]

  args = sys.argv[1:]

  # NixPak runs `bwrap <sandbox options> -- <app command>`.
  # Its xdg-dbus-proxy invocation has no "--" separator and passes through unchanged.
  if "--" in args:
      home = os.environ.get("HOME", "")
      extra_binds = []
      if home and os.path.isdir(home):
          real_home = os.path.realpath(home)
          allowed_set = {
              d for d in ALLOW_DIRS
              if d and "/" not in d and d not in (".", "..") and not d.startswith(".")
          }
          for name in sorted(allowed_set):
              entry_path = os.path.join(home, name)
              if not os.path.lexists(entry_path):
                  continue
              try:
                  # Skip symlinks pointing outside $HOME, to $HOME itself, or into
                  # dot-directories / non-allowlisted top-level directories.
                  if os.path.islink(entry_path):
                      target = os.path.realpath(entry_path)
                      if not target.startswith(real_home + os.sep):
                          continue
                      rel_parts = os.path.relpath(target, real_home).split(os.sep)
                      if not rel_parts or rel_parts[0].startswith(".") or rel_parts[0] not in allowed_set:
                          continue
                  if os.path.isdir(entry_path):
                      extra_binds += ["--bind", entry_path, entry_path]
              except OSError:
                  continue
      separator = args.index("--")
      args[separator:separator] = extra_binds

  os.execv(REAL_BWRAP, [REAL_BWRAP, *args])
''
