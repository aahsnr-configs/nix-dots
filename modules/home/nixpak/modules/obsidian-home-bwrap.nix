# Dynamic default-deny dotfile $HOME bwrap wrapper for Obsidian.
#
# Obsidian lets users open/create vaults in any markdown directory under ~/,
# while community plugins execute unsandboxed Node.js code. Instead of mounting
# $HOME wholesale (which exposes ~/.ssh, ~/.gnupg, ~/.config/gh, ~/.gemini, etc.)
# or locking vaults to one fixed folder, this wrapper leaves $HOME as a private
# tmpfs and dynamically binds every non-dot top-level directory under $HOME
# (minus excludeDirs such as ~/Git) at launch time.
{
  pkgs,
  excludeDirs ? ["Git" "bin" "go"],
}:
pkgs.writers.writePython3Bin "bwrap"
{
  flakeIgnore = ["E501"];
}
''
  import os
  import sys

  REAL_BWRAP = "${pkgs.bubblewrap}/bin/bwrap"
  EXCLUDE_DIRS = set([${pkgs.lib.concatMapStringsSep ", " builtins.toJSON excludeDirs}])

  args = sys.argv[1:]

  # NixPak runs `bwrap <sandbox options> -- <app command>`.
  # Its xdg-dbus-proxy invocation has no "--" separator and passes through unchanged.
  if "--" in args:
      home = os.environ.get("HOME", "")
      extra_binds = []
      if home and os.path.isdir(home):
          real_home = os.path.realpath(home)
          try:
              entries = sorted(os.scandir(home), key=lambda e: e.name)
          except OSError:
              entries = []
          for entry in entries:
              # Default-deny all dotfiles and dot-directories (~/.ssh, ~/.config, etc.).
              if entry.name.startswith(".") or entry.name in EXCLUDE_DIRS:
                  continue
              try:
                  # Skip symlinks pointing outside $HOME, to $HOME itself, or into
                  # dot-directories / EXCLUDE_DIRS to prevent symlink escape.
                  if entry.is_symlink():
                      target = os.path.realpath(entry.path)
                      if not target.startswith(real_home + os.sep):
                          continue
                      rel_parts = os.path.relpath(target, real_home).split(os.sep)
                      if not rel_parts or rel_parts[0].startswith(".") or rel_parts[0] in EXCLUDE_DIRS:
                          continue
                  if entry.is_dir(follow_symlinks=True):
                      extra_binds += ["--bind", entry.path, entry.path]
              except OSError:
                  continue
      separator = args.index("--")
      args[separator:separator] = extra_binds

  os.execv(REAL_BWRAP, [REAL_BWRAP, *args])
''
