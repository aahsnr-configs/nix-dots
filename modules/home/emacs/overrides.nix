# Minimal compile-time overrides on top of emacs-overlay / nixpkgs epkgs.
# - Preserve MPS's SIGSEGV barrier handler in `zmq` (`emacs-igc-pgtk`).
{...}: _final: prev: {
  # emacs-zmq resets SIGSEGV to SIG_DFL in emacs_module_init(). Under
  # emacs-igc-pgtk, MPS relies on SIGSEGV for GC read/write barriers, so
  # clobbering the SIGSEGV handler kills Emacs on the first GC barrier hit
  # after loading emacs-zmq.so (affecting both jupyter compilation and runtime).
  zmq = prev.zmq.overrideAttrs (old: {
    postPatch =
      (old.postPatch or "")
      + ''
        substituteInPlace src/emacs-zmq.c \
          --replace-fail '    if (signal (SIGSEGV, SIG_DFL) == SIG_ERR)
                return 3;' '    /* Preserve Emacs/MPS SIGSEGV handler. */'
      '';
  });
}
