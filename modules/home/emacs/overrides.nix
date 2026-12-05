# Minimal compile-time overrides on top of emacs-overlay / nixpkgs epkgs.
# - LSP_USE_PLISTS = "true" on lsp-mode and its direct macro consumers.
# - Preserve MPS's SIGSEGV barrier handler in `zmq` (`emacs-igc-pgtk`).
{...}: let
  withLspPlists = pkg:
    pkg.overrideAttrs (old: {
      env = (old.env or {}) // {LSP_USE_PLISTS = "true";};
    });
in
  _final: prev: {
    lsp-mode = withLspPlists prev.lsp-mode;
    lsp-ui = withLspPlists prev.lsp-ui;
    consult-lsp = withLspPlists prev.consult-lsp;
    lsp-treemacs = withLspPlists prev.lsp-treemacs;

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
