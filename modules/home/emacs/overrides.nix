# Minimal compile-time overrides on top of emacs-overlay / nixpkgs epkgs.
# - LSP_USE_PLISTS = "true" on lsp-mode and its direct macro consumers.
# - Preserve MPS's SIGSEGV barrier handler in `zmq` (`emacs-igc-pgtk`) and shim
#   `zmq_poller_*` onto stable `zmq_poll()` so `zmq` links against cached `pkgs.zeromq`.
{pkgs}: let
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

    # 1. emacs-zmq resets SIGSEGV to SIG_DFL in emacs_module_init(). Under
    #    emacs-igc-pgtk, MPS relies on SIGSEGV for GC read/write barriers, so
    #    clobbering the SIGSEGV handler kills Emacs on the first GC barrier hit
    #    after loading emacs-zmq.so (affecting both jupyter compilation and runtime).
    # 2. nixpkgs's melpa-packages.nix passes (pkgs.zeromq.override { enableDrafts = true; })
    #    which misses cache.nixos.org and forces a local C++/CMake build of zeromq.
    #    Replace it with cached pkgs.zeromq and compile zmq-draft-compat.c into emacs-zmq.so.
    zmq = prev.zmq.overrideAttrs (old: {
      buildInputs =
        map (p:
          if (p.pname or null) == "zeromq"
          then pkgs.zeromq
          else p)
        (old.buildInputs or []);
      postPatch =
        (old.postPatch or "")
        + ''
          substituteInPlace src/emacs-zmq.c \
            --replace-fail '    if (signal (SIGSEGV, SIG_DFL) == SIG_ERR)
                  return 3;' '    /* Preserve Emacs/MPS SIGSEGV handler. */'
          substituteInPlace src/configure.ac \
            --replace-fail 'AC_SEARCH_LIBS([zmq_poller_new], [zmq], [' 'AC_SEARCH_LIBS([zmq_poll], [zmq], ['
          cp ${./zmq-draft-compat.c} src/draft-compat.c
          substituteInPlace src/Makefile.am \
            --replace-fail 'emacs_zmq_la_SOURCES = socket.c context.c msg.c constants.c util.c core.c poll.c emacs-zmq.c' \
            'AM_CPPFLAGS = -DZMQ_BUILD_DRAFT_API=1
          emacs_zmq_la_SOURCES = socket.c context.c msg.c constants.c util.c core.c poll.c draft-compat.c emacs-zmq.c'
        '';
    });
  }
