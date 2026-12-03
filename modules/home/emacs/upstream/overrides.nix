{pkgs, ...}: let
  withLspPlists = pkg:
    pkg.overrideAttrs (old: {
      env = (old.env or {}) // {LSP_USE_PLISTS = "true";};
    });

  withWritableHome = pkg:
    pkg.overrideAttrs (old: {
      nativeBuildInputs = (old.nativeBuildInputs or []) ++ [pkgs.writableTmpDirAsHomeHook];
    });
in {
  # Compile-time LSP plist optimization across lsp-mode and direct macro consumers.
  lsp-mode = withLspPlists;
  lsp-ui = withLspPlists;
  consult-lsp = withLspPlists;
  lsp-treemacs = withLspPlists;

  # Sandbox-safe writable $HOME during byte-compilation.
  auctex = pkg:
    pkg.overrideAttrs (old: {
      nativeBuildInputs =
        (old.nativeBuildInputs or [])
        ++ [
          pkgs.writableTmpDirAsHomeHook
          pkgs.gnumake
          pkgs.texinfo
        ];
    });
  auctex-cont-latexmk = withWritableHome;
  evil-tex = withWritableHome;
  org-pdftools = withWritableHome;

  # treemacs-magit invokes git during byte-compilation.
  treemacs-magit = pkg:
    pkg.overrideAttrs (old: {
      nativeBuildInputs = (old.nativeBuildInputs or []) ++ [pkgs.git];
    });

  # Point treemacs directly at the Nix store python3 binary.
  treemacs = pkg:
    pkg.overrideAttrs (old: {
      postPatch =
        (old.postPatch or "")
        + ''
          substituteInPlace src/elisp/treemacs-customization.el \
            --replace-quiet 'treemacs-python-executable (treemacs--find-python3)' \
            'treemacs-python-executable "${pkgs.python3}/bin/python3"'
        '';
    });
}
