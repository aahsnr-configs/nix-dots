# Per-package overrides for upstream TeX Live derivations built by builder.nix.
# Script-shipping packages listed in `manifest.scriptPackages` install and
# patch their CLI scripts into `$out/bin/` so `texlive.withPackages` preserves
# working executables instead of shadowing Nixpkgs's wrappers.
{pkgs, ...}: let
  withScriptBin = {
    extraBuildInputs ? [],
    binCommands,
  }: drv:
    drv.overrideAttrs (old: {
      outputs = [
        "out"
        "tex"
      ];
      buildInputs = (old.buildInputs or []) ++ [pkgs.perl] ++ extraBuildInputs;
      postInstall =
        (old.postInstall or "")
        + ''
          mkdir -p "$out/bin"
          ${binCommands}
          # Rewrite CTAN polyglot `eval '(exit $?0)' && eval 'exec perl ...'` headers
          # to a standard perl shebang so patchShebangs rewrites them cleanly.
          for f in "$out"/bin/*; do
            if [ -f "$f" ] && [ ! -L "$f" ]; then
              sed -i -E "1{
                /^eval '/{
                  N
                  /^eval '.*exec perl/{
                    s|^.*$|#!${pkgs.perl}/bin/perl|
                  }
                }
              }" "$f"
            fi
          done
        '';
    });
in {
  epstopdf = withScriptBin {
    binCommands = ''
      install -m 0755 "$tex/scripts/epstopdf/epstopdf.pl" "$out/bin/epstopdf"
      ln -s epstopdf "$out/bin/repstopdf"
    '';
  };

  glossaries = withScriptBin {
    extraBuildInputs = [pkgs.texlive.pkgs.luatex.out];
    binCommands = ''
      install -m 0755 "$tex/scripts/glossaries/makeglossaries" "$out/bin/makeglossaries"
      if [ -f "$tex/scripts/glossaries/makeglossaries-lite.lua" ]; then
        install -m 0755 "$tex/scripts/glossaries/makeglossaries-lite.lua" "$out/bin/makeglossaries-lite"
      fi
    '';
  };

  latexmk = withScriptBin {
    binCommands = ''
      install -m 0755 "$tex/scripts/latexmk/latexmk.pl" "$out/bin/latexmk"
    '';
  };
}
