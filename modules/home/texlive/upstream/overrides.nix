# Per-package overrides for upstream TeX Live derivations built by builder.nix.
# Script-shipping packages listed in `manifest.scriptPackages` install and
# patch their CLI scripts into `$out/bin/` so `texlive.withPackages` preserves
# working executables instead of shadowing Nixpkgs's wrappers.
{pkgs, ...}: let
  withPerlBin = binCommands: drv:
    drv.overrideAttrs (old: {
      outputs = [
        "out"
        "tex"
      ];
      buildInputs = (old.buildInputs or []) ++ [pkgs.perl];
      postInstall =
        (old.postInstall or "")
        + ''
          mkdir -p "$out/bin"
          ${binCommands}
        '';
    });
in {
  epstopdf = withPerlBin ''
    install -m 0755 "$tex/scripts/epstopdf/epstopdf.pl" "$out/bin/epstopdf"
    ln -s epstopdf "$out/bin/repstopdf"
  '';

  glossaries = withPerlBin ''
    install -m 0755 "$tex/scripts/glossaries/makeglossaries" "$out/bin/makeglossaries"
    if [ -f "$tex/scripts/glossaries/makeglossaries-lite.lua" ]; then
      install -m 0755 "$tex/scripts/glossaries/makeglossaries-lite.lua" "$out/bin/makeglossaries-lite"
    fi
  '';

  latexmk = withPerlBin ''
    install -m 0755 "$tex/scripts/latexmk/latexmk.pl" "$out/bin/latexmk"
  '';
}
