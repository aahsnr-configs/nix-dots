# Per-package binary container overrides for upstream TeX Live derivations.
# Script-shipping packages listed in `manifest.scriptPackages` install and
# patch their CLI scripts into a separate `out` container so `texlive.withPackages`
# preserves working executables without shadowing Nixpkgs's wrappers.
{
  lib,
  pkgs,
  ...
}: let
  mkBinContainer = {
    extraBuildInputs ? [],
    binCommands,
    extraPostFixup ? "",
  }: base: let
    rawBin = pkgs.stdenvNoCC.mkDerivation (finalAttrs: {
      inherit (base) pname version;
      outputs = ["out"];
      strictDeps = true;
      dontUnpack = true;
      dontConfigure = true;
      dontBuild = true;
      # Keep extraBuildInputs before pkgs.perl (mirroring build-texlive-package.nix)
      # so any perl.withPackages wrapper takes precedence in HOST_PATH.
      buildInputs = extraBuildInputs ++ [pkgs.perl];
      inherit (base) tex;
      patchScripts = ./patch-scripts.sed;
      installPhase = ''
        runHook preInstall
        mkdir -p "$out/bin"
        tex="${finalAttrs.tex}"
        ${binCommands}

        interpPerl="$(PATH="''${HOST_PATH:-}" command -v perl)"
        interpJava="$(PATH="''${HOST_PATH:-}" command -v java || :)"
        interpWish="$(PATH="''${HOST_PATH:-}" command -v wish || :)"
        scriptsFolder="${finalAttrs.tex}/scripts/${finalAttrs.pname}"

        substitute "${finalAttrs.patchScripts}" "$TMPDIR/patch-scripts.sed" \
          --replace-fail '@interpPerl@' "$interpPerl" \
          --replace-fail '@interpJava@' "$interpJava" \
          --replace-fail '@interpWish@' "$interpWish" \
          --replace-fail '@scriptsFolder@' "$scriptsFolder"

        # Mirror Nixpkgs make-bin-containers.sh: patch polyglot Perl headers,
        # append -I<scriptsFolder> to Perl shebangs, rewrite exec/jarpath/scriptname.
        # fixupPhase's patchShebangs then rewrites remaining `#!/usr/bin/env ...` headers.
        shopt -s nullglob
        patchedCount=0
        for f in "$out"/bin/*; do
          if [ -f "$f" ] && [ ! -L "$f" ]; then
            binname="$(basename "$f")"
            sed -f "$TMPDIR/patch-scripts.sed" \
              -e 's/^scriptname=`basename "\$0"`$/'"scriptname='$binname'/" \
              -e 's/^scriptname=`basename "\$0" .sh`$/'"scriptname='$(basename "$binname" .sh)'/" \
              "$f" > "$TMPDIR/patched-script"
            install -m 0755 "$TMPDIR/patched-script" "$f"
            patchedCount=$((patchedCount + 1))
          fi
        done
        if [ "$patchedCount" -eq 0 ]; then
          echo "error: no scripts installed in '$out/bin' for ${finalAttrs.pname}" >&2
          exit 1
        fi
        runHook postInstall
      '';
      passthru =
        base.passthru
        // {
          outputSpecified = true;
          tlOutputName = "out";
        };
      inherit (base) meta;
    });

    binDrv =
      if extraPostFixup == ""
      then rawBin
      else
        rawBin.overrideAttrs (_finalAttrs: previousAttrs: {
          postFixup = (previousAttrs.postFixup or "") + "\n" + extraPostFixup;
        });
    allOutputs = ["out"] ++ lib.remove "out" base.outputs;
    siblingContainers =
      lib.mapAttrs (_: drv: drv // finalContainers) (lib.getAttrs (lib.remove "out" base.outputs) base);
    finalContainers = siblingContainers // {out = binDrv // finalContainers;};
  in
    assert lib.assertMsg (base ? tex && base.tex ? outPath)
    "modules/home/texlive/upstream/overrides.nix: scriptPackage '${base.pname}' requires a 'tex' runfiles container";
      base
      // {
        outputs = allOutputs;
      }
      // finalContainers;
in {
  epstopdf = mkBinContainer {
    extraBuildInputs = [pkgs.ghostscript_headless];
    binCommands = ''
      install -m 0755 "$tex/scripts/epstopdf/epstopdf.pl" "$out/bin/epstopdf"
      ln -s "$out/bin/epstopdf" "$out/bin/repstopdf"
    '';
    # Mirror Nixpkgs tlpdb-overrides.nix: build-tex-env.nix excludes Perl scripts
    # from needsGhostscript, so inject ghostscript_headless into $ENV{PATH}.
    extraPostFixup = ''
      sed -i '2i$ENV{PATH}='"'${lib.makeBinPath [pkgs.ghostscript_headless]}'"' . ($ENV{PATH} ? ":$ENV{PATH}" : '"'''"');' "$out/bin/epstopdf"
    '';
  };

  glossaries = mkBinContainer {
    extraBuildInputs = [pkgs.texlive.bin.luatex];
    binCommands = ''
      install -m 0755 "$tex/scripts/glossaries/makeglossaries" "$out/bin/makeglossaries"
      install -m 0755 "$tex/scripts/glossaries/makeglossaries-lite.lua" "$out/bin/makeglossaries-lite"
    '';
  };

  latexmk = mkBinContainer {
    binCommands = ''
      install -m 0755 "$tex/scripts/latexmk/latexmk.pl" "$out/bin/latexmk"
    '';
  };
}
