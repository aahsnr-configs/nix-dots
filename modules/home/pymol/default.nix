# PyMOL 3.1.0 (latest stable upstream open-source release) wrapped for Wayland/Hyprland
# compatibility plus structural-biology companion CLI tools and embedded Python extras.
{
  lib,
  pkgs,
  ...
}: let
  # External CLI tools invoked by PyMOL's built-in plugins/commands (APBS Electrostatics,
  # movie export, POV-Ray raytracing) and standard molecular workflows (format conversion,
  # ligand protonation/charges, secondary structure assignment).
  # Note: `ffmpeg` and `imagemagick` are already installed system-wide in
  # `modules/system/pkgs/default.nix`; they are also added to PyMOL's wrapper PATH here.
  pymolCompanionPackages = with pkgs; [
    apbs
    pdb2pqr
    openbabel
    dssp
    povray
  ];

  pymolRuntimeTools =
    pymolCompanionPackages
    ++ (with pkgs; [
      ffmpeg
      imagemagick
    ]);

  # Optional Python packages for PyMOL's embedded interpreter (matching `pkgs.pymol`'s
  # `pkgs.python3` ABI): `biopython` (seqalign), `msgpack` (bcif/MMTF), `pillow`,
  # `requests`, and `scipy`.
  pymolPythonEnv = pkgs.python3.withPackages (ps:
    with ps; [
      biopython
      msgpack
      pillow
      requests
      scipy
    ]);

  pymolWrapped = pkgs.symlinkJoin {
    name = "pymol-${pkgs.pymol.version}";
    paths = [pkgs.pymol];
    nativeBuildInputs = [pkgs.makeWrapper];
    postBuild = ''
      rm "$out/bin/pymol"
      makeWrapper "${pkgs.pymol}/bin/pymol" "$out/bin/pymol" \
        --set QT_QPA_PLATFORM xcb \
        --prefix PATH : "${lib.makeBinPath pymolRuntimeTools}" \
        --suffix PYTHONPATH : "${pymolPythonEnv}/${pkgs.python3.sitePackages}"

      # Point the desktop entry to our wrapped binary (with %F for MIME file opening)
      # and expose the SVG icon under the standard hicolor theme path for launchers.
      if [ -e "$out/share/applications/pymol.desktop" ]; then
        rm "$out/share/applications/pymol.desktop"
        substitute "${pkgs.pymol}/share/applications/pymol.desktop" \
          "$out/share/applications/pymol.desktop" \
          --replace-fail "Exec=pymol" "Exec=$out/bin/pymol %F"
      fi

      mkdir -p "$out/share/icons/hicolor/scalable/apps"
      ln -sf "${pkgs.pymol}/share/icons/pymol.svg" \
        "$out/share/icons/hicolor/scalable/apps/pymol.svg"
    '';
    meta = pkgs.pymol.meta;
  };
in {
  home.packages =
    [pymolWrapped]
    ++ pymolCompanionPackages;
}
