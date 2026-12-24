# PyMOL 3.1.0 (latest stable upstream open-source release) wrapped for Wayland/Hyprland
# compatibility and 4K HiDPI Qt5 scaling, plus structural-biology companion CLI tools
# and embedded Python extras.
{
  config,
  lib,
  osConfig ? null,
  pkgs,
  ...
}: let
  cfg = config.nixDots.pymol;
  hostName =
    if osConfig != null
    then osConfig.networking.hostName or ""
    else "";
  defaultHostScale =
    if hostName == "aevora"
    then "2"
    else "1";
  configuredScale =
    if cfg.scaleFactor != null
    then cfg.scaleFactor
    else "";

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

  # Scoped PyMOL launcher (invoked by both CLI `pymol` and `pymol.desktop`).
  # Forces Qt5 onto XCB (`QT_QPA_PLATFORM=xcb`) to avoid Wayland/NVIDIA OpenGL crashes
  # and applies per-app HiDPI scaling under Hyprland's `xwayland.force_zero_scaling = true`
  # so both Qt5 widgets and PyMOL's OpenGL `display_scale_factor` render crisply on 4K displays.
  pymolLauncher = pkgs.writeShellApplication {
    name = "pymol";
    runtimeInputs = pymolRuntimeTools ++ [pkgs.jq];
    text = ''
      export QT_QPA_PLATFORM=xcb
      export PYTHONPATH="''${PYTHONPATH:+''${PYTHONPATH}:}${pymolPythonEnv}/${pkgs.python3.sitePackages}"

      if [ -z "''${QT_SCALE_FACTOR:-}" ] && [ -z "''${QT_SCREEN_SCALE_FACTORS:-}" ]; then
        scale=${lib.escapeShellArg configuredScale}
        if [ -z "$scale" ]; then
          hyprctl_bin=""
          if command -v hyprctl >/dev/null 2>&1; then
            hyprctl_bin="$(command -v hyprctl)"
          elif [ -x /run/current-system/sw/bin/hyprctl ]; then
            hyprctl_bin=/run/current-system/sw/bin/hyprctl
          fi

          if [ -n "''${HYPRLAND_INSTANCE_SIGNATURE:-}" ] && [ -n "$hyprctl_bin" ]; then
            scale="$("$hyprctl_bin" monitors -j 2>/dev/null | jq -r '
              (map(select(.focused == true)) | .[0].scale) // .[0].scale // empty
            ' 2>/dev/null || true)"
          fi

          if [ -z "$scale" ]; then
            scale=${lib.escapeShellArg defaultHostScale}
          fi
        fi

        if [ -n "$scale" ] && jq -ne --arg s "$scale" '($s | tonumber? // 0) > 1' >/dev/null 2>&1; then
          scale="$(jq -rn --arg s "$scale" '($s | tonumber | tostring) | if contains(".") then sub("0+$"; "") | sub("\\.$"; "") else . end')"
          export QT_AUTO_SCREEN_SCALE_FACTOR=0
          export QT_ENABLE_HIGHDPI_SCALING=0
          export QT_SCALE_FACTOR="$scale"
        fi
      fi

      exec "${pkgs.pymol}/bin/pymol" "$@"
    '';
  };

  pymolWrapped = pkgs.symlinkJoin {
    name = "pymol-${pkgs.pymol.version}";
    paths = [pkgs.pymol];
    postBuild = ''
      rm "$out/bin/pymol"
      ln -s "${pymolLauncher}/bin/pymol" "$out/bin/pymol"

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
  options.nixDots.pymol = {
    scaleFactor = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = ''
        Optional fixed Qt5 scale factor for PyMOL (e.g. `"2"` or `"1.5"`).
        When `null` (default), PyMOL reads the focused Hyprland monitor scale via
        `hyprctl monitors -j` and falls back to `"2"` on `aevora` (4K) and `"1"` elsewhere.
      '';
    };
  };

  config = {
    home.packages =
      [pymolWrapped]
      ++ pymolCompanionPackages;
  };
}
