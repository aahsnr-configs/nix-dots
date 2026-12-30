# System-wide theming via Stylix (wallpaper-derived Base24 palettes,
# uniform JetBrainsMono Nerd Font, Papirus-Dark icons, and Bibata-Modern-Ice cursors).
{
  config,
  inputs,
  lib,
  pkgs,
  ...
}: let
  palettes = import ./palettes.nix;
  themeNames = builtins.attrNames palettes;
  cfg = config.nixDots.theme;
  palette = palettes.${cfg.active};

  # Recolor Papirus folders and UI/symbolic/semantic icons to the active Stylix Base24 palette
  # while keeping third-party app logos in `apps/` untouched and preserving `FollowsColorScheme=true`.
  papirusRecolorScript = pkgs.writeText "papirus-stylix-recolor.py" ''
    import os
    import re
    import shutil
    import sys

    root = sys.argv[1]
    base01 = "#${palette.base01}"
    base05 = "#${palette.base05}"
    base08 = "#${palette.base08}"
    base0a = "#${palette.base0A}"
    base0b = "#${palette.base0B}"
    base0d = "#${palette.base0D}"
    base0f = "#${palette.base0F}"

    def compile_map(mapping):
        lower = {k.lower(): v for k, v in mapping.items()}
        pattern = re.compile("|".join(re.escape(k) for k in lower), re.IGNORECASE)
        return pattern, lower

    def apply_map(text, compiled):
        pattern, lower = compiled
        return pattern.sub(lambda m: lower[m.group(0).lower()], text)

    # Global CSS ColorScheme highlight & semantic tokens across all three themes.
    semantic_css = compile_map({
        "color:#4285f4": f"color:{base0d}",
        "color:#5294e2": f"color:{base0d}",
        "color:#ff9800": f"color:{base0a}",
        "color:#4caf50": f"color:{base0b}",
        "color:#f44336": f"color:{base08}",
    })

    # Dark/base foreground tokens (CSS ColorScheme-Text + literal #dfdfdf fills/strokes/attributes/gradients).
    dark_fg = compile_map({
        "#dfdfdf": base05,
    })

    # Detached Papirus-Dark symbolic icons: remap upstream #444444 dark text to Stylix base05
    # so non-GTK SVG loaders (Qt/QML/Electron/tray consumers) render crisp light glyphs on dark surfaces.
    dark_symbolic_fg = compile_map({
        "#444444": base05,
    })

    # Papirus-Light foreground tokens: map #444444 to Stylix dark surface base01 for crisp light-mode contrast.
    light_fg = compile_map({
        "#444444": base01,
    })

    # Folder SVG fills (front body #5294e2, back tab #4877b1, emblem #1d344f, paper #e4e4e4).
    folder_colors = compile_map({
        "#5294e2": base0d,
        "#4877b1": base0f,
        "#1d344f": base01,
        "#e4e4e4": base05,
    })

    # Accent & semantic fills in UI, status, panel, device, emblem, and mimetype icons (excluding apps/).
    accent_colors = compile_map({
        "#5294e2": base0d,
        "#4285f4": base0d,
        "#4671e6": base0d,
        "#4caf50": base0b,
        "#f44336": base08,
        "#ff9800": base0a,
    })

    # Detach Papirus-Dark symbolic directories from ../../Papirus/*/symbolic so dark symbolic icons
    # can use Stylix base05 foregrounds without mutating Papirus / Papirus-Light light-mode icons.
    # Materialize any symlink that escapes symbolic/ (e.g. ../../actions/* or ../../panel/*) so
    # zero symlinks break and every dark symbolic icon gets recolored consistently.
    dark_dir = os.path.join(root, "share", "icons", "Papirus-Dark")
    for sz in ("16x16", "22x22", "24x24"):
        sym_link = os.path.join(dark_dir, sz, "symbolic")
        if os.path.islink(sym_link):
            src_dir = os.path.realpath(sym_link)
            os.unlink(sym_link)
            shutil.copytree(src_dir, sym_link, symlinks=True)
            sym_root = os.path.realpath(sym_link)
            for dp, _, fns in os.walk(sym_link):
                rel_dp = os.path.relpath(dp, sym_link)
                for fn in fns:
                    dst_p = os.path.join(dp, fn)
                    if not os.path.islink(dst_p):
                        continue
                    resolved_dst = os.path.realpath(dst_p)
                    escapes = not (resolved_dst == sym_root or resolved_dst.startswith(sym_root + os.sep))
                    if escapes or not os.path.exists(dst_p):
                        src_orig = os.path.realpath(os.path.join(src_dir, rel_dp, fn))
                        if os.path.isfile(src_orig):
                            os.unlink(dst_p)
                            shutil.copy2(src_orig, dst_p)

    dark_32 = os.path.join(dark_dir, "32x32")
    if os.path.islink(dark_32):
        src_32 = os.path.realpath(dark_32)
        os.unlink(dark_32)
        os.makedirs(dark_32)
        for entry in os.listdir(src_32):
            dst_entry = os.path.join(dark_32, entry)
            if entry == "symbolic":
                os.symlink("../16x16/symbolic", dst_entry)
            else:
                os.symlink(os.path.join("..", "..", "Papirus", "32x32", entry), dst_entry)

    ui_categories = {
        "actions",
        "animations",
        "categories",
        "devices",
        "emblems",
        "mimetypes",
        "panel",
        "places",
        "status",
        "symbolic",
        "symbolic-up-to-20",
    }

    for theme in ("Papirus", "Papirus-Dark", "Papirus-Light"):
        theme_dir = os.path.join(root, "share", "icons", theme)
        if not os.path.isdir(theme_dir):
            continue

        index_path = os.path.join(theme_dir, "index.theme")
        if os.path.isfile(index_path) and not os.path.islink(index_path):
            with open(index_path, "r", encoding="utf-8") as fh:
                content = fh.read()
            if "FollowsColorScheme=" not in content:
                content = content.replace("[Icon Theme]\n", "[Icon Theme]\nFollowsColorScheme=true\n", 1)
                with open(index_path, "w", encoding="utf-8") as fh:
                    fh.write(content)

        for dirpath, _, filenames in os.walk(theme_dir):
            parts = set(dirpath.split(os.sep))
            if not (parts & ui_categories):
                continue
            in_places = "places" in parts
            in_symbolic = "symbolic" in parts or "symbolic-up-to-20" in parts

            for fn in filenames:
                if not fn.endswith(".svg"):
                    continue
                path = os.path.join(dirpath, fn)
                if os.path.islink(path):
                    continue
                try:
                    with open(path, "r", encoding="utf-8") as fh:
                        src = fh.read()
                except UnicodeDecodeError:
                    continue

                out = apply_map(src, semantic_css)
                if theme == "Papirus-Light":
                    out = apply_map(out, light_fg)
                else:
                    out = apply_map(out, dark_fg)
                    if theme == "Papirus-Dark" and in_symbolic:
                        out = apply_map(out, dark_symbolic_fg)

                if in_places and ("folder" in fn or fn.startswith("user-") or "inode-directory" in fn):
                    out = apply_map(out, folder_colors)
                else:
                    out = apply_map(out, accent_colors)

                if out != src:
                    with open(path, "w", encoding="utf-8") as fh:
                        fh.write(out)
  '';

  papirusStylix =
    pkgs.runCommandLocal "papirus-icon-theme-stylix-${cfg.active}-${pkgs.papirus-icon-theme.version}" {
      nativeBuildInputs = [
        pkgs.python3
        pkgs.gtk3
      ];
    } ''
      cp -a ${pkgs.papirus-icon-theme} "$out"
      chmod -R u+w "$out"
      python3 ${papirusRecolorScript} "$out"
      for theme in Papirus Papirus-Dark Papirus-Light; do
        if [ -f "$out/share/icons/$theme/index.theme" ]; then
          rm -f "$out/share/icons/$theme/icon-theme.cache"
          gtk-update-icon-cache -q -f -t "$out/share/icons/$theme"
        fi
      done
      python3 - "$out" "#${palette.base01}" "#${palette.base05}" "#${palette.base0D}" "#${palette.base0F}" <<'PY'
      import os, sys
      out, base01, base05, base0d, base0f = sys.argv[1:6]
      icons = os.path.join(out, "share", "icons")

      def read_real(rel):
          p = os.path.realpath(os.path.join(icons, rel))
          assert os.path.isfile(p), f"missing expected icon: {rel} -> {p}"
          return open(p, encoding="utf-8").read().lower()

      for sz in ("22x22", "24x24", "32x32", "48x48", "64x64"):
          folder = read_real(f"Papirus-Dark/{sz}/places/folder.svg")
          assert base0d.lower() in folder and base0f.lower() in folder, f"{sz} folder.svg missing Stylix base0D/base0F"
          assert "#5294e2" not in folder and "#4877b1" not in folder, f"{sz} folder.svg still has raw Papirus blue"

          home_folder = read_real(f"Papirus-Dark/{sz}/places/user-home.svg")
          assert base0d.lower() in home_folder and base0f.lower() in home_folder and base01.lower() in home_folder, f"{sz} user-home.svg missing Stylix colors"
          assert "#5294e2" not in home_folder and "#4877b1" not in home_folder and "#1d344f" not in home_folder, f"{sz} user-home.svg still has raw Papirus colors"

      sym = read_real("Papirus-Dark/16x16/symbolic/places/folder-symbolic.svg")
      assert f"color:{base05.lower()}" in sym and "#444444" not in sym, "Papirus-Dark symbolic icon not recolored to base05"

      sym32 = read_real("Papirus-Dark/32x32/symbolic/places/folder-symbolic.svg")
      assert f"color:{base05.lower()}" in sym32 and "#444444" not in sym32, "Papirus-Dark 32x32 symbolic icon not recolored to base05"

      avatar = read_real("Papirus-Dark/22x22/status/avatar-default.svg")
      assert base0d.lower() in avatar and "#5294e2" not in avatar, "status/avatar-default.svg still has uppercase #5294E2"

      batt = read_real("Papirus-Dark/32x32/status/battery-000-charging.svg")
      assert base0d.lower() in batt and "#4671e6" not in batt, "status/battery-000-charging.svg still has #4671e6"

      anim = read_real("Papirus-Dark/22x22/animations/nm-stage01-connecting01.svg")
      assert base05.lower() in anim and "#dfdfdf" not in anim, "animations/nm-stage01-connecting01.svg still has #dfdfdf"

      vpn_anim = read_real("Papirus-Dark/22x22/animations/nm-vpn-connecting01.svg")
      assert base05.lower() in vpn_anim and "#dfdfdf" not in vpn_anim, "animations/nm-vpn-connecting01.svg still has #dfdfdf"

      printer_sym = read_real("Papirus-Dark/16x16/symbolic/status/printer-error-symbolic.svg")
      assert f"color:{base05.lower()}" in printer_sym and "#444444" not in printer_sym, "symbolic/status/printer-error-symbolic.svg still has #444444"

      for rel in ("Papirus-Dark/16x16/symbolic", "Papirus-Dark/22x22/symbolic", "Papirus-Dark/24x24/symbolic", "Papirus-Dark/32x32"):
          for dp, dns, fns in os.walk(os.path.join(icons, rel)):
              for name in dns + fns:
                  p = os.path.join(dp, name)
                  assert not (os.path.islink(p) and not os.path.exists(p)), f"broken symlink: {p}"
      PY
    '';
  # Use Hyprland's pinned hyprcursor (same store path cached on hyprland.cachix.org)
  # so compiled `.hlc` cursors stay ABI-matched with the pinned Hyprland release.
  hyprcursorPkg =
    (inputs.hyprland.inputs.nixpkgs.legacyPackages.${pkgs.stdenv.hostPlatform.system}.extend
      inputs.hyprland.overlays.hyprland-packages).hyprcursor;

  # Bundle native Hyprcursor assets (`hyprcursors/` + `manifest.hl`) alongside
  # `pkgs.bibata-cursors`'s XCursor files so Hyprland, GTK, Qt, XWayland, and
  # sandboxed apps all render crisp Bibata cursors from one Stylix package.
  bibataUnified =
    pkgs.runCommandLocal "bibata-cursors-unified-${pkgs.bibata-cursors.version}" {
      nativeBuildInputs = [
        hyprcursorPkg
        pkgs.xcur2png
      ];
    } ''
      cp -r ${pkgs.bibata-cursors} "$out"
      chmod -R u+w "$out"
      work="$(mktemp -d)"
      mkdir -p "$work/extracted" "$work/compiled"
      hyprcursor-util --extract "$out/share/icons/Bibata-Modern-Ice" --output "$work/extracted"
      sed -i 's/^name = .*/name = Bibata-Modern-Ice/' "$work/extracted/extracted_Bibata-Modern-Ice/manifest.hl"
      hyprcursor-util --create "$work/extracted/extracted_Bibata-Modern-Ice" --output "$work/compiled"
      cp -r "$work/compiled/theme_Bibata-Modern-Ice/hyprcursors" "$out/share/icons/Bibata-Modern-Ice/"
      cp "$work/compiled/theme_Bibata-Modern-Ice/manifest.hl" "$out/share/icons/Bibata-Modern-Ice/"
    '';
in {
  options.nixDots.theme = {
    active = lib.mkOption {
      type = lib.types.enum themeNames;
      default = "velvet-chrome";
      description = "Active Stylix Base24 color palette derived from wallpaper.jpeg.";
    };
  };

  config = {
    stylix = {
      enable = true;
      autoEnable = true;
      # Temporary while locked stylix lags the nixpkgs/home-manager 27.05 release bump (Dec 2026).
      enableReleaseChecks = false;
      polarity = "dark";
      image = ../../home/noctalia/wallpaper.jpeg;
      base16Scheme = palettes.${cfg.active};

      # Keep our custom Plymouth boot splash (square_hud in kernel/bootloader.nix)
      # instead of letting Stylix override boot.plymouth.theme with "stylix".
      targets.plymouth.enable = false;
      # Disable NixOS gtksourceview overlay (forces local rebuilds of gtksourceview4/5,
      # bazaar, pods, virt-manager, and input-remapper). Home Manager's gtksourceview
      # target still deploys stylix.xml under ~/.local/share/gtksourceview-*/styles/.
      targets.gtksourceview.enable = false;

      cursor = {
        package = bibataUnified;
        name = "Bibata-Modern-Ice";
        size = 24;
      };

      icons = {
        enable = true;
        package = papirusStylix;
        dark = "Papirus-Dark";
        light = "Papirus-Light";
      };

      fonts = {
        monospace = {
          package = pkgs.nerd-fonts.jetbrains-mono;
          name = "JetBrainsMono Nerd Font";
        };
        sansSerif = config.stylix.fonts.monospace;
        serif = config.stylix.fonts.monospace;
        emoji = {
          package = pkgs.noto-fonts-color-emoji;
          name = "Noto Color Emoji";
        };
        sizes = {
          applications = 11;
          terminal = 13;
          desktop = 11;
          popups = 11;
        };
      };

      opacity = {
        terminal = 0.95;
      };
    };

    # Expose unified Bibata cursor (XCursor + Hyprcursor) and Stylix-colored Papirus icons under
    # /run/current-system/sw/share/icons for Flatpak, Greeter, and XWayland apps.
    environment.systemPackages = [
      bibataUnified
      papirusStylix
    ];
  };
}
