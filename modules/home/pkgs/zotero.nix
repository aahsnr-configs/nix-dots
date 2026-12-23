# Declarative Zotero 11.0 package built from the official Linux x86_64 release tarball.
# Plain-English summary:
# - Upstream Zotero 11.0 (released 2026-12-21) bundles maintained Firefox ESR 153,
#   avoiding nixpkgs's older Zotero 9/10 packages that pull EOL Firefox ESR 140.
# - Uses `patchelfUnstable` + `--no-clobber-old-sections` (matching nixpkgs's
#   `firefox-bin`) so Mozilla's `relrhack` relocations stay intact, wraps GTK3/Wayland
#   via `wrapGAppsHook3`, and disables in-app self-updates via `distribution/policies.json`.
# - Can be replaced back with `pkgs.zotero` once nixpkgs upgrades to Zotero 11+.
{
  adwaita-icon-theme,
  alsa-lib,
  atk,
  autoPatchelfHook,
  cairo,
  copyDesktopItems,
  cups,
  curl,
  dbus,
  dbus-glib,
  expat,
  fetchurl,
  fontconfig,
  freetype,
  gdk-pixbuf,
  glib,
  gtk3,
  lib,
  libGL,
  libdrm,
  libnotify,
  libpulseaudio,
  libva,
  libx11,
  libxcb,
  libxcomposite,
  libxcursor,
  libxdamage,
  libxext,
  libxfixes,
  libxi,
  libxinerama,
  libxkbcommon,
  libxrandr,
  libxrender,
  libxshmfence,
  libxt,
  libxtst,
  makeBinaryWrapper,
  makeDesktopItem,
  mesa,
  pango,
  patchelfUnstable,
  pciutils,
  pipewire,
  speechd-minimal,
  stdenv,
  udev,
  wayland,
  wrapGAppsHook3,
}: let
  version = "11.0";

  # System libraries needed by bundled Gecko/Firefox ESR 153 (deliberately excludes
  # nss/nspr so Zotero uses its own ABI-matched bundled libnss3/libnspr4).
  runtimeLibs = [
    adwaita-icon-theme
    alsa-lib
    atk
    cairo
    cups
    curl
    dbus
    dbus-glib
    expat
    fontconfig
    freetype
    gdk-pixbuf
    glib
    gtk3
    libGL
    libdrm
    libnotify
    libpulseaudio
    libva.out
    libx11
    libxcb
    libxcomposite
    libxcursor
    libxdamage
    libxext
    libxfixes
    libxi
    libxinerama
    libxkbcommon
    libxrandr
    libxrender
    libxshmfence
    libxt
    libxtst
    mesa
    pango
    pciutils
    pipewire
    speechd-minimal
    stdenv.cc.cc.lib
    udev
    wayland
  ];

  policiesJson = builtins.toJSON {
    policies = {
      DisableAppUpdate = true;
    };
  };
in
  stdenv.mkDerivation {
    pname = "zotero";
    inherit version;

    src = fetchurl {
      url = "https://download.zotero.org/client/release/${version}/Zotero-${version}_linux-x86_64.tar.xz";
      hash = "sha256-twGzocI1AJghFySofcOdyxXjcEaugYtf9wENe1RUB7o=";
    };

    nativeBuildInputs = [
      autoPatchelfHook
      copyDesktopItems
      makeBinaryWrapper
      patchelfUnstable
      wrapGAppsHook3
    ];

    buildInputs = runtimeLibs;

    runtimeDependencies = [
      cups
      curl
      dbus-glib
      libGL
      libdrm
      libnotify
      libpulseaudio
      libva.out
      mesa
      pciutils
      pipewire
      speechd-minimal
      udev
      wayland
    ];

    # Firefox ESR 153 uses Mozilla "relrhack" relocations at fixed offsets.
    patchelfFlags = ["--no-clobber-old-sections"];

    appendRunpaths = [
      "${placeholder "out"}/libexec/zotero"
      "${pipewire}/lib"
    ];

    dontBuild = true;
    dontStrip = true;
    dontWrapGApps = true;

    desktopItems = [
      (makeDesktopItem {
        name = "zotero";
        desktopName = "Zotero";
        genericName = "Reference Manager";
        comment = "Collect, organize, annotate, cite, and share research";
        exec = "zotero --url %u";
        icon = "zotero";
        type = "Application";
        terminal = false;
        categories = ["Office" "Education" "Science"];
        startupWMClass = "Zotero";
        mimeTypes = [
          "x-scheme-handler/zotero"
          "application/x-endnote-refer"
          "application/x-research-info-systems"
          "text/ris"
          "text/x-research-info-systems"
          "application/x-inst-for-Scientific-info"
          "application/mods+xml"
          "application/rdf+xml"
          "application/x-bibtex"
          "text/x-bibtex"
          "application/marc"
          "application/vnd.citationstyles.style+xml"
        ];
        extraConfig = {
          X-GNOME-SingleWindow = "true";
        };
      })
    ];

    installPhase = ''
      runHook preInstall

      mkdir -p "$out/bin" "$out/libexec/zotero/distribution"
      cp -a ./* "$out/libexec/zotero/"

      printf '%s\n' '${policiesJson}' > "$out/libexec/zotero/distribution/policies.json"

      # Install available application icons (tarball ships icons/icon*.png + symbolic.svg).
      for size in 32 64 128; do
        if [ -f "icons/icon''${size}.png" ]; then
          install -Dm644 "icons/icon''${size}.png" "$out/share/icons/hicolor/''${size}x''${size}/apps/zotero.png"
        fi
      done
      if [ -f "icons/symbolic.svg" ]; then
        install -Dm644 "icons/symbolic.svg" "$out/share/icons/hicolor/symbolic/apps/zotero-symbolic.svg"
      fi

      runHook postInstall
    '';

    preFixup = ''
      makeWrapper "$out/libexec/zotero/zotero" "$out/bin/zotero" \
        "''${gappsWrapperArgs[@]}" \
        --set-default MOZ_ENABLE_WAYLAND 1
    '';

    meta = {
      homepage = "https://www.zotero.org/";
      description = "Collect, organize, annotate, cite, and share research (Zotero 11 on Firefox ESR 153)";
      license = lib.licenses.agpl3Only;
      mainProgram = "zotero";
      platforms = ["x86_64-linux"];
    };
  }
