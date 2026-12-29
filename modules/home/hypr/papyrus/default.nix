{
  cmake,
  hyprland,
  lib,
  ninja,
  pkg-config,
}:
hyprland.stdenv.mkDerivation {
  pname = "papyrus";
  version = "0.4.1";
  src = lib.fileset.toSource {
    root = ./.;
    fileset = lib.fileset.unions [
      ./CMakeLists.txt
      ./src
      ./tests/ModelTests.cpp
      ./tests/LeftscrollModelTests.cpp
    ];
  };

  nativeBuildInputs = [
    cmake
    ninja
    pkg-config
  ];

  buildInputs =
    [hyprland]
    ++ (hyprland.buildInputs or []);

  dontUseCmakeBuildDir = false;
  doCheck = true;

  checkPhase = ''
    runHook preCheck
    ctest --output-on-failure
    runHook postCheck
  '';

  installPhase = ''
    runHook preInstall
    mkdir -p "$out/lib"
    cp libpapyrus.so "$out/lib/libpapyrus.so"
    runHook postInstall
  '';

  meta = {
    description = "Unified native Hyprland 0.57 C++ plugin combining dawsers/scroll (2D scrolling, GPU overview, workspace grid, jump labels, scale_content, trails, selection, spaces), hy3 (recursive split/tab trees, Stylix tab bars, autotiling), and Niri-inspired leftscroll";
    platforms = hyprland.meta.platforms or ["x86_64-linux"];
  };
}
