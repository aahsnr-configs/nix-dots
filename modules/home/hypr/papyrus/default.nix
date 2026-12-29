{
  cmake,
  hyprland,
  lib,
  ninja,
  pkg-config,
  enableSanitizers ? false,
  buildPlugin ? true,
}:
hyprland.stdenv.mkDerivation (
  {
    pname =
      if buildPlugin
      then "papyrus"
      else "papyrus-core-tests";
    version = "0.5.0";
    strictDeps = true;

    src = lib.fileset.toSource {
      root = ./.;
      fileset = lib.fileset.unions [
        ./CMakeLists.txt
        ./src
        ./tests/ModelTests.cpp
        ./tests/LeftscrollModelTests.cpp
        ./tests/WorkflowAndArgsTests.cpp
      ];
    };

    nativeBuildInputs =
      [
        cmake
        ninja
      ]
      ++ lib.optionals buildPlugin [pkg-config];

    buildInputs = lib.optionals buildPlugin ([hyprland] ++ (hyprland.buildInputs or []));

    hardeningDisable = lib.optionals enableSanitizers ["fortify"];

    cmakeFlags = [
      (lib.cmakeBool "PAPYRUS_BUILD_PLUGIN" buildPlugin)
      (lib.cmakeBool "PAPYRUS_ENABLE_SANITIZERS" enableSanitizers)
      (lib.cmakeBool "BUILD_TESTING" true)
    ];

    doCheck = true;

    checkPhase = ''
      runHook preCheck
      ${lib.optionalString enableSanitizers ''
        export UBSAN_OPTIONS=print_stacktrace=1:halt_on_error=1
        export ASAN_OPTIONS=detect_leaks=0
      ''}
      ctest --output-on-failure -j "$NIX_BUILD_CORES"
      runHook postCheck
    '';

    meta = {
      description = "Unified native Hyprland 0.57 C++ plugin combining dawsers/scroll (2D scrolling, GPU overview, workspace grid, jump labels, scale_content, trails, selection, spaces), hy3 (recursive split/tab trees, Stylix tab bars, autotiling), and Niri-inspired leftscroll";
      platforms = hyprland.meta.platforms or ["x86_64-linux"];
    };
  }
  // lib.optionalAttrs (!buildPlugin) {
    installPhase = ''
      runHook preInstall
      mkdir -p "$out"
      printf 'PAPYRUS_CORE_TESTS_OK\n' > "$out/result"
      runHook postInstall
    '';
  }
)
