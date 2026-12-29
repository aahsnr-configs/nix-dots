{
  cmake,
  hyprland,
  lib,
  libxkbcommon,
  ninja,
  pkg-config,
  xkeyboard_config,
  enableSanitizers ? false,
  buildPlugin ? true,
  buildProxy ? true,
}:
hyprland.stdenv.mkDerivation (
  {
    pname =
      if buildPlugin
      then "hyprswhkd"
      else if buildProxy
      then "hyprswhkd-cli"
      else "hyprswhkd-core-tests";
    version = "0.6.3";
    strictDeps = true;

    src = lib.fileset.toSource {
      root = ./.;
      fileset = lib.fileset.unions [
        ./CMakeLists.txt
        ./src
        ./tests/TestAssert.hpp
        ./tests/ParserAndExpanderTests.cpp
        ./tests/EngineStateMachineTests.cpp
        ./tests/XkbAndButtonTests.cpp
        ./tests/RunnerAndProtocolTests.cpp
        ./tests/ProxyCliTests.cpp
      ];
    };

    nativeBuildInputs = [
      cmake
      ninja
      pkg-config
    ];

    buildInputs =
      [libxkbcommon]
      ++ lib.optionals buildPlugin ([hyprland] ++ (hyprland.buildInputs or []));

    hardeningDisable = lib.optionals enableSanitizers ["fortify"];

    cmakeFlags = [
      (lib.cmakeBool "HYPRSWHKD_BUILD_PLUGIN" buildPlugin)
      (lib.cmakeBool "HYPRSWHKD_BUILD_PROXY" buildProxy)
      (lib.cmakeBool "HYPRSWHKD_ENABLE_SANITIZERS" enableSanitizers)
      (lib.cmakeBool "BUILD_TESTING" true)
    ];

    doCheck = true;

    checkPhase = ''
      runHook preCheck
      export XKB_CONFIG_ROOT="${xkeyboard_config}/share/X11/xkb"
      ${lib.optionalString enableSanitizers ''
        export UBSAN_OPTIONS=print_stacktrace=1:halt_on_error=1
        # LeakSanitizer ptrace is blocked inside Linux Nix build sandboxes.
        export ASAN_OPTIONS=detect_leaks=0
      ''}
      ctest --output-on-failure -j "$NIX_BUILD_CORES"
      runHook postCheck
    '';

    meta =
      {
        description = "1-1 baskerville/sxhkd v0.6.3 parity Hyprland 0.57 C++23 plugin and unprivileged companion hyprswhkd CLI/signal proxy";
        platforms = hyprland.meta.platforms or ["x86_64-linux"];
      }
      // lib.optionalAttrs buildProxy {
        mainProgram = "hyprswhkd";
      };
  }
  // lib.optionalAttrs (!buildPlugin && !buildProxy) {
    installPhase = ''
      runHook preInstall
      mkdir -p "$out"
      printf 'HYPRSWHKD_CORE_TESTS_OK\n' > "$out/result"
      runHook postInstall
    '';
  }
)
