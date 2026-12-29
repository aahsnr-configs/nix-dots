cmake_minimum_required(VERSION 3.25)
project(hyprswhkd VERSION 0.6.3 LANGUAGES CXX)

if(NOT CMAKE_BUILD_TYPE AND NOT CMAKE_CONFIGURATION_TYPES)
    set(CMAKE_BUILD_TYPE "RelWithDebInfo" CACHE STRING "Build type" FORCE)
endif()

set(CMAKE_CXX_STANDARD 23)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_CXX_EXTENSIONS OFF)
set(CMAKE_CXX_VISIBILITY_PRESET hidden)
set(CMAKE_VISIBILITY_INLINES_HIDDEN ON)

include(CTest)

option(HYPRSWHKD_BUILD_PLUGIN "Build Hyprland plugin DSO" ON)
option(HYPRSWHKD_BUILD_PROXY "Build companion unprivileged hyprswhkd CLI/signal proxy" ON)
option(HYPRSWHKD_ENABLE_SANITIZERS "Enable ASan+UBSan on tests" OFF)

find_package(PkgConfig REQUIRED)
pkg_check_modules(XKBCOMMON REQUIRED IMPORTED_TARGET xkbcommon)

set(HYPRSWHKD_WARNINGS
    -Wall
    -Wextra
    -Wshadow
    -Wnon-virtual-dtor
    -Woverloaded-virtual
    -Wnull-dereference
    -Wformat=2
    -Wimplicit-fallthrough
    -Wundef
)

set(HYPRSWHKD_CORE_SOURCES
    src/KeysymTable.cpp
    src/XkbResolver.cpp
    src/Parser.cpp
    src/Engine.cpp
    src/Protocol.cpp
    src/Runner.cpp
)

add_library(hyprswhkd_core STATIC ${HYPRSWHKD_CORE_SOURCES})
set_target_properties(hyprswhkd_core PROPERTIES POSITION_INDEPENDENT_CODE ON)
target_include_directories(hyprswhkd_core PUBLIC src)
target_compile_options(hyprswhkd_core PRIVATE ${HYPRSWHKD_WARNINGS})
target_link_libraries(hyprswhkd_core PUBLIC PkgConfig::XKBCOMMON)

set(HYPRSWHKD_TEST_CORE_TARGET hyprswhkd_core)
if(HYPRSWHKD_ENABLE_SANITIZERS)
    if(HYPRSWHKD_BUILD_PLUGIN OR HYPRSWHKD_BUILD_PROXY)
        add_library(hyprswhkd_core_san STATIC ${HYPRSWHKD_CORE_SOURCES})
        set_target_properties(hyprswhkd_core_san PROPERTIES POSITION_INDEPENDENT_CODE ON)
        target_include_directories(hyprswhkd_core_san PUBLIC src)
        target_compile_options(hyprswhkd_core_san PRIVATE
            ${HYPRSWHKD_WARNINGS}
            -Werror
            -fsanitize=address,undefined
            -fno-omit-frame-pointer
            -fno-sanitize-recover=all
        )
        target_link_options(hyprswhkd_core_san PUBLIC -fsanitize=address,undefined)
        target_link_libraries(hyprswhkd_core_san PUBLIC PkgConfig::XKBCOMMON)
        set(HYPRSWHKD_TEST_CORE_TARGET hyprswhkd_core_san)
    else()
        target_compile_options(hyprswhkd_core PRIVATE
            -Werror
            -fsanitize=address,undefined
            -fno-omit-frame-pointer
            -fno-sanitize-recover=all
        )
        target_link_options(hyprswhkd_core PUBLIC -fsanitize=address,undefined)
    endif()
endif()

if(HYPRSWHKD_BUILD_PLUGIN)
    pkg_check_modules(HYPRLAND REQUIRED IMPORTED_TARGET hyprland)
    pkg_check_modules(LUA REQUIRED IMPORTED_TARGET lua)

    add_library(hyprswhkd_plugin SHARED
        src/Plugin.cpp
    )

    # Hyprland v0.57.2 exposes core managers (`g_pInputManager`, `g_pSeatManager`,
    # `g_layoutManager`, `g_pSessionLockManager`, `g_pCompositor`, `Log::logger`, ...)
    # as header-defined C++17 `inline` variables without visibility attributes.
    # Keep default visibility on the plugin DSO so those globals and their `_ZGV*`
    # init guards bind dynamically to Hyprland's live singletons instead of emitting
    # private null-initialized `LOCAL HIDDEN` BSS copies (all `HyprSwhkdPlugin` internals
    # stay hidden via `namespace __attribute__((visibility("hidden"))) HyprSwhkdPlugin`).
    set_target_properties(hyprswhkd_plugin PROPERTIES
        OUTPUT_NAME hyprswhkd
        CXX_VISIBILITY_PRESET default
        VISIBILITY_INLINES_HIDDEN OFF
    )

    target_compile_definitions(hyprswhkd_plugin PRIVATE
        HYPRSWHKD_VERSION="${PROJECT_VERSION}"
        WLR_USE_UNSTABLE
    )

    target_compile_options(hyprswhkd_plugin PRIVATE
        ${HYPRSWHKD_WARNINGS}
        -fno-gnu-unique
    )

    target_link_libraries(hyprswhkd_plugin PRIVATE
        hyprswhkd_core
        PkgConfig::HYPRLAND
        PkgConfig::LUA
    )

    install(TARGETS hyprswhkd_plugin LIBRARY DESTINATION lib)
endif()

if(HYPRSWHKD_BUILD_PROXY)
    add_executable(hyprswhkd_cli src/ProxyMain.cpp)
    set_target_properties(hyprswhkd_cli PROPERTIES
        OUTPUT_NAME hyprswhkd
    )
    target_compile_definitions(hyprswhkd_cli PRIVATE
        HYPRSWHKD_VERSION="${PROJECT_VERSION}"
    )
    if(HYPRSWHKD_ENABLE_SANITIZERS)
        target_compile_options(hyprswhkd_cli PRIVATE
            ${HYPRSWHKD_WARNINGS}
            -Werror
            -fsanitize=address,undefined
            -fno-omit-frame-pointer
            -fno-sanitize-recover=all
        )
        target_link_options(hyprswhkd_cli PRIVATE -fsanitize=address,undefined)
        target_link_libraries(hyprswhkd_cli PRIVATE ${HYPRSWHKD_TEST_CORE_TARGET})
    else()
        target_compile_options(hyprswhkd_cli PRIVATE ${HYPRSWHKD_WARNINGS} -Werror)
        target_link_libraries(hyprswhkd_cli PRIVATE hyprswhkd_core)
    endif()
    install(TARGETS hyprswhkd_cli RUNTIME DESTINATION bin)
endif()

if(BUILD_TESTING)
    function(hyprswhkd_add_unit_test target_name test_name source_file)
        add_executable(${target_name} ${source_file})
        target_link_libraries(${target_name} PRIVATE ${HYPRSWHKD_TEST_CORE_TARGET})
        target_compile_options(${target_name} PRIVATE ${HYPRSWHKD_WARNINGS} -Werror -UNDEBUG)
        if(HYPRSWHKD_ENABLE_SANITIZERS)
            target_compile_options(${target_name} PRIVATE
                -fsanitize=address,undefined
                -fno-omit-frame-pointer
                -fno-sanitize-recover=all
            )
            target_link_options(${target_name} PRIVATE -fsanitize=address,undefined)
        endif()
        add_test(NAME ${test_name} COMMAND ${target_name})
    endfunction()

    hyprswhkd_add_unit_test(parser_expander_tests parser_expander_tests tests/ParserAndExpanderTests.cpp)
    hyprswhkd_add_unit_test(engine_state_tests engine_state_tests tests/EngineStateMachineTests.cpp)
    hyprswhkd_add_unit_test(xkb_button_tests xkb_button_tests tests/XkbAndButtonTests.cpp)
    hyprswhkd_add_unit_test(runner_protocol_tests runner_protocol_tests tests/RunnerAndProtocolTests.cpp)

    if(HYPRSWHKD_BUILD_PROXY)
        hyprswhkd_add_unit_test(proxy_cli_tests proxy_cli_tests tests/ProxyCliTests.cpp)
        target_compile_definitions(proxy_cli_tests PRIVATE
            HYPRSWHKD_CLI_BIN="$<TARGET_FILE:hyprswhkd_cli>"
        )
    endif()
endif()
