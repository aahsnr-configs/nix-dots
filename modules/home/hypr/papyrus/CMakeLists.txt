cmake_minimum_required(VERSION 3.25)
project(papyrus VERSION 0.5.0 LANGUAGES CXX)

if(NOT CMAKE_BUILD_TYPE AND NOT CMAKE_CONFIGURATION_TYPES)
    set(CMAKE_BUILD_TYPE "RelWithDebInfo" CACHE STRING "Build type" FORCE)
endif()

set(CMAKE_CXX_STANDARD 23)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_CXX_EXTENSIONS OFF)
set(CMAKE_CXX_VISIBILITY_PRESET hidden)
set(CMAKE_VISIBILITY_INLINES_HIDDEN ON)

include(CTest)

option(PAPYRUS_BUILD_PLUGIN "Build Hyprland plugin DSO" ON)
option(PAPYRUS_ENABLE_SANITIZERS "Enable ASan+UBSan on tests" OFF)

set(PAPYRUS_WARNINGS
    -Wall
    -Wextra
    -Wshadow
    -Wnon-virtual-dtor
    -Woverloaded-virtual
    -Wnull-dereference
)

set(PAPYRUS_CORE_SOURCES
    src/CommonArgs.cpp
    src/PapyrusTree.cpp
    src/PapyrusModel.cpp
    src/LeftscrollModel.cpp
    src/WorkflowCore.cpp
)

add_library(papyrus_core STATIC ${PAPYRUS_CORE_SOURCES})
set_target_properties(papyrus_core PROPERTIES POSITION_INDEPENDENT_CODE ON)
target_include_directories(papyrus_core PUBLIC src)
target_compile_options(papyrus_core PRIVATE ${PAPYRUS_WARNINGS})

set(PAPYRUS_TEST_CORE_TARGET papyrus_core)
if(PAPYRUS_ENABLE_SANITIZERS)
    if(PAPYRUS_BUILD_PLUGIN)
        # Keep the Hyprland plugin DSO uninstrumented while instrumenting core logic for tests.
        add_library(papyrus_core_san STATIC ${PAPYRUS_CORE_SOURCES})
        set_target_properties(papyrus_core_san PROPERTIES POSITION_INDEPENDENT_CODE ON)
        target_include_directories(papyrus_core_san PUBLIC src)
        target_compile_options(papyrus_core_san PRIVATE
            ${PAPYRUS_WARNINGS}
            -Werror
            -fsanitize=address,undefined
            -fno-omit-frame-pointer
            -fno-sanitize-recover=all
        )
        target_link_options(papyrus_core_san PUBLIC -fsanitize=address,undefined)
        set(PAPYRUS_TEST_CORE_TARGET papyrus_core_san)
    else()
        target_compile_options(papyrus_core PRIVATE
            -Werror
            -fsanitize=address,undefined
            -fno-omit-frame-pointer
            -fno-sanitize-recover=all
        )
        target_link_options(papyrus_core PUBLIC -fsanitize=address,undefined)
    endif()
endif()

if(PAPYRUS_BUILD_PLUGIN)
    find_package(PkgConfig REQUIRED)
    pkg_check_modules(HYPRLAND REQUIRED IMPORTED_TARGET hyprland)
    pkg_check_modules(PIXMAN REQUIRED IMPORTED_TARGET pixman-1)
    pkg_check_modules(LIBDRM REQUIRED IMPORTED_TARGET libdrm)
    pkg_check_modules(XKBCOMMON REQUIRED IMPORTED_TARGET xkbcommon)
    pkg_check_modules(LUA REQUIRED IMPORTED_TARGET lua)

    add_library(papyrus SHARED
        src/main.cpp
        src/PapyrusLayout.cpp
        src/LeftscrollLayout.cpp
        src/WorkflowState.cpp
        src/RenderHooks.cpp
        src/InputHooks.cpp
    )

    # Hyprland v0.57.2 exposes core managers (`g_pInputManager`, `g_pSeatManager`,
    # `g_layoutManager`, `g_pSessionLockManager`, `g_pHyprRenderer`, `Log::logger`, ...)
    # as header-defined C++17 `inline` variables without visibility attributes.
    # Keep default visibility on the plugin DSO so those globals and their `_ZGV*`
    # init guards bind dynamically to Hyprland's live singletons instead of emitting
    # private null-initialized `LOCAL HIDDEN` BSS copies (all `Papyrus` internals stay
    # hidden via `namespace __attribute__((visibility("hidden"))) Papyrus`).
    set_target_properties(papyrus PROPERTIES
        CXX_VISIBILITY_PRESET default
        VISIBILITY_INLINES_HIDDEN OFF
    )

    target_compile_definitions(papyrus PRIVATE
        PAPYRUS_VERSION="${PROJECT_VERSION}"
        WLR_USE_UNSTABLE
    )

    target_compile_options(papyrus PRIVATE
        ${PAPYRUS_WARNINGS}
        -fno-gnu-unique
    )

    target_link_libraries(papyrus PRIVATE
        papyrus_core
        PkgConfig::HYPRLAND
        PkgConfig::PIXMAN
        PkgConfig::LIBDRM
        PkgConfig::XKBCOMMON
        PkgConfig::LUA
    )

    install(TARGETS papyrus LIBRARY DESTINATION lib)
endif()

if(BUILD_TESTING)
    function(papyrus_add_unit_test target_name test_name source_file)
        add_executable(${target_name} ${source_file})
        target_link_libraries(${target_name} PRIVATE ${PAPYRUS_TEST_CORE_TARGET})
        target_compile_options(${target_name} PRIVATE ${PAPYRUS_WARNINGS} -Werror)
        if(PAPYRUS_ENABLE_SANITIZERS)
            target_compile_options(${target_name} PRIVATE
                -fsanitize=address,undefined
                -fno-omit-frame-pointer
                -fno-sanitize-recover=all
            )
            target_link_options(${target_name} PRIVATE -fsanitize=address,undefined)
        endif()
        add_test(NAME ${test_name} COMMAND ${target_name})
    endfunction()

    papyrus_add_unit_test(papyrus_tests papyrus_model_tests tests/ModelTests.cpp)
    papyrus_add_unit_test(leftscroll_tests leftscroll_model_tests tests/LeftscrollModelTests.cpp)
    papyrus_add_unit_test(workflow_args_tests workflow_args_tests tests/WorkflowAndArgsTests.cpp)
endif()
