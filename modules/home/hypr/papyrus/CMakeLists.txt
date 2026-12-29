cmake_minimum_required(VERSION 3.25)
project(papyrus VERSION 0.4.1 LANGUAGES CXX)

set(CMAKE_CXX_STANDARD 23)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_CXX_EXTENSIONS OFF)

enable_testing()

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

target_compile_options(papyrus PRIVATE
    -Wall
    -Wextra
    -Wno-unused-parameter
    -fno-gnu-unique
    -DWLR_USE_UNSTABLE
)

target_link_libraries(papyrus PRIVATE
    PkgConfig::HYPRLAND
    PkgConfig::PIXMAN
    PkgConfig::LIBDRM
    PkgConfig::XKBCOMMON
    PkgConfig::LUA
)

add_executable(papyrus_tests
    tests/ModelTests.cpp
)

target_include_directories(papyrus_tests PRIVATE src)
target_compile_options(papyrus_tests PRIVATE -Wall -Wextra -Werror)

add_test(NAME papyrus_model_tests COMMAND papyrus_tests)

add_executable(leftscroll_tests
    tests/LeftscrollModelTests.cpp
)

target_include_directories(leftscroll_tests PRIVATE src)
target_compile_options(leftscroll_tests PRIVATE -Wall -Wextra -Werror)

add_test(NAME leftscroll_model_tests COMMAND leftscroll_tests)
