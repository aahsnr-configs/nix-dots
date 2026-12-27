{
  config,
  lib,
  inputs,
  pkgs,
  ...
}: let
  system = pkgs.stdenv.hostPlatform.system;
  inherit (import ./vars.nix {inherit lib;}) inline lua; # bind mainMod (used by scrolloverview)
  pluginSettings = {
    hy3 = {
      tabs = {
        height = 22;
        padding = 6;
        render_text = false;
        from_top = false;
        radius = 6;
        border_width = 2;
        text_font = config.stylix.fonts.sansSerif.name;
        text_height = 8;
        text_padding = 3;
      };
      autotile = {
        enable = true;
        trigger_width = 600;
        trigger_height = 200;
        workspaces = "all";
      };
      group_inset = 10;
      node_collapse_policy = 2;
      tab_first_window = false;
    };
    # scrolloverview = {
    #   gesture_distance = 300;
    #   scale = 0.5;
    #   workspace_gap = 100;
    #   layout = "vertical";
    #   wallpaper = 2;
    #   blur = true;
    #   shadow = {
    #     enabled = true;
    #     range = 50;
    #   };
    # };
  };
  applyPluginSettings = name: settings: ''
    if hl.plugin.${name} ~= nil then
      hl.config(${lua {plugin.${name} = settings;}})
    end
  '';
  hy3Pkg = inputs.hy3.packages.${system}.hy3.overrideAttrs (old: {
    # Hyprland 0.57 git (67d56b3) moved several headers and converted global manager
    # pointers into singleton getter functions. Keep patches idempotent so weekly
    # flake updates stay clean once upstream outfoxxed/hy3 catches up.
    postPatch =
      (old.postPatch or "")
      + ''
        if [ -f src/globals.hpp ]; then
          sed -i '/#include <hyprlang\.hpp>/d' src/globals.hpp
        fi
        for f in src/*.cpp src/*.hpp; do
          [ -f "$f" ] || continue
          sed -i \
            -e 's|#include <hyprland/src/state/WorkspaceState\.hpp>|#include <hyprland/src/state/workspace/State.hpp>|g' \
            -e 's|#include <hyprland/src/managers/fullscreen/FullscreenController\.hpp>|#include <hyprland/src/fullscreen/FullscreenController.hpp>|g' \
            -e 's|#include <hyprland/src/managers/input/InputManager\.hpp>|#include <hyprland/src/input/InputManager.hpp>|g' \
            -e 's|#include <hyprland/src/managers/SeatManager\.hpp>|#include <hyprland/src/seat/SeatManager.hpp>|g' \
            -e 's|State::workspaceState()->|State::Workspace::state()->|g' \
            -e 's|Log::logger->|Log::logger()->|g' \
            -e 's|g_pInputManager->|Input::mgr()->|g' \
            -e 's|g_pSeatManager->|Seat::mgr()->|g' \
            -e 's|Seat::mgr()->m_state\.|Seat::mgr()->state().|g' \
            -e 's|g_pPluginSystem->|Plugins::system()->|g' \
            -e 's|g_pHyprRenderer->damageWindow(|Monitor::Damage::window(|g' \
            -e 's|g_pHyprRenderer->damageMonitor(|Monitor::Damage::monitor(|g' \
            -e 's|g_pHyprRenderer->damageBox(|Monitor::Damage::box(|g' \
            -e 's|g_pHyprRenderer->damageRegion(|Monitor::Damage::region(|g' \
            -e 's|g_pHyprRenderer->damageSurface(|Monitor::Damage::surface(|g' \
            -e 's|Render::renderer()->damageWindow(|Monitor::Damage::window(|g' \
            -e 's|g_pHyprRenderer->|Render::renderer()->|g' \
            -e 's|Render::GL::g_pHyprOpenGL->|Render::GL::gl()->|g' \
            -e 's|using Render::GL::g_pHyprOpenGL;||g' \
            -e 's|g_pHyprOpenGL->|Render::GL::gl()->|g' \
            "$f"
        done
        for f in src/*.cpp; do
          [ -f "$f" ] || continue
          if grep -q 'Monitor::Damage::' "$f" && ! grep -q 'output/Damage.hpp' "$f"; then
            sed -i '1i #include <hyprland/src/output/Damage.hpp>' "$f"
          fi
        done
        if [ -f src/Hy3Node.cpp ] && ! grep -q 'input/InputManager.hpp' src/Hy3Node.cpp; then
          sed -i '1i #include <hyprland/src/input/InputManager.hpp>' src/Hy3Node.cpp
        fi
        if [ -f src/main.cpp ] && ! grep -q 'render/Renderer.hpp' src/main.cpp; then
          sed -i '1i #include <hyprland/src/render/Renderer.hpp>' src/main.cpp
        fi
      '';
  });
  # scrolloverviewPkg = inputs.hyprland-scroll-overview.packages.${system}.scrolloverview.overrideAttrs (old: {
  #   # Hyprland 0.57 removed hyprlang and changed rounding() to Math::SCornerRadii (upstream PR #103).
  #   # Conditionally applied so weekly flake updates stay clean once PR #103 merges.
  #   postPatch =
  #     (old.postPatch or "")
  #     + ''
  #       if grep -q 'Hyprlang::' Config.hpp 2>/dev/null; then
  #         patch -p1 < ${./patches/scrolloverview-hyprland-0.57.patch}
  #       fi
  #     '';
  # });
in {
  wayland.windowManager.hyprland = {
    plugins = [
      hy3Pkg
      # scrolloverviewPkg
    ];
    settings = {
      # Home Manager loads the plugins before evaluating Lua locals.
      _plugin_settings._var = inline "(function() ${lib.concatStrings (lib.mapAttrsToList applyPluginSettings pluginSettings)} end)()";
      # bind = [
      #   (bind "${mainMod} + Tab" (inline ''function() if hl.plugin.scrolloverview ~= nil then hl.plugin.scrolloverview.overview("toggle all") end end''))
      # ];
    };
  };
}
