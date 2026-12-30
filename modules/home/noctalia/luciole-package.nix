# Shared slim-topbar Luciole package used by both Home Manager (`programs.luciole.package`)
# and NixOS XDG Desktop Portal (`xdg.portal.extraPortals`) so main windows and file-chooser
# dialogs share one exact store path with identical compact chrome proportions.
{
  inputs,
  pkgs,
}:
inputs.luciole.packages.${pkgs.stdenv.hostPlatform.system}.default.overrideAttrs (old: {
  postPatch =
    (old.postPatch or "")
    + ''
      # Align Luciole animation duration (185 ms) with Hyprland / Noctalia and tighten
      # control heights (32/38 px -> 22/24 px) so top-bar pills tightly hug 14.0 px text.
      substituteInPlace lib/ui/style.h \
        --replace-fail "inline constexpr int animNormal = 200;" "inline constexpr int animNormal = 185;" \
        --replace-fail "inline constexpr float controlHeightSm = 32.0F;" "inline constexpr float controlHeightSm = 22.0F;" \
        --replace-fail "inline constexpr float controlHeight = 38.0F;" "inline constexpr float controlHeight = 24.0F;"

      # Eliminate oversized 8 px top/bottom button padding that previously inflated toolbar
      # buttons and breadcrumbs to 32-33 px regardless of controlHeight.
      substituteInPlace lib/ui/controls/button.cpp \
        --replace-fail "  setPadding(Style::spaceSm);" "  setPadding(Style::spaceXs);" \
        --replace-fail "  setPadding(Style::spaceSm, Style::spaceMd);" "  setPadding(2.0F, Style::spaceSm);"

      # Tighten vertical padding inside the toolbar Grid/List/Column segmented view switch.
      substituteInPlace lib/ui/controls/segmented.cpp \
        --replace-fail "    button.setPadding(Style::spaceXs * m_scale, Style::spaceSm * m_scale);" "    button.setPadding(2.0F * m_scale, Style::spaceSm * m_scale);" \
        --replace-fail "  button.setPadding(Style::spaceXs * m_scale, Style::spaceMd * m_scale);" "  button.setPadding(2.0F * m_scale, Style::spaceMd * m_scale);"

      # Keep text cursor height clean inside 24 px location and search inputs.
      substituteInPlace lib/ui/controls/input.cpp \
        --replace-fail "  constexpr float kCursorPadV = 4.0F;" "  constexpr float kCursorPadV = 2.0F;"

      # Slim the tab strip (48 -> 26 px), navigation toolbar (48 -> 28 px), and chooser footer (54 -> 32 px).
      substituteInPlace src/app/workspace_layout.h \
        --replace-fail "constexpr float kTabStripHeight = Style::controlHeightSm + 2.0F * kWorkspaceInset;" "constexpr float kTabStripHeight = Style::controlHeightSm + 4.0F;" \
        --replace-fail "constexpr float kNavigationToolbarHeight = Style::controlHeightSm + 2.0F * kWorkspaceInset;" "constexpr float kNavigationToolbarHeight = Style::controlHeight + 4.0F;" \
        --replace-fail "constexpr float kChooserFooterHeight = Style::controlHeight + 2.0F * Style::spaceSm;" "constexpr float kChooserFooterHeight = Style::controlHeight + 2.0F * Style::spaceXs;"

      # Slim the list-view column header bar (Name/Size/Modified: 44 -> 26 px, viewport 32 -> 22 px).
      substituteInPlace src/app/page/details_header_controller.cpp \
        --replace-fail "           .paddingV = Style::radiusMd," "           .paddingV = 2.0F," \
        --replace-fail "           .height = Style::controlHeightSm + 2.0F * Style::radiusMd}," "           .height = Style::controlHeightSm + 4.0F}," \
        --replace-fail "               .height = 32.0F," "               .height = Style::controlHeightSm,"

      # Slim the split-pane header (32 -> 26 px) and CSD titlebar fallback (48 -> 28 px).
      substituteInPlace src/app/page/browser_page.cpp \
        --replace-fail "                   .height = 32.0F," "                   .height = Style::controlHeightSm + 4.0F," \
        --replace-fail "                       .controlHeight = 24.0F," "                       .controlHeight = Style::controlHeightSm," \
        --replace-fail "       .height = 48.0F}," "       .height = kNavigationToolbarHeight},"
    '';
})
