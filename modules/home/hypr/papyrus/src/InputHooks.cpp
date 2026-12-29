#include "PapyrusLayout.hpp"
#include "LeftscrollLayout.hpp"

#include <algorithm>
#include <array>
#include <chrono>
#include <cmath>
#include <xkbcommon/xkbcommon-keysyms.h>

namespace __attribute__((visibility("hidden"))) Papyrus {

    namespace {
        constexpr uint32_t kBtnLeft       = 272; // BTN_LEFT
        constexpr uint32_t kBtnRight      = 273; // BTN_RIGHT
        constexpr uint32_t kBtnMiddle     = 274; // BTN_MIDDLE
        constexpr int64_t  kDoubleClickMs = 320;
        constexpr size_t   kLayerTop      = 2;
        constexpr size_t   kLayerOverlay  = 3;

        PHLMONITOR monitorAtPoint(const Vector2D& pos) {
            for (const auto& m : State::monitorState()->monitors()) {
                if (!m || !m->m_enabled)
                    continue;
                const CBox b{m->m_position, m->m_size};
                if (b.containsPoint(pos))
                    return m;
            }
            return Desktop::focusState()->monitor();
        }

        bool hitsTopOrOverlayLayer(const PHLMONITOR& mon, const Vector2D& globalPos) {
            if (!mon)
                return false;
            const std::array<size_t, 2> layers = {kLayerOverlay, kLayerTop};
            for (size_t idx : layers) {
                Vector2D local;
                PHLLS    found = nullptr;
                auto     surf  = Desktop::viewState()->hitTest().layerSurfaceAt(globalPos, &mon->m_layerSurfaceLayers[idx], &local, &found);
                if (surf && found && found->mapped() && !found->isHiddenByFullscreen(mon))
                    return true;
            }
            return false;
        }

        bool hitsFloatingWindow(const PHLWORKSPACE& ws, const PHLMONITOR& mon, const Vector2D& worldGlobalPos) {
            if (!ws)
                return false;
            for (const auto& w : Desktop::windowState()->windows()) {
                if (!w || !w->mapped() || w->isHidden() || !w->isFloating())
                    continue;
                if (w->presentation().onSpecialWorkspace())
                    continue;
                const bool pinnedOnMon = (w->m_state & Desktop::View::WINDOW_STATE_PINNED) && mon && (w->m_monitor.lock() == mon);
                if (!pinnedOnMon && w->presentation().workspace() != ws)
                    continue;
                const CBox b{w->position(Desktop::View::IGeometric::GEOMETRIC_CURRENT), w->size(Desktop::View::IGeometric::GEOMETRIC_CURRENT)};
                if (b.containsPoint(worldGlobalPos))
                    return true;
            }
            return false;
        }

        PHLWINDOW hitTestWorkspaceWindow(const PHLWORKSPACE& ws, const Vector2D& worldGlobalPos) {
            if (!ws)
                return nullptr;

            const auto& allWins = Desktop::windowState()->windows();
            const auto  activeW = Desktop::focusState()->window();

            auto contains = [&](const PHLWINDOW& w) {
                if (!w || !w->mapped() || w->isHidden())
                    return false;
                if (w->presentation().onSpecialWorkspace() || w->presentation().workspace() != ws)
                    return false;
                const CBox b{w->position(Desktop::View::IGeometric::GEOMETRIC_CURRENT), w->size(Desktop::View::IGeometric::GEOMETRIC_CURRENT)};
                return b.containsPoint(worldGlobalPos);
            };

            for (auto it = allWins.rbegin(); it != allWins.rend(); ++it) {
                if ((*it)->isFloating() && contains(*it))
                    return *it;
            }
            if (activeW && !activeW->isFloating() && contains(activeW))
                return activeW;

            for (auto it = allWins.rbegin(); it != allWins.rend(); ++it) {
                if (!(*it)->isFloating() && contains(*it))
                    return *it;
            }
            return nullptr;
        }

        bool isSuperHeld() {
            return sc<bool>(Input::mgr()->getModsFromAllKBs() & Input::HL_MODIFIER_META);
        }

        uint32_t steadyNowMs() {
            return sc<uint32_t>(std::chrono::duration_cast<std::chrono::milliseconds>(std::chrono::steady_clock::now().time_since_epoch()).count());
        }

        void deliverSurfaceMotion(const PHLWINDOW& w, const Vector2D& worldGlobalPos, uint32_t timeMs) {
            if (!w)
                return;
            const float            cs     = getContentScale(w);
            const Vector2D         winPos = w->position(Desktop::View::IGeometric::GEOMETRIC_CURRENT);
            SP<CWLSurfaceResource> surf   = nullptr;
            Vector2D               local;

            if (!w->backend().isX11()) {
                const Vector2D queryPos = (std::abs(cs - 1.0f) <= 0.001f) ? worldGlobalPos : (winPos + (worldGlobalPos - winPos) / sc<double>(cs));
                surf                    = Desktop::viewState()->hitTest().windowSurfaceAt(queryPos, w, local);
            }
            if (!surf) {
                surf = w->resource();
                if (!surf)
                    return;
                local = (worldGlobalPos - winPos) / sc<double>(cs);
                if (w->backend().isX11())
                    local = w->backend().surfaceLocalToBuffer(local);
            }

            Seat::mgr()->setPointerFocus(surf, local);
            Seat::mgr()->sendPointerMotion(timeMs, local);
            Seat::mgr()->sendPointerFrame();
        }

        void deliverPointerAxis(const Input::SPointerAxisEvent& e) {
            static auto PSCROLLFACTOR         = CConfigValue<Config::FLOAT>("input:scroll_factor");
            static auto PTOUCHPADSCROLLFACTOR = CConfigValue<Config::FLOAT>("input:touchpad:scroll_factor");

            const bool  isTouchpad = (e.source == WL_POINTER_AXIS_SOURCE_FINGER);
            const float factor     = isTouchpad ? (PTOUCHPADSCROLLFACTOR.good() ? *PTOUCHPADSCROLLFACTOR : 1.0f)
                                                : (PSCROLLFACTOR.good() ? *PSCROLLFACTOR : 1.0f);

            const double  delta    = e.delta * sc<double>(factor);
            const int32_t value120 = sc<int32_t>(std::round(sc<double>(factor) * sc<double>(e.deltaDiscrete)));
            int32_t       discrete = 0;
            if (value120 != 0)
                discrete = sc<int32_t>(std::copysign(std::max(1.0, std::round(std::abs(sc<double>(value120)) / 120.0)), sc<double>(value120)));

            auto relDir = e.relativeDirection;
            if (factor < 0.0f)
                relDir = (relDir == WL_POINTER_AXIS_RELATIVE_DIRECTION_IDENTICAL) ? WL_POINTER_AXIS_RELATIVE_DIRECTION_INVERTED
                                                                                  : WL_POINTER_AXIS_RELATIVE_DIRECTION_IDENTICAL;

            Seat::mgr()->sendPointerAxis(e.timeMs, e.axis, delta, discrete, value120, e.source, relDir);
            Seat::mgr()->sendPointerFrame();
        }

        void scheduleCursorFrame(const PHLMONITOR& mon) {
            if (mon)
                mon->scheduleFrame(Aquamarine::IOutput::AQ_SCHEDULE_CURSOR_MOVE);
        }

        void onMouseMoveEvent(Vector2D mousePos, Event::SCallbackInfo& info) {
            if (SessionLock::mgr()->isSessionLocked()) {
                resetPanState();
                return;
            }

            // Super + Middle Mouse Drag: smooth 2D canvas panning (1:1 dawsers/scroll).
            if (g_state.pan.active) {
                const auto panWs = g_state.pan.ws.lock();
                const auto curMon = monitorAtPoint(mousePos);
                if (!panWs || !curMon || curMon->m_activeWorkspace != panWs || curMon->m_activeSpecialWorkspace) {
                    resetPanState();
                    return;
                }
                const Vector2D delta = mousePos - g_state.pan.lastPos;
                g_state.pan.lastPos  = mousePos;
                if (auto* algo = findAlgoForWorkspace(panWs))
                    algo->panBy(delta.x, delta.y);
                else if (auto* ls = findLeftscrollForWorkspace(panWs))
                    ls->panBy(delta.x);
                scheduleCursorFrame(curMon);
                info.cancelled = true;
                return;
            }

            // Never interfere with Hyprland's active interactive drag/resize controller.
            if (Layout::mgr()->dragController()->target())
                return;

            const auto mon = monitorAtPoint(mousePos);
            if (!mon || hitsTopOrOverlayLayer(mon, mousePos))
                return;

            // Multi-workspace overview grid hover.
            if (g_state.grid.active && g_state.grid.monitorId == mon->m_id) {
                const Vector2D localPos = mousePos - mon->m_position;
                int            newHover = -1;
                for (size_t i = 0; i < g_state.grid.tiles.size(); ++i) {
                    if (g_state.grid.tiles[i].cardBox.containsPoint(localPos)) {
                        newHover = sc<int>(i);
                        break;
                    }
                }
                if (newHover != g_state.grid.hoveredTile) {
                    g_state.grid.hoveredTile = newHover;
                    Monitor::Damage::monitor(mon);
                }
                scheduleCursorFrame(mon);
                info.cancelled = true;
                return;
            }

            if (mon->m_activeSpecialWorkspace)
                return;

            const auto ws = mon->m_activeWorkspace;
            if (!ws || ws->type() == Workspace::eWorkspaceType::SPECIAL)
                return;

            // Single-workspace overview / scaled hover.
            if (auto it = g_state.workspaces.find(wsPtr(ws)); it != g_state.workspaces.end() && it->second.curScale < 0.999f) {
                const auto&    st       = it->second;
                const Vector2D localMon = mousePos - mon->m_position;
                const Vector2D worldPos = mon->m_position + (localMon - st.curTranslate) / sc<double>(st.curScale);

                if (auto w = hitTestWorkspaceWindow(ws, worldPos)) {
                    deliverSurfaceMotion(w, worldPos, steadyNowMs());

                    static auto PFOLLOWMOUSE = CConfigValue<Config::INTEGER>("input:follow_mouse");
                    if (PFOLLOWMOUSE.good() && *PFOLLOWMOUSE == 1 && Desktop::focusState()->window() != w) {
                        Desktop::focusState()->fullWindowFocus(w, Desktop::FOCUS_REASON_FFM);
                        Monitor::Damage::monitor(mon);
                    }
                }
                scheduleCursorFrame(mon);
                info.cancelled = true;
                return;
            }

            // Normal 1.0x view: scale_content pointer mapping.
            if (!g_state.windowScales.empty()) {
                if (auto w = hitTestWorkspaceWindow(ws, mousePos); w && std::abs(getContentScale(w) - 1.0f) > 0.001f) {
                    deliverSurfaceMotion(w, mousePos, steadyNowMs());
                    scheduleCursorFrame(mon);
                    info.cancelled = true;
                }
            }
        }

        void onMouseButtonEvent(Input::SPointerButtonEvent e, Event::SCallbackInfo& info) {
            if (SessionLock::mgr()->isSessionLocked()) {
                resetPanState();
                g_state.swallowedButtons.clear();
                g_state.forwardedButtonOwners.clear();
                return;
            }

            const Vector2D mousePos = Input::mgr()->getMouseCoordsInternal();
            const bool     pressed  = (e.state == WL_POINTER_BUTTON_STATE_PRESSED);

            // End Super + Middle Mouse pan drag cleanly on button release.
            if (g_state.pan.active && e.button == kBtnMiddle && !pressed) {
                const auto panWs = g_state.pan.ws.lock();
                resetPanState();
                g_state.swallowedButtons.erase(e.button);
                if (auto* algo = findAlgoForWorkspace(panWs))
                    algo->finishPanSnap();
                else if (auto* ls = findLeftscrollForWorkspace(panWs))
                    ls->finishPanSnap();
                info.cancelled = true;
                return;
            }

            // Always balance button releases symmetrically with intercepted presses so clients never see stuck buttons.
            if (!pressed) {
                if (g_state.swallowedButtons.erase(e.button) > 0) {
                    info.cancelled = true;
                    return;
                }
                if (auto it = g_state.forwardedButtonOwners.find(e.button); it != g_state.forwardedButtonOwners.end()) {
                    const auto owner = it->second.lock();
                    g_state.forwardedButtonOwners.erase(it);
                    if (owner && owner->mapped()) {
                        Seat::mgr()->sendPointerButton(e.timeMs, e.button, e.state);
                        Seat::mgr()->sendPointerFrame();
                    }
                    info.cancelled = true;
                    return;
                }
                // Release belongs to a normal client press (never started in Papyrus): let Hyprland deliver it!
                return;
            }

            // Never swallow presses belonging to Hyprland's active interactive drag/resize.
            if (Layout::mgr()->dragController()->target())
                return;

            // Begin Super + Middle Mouse pan drag on a scrolling `papyrus` workspace (outside overview/grid/fullscreen/layers).
            if (isSuperHeld() && e.button == kBtnMiddle) {
                const auto mon = monitorAtPoint(mousePos);
                const auto ws  = mon ? mon->m_activeWorkspace : nullptr;
                if (mon && ws && !isMonitorInSpecialView(mon) && !mon->m_activeSpecialWorkspace && !hitsTopOrOverlayLayer(mon, mousePos) &&
                    !Fullscreen::controller()->getPresentedFullscreenWindow(ws)) {
                    auto* const algo = findAlgoForWorkspace(ws);
                    auto* const ls   = findLeftscrollForWorkspace(ws);
                    if ((algo && !algo->model().isTreeMode()) || ls != nullptr) {
                        g_state.pan.active    = true;
                        g_state.pan.monitorId = mon->m_id;
                        g_state.pan.ws        = ws;
                        g_state.pan.lastPos   = mousePos;
                        g_state.swallowedButtons.insert(e.button);
                        info.cancelled = true;
                        return;
                    }
                }
            }

            if (isSuperHeld())
                return;

            const auto mon = monitorAtPoint(mousePos);
            if (!mon || hitsTopOrOverlayLayer(mon, mousePos))
                return;

            // Multi-workspace overview grid click.
            if (g_state.grid.active && g_state.grid.monitorId == mon->m_id) {
                if (e.button == kBtnRight) {
                    cancelJump(false);
                    cmdOverviewWorkspaces("off");
                } else if (e.button == kBtnLeft) {
                    const Vector2D localPos = mousePos - mon->m_position;
                    for (const auto& tile : g_state.grid.tiles) {
                        if (!tile.cardBox.containsPoint(localPos))
                            continue;
                        auto      targetWs   = tile.workspace.lock();
                        PHLWINDOW clickedWin = nullptr;
                        for (auto wit = tile.windows.rbegin(); wit != tile.windows.rend(); ++wit) {
                            if (wit->screenLogicalBox.containsPoint(localPos)) {
                                clickedWin = wit->window.lock();
                                break;
                            }
                        }
                        cancelJump(false);
                        g_state.grid.active = false;
                        g_state.grid.tiles.clear();
                        releaseGridFramebuffers();
                        scheduleCleanupFrames(mon, 3);
                        if (targetWs) {
                            const auto targetMon = targetWs->m_monitor.lock() ? targetWs->m_monitor.lock() : mon;
                            if (targetMon && targetMon != mon)
                                Desktop::focusState()->rawMonitorFocus(targetMon);
                            if (targetMon && targetMon->m_activeWorkspace != targetWs)
                                targetMon->changeWorkspace(targetWs);
                        }
                        if (clickedWin)
                            Desktop::focusState()->fullWindowFocus(clickedWin, Desktop::FOCUS_REASON_CLICK_DOWN);
                        syncWorkspaceLayout(targetWs);
                        Monitor::Damage::monitor(mon);
                        if (targetWs) {
                            if (auto targetMon = targetWs->m_monitor.lock(); targetMon && targetMon != mon)
                                Monitor::Damage::monitor(targetMon);
                        }
                        break;
                    }
                }
                g_state.swallowedButtons.insert(e.button);
                info.cancelled = true;
                return;
            }

            if (mon->m_activeSpecialWorkspace)
                return;

            const auto ws = mon->m_activeWorkspace;
            if (!ws || ws->type() == Workspace::eWorkspaceType::SPECIAL)
                return;

            // Single-workspace overview / scaled click.
            if (auto it = g_state.workspaces.find(wsPtr(ws)); it != g_state.workspaces.end() && it->second.curScale < 0.999f) {
                const auto&    st       = it->second;
                const Vector2D localMon = mousePos - mon->m_position;
                const Vector2D worldPos = mon->m_position + (localMon - st.curTranslate) / sc<double>(st.curScale);

                if (!hitsFloatingWindow(ws, mon, worldPos)) {
                    if (auto tabHit = hitTestWorkspaceTabBar(ws, worldPos)) {
                        if (auto* algo = findAlgoForWorkspace(ws)) {
                            if (e.button == kBtnLeft) {
                                if (auto sid = algo->model().focusTab("", sc<int>(tabHit->tabIndex + 1), false, tabHit->groupNodeId)) {
                                    algo->recalculate();
                                    algo->focusWindowById(*sid, false);
                                    Monitor::Damage::monitor(mon);
                                }
                            } else if (e.button == kBtnMiddle) {
                                algo->killSubtreeByWindowId(tabHit->windowId);
                            }
                        }
                        g_state.swallowedButtons.insert(e.button);
                        info.cancelled = true;
                        return;
                    }
                }

                if (auto w = hitTestWorkspaceWindow(ws, worldPos)) {
                    deliverSurfaceMotion(w, worldPos, e.timeMs);

                    if (Desktop::focusState()->window() != w)
                        Desktop::focusState()->fullWindowFocus(w, Desktop::FOCUS_REASON_CLICK_DOWN);

                    const bool exitOnClick = g_state.cfg.exitOnClick && g_state.cfg.exitOnClick->value();
                    bool       doubleClick = false;
                    if (e.button == kBtnLeft) {
                        const auto now     = std::chrono::steady_clock::now();
                        const auto elapsed = std::chrono::duration_cast<std::chrono::milliseconds>(now - g_state.clickTracker.lastClickTime).count();
                        if (g_state.clickTracker.lastWindow.lock() == w && elapsed > 0 && elapsed <= kDoubleClickMs)
                            doubleClick = true;
                        g_state.clickTracker.lastWindow    = w;
                        g_state.clickTracker.lastClickTime = now;
                    }

                    if ((exitOnClick && e.button == kBtnLeft) || doubleClick) {
                        cancelJump(false);
                        cmdOverview("off");
                        g_state.swallowedButtons.insert(e.button);
                        info.cancelled = true;
                        return;
                    }

                    Seat::mgr()->sendPointerButton(e.timeMs, e.button, e.state);
                    Seat::mgr()->sendPointerFrame();
                    g_state.forwardedButtonOwners[e.button] = w;
                    Monitor::Damage::monitor(mon);
                } else {
                    if (e.button == kBtnRight) {
                        cancelJump(false);
                        cmdOverview("off");
                    }
                    g_state.swallowedButtons.insert(e.button);
                }
                info.cancelled = true;
                return;
            }

            // Normal 1.0x view: tab bar click / middle-click close (only when not occluded by a floating/pinned window).
            if (!hitsFloatingWindow(ws, mon, mousePos)) {
                if (auto tabHit = hitTestWorkspaceTabBar(ws, mousePos)) {
                    if (auto* algo = findAlgoForWorkspace(ws)) {
                        if (e.button == kBtnLeft) {
                            if (auto sid = algo->model().focusTab("", sc<int>(tabHit->tabIndex + 1), false, tabHit->groupNodeId)) {
                                algo->recalculate();
                                algo->focusWindowById(*sid, false);
                                Monitor::Damage::monitor(mon);
                            }
                        } else if (e.button == kBtnMiddle) {
                            algo->killSubtreeByWindowId(tabHit->windowId);
                        }
                    }
                    g_state.swallowedButtons.insert(e.button);
                    info.cancelled = true;
                    return;
                }
            }

            // Normal 1.0x view: content-scaled window click mapping.
            if (!g_state.windowScales.empty()) {
                if (auto w = hitTestWorkspaceWindow(ws, mousePos); w && std::abs(getContentScale(w) - 1.0f) > 0.001f) {
                    deliverSurfaceMotion(w, mousePos, e.timeMs);
                    if (Desktop::focusState()->window() != w)
                        Desktop::focusState()->fullWindowFocus(w, Desktop::FOCUS_REASON_CLICK_DOWN);
                    Seat::mgr()->sendPointerButton(e.timeMs, e.button, e.state);
                    Seat::mgr()->sendPointerFrame();
                    g_state.forwardedButtonOwners[e.button] = w;
                    info.cancelled                          = true;
                }
            }
        }

        void handleTabBarScroll(const PHLMONITOR& mon, const PHLWORKSPACE& ws, uint64_t groupNodeId, const Input::SPointerAxisEvent& e) {
            constexpr double kTouchpadDetent = 15.0;
            const double     signedDelta = (e.relativeDirection == WL_POINTER_AXIS_RELATIVE_DIRECTION_INVERTED) ? -e.delta : e.delta;

            std::string dir;
            if (e.source == WL_POINTER_AXIS_SOURCE_FINGER || e.source == WL_POINTER_AXIS_SOURCE_CONTINUOUS) {
                if (g_state.tabScrollGroupId != groupNodeId || std::abs(signedDelta) < 0.001) {
                    g_state.tabScrollGroupId = groupNodeId;
                    g_state.tabScrollAccum   = 0.0;
                }
                g_state.tabScrollAccum += signedDelta;
                if (g_state.tabScrollAccum <= -kTouchpadDetent) {
                    dir = "l";
                    g_state.tabScrollAccum += kTouchpadDetent;
                } else if (g_state.tabScrollAccum >= kTouchpadDetent) {
                    dir = "r";
                    g_state.tabScrollAccum -= kTouchpadDetent;
                }
            } else {
                g_state.tabScrollAccum   = 0.0;
                g_state.tabScrollGroupId = groupNodeId;
                if (std::abs(signedDelta) > 0.01)
                    dir = (signedDelta < 0.0) ? "l" : "r";
            }

            if (!dir.empty()) {
                if (auto* algo = findAlgoForWorkspace(ws)) {
                    if (auto sid = algo->model().focusTab(dir, std::nullopt, true, groupNodeId)) {
                        algo->recalculate();
                        algo->focusWindowById(*sid, false);
                        Monitor::Damage::monitor(mon);
                    }
                }
            }
        }

        void onMouseAxisEvent(Input::SPointerAxisEvent e, Event::SCallbackInfo& info) {
            if (SessionLock::mgr()->isSessionLocked())
                return;
            if (isSuperHeld() || Layout::mgr()->dragController()->target())
                return;

            const Vector2D mousePos = Input::mgr()->getMouseCoordsInternal();
            const auto     mon      = monitorAtPoint(mousePos);
            if (!mon || hitsTopOrOverlayLayer(mon, mousePos))
                return;

            if (g_state.grid.active && g_state.grid.monitorId == mon->m_id) {
                info.cancelled = true;
                return;
            }

            if (mon->m_activeSpecialWorkspace)
                return;

            const auto ws = mon->m_activeWorkspace;
            if (!ws || ws->type() == Workspace::eWorkspaceType::SPECIAL)
                return;

            if (auto it = g_state.workspaces.find(wsPtr(ws)); it != g_state.workspaces.end() && it->second.curScale < 0.999f) {
                const auto&    st       = it->second;
                const Vector2D localMon = mousePos - mon->m_position;
                const Vector2D worldPos = mon->m_position + (localMon - st.curTranslate) / sc<double>(st.curScale);

                if (!hitsFloatingWindow(ws, mon, worldPos)) {
                    if (auto tabHit = hitTestWorkspaceTabBar(ws, worldPos)) {
                        handleTabBarScroll(mon, ws, tabHit->groupNodeId, e);
                        info.cancelled = true;
                        return;
                    }
                }

                if (auto w = hitTestWorkspaceWindow(ws, worldPos)) {
                    deliverSurfaceMotion(w, worldPos, e.timeMs);
                    deliverPointerAxis(e);
                }
                info.cancelled = true;
                return;
            }

            // Normal 1.0x view: scroll wheel over tab bar cycles tabs (only when not occluded by a floating/pinned window).
            if (!hitsFloatingWindow(ws, mon, mousePos)) {
                if (auto tabHit = hitTestWorkspaceTabBar(ws, mousePos)) {
                    handleTabBarScroll(mon, ws, tabHit->groupNodeId, e);
                    info.cancelled = true;
                    return;
                }
            }

            // Normal 1.0x view: scale_content pointer axis mapping.
            if (!g_state.windowScales.empty()) {
                if (auto w = hitTestWorkspaceWindow(ws, mousePos); w && std::abs(getContentScale(w) - 1.0f) > 0.001f) {
                    deliverSurfaceMotion(w, mousePos, e.timeMs);
                    deliverPointerAxis(e);
                    info.cancelled = true;
                }
            }
        }

        void onKeyboardKeyEvent(Input::SKeyEvent e, Event::SCallbackInfo& info) {
            if (SessionLock::mgr()->isSessionLocked()) {
                if (g_state.jump.active)
                    cancelJump(false);
                g_state.jump.swallowedKeys.clear();
                return;
            }

            if (!g_state.jump.active) {
                if (e.state == WL_KEYBOARD_KEY_STATE_RELEASED && g_state.jump.swallowedKeys.erase(e.keycode) > 0) {
                    info.cancelled = true;
                    return;
                }
                if (g_state.grid.active && e.state == WL_KEYBOARD_KEY_STATE_PRESSED) {
                    const auto kb = Seat::mgr()->m_keyboard.lock();
                    if (!kb)
                        return;
                    xkb_state* xkbSt = kb->m_xkbSymState ? kb->m_xkbSymState : kb->m_xkbState;
                    if (!xkbSt)
                        return;
                    const xkb_keysym_t sym = xkb_state_key_get_one_sym(xkbSt, e.keycode + 8);
                    if (sym == XKB_KEY_Escape) {
                        g_state.jump.swallowedKeys.insert(e.keycode);
                        info.cancelled = true;
                        cmdOverviewWorkspaces("off");
                        return;
                    }
                    if (sym == XKB_KEY_Return || sym == XKB_KEY_KP_Enter) {
                        g_state.jump.swallowedKeys.insert(e.keycode);
                        info.cancelled = true;
                        PHLWORKSPACE targetWs = nullptr;
                        if (g_state.grid.hoveredTile >= 0 && sc<size_t>(g_state.grid.hoveredTile) < g_state.grid.tiles.size())
                            targetWs = g_state.grid.tiles[sc<size_t>(g_state.grid.hoveredTile)].workspace.lock();
                        const auto gridMonId = g_state.grid.monitorId;
                        cmdOverviewWorkspaces("off");
                        if (targetWs) {
                            PHLMONITOR gridMon = nullptr;
                            for (const auto& m : State::monitorState()->monitors()) {
                                if (m && m->m_id == gridMonId) {
                                    gridMon = m;
                                    break;
                                }
                            }
                            const auto targetMon = targetWs->m_monitor.lock() ? targetWs->m_monitor.lock() : gridMon;
                            if (targetMon && gridMon && targetMon != gridMon)
                                Desktop::focusState()->rawMonitorFocus(targetMon);
                            if (targetMon && targetMon->m_activeWorkspace != targetWs)
                                targetMon->changeWorkspace(targetWs);
                            syncWorkspaceLayout(targetWs);
                            if (targetMon)
                                Monitor::Damage::monitor(targetMon);
                        }
                        return;
                    }
                }
                return;
            }

            if (e.state == WL_KEYBOARD_KEY_STATE_RELEASED) {
                if (g_state.jump.swallowedKeys.erase(e.keycode) > 0)
                    info.cancelled = true;
                return;
            }

            const auto kb = Seat::mgr()->m_keyboard.lock();
            if (!kb)
                return;

            xkb_state* xkbSt = kb->m_xkbSymState ? kb->m_xkbSymState : kb->m_xkbState;
            if (!xkbSt)
                return;

            xkb_keysym_t sym = xkb_state_key_get_one_sym(xkbSt, e.keycode + 8);
            if (sym == XKB_KEY_Shift_L || sym == XKB_KEY_Shift_R || sym == XKB_KEY_Control_L || sym == XKB_KEY_Control_R || sym == XKB_KEY_Alt_L || sym == XKB_KEY_Alt_R ||
                sym == XKB_KEY_Super_L || sym == XKB_KEY_Super_R || sym == XKB_KEY_ISO_Level3_Shift || sym == XKB_KEY_Caps_Lock || sym == XKB_KEY_Meta_L || sym == XKB_KEY_Meta_R)
                return;

            // Fall back to static/Latin keymap on non-Latin keyboard layouts so ASCII jump labels always work.
            const bool isAsciiOrCtrl = (sym == XKB_KEY_Escape || sym == XKB_KEY_BackSpace || (sym >= XKB_KEY_a && sym <= XKB_KEY_z) || (sym >= XKB_KEY_A && sym <= XKB_KEY_Z));
            if (!isAsciiOrCtrl && kb->m_xkbStaticState)
                sym = xkb_state_key_get_one_sym(kb->m_xkbStaticState, e.keycode + 8);

            g_state.jump.swallowedKeys.insert(e.keycode);
            info.cancelled = true;

            if (sym == XKB_KEY_Escape) {
                cancelJump(true);
                return;
            }

            if (sym == XKB_KEY_BackSpace) {
                if (!g_state.jump.typedPrefix.empty()) {
                    g_state.jump.typedPrefix.pop_back();
                    damageMonitorById(g_state.jump.monitorId);
                } else {
                    cancelJump(true);
                }
                return;
            }

            char ch = 0;
            if (sym >= XKB_KEY_a && sym <= XKB_KEY_z)
                ch = sc<char>('a' + (sym - XKB_KEY_a));
            else if (sym >= XKB_KEY_A && sym <= XKB_KEY_Z)
                ch = sc<char>('a' + (sym - XKB_KEY_A));
            else
                return;

            g_state.jump.typedPrefix.push_back(ch);

            bool hasPrefixMatch = false;
            for (const auto& t : g_state.jump.targets) {
                if (t.label == g_state.jump.typedPrefix) {
                    const auto targetWs  = t.workspace.lock();
                    const auto targetWin = t.window.lock();
                    const auto monId     = g_state.jump.monitorId;

                    cancelJump(false);
                    if (g_state.grid.active) {
                        g_state.grid.active = false;
                        g_state.grid.tiles.clear();
                        releaseGridFramebuffers();
                    }

                    PHLMONITOR mon = nullptr;
                    for (const auto& m : State::monitorState()->monitors()) {
                        if (m && m->m_id == monId) {
                            mon = m;
                            break;
                        }
                    }
                    if (targetWs) {
                        const auto targetMon = targetWs->m_monitor.lock() ? targetWs->m_monitor.lock() : mon;
                        if (auto it = g_state.workspaces.find(wsPtr(targetWs)); it != g_state.workspaces.end()) {
                            it->second.overview    = false;
                            it->second.manualScale = 1.0f;
                            if (targetMon)
                                startWorkspaceTransformAnim(targetWs, targetMon, it->second, true);
                        }
                        if (targetMon && targetMon != mon)
                            Desktop::focusState()->rawMonitorFocus(targetMon);
                        if (targetMon && targetMon->m_activeWorkspace != targetWs)
                            targetMon->changeWorkspace(targetWs);
                    }
                    if (targetWin) {
                        if (targetWin->isHidden())
                            targetWin->setHidden(false);
                        Desktop::focusState()->fullWindowFocus(targetWin, Desktop::FOCUS_REASON_KEYBIND);
                    }

                    syncWorkspaceLayout(targetWs);
                    damageMonitorById(monId);
                    if (targetWs) {
                        if (auto targetMon = targetWs->m_monitor.lock(); targetMon && targetMon->m_id != monId)
                            Monitor::Damage::monitor(targetMon);
                    }
                    return;
                }
                if (t.label.starts_with(g_state.jump.typedPrefix))
                    hasPrefixMatch = true;
            }

            if (!hasPrefixMatch) {
                cancelJump(true);
                return;
            }
            damageMonitorById(g_state.jump.monitorId);
        }
    } // namespace

    std::optional<STabHitResult> hitTestWorkspaceTabBar(const PHLWORKSPACE& ws, const Vector2D& worldGlobalPos) {
        if (!ws)
            return std::nullopt;
        if (Fullscreen::controller()->getPresentedFullscreenWindow(ws))
            return std::nullopt;
        auto* algo = findAlgoForWorkspace(ws);
        if (!algo)
            return std::nullopt;
        // Reverse-iterate painter's order so pinnedStart/pinnedEnd tab bars win over scrolled unpinned bars.
        const auto& bars = algo->tabBars();
        for (auto it = bars.rbegin(); it != bars.rend(); ++it) {
            const auto& bar = *it;
            if (!bar.barRect.contains(worldGlobalPos.x, worldGlobalPos.y))
                continue;
            for (size_t i = 0; i < bar.segments.size(); ++i) {
                if (bar.segments[i].rect.contains(worldGlobalPos.x, worldGlobalPos.y))
                    return STabHitResult{bar.groupNodeId, i, bar.segments[i].windowId};
            }
        }
        return std::nullopt;
    }

    uint64_t hoveredTabGroupForMonitor(const PHLMONITOR& mon) {
        if (!mon || !mon->m_activeWorkspace || mon->m_activeSpecialWorkspace)
            return 0;
        const auto     ws       = mon->m_activeWorkspace;
        const Vector2D mousePos = Input::mgr()->getMouseCoordsInternal();
        Vector2D       worldPos = mousePos;
        if (auto it = g_state.workspaces.find(wsPtr(ws)); it != g_state.workspaces.end() && it->second.curScale < 0.999f) {
            const Vector2D localMon = mousePos - mon->m_position;
            worldPos                = mon->m_position + (localMon - it->second.curTranslate) / sc<double>(it->second.curScale);
        }
        if (hitsFloatingWindow(ws, mon, worldPos))
            return 0;
        if (auto hit = hitTestWorkspaceTabBar(ws, worldPos))
            return hit->groupNodeId;
        return 0;
    }

    void installInputHooks() {
        g_state.onMouseMove   = Event::bus()->m_events.input.mouse.move.listen(onMouseMoveEvent);
        g_state.onMouseButton = Event::bus()->m_events.input.mouse.button.listen(onMouseButtonEvent);
        g_state.onMouseAxis   = Event::bus()->m_events.input.mouse.axis.listen(onMouseAxisEvent);
        g_state.onKeyboardKey = Event::bus()->m_events.input.keyboard.key.listen(onKeyboardKeyEvent);
    }

    void removeInputHooks() {
        g_state.onMouseMove.reset();
        g_state.onMouseButton.reset();
        g_state.onMouseAxis.reset();
        g_state.onKeyboardKey.reset();
        g_state.jump.swallowedKeys.clear();
        g_state.swallowedButtons.clear();
        g_state.forwardedButtonOwners.clear();
        g_state.tabScrollAccum   = 0.0;
        g_state.tabScrollGroupId = 0;
        resetPanState();
    }

} // namespace Papyrus
