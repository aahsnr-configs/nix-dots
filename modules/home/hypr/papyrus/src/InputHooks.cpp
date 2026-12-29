#include "PapyrusLayout.hpp"
#include "LeftscrollLayout.hpp"

#include <hyprland/src/keybinds/Manager.hpp>
#include <hyprland/src/pointer/cursor/CursorShapeOverrideController.hpp>
#include <hyprland/src/protocols/core/DataDevice.hpp>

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
        constexpr uint32_t kEvdevKeyEsc   = 1;   // KEY_ESC
        constexpr int64_t  kDoubleClickMs = 320;
        constexpr size_t   kLayerTop      = 2;
        constexpr size_t   kLayerOverlay  = 3;

        struct SWheelEmulationState {
            bool     lastSign = false;
            bool     lastAxis = false;
            uint32_t lastTime = 0;
            int32_t  accum    = 0;
        };

        SWheelEmulationState g_wheelState;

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

        PHLMONITOR findMonitorById(MONITORID id) {
            if (id == MONITOR_INVALID)
                return nullptr;
            for (const auto& m : State::monitorState()->monitors()) {
                if (m && m->m_id == id)
                    return m;
            }
            return nullptr;
        }

        bool isDndActive() {
            return PROTO::data && PROTO::data->dndActive();
        }

        bool hasNativePointerGrabOrBlock() {
            if (isDndActive())
                return true;
            if (Input::mgr()->isConstrained())
                return true;
            if (Input::mgr()->getClickMode() != CLICKMODE_DEFAULT)
                return true;
            if (Seat::mgr()->m_seatGrab != nullptr)
                return true;
            if (Layout::mgr()->dragController()->target() != nullptr)
                return true;
            return false;
        }

        bool hitsTopOrOverlayLayer(const PHLMONITOR& mon, const Vector2D& globalPos) {
            if (!mon)
                return false;
            if (Input::mgr()->m_relay.popupFromCoords(globalPos) != nullptr)
                return true;
            if (Desktop::viewState()->hitTest().layerPopupSurfaceAt(globalPos, mon, nullptr, nullptr) != nullptr)
                return true;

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

        bool canFocusWindowFFM(const PHLWINDOW& w) {
            if (!w || !w->mapped() || w->isHidden())
                return false;
            if (w->shouldntFocus() || !w->acceptsInput())
                return false;
            if (w->m_ruleApplicator && w->m_ruleApplicator->noFocus().valueOrDefault())
                return false;
            return true;
        }

        void clearStaleAppCursor() {
            if (seatState().pointerFocus.lock())
                Seat::mgr()->setPointerFocus(nullptr, Vector2D{0.0, 0.0});
#if PAPYRUS_NEW_API
            if (Pointer::Cursor::overrideController())
                Pointer::Cursor::overrideController()->unsetOverride(Pointer::Cursor::CURSOR_OVERRIDE_WINDOW_EDGE);
            Input::mgr()->resetEmptyFocusCursor();
#else
            if (Pointer::Cursor::overrideController)
                Pointer::Cursor::overrideController->unsetOverride(Pointer::Cursor::CURSOR_OVERRIDE_WINDOW_EDGE);
#endif
        }

        bool hitsFloatingWindow(const PHLWORKSPACE& ws, const PHLMONITOR& mon, const Vector2D& worldGlobalPos, bool includePinned = true) {
            if (!ws)
                return false;
            const bool isSpecial = (ws->type() == Workspace::eWorkspaceType::SPECIAL);
            for (const auto& w : Desktop::windowState()->windows()) {
                if (!w || !w->mapped() || w->isHidden() || !w->isFloating())
                    continue;
                const bool isPinned    = sc<bool>(w->m_state & Desktop::View::WINDOW_STATE_PINNED);
                const bool pinnedOnMon = includePinned && !isSpecial && isPinned && mon && (w->m_monitor.lock() == mon);
                if (!pinnedOnMon) {
                    if (windowOnSpecialWorkspace(w) != isSpecial)
                        continue;
                    if (windowPresentationWorkspace(w) != ws)
                        continue;
                }
                const CBox b{w->position(Desktop::View::IGeometric::GEOMETRIC_CURRENT), w->size(Desktop::View::IGeometric::GEOMETRIC_CURRENT)};
                if (b.containsPoint(worldGlobalPos) || w->hasPopupAt(worldGlobalPos))
                    return true;
            }
            return false;
        }

        PHLWINDOW hitTestWorkspaceWindow(const PHLWORKSPACE& ws, const PHLMONITOR& mon, const Vector2D& worldGlobalPos, bool includePinned = true) {
            if (!ws)
                return nullptr;

            const auto& allWins   = Desktop::windowState()->windows();
            const auto  activeW   = Desktop::focusState()->window();
            const auto  fsWin     = presentedFullscreenWindow(ws);
            const bool  isSpecial = (ws->type() == Workspace::eWorkspaceType::SPECIAL);

            auto matchesGeometry = [&](const PHLWINDOW& w) -> bool {
                const CBox b{w->position(Desktop::View::IGeometric::GEOMETRIC_CURRENT), w->size(Desktop::View::IGeometric::GEOMETRIC_CURRENT)};
                return b.containsPoint(worldGlobalPos) || w->hasPopupAt(worldGlobalPos);
            };

            auto visibleInWorkspace = [&](const PHLWINDOW& w) -> bool {
                if (!w || !w->mapped() || w->isHidden())
                    return false;
                const bool isPinned = sc<bool>(w->m_state & Desktop::View::WINDOW_STATE_PINNED);
                if (isPinned) {
                    if (!includePinned || isSpecial || !mon || w->m_monitor.lock() != mon)
                        return false;
                    return !fsWin || windowShouldRenderOverFullscreen(w);
                }
                if (windowOnSpecialWorkspace(w) != isSpecial)
                    return false;
                if (windowPresentationWorkspace(w) != ws)
                    return false;
                if (fsWin && w != fsWin && !(w->isFloating() && windowShouldRenderOverFullscreen(w)))
                    return false;
                return true;
            };

            // 1. Pinned windows sit above floating windows.
            if (includePinned && !isSpecial) {
                for (auto it = allWins.rbegin(); it != allWins.rend(); ++it) {
                    const auto& w = *it;
                    if (w && (w->m_state & Desktop::View::WINDOW_STATE_PINNED) && visibleInWorkspace(w) && matchesGeometry(w))
                        return w;
                }
            }

            // 2. Floating windows (respecting fullscreen occlusion).
            for (auto it = allWins.rbegin(); it != allWins.rend(); ++it) {
                const auto& w = *it;
                if (w && w->isFloating() && !(w->m_state & Desktop::View::WINDOW_STATE_PINNED) && visibleInWorkspace(w) && matchesGeometry(w))
                    return w;
            }

            // 3. Presented fullscreen window (occludes all tiled windows behind it).
            if (fsWin) {
                if (visibleInWorkspace(fsWin) && matchesGeometry(fsWin))
                    return fsWin;
                return nullptr;
            }

            // 4. Focused tiled window first, then remaining tiled windows in reverse z-order.
            if (activeW && !activeW->isFloating() && visibleInWorkspace(activeW) && matchesGeometry(activeW))
                return activeW;

            for (auto it = allWins.rbegin(); it != allWins.rend(); ++it) {
                const auto& w = *it;
                if (w && !w->isFloating() && visibleInWorkspace(w) && matchesGeometry(w))
                    return w;
            }
            return nullptr;
        }

        bool isSuperHeld() {
            return sc<bool>(Input::mgr()->getModsFromAllKBs() & Input::HL_MODIFIER_META);
        }

        bool isSuperKeysym(xkb_keysym_t sym) {
            return sym == XKB_KEY_Super_L || sym == XKB_KEY_Super_R || sym == XKB_KEY_Meta_L || sym == XKB_KEY_Meta_R;
        }

        bool isWindowOnRegularWorkspace(const PHLWINDOW& w, const PHLWORKSPACE& ws) {
            if (!w || !ws || !w->mapped() || w->isHidden())
                return false;
            if (w->m_state & Desktop::View::WINDOW_STATE_PINNED)
                return false;
            if (windowOnSpecialWorkspace(w) || ws->type() == Workspace::eWorkspaceType::SPECIAL)
                return false;
            return windowPresentationWorkspace(w) == ws;
        }

        CBox windowGoalBoxGlobal(const PHLWINDOW& w) {
            const Vector2D goalSz = w->size(Desktop::View::IGeometric::GEOMETRIC_GOAL);
            if (goalSz.x > 1.0 && goalSz.y > 1.0)
                return {w->position(Desktop::View::IGeometric::GEOMETRIC_GOAL), goalSz};
            return {w->position(Desktop::View::IGeometric::GEOMETRIC_CURRENT), w->size(Desktop::View::IGeometric::GEOMETRIC_CURRENT)};
        }

        uint32_t steadyNowMs() {
            return sc<uint32_t>(std::chrono::duration_cast<std::chrono::milliseconds>(std::chrono::steady_clock::now().time_since_epoch()).count());
        }

        // Compute effective per-axis content scale aligned with hkSendWindowSize's clamp and actual reportedSize().
        Vector2D effectiveContentScale(const PHLWINDOW& w) {
            if (!w)
                return {1.0, 1.0};
            const float cs = getContentScale(w);
            if (std::abs(cs - 1.0f) <= 0.001f)
                return {1.0, 1.0};

            const Vector2D curSize = w->size(Desktop::View::IGeometric::GEOMETRIC_CURRENT);
            const Vector2D repSize = w->backend().reportedSize();
            if (curSize.x > 1.0 && curSize.y > 1.0 && repSize.x > 1.0 && repSize.y > 1.0) {
                const Vector2D ratio = {curSize.x / repSize.x, curSize.y / repSize.y};
                if (std::isfinite(ratio.x) && std::isfinite(ratio.y) && ratio.x > 0.05 && ratio.y > 0.05)
                    return ratio;
            }
            if (curSize.x > 1.0 && curSize.y > 1.0) {
                const Vector2D expectedClient = computeScaledClientSize(curSize, cs);
                return {curSize.x / expectedClient.x, curSize.y / expectedClient.y};
            }
            return {sc<double>(cs), sc<double>(cs)};
        }

        Vector2D mapScreenToWorldForWindow(const PHLWINDOW& w, const Vector2D& screenPos) {
            if (!w)
                return screenPos;
            const auto ws  = w->m_workspace ? w->m_workspace : windowPresentationWorkspace(w);
            const auto mon = w->m_monitor.lock() ? w->m_monitor.lock() : (ws ? ws->m_monitor.lock() : nullptr);
            if (ws && mon && ws->type() != Workspace::eWorkspaceType::SPECIAL) {
                if (auto it = g_state.workspaces.find(wsKey(ws)); it != g_state.workspaces.end() && it->second.curScale < 0.999f) {
                    const Vector2D localMon = screenPos - mon->m_position;
                    return mon->m_position + (localMon - it->second.curTranslate) / sc<double>(it->second.curScale);
                }
            }
            return screenPos;
        }

        Vector2D computeMainSurfaceLocal(const PHLWINDOW& w, const Vector2D& worldGlobalPos) {
            const Vector2D effScale = effectiveContentScale(w);
            const Vector2D winPos   = w->position(Desktop::View::IGeometric::GEOMETRIC_CURRENT);
            Vector2D       local    = {
                (worldGlobalPos.x - winPos.x) / effScale.x,
                (worldGlobalPos.y - winPos.y) / effScale.y,
            };
            // Account for Wayland CSD xdg_surface.set_window_geometry offset.
            if (!w->backend().isX11())
                local = local + w->backend().geometry().box.pos();
            else
                local = w->backend().surfaceLocalToBuffer(local);
            return local;
        }

        void deliverSurfaceMotion(const PHLWINDOW& w, const Vector2D& worldGlobalPos, uint32_t timeMs) {
            if (!w)
                return;
            const Vector2D         effScale = effectiveContentScale(w);
            const Vector2D         winPos   = w->position(Desktop::View::IGeometric::GEOMETRIC_CURRENT);
            SP<CWLSurfaceResource> surf     = nullptr;
            Vector2D               local;

            if (!w->backend().isX11()) {
                const bool     isScaled = (std::abs(effScale.x - 1.0) > 0.001 || std::abs(effScale.y - 1.0) > 0.001);
                const Vector2D queryPos = isScaled ? Vector2D{winPos.x + (worldGlobalPos.x - winPos.x) / effScale.x, winPos.y + (worldGlobalPos.y - winPos.y) / effScale.y}
                                                   : worldGlobalPos;
                surf                    = Desktop::viewState()->hitTest().windowSurfaceAt(queryPos, w, local);
            }
            if (!surf) {
                surf = w->resource();
                if (!surf)
                    return;
                local = computeMainSurfaceLocal(w, worldGlobalPos);
            }

            Seat::mgr()->setPointerFocus(surf, local);
            Seat::mgr()->sendPointerMotion(timeMs, local);
            Seat::mgr()->sendPointerFrame();
        }

        void deliverPointerAxis(const Input::SPointerAxisEvent& e, const PHLWINDOW& targetWin) {
            static auto PSCROLLFACTOR         = CConfigValue<Config::FLOAT>("input:scroll_factor");
            static auto PTOUCHPADSCROLLFACTOR = CConfigValue<Config::FLOAT>("input:touchpad:scroll_factor");
            static auto PEMULATEDISCRETE      = CConfigValue<Config::INTEGER>("input:emulate_discrete_scroll");

            const bool isTouchpad = (e.source == WL_POINTER_AXIS_SOURCE_FINGER);
            float      factor     = isTouchpad ? (PTOUCHPADSCROLLFACTOR.good() ? *PTOUCHPADSCROLLFACTOR : 1.0f)
                                               : (PSCROLLFACTOR.good() ? *PSCROLLFACTOR : 1.0f);

            if (const auto mouse = Seat::mgr()->m_mouse.lock(); mouse && mouse->m_scrollFactor.has_value())
                factor = *mouse->m_scrollFactor;

            if (targetWin) {
                if (isTouchpad && targetWin->isScrollTouchpadOverridden())
                    factor = targetWin->getScrollTouchpad();
                else if (!isTouchpad && targetWin->isScrollMouseOverridden())
                    factor = targetWin->getScrollMouse();
            }

            const double  delta    = e.delta * sc<double>(factor);
            const int32_t value120 = sc<int32_t>(std::round(sc<double>(factor) * sc<double>(e.deltaDiscrete)));
            int32_t       discrete = 0;

            if (e.source == WL_POINTER_AXIS_SOURCE_WHEEL && value120 != 0) {
                const int64_t emulate  = PEMULATEDISCRETE.good() ? *PEMULATEDISCRETE : 1;
                const bool    curSign  = (value120 < 0);
                const bool    curAxis  = (e.axis != WL_POINTER_AXIS_VERTICAL_SCROLL);
                const bool    timedOut = (e.timeMs < g_wheelState.lastTime) || ((e.timeMs - g_wheelState.lastTime) > 1000u);

                if (curSign != g_wheelState.lastSign || curAxis != g_wheelState.lastAxis || timedOut)
                    g_wheelState.accum = 0;

                g_wheelState.lastSign = curSign;
                g_wheelState.lastAxis = curAxis;
                g_wheelState.lastTime = e.timeMs;

                if (emulate <= 0) {
                    discrete = value120 / 120;
                } else {
                    g_wheelState.accum += value120;
                    discrete = g_wheelState.accum / 120;
                    g_wheelState.accum %= 120;
                }
            } else if (value120 != 0) {
                discrete = value120 / 120;
            }

            auto relDir = e.relativeDirection;
            if (factor < 0.0f) {
                relDir = (relDir == WL_POINTER_AXIS_RELATIVE_DIRECTION_IDENTICAL) ? WL_POINTER_AXIS_RELATIVE_DIRECTION_INVERTED
                                                                                  : WL_POINTER_AXIS_RELATIVE_DIRECTION_IDENTICAL;
            }

            Seat::mgr()->sendPointerAxis(e.timeMs, e.axis, delta, discrete, value120, e.source, relDir);
            Seat::mgr()->sendPointerFrame();
        }

        void scheduleCursorFrame(const PHLMONITOR& mon) {
            if (mon)
                mon->scheduleFrame(Aquamarine::IOutput::AQ_SCHEDULE_CURSOR_MOVE);
        }

        void finishActivePan() {
            const auto panWs = g_state.pan.ws.lock();
            if (auto* algo = findAlgoForWorkspace(panWs))
                algo->finishPanSnap();
            else if (auto* ls = findLeftscrollForWorkspace(panWs))
                ls->finishPanSnap();
            resetPanState();
        }

        // Lazy standalone US XKB fallback for physical-key ASCII labels on non-Latin single layouts.
        xkb_keysym_t lookupUsPhysicalKeysym(uint32_t keycode) {
            if (!g_state.usXkbState) {
                if (!g_state.usXkbContext)
                    g_state.usXkbContext = xkb_context_new(XKB_CONTEXT_NO_FLAGS);
                if (g_state.usXkbContext && !g_state.usXkbKeymap) {
                    xkb_rule_names rules{};
                    rules.layout        = "us";
                    g_state.usXkbKeymap = xkb_keymap_new_from_names(g_state.usXkbContext, &rules, XKB_KEYMAP_COMPILE_NO_FLAGS);
                }
                if (g_state.usXkbKeymap)
                    g_state.usXkbState = xkb_state_new(g_state.usXkbKeymap);
            }
            if (!g_state.usXkbState)
                return XKB_KEY_NoSymbol;
            return xkb_state_key_get_one_sym(g_state.usXkbState, keycode + 8);
        }

        SP<IKeyboard> resolveAnyActiveKeyboard() {
            if (auto kb = Seat::mgr()->m_keyboard.lock())
                return kb;
            for (const auto& kb : Input::mgr()->m_keyboards) {
                if (kb && (kb->m_xkbSymState || kb->m_xkbState))
                    return kb;
            }
            return nullptr;
        }

        xkb_keysym_t resolveKeysymForKeycode(uint32_t keycode, bool withAsciiFallback) {
            xkb_keysym_t sym = XKB_KEY_NoSymbol;
            const auto   kb  = resolveAnyActiveKeyboard();
            if (kb) {
                if (xkb_state* xkbSt = kb->m_xkbSymState ? kb->m_xkbSymState : kb->m_xkbState)
                    sym = xkb_state_key_get_one_sym(xkbSt, keycode + 8);
            }
            if (sym == XKB_KEY_NoSymbol && keycode == kEvdevKeyEsc)
                return XKB_KEY_Escape;

            if (!withAsciiFallback)
                return sym;

            auto isAsciiOrCtrl = [](xkb_keysym_t s) {
                return s == XKB_KEY_Escape || s == XKB_KEY_BackSpace || (s >= XKB_KEY_a && s <= XKB_KEY_z) || (s >= XKB_KEY_A && s <= XKB_KEY_Z);
            };
            if (isAsciiOrCtrl(sym))
                return sym;

            if (kb && kb->m_xkbStaticState) {
                const xkb_keysym_t staticSym = xkb_state_key_get_one_sym(kb->m_xkbStaticState, keycode + 8);
                if (isAsciiOrCtrl(staticSym))
                    return staticSym;
            }

            const xkb_keysym_t usSym = lookupUsPhysicalKeysym(keycode);
            if (isAsciiOrCtrl(usSym))
                return usSym;
            return sym;
        }

        bool isModifierKeysym(xkb_keysym_t sym) {
            switch (sym) {
                case XKB_KEY_Shift_L:
                case XKB_KEY_Shift_R:
                case XKB_KEY_Control_L:
                case XKB_KEY_Control_R:
                case XKB_KEY_Alt_L:
                case XKB_KEY_Alt_R:
                case XKB_KEY_Super_L:
                case XKB_KEY_Super_R:
                case XKB_KEY_Meta_L:
                case XKB_KEY_Meta_R:
                case XKB_KEY_Hyper_L:
                case XKB_KEY_Hyper_R:
                case XKB_KEY_Caps_Lock:
                case XKB_KEY_Num_Lock:
                case XKB_KEY_Scroll_Lock:
                case XKB_KEY_ISO_Level3_Shift:
                case XKB_KEY_ISO_Level5_Shift:
                case XKB_KEY_Mode_switch:
                case XKB_KEY_ISO_Next_Group:
                case XKB_KEY_ISO_Prev_Group: return true;
                default: return false;
            }
        }

        bool isXf86OrVtKeysym(xkb_keysym_t sym) {
            if (sym >= XKB_KEY_XF86Switch_VT_1 && sym <= XKB_KEY_XF86Switch_VT_12)
                return true;
            return sym >= 0x1008FF00u && sym <= 0x1008FFFFu;
        }

        bool isPointOnOffscreenVerticalGap(const PHLWORKSPACE& ws, const PHLMONITOR& mon, const Vector2D& mousePos) {
            if (!ws || !mon || ws->type() == Workspace::eWorkspaceType::SPECIAL || isWorkspaceZoomed(ws) || presentedFullscreenWindow(ws))
                return false;
            if (!mon->logicalBoxMinusReserved().containsPoint(mousePos))
                return false;
            if (hitsFloatingWindow(ws, mon, mousePos, /*includePinned=*/true))
                return false;
            auto* const algo = findAlgoForWorkspace(ws);
            if (!algo || algo->model().isTreeMode() || algo->model().transposed)
                return false;
            return algo->model().isPointInOffscreenVerticalGap(mousePos.x, mousePos.y, algo->workAreaRect());
        }

        void onMouseMoveEvent(Vector2D mousePos, Event::SCallbackInfo& info) {
            if (SessionLock::mgr()->isSessionLocked()) {
                releaseAllForwardedButtons();
                resetVerticalScrollState();
                if (g_state.pan.active)
                    finishActivePan();
                return;
            }

            // Suppress accidental FFM hover steals while vertical PDF scroll is actively animating (hold or tap glide).
            if (g_state.vscroll.active) {
                const auto vMon = findMonitorById(g_state.vscroll.monitorId);
                const auto vWs  = g_state.vscroll.ws.lock();
                if (!vMon || !vWs || vMon->m_activeWorkspace != vWs || vMon->m_activeSpecialWorkspace || isMonitorInSpecialView(vMon)) {
                    resetVerticalScrollState();
                } else if (const auto curMon = monitorAtPoint(mousePos); curMon && curMon->m_id == vMon->m_id) {
                    scheduleCursorFrame(curMon);
                    info.cancelled = true;
                    return;
                }
            }

            // Super + Middle Mouse Drag: smooth horizontal canvas panning in normal `papyrus` mode.
            if (g_state.pan.active) {
                const auto panWs  = g_state.pan.ws.lock();
                const auto curMon = monitorAtPoint(mousePos);
                if (!panWs || !curMon || curMon->m_id != g_state.pan.monitorId || curMon->m_activeWorkspace != panWs || curMon->m_activeSpecialWorkspace) {
                    finishActivePan();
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

            // Bail out cleanly to Hyprland during DnD, pointer constraints, kill mode, seat grabs, or active drag/resize.
            if (hasNativePointerGrabOrBlock())
                return;

            // Keep pointer focus locked to the forwarded button owner while dragging inside scaled/overviewed windows.
            if (!g_state.forwardedButtonOwners.empty()) {
                const auto& owner = g_state.forwardedButtonOwners.begin()->second;
                auto        w     = owner.window.lock();
                auto        surf  = owner.surface.lock();
                if (w && w->mapped()) {
                    const Vector2D worldPos = mapScreenToWorldForWindow(w, mousePos);
                    if (surf && surf != w->resource()) {
                        Vector2D local;
                        if (!w->backend().isX11()) {
                            const Vector2D effScale = effectiveContentScale(w);
                            const Vector2D winPos   = w->position(Desktop::View::IGeometric::GEOMETRIC_CURRENT);
                            const Vector2D queryPos = {winPos.x + (worldPos.x - winPos.x) / effScale.x, winPos.y + (worldPos.y - winPos.y) / effScale.y};
                            local                   = Desktop::viewState()->hitTest().surfaceLocalAt(queryPos, w, surf);
                        } else {
                            local = computeMainSurfaceLocal(w, worldPos);
                        }
                        if (seatState().pointerFocus.lock() != surf)
                            Seat::mgr()->setPointerFocus(surf, local);
                        Seat::mgr()->sendPointerMotion(steadyNowMs(), local);
                        Seat::mgr()->sendPointerFrame();
                    } else {
                        const auto targetSurf = surf ? surf : w->resource();
                        if (targetSurf) {
                            const Vector2D local = computeMainSurfaceLocal(w, worldPos);
                            if (seatState().pointerFocus.lock() != targetSurf)
                                Seat::mgr()->setPointerFocus(targetSurf, local);
                            Seat::mgr()->sendPointerMotion(steadyNowMs(), local);
                            Seat::mgr()->sendPointerFrame();
                        }
                    }
                    scheduleCursorFrame(monitorAtPoint(mousePos));
                    info.cancelled = true;
                    return;
                }
            }

            const auto mon = monitorAtPoint(mousePos);
            if (!mon || hitsTopOrOverlayLayer(mon, mousePos))
                return;

            // Multi-workspace overview grid hover.
            if (g_state.grid.active && g_state.grid.monitorId == mon->m_id) {
                if (Desktop::focusState()->monitor() != mon)
                    Desktop::focusState()->rawMonitorFocus(mon);
                clearStaleAppCursor();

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
                    markMonitorDirty(mon->m_id);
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
            if (auto it = g_state.workspaces.find(wsKey(ws)); it != g_state.workspaces.end() && it->second.curScale < 0.999f) {
                if (Desktop::focusState()->monitor() != mon)
                    Desktop::focusState()->rawMonitorFocus(mon);

                const auto& st = it->second;
                if (st.animExiting) {
                    // Avoid spurious pointer-enter events on unrelated windows sweeping past the cursor during Overview exit.
                    clearStaleAppCursor();
                } else {
                    const Vector2D localMon = mousePos - mon->m_position;
                    const Vector2D worldPos = mon->m_position + (localMon - st.curTranslate) / sc<double>(st.curScale);

                    if (auto w = hitTestWorkspaceWindow(ws, mon, worldPos, /*includePinned=*/false)) {
                        deliverSurfaceMotion(w, worldPos, steadyNowMs());

                        static auto PFOLLOWMOUSE = CConfigValue<Config::INTEGER>("input:follow_mouse");
                        // Guard Overview FFM with st.overview so exit-animation sweeps do not steal focus.
                        if (st.overview && PFOLLOWMOUSE.good() && *PFOLLOWMOUSE == 1 && Desktop::focusState()->window() != w && canFocusWindowFFM(w)) {
                            Desktop::focusState()->fullWindowFocus(w, Desktop::FOCUS_REASON_FFM);
                            markMonitorDirty(mon->m_id);
                            Monitor::Damage::monitor(mon);
                        }
                    } else {
                        clearStaleAppCursor();
                    }
                }
                scheduleCursorFrame(mon);
                info.cancelled = true;
                return;
            }

            // Normal 1.0x view: ignore top/bottom outer `gaps_out` strips above/below overflowing vertical stacks
            // so cursor movement never hits or focuses an off-screen vertical neighbor.
            if (isPointOnOffscreenVerticalGap(ws, mon, mousePos)) {
                scheduleCursorFrame(mon);
                info.cancelled = true;
                return;
            }

            // Normal 1.0x view: scale_content pointer mapping (only when cursor is over a content-scaled window).
            if (!g_state.windowScales.empty()) {
                if (auto w = hitTestWorkspaceWindow(ws, mon, mousePos, /*includePinned=*/true); w && std::abs(getContentScale(w) - 1.0f) > 0.001f) {
                    deliverSurfaceMotion(w, mousePos, steadyNowMs());
                    static auto PFOLLOWMOUSE = CConfigValue<Config::INTEGER>("input:follow_mouse");
                    if (PFOLLOWMOUSE.good() && *PFOLLOWMOUSE == 1 && Desktop::focusState()->window() != w && canFocusWindowFFM(w)) {
                        Desktop::focusState()->fullWindowFocus(w, Desktop::FOCUS_REASON_FFM);
                        Monitor::Damage::monitor(mon);
                    }
                    scheduleCursorFrame(mon);
                    info.cancelled = true;
                }
            }
        }

        void onMouseButtonEvent(Input::SPointerButtonEvent e, Event::SCallbackInfo& info) {
            if (SessionLock::mgr()->isSessionLocked()) {
                releaseAllForwardedButtons();
                if (g_state.pan.active)
                    finishActivePan();
                g_state.swallowedButtons.clear();
                return;
            }

            const Vector2D mousePos = Input::mgr()->getMouseCoordsInternal();
            const bool     pressed  = (e.state == WL_POINTER_BUTTON_STATE_PRESSED);

            // End Super + Middle Mouse pan drag cleanly on button release.
            if (g_state.pan.active && e.button == kBtnMiddle && !pressed) {
                g_state.swallowedButtons.erase(e.button);
                finishActivePan();
                info.cancelled = true;
                return;
            }

            // Always balance button releases symmetrically with intercepted presses so clients never see stuck buttons.
            if (!pressed) {
                // If Wayland DnD started during a forwarded press, let Hyprland's DataDevice complete the drop cleanly.
                if (isDndActive()) {
                    g_state.swallowedButtons.erase(e.button);
                    g_state.forwardedButtonOwners.erase(e.button);
                    return;
                }
                if (g_state.swallowedButtons.erase(e.button) > 0) {
                    info.cancelled = true;
                    return;
                }
                if (auto it = g_state.forwardedButtonOwners.find(e.button); it != g_state.forwardedButtonOwners.end()) {
                    const auto owner = it->second;
                    g_state.forwardedButtonOwners.erase(it);
                    auto surf = owner.surface.lock();
                    if (!surf) {
                        if (auto w = owner.window.lock(); w && w->mapped())
                            surf = w->resource();
                    }
                    if (surf) {
                        if (seatState().pointerFocus.lock() != surf) {
                            Vector2D local{0.0, 0.0};
                            if (auto w = owner.window.lock(); w && w->mapped())
                                local = computeMainSurfaceLocal(w, mapScreenToWorldForWindow(w, mousePos));
                            Seat::mgr()->setPointerFocus(surf, local);
                        }
                        Seat::mgr()->sendPointerButton(e.timeMs, e.button, WL_POINTER_BUTTON_STATE_RELEASED);
                        Seat::mgr()->sendPointerFrame();
                    }
                    if (g_state.forwardedButtonOwners.empty())
                        Input::mgr()->simulateMouseMovement();
                    info.cancelled = true;
                    return;
                }
                // Release belongs to a normal client press (never started in Papyrus): let Hyprland deliver it!
                return;
            }

            // Bail out early during DnD, pointer constraints, kill mode, seat grabs, or active drag/resize.
            if (hasNativePointerGrabOrBlock())
                return;

            // Begin Super + Middle Mouse pan drag on a scrolling `papyrus` or `leftscroll` workspace.
            if (isSuperHeld() && e.button == kBtnMiddle) {
                const auto mon = monitorAtPoint(mousePos);
                const auto ws  = mon ? mon->m_activeWorkspace : nullptr;
                if (mon && ws && !isMonitorInSpecialView(mon) && !mon->m_activeSpecialWorkspace && !hitsTopOrOverlayLayer(mon, mousePos) &&
                    !presentedFullscreenWindow(ws)) {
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
                if (Desktop::focusState()->monitor() != mon)
                    Desktop::focusState()->rawMonitorFocus(mon);

                if (e.button == kBtnRight) {
                    cancelJump(false);
                    cmdOverviewWorkspaces("off", mon);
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
                        cmdOverviewWorkspaces("off", mon);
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
                        markMonitorDirty(mon->m_id);
                        Monitor::Damage::monitor(mon);
                        if (targetWs) {
                            if (auto targetMon = targetWs->m_monitor.lock(); targetMon && targetMon != mon) {
                                markMonitorDirty(targetMon->m_id);
                                Monitor::Damage::monitor(targetMon);
                            }
                        }
                        break;
                    }
                }
                g_state.swallowedButtons.insert(e.button);
                info.cancelled = true;
                return;
            }

            const auto activeWs = mon->m_activeSpecialWorkspace ? mon->m_activeSpecialWorkspace : mon->m_activeWorkspace;
            if (!activeWs)
                return;

            // Single-workspace overview / scaled click (regular workspaces only).
            if (!mon->m_activeSpecialWorkspace && activeWs->type() != Workspace::eWorkspaceType::SPECIAL) {
                if (auto it = g_state.workspaces.find(wsKey(activeWs)); it != g_state.workspaces.end() && it->second.curScale < 0.999f) {
                    const auto&    st       = it->second;
                    const Vector2D localMon = mousePos - mon->m_position;
                    const Vector2D worldPos = mon->m_position + (localMon - st.curTranslate) / sc<double>(st.curScale);

                    if ((e.button == kBtnLeft || e.button == kBtnMiddle) && Input::mgr()->getModsFromAllKBs() == Input::HL_MODIFIER_NONE &&
                        !hitsFloatingWindow(activeWs, mon, worldPos, /*includePinned=*/false)) {
                        if (auto tabHit = hitTestWorkspaceTabBar(activeWs, worldPos)) {
                            if (auto* algo = findAlgoForWorkspace(activeWs)) {
                                if (e.button == kBtnLeft) {
                                    if (auto sid = algo->model().focusTab("", sc<int>(tabHit->tabIndex + 1), false, tabHit->groupNodeId)) {
                                        algo->recalculate();
                                        algo->focusWindowById(*sid, false);
                                        markMonitorDirty(mon->m_id);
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

                    if (auto w = hitTestWorkspaceWindow(activeWs, mon, worldPos, /*includePinned=*/false)) {
                        if (Keybinds::mgr()->onMouseEvent(e, Seat::mgr()->m_mouse.lock())) {
                            g_state.swallowedButtons.insert(e.button);
                            info.cancelled = true;
                            return;
                        }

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
                            if (auto* algo = findAlgoForWorkspace(activeWs); algo && !w->isFloating())
                                algo->model().clearActiveManualOffsetY();
                            cancelJump(false);
                            cmdOverview("off", mon);
                            g_state.swallowedButtons.insert(e.button);
                            info.cancelled = true;
                            return;
                        }

                        Seat::mgr()->sendPointerButton(e.timeMs, e.button, e.state);
                        Seat::mgr()->sendPointerFrame();
                        g_state.forwardedButtonOwners[e.button] = SForwardedButtonOwner{w, seatState().pointerFocus};
                        markMonitorDirty(mon->m_id);
                        Monitor::Damage::monitor(mon);
                    } else {
                        if (e.button == kBtnRight) {
                            cancelJump(false);
                            cmdOverview("off", mon);
                        }
                        g_state.swallowedButtons.insert(e.button);
                    }
                    info.cancelled = true;
                    return;
                }
            }

            // Normal 1.0x view: prevent clicks in the top/bottom outer `gaps_out` strip from focusing an off-screen vertical neighbor.
            if (!mon->m_activeSpecialWorkspace && isPointOnOffscreenVerticalGap(activeWs, mon, mousePos)) {
                (void)Keybinds::mgr()->onMouseEvent(e, Seat::mgr()->m_mouse.lock());
                g_state.swallowedButtons.insert(e.button);
                info.cancelled = true;
                return;
            }

            // Normal 1.0x view: tab bar click / middle-click close (unmodified LMB/MMB only, not occluded by floating/pinned).
            if ((e.button == kBtnLeft || e.button == kBtnMiddle) && Input::mgr()->getModsFromAllKBs() == Input::HL_MODIFIER_NONE &&
                !hitsFloatingWindow(activeWs, mon, mousePos, /*includePinned=*/true)) {
                if (auto tabHit = hitTestWorkspaceTabBar(activeWs, mousePos)) {
                    if (auto* algo = findAlgoForWorkspace(activeWs)) {
                        if (e.button == kBtnLeft) {
                            if (auto sid = algo->model().focusTab("", sc<int>(tabHit->tabIndex + 1), false, tabHit->groupNodeId, /*preserveVerticalScroll=*/true)) {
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

            // Normal 1.0x view: content-scaled window click mapping (never swallows normal 1.0x windows or side-button binds).
            if (!g_state.windowScales.empty()) {
                if (auto w = hitTestWorkspaceWindow(activeWs, mon, mousePos, /*includePinned=*/true); w && std::abs(getContentScale(w) - 1.0f) > 0.001f) {
                    if (Keybinds::mgr()->onMouseEvent(e, Seat::mgr()->m_mouse.lock())) {
                        g_state.swallowedButtons.insert(e.button);
                        info.cancelled = true;
                        return;
                    }
                    deliverSurfaceMotion(w, mousePos, e.timeMs);
                    if (Desktop::focusState()->window() != w)
                        Desktop::focusState()->fullWindowFocus(w, Desktop::FOCUS_REASON_CLICK_DOWN);
                    Seat::mgr()->sendPointerButton(e.timeMs, e.button, e.state);
                    Seat::mgr()->sendPointerFrame();
                    g_state.forwardedButtonOwners[e.button] = SForwardedButtonOwner{w, seatState().pointerFocus};
                    info.cancelled                          = true;
                }
            }
        }

        void handleTabBarScroll(const PHLMONITOR& mon, const PHLWORKSPACE& ws, uint64_t groupNodeId, const Input::SPointerAxisEvent& e) {
            constexpr double kTouchpadDetent = 15.0;
            constexpr double kWheelDetent120 = 120.0;
            const double     signedDelta     = (e.relativeDirection == WL_POINTER_AXIS_RELATIVE_DIRECTION_INVERTED) ? -e.delta : e.delta;

            std::string dir;
            if (e.source == WL_POINTER_AXIS_SOURCE_FINGER || e.source == WL_POINTER_AXIS_SOURCE_CONTINUOUS) {
                if (g_state.tabScrollGroupId != groupNodeId || std::abs(signedDelta) < 0.001 ||
                    (g_state.tabScrollAccum != 0.0 && ((signedDelta < 0.0) != (g_state.tabScrollAccum < 0.0)))) {
                    g_state.tabScrollGroupId = groupNodeId;
                    g_state.tabScrollAccum   = 0.0;
                }
                g_state.tabScrollAccum += signedDelta;
                if (g_state.tabScrollAccum <= -kTouchpadDetent) {
                    dir                    = "l";
                    g_state.tabScrollAccum = std::clamp(g_state.tabScrollAccum + kTouchpadDetent, -kTouchpadDetent * 0.5, 0.0);
                } else if (g_state.tabScrollAccum >= kTouchpadDetent) {
                    dir                    = "r";
                    g_state.tabScrollAccum = std::clamp(g_state.tabScrollAccum - kTouchpadDetent, 0.0, kTouchpadDetent * 0.5);
                }
            } else {
                const double signedV120 = (e.deltaDiscrete != 0)
                    ? ((e.relativeDirection == WL_POINTER_AXIS_RELATIVE_DIRECTION_INVERTED) ? -sc<double>(e.deltaDiscrete) : sc<double>(e.deltaDiscrete))
                    : ((std::abs(signedDelta) > 0.01) ? std::copysign(kWheelDetent120, signedDelta) : 0.0);

                if (g_state.tabScrollGroupId != groupNodeId || std::abs(signedV120) < 0.001 ||
                    (g_state.tabScrollAccum != 0.0 && ((signedV120 < 0.0) != (g_state.tabScrollAccum < 0.0)))) {
                    g_state.tabScrollGroupId = groupNodeId;
                    g_state.tabScrollAccum   = 0.0;
                }
                g_state.tabScrollAccum += signedV120;
                if (g_state.tabScrollAccum <= -kWheelDetent120) {
                    dir                    = "l";
                    g_state.tabScrollAccum = 0.0;
                } else if (g_state.tabScrollAccum >= kWheelDetent120) {
                    dir                    = "r";
                    g_state.tabScrollAccum = 0.0;
                }
            }

            if (!dir.empty()) {
                if (auto* algo = findAlgoForWorkspace(ws)) {
                    if (auto sid = algo->model().focusTab(dir, std::nullopt, true, groupNodeId, /*preserveVerticalScroll=*/!isWorkspaceZoomed(ws))) {
                        algo->recalculate();
                        algo->focusWindowById(*sid, false);
                        markMonitorDirty(mon->m_id);
                        Monitor::Damage::monitor(mon);
                    }
                }
            }
        }

        void onMouseAxisEvent(Input::SPointerAxisEvent e, Event::SCallbackInfo& info) {
            if (SessionLock::mgr()->isSessionLocked())
                return;
            if (isSuperHeld() || hasNativePointerGrabOrBlock())
                return;

            const Vector2D mousePos = Input::mgr()->getMouseCoordsInternal();
            const auto     mon      = monitorAtPoint(mousePos);
            if (!mon || hitsTopOrOverlayLayer(mon, mousePos))
                return;

            const auto checkKeybindsFirst = [&]() -> bool {
                if (Keybinds::mgr()->onAxisEvent(e, Seat::mgr()->m_mouse.lock())) {
                    info.cancelled = true;
                    return true;
                }
                return false;
            };

            if (g_state.grid.active && g_state.grid.monitorId == mon->m_id) {
                if (checkKeybindsFirst())
                    return;
                info.cancelled = true;
                return;
            }

            const auto activeWs = mon->m_activeSpecialWorkspace ? mon->m_activeSpecialWorkspace : mon->m_activeWorkspace;
            if (!activeWs)
                return;

            if (!mon->m_activeSpecialWorkspace && activeWs->type() != Workspace::eWorkspaceType::SPECIAL) {
                if (auto it = g_state.workspaces.find(wsKey(activeWs)); it != g_state.workspaces.end() && it->second.curScale < 0.999f) {
                    if (checkKeybindsFirst())
                        return;

                    const auto&    st       = it->second;
                    const Vector2D localMon = mousePos - mon->m_position;
                    const Vector2D worldPos = mon->m_position + (localMon - st.curTranslate) / sc<double>(st.curScale);

                    if (Input::mgr()->getModsFromAllKBs() == Input::HL_MODIFIER_NONE && !hitsFloatingWindow(activeWs, mon, worldPos, /*includePinned=*/false)) {
                        if (auto tabHit = hitTestWorkspaceTabBar(activeWs, worldPos)) {
                            handleTabBarScroll(mon, activeWs, tabHit->groupNodeId, e);
                            info.cancelled = true;
                            return;
                        }
                    }

                    if (auto w = hitTestWorkspaceWindow(activeWs, mon, worldPos, /*includePinned=*/false)) {
                        deliverSurfaceMotion(w, worldPos, e.timeMs);
                        deliverPointerAxis(e, w);
                    }
                    info.cancelled = true;
                    return;
                }
            }

            // Normal 1.0x view: scroll wheel over tab bar cycles tabs (only unmodified scroll, after checking wheel binds).
            if (Input::mgr()->getModsFromAllKBs() == Input::HL_MODIFIER_NONE && !hitsFloatingWindow(activeWs, mon, mousePos, /*includePinned=*/true)) {
                if (auto tabHit = hitTestWorkspaceTabBar(activeWs, mousePos)) {
                    if (checkKeybindsFirst())
                        return;
                    handleTabBarScroll(mon, activeWs, tabHit->groupNodeId, e);
                    info.cancelled = true;
                    return;
                }
            }

            // Normal 1.0x view: scale_content pointer axis mapping.
            if (!g_state.windowScales.empty()) {
                if (auto w = hitTestWorkspaceWindow(activeWs, mon, mousePos, /*includePinned=*/true); w && std::abs(getContentScale(w) - 1.0f) > 0.001f) {
                    if (checkKeybindsFirst())
                        return;
                    deliverSurfaceMotion(w, mousePos, e.timeMs);
                    deliverPointerAxis(e, w);
                    info.cancelled = true;
                }
            }
        }

        void onKeyboardKeyEvent(Input::SKeyEvent e, Event::SCallbackInfo& info) {
            if (SessionLock::mgr()->isSessionLocked()) {
                resetVerticalScrollState();
                if (g_state.jump.active)
                    cancelJump(false);
                g_state.jump.swallowedKeys.clear();
                return;
            }

            if (!g_state.jump.active) {
                if (e.state == WL_KEYBOARD_KEY_STATE_RELEASED) {
                    if (g_state.vscroll.held) {
                        bool releasedHold = false;
                        if (e.keycode == g_state.vscroll.heldKeycode) {
                            g_state.vscroll.held        = false;
                            g_state.vscroll.heldKeycode = 0;
                            releasedHold                = true;
                        } else if (isSuperKeysym(resolveKeysymForKeycode(e.keycode, /*withAsciiFallback=*/false))) {
                            // Never swallow Super release so XKB modifier state stays valid; simply end continuous hold.
                            g_state.vscroll.held = false;
                            releasedHold         = true;
                        }
                        if (releasedHold && std::abs(g_state.vscroll.remTargetPx) <= 0.5 && std::abs(g_state.vscroll.velocityPx) <= 12.0)
                            resetVerticalScrollState();
                    }
                    if (g_state.jump.swallowedKeys.erase(e.keycode) > 0) {
                        info.cancelled = true;
                        return;
                    }
                }
                if (g_state.grid.active && e.state == WL_KEYBOARD_KEY_STATE_PRESSED) {
                    const xkb_keysym_t sym = resolveKeysymForKeycode(e.keycode, /*withAsciiFallback=*/false);
                    if (sym == XKB_KEY_Escape || e.keycode == kEvdevKeyEsc) {
                        g_state.jump.swallowedKeys.insert(e.keycode);
                        info.cancelled = true;
                        const auto gridMon = findMonitorById(g_state.grid.monitorId);
                        cmdOverviewWorkspaces("off", gridMon);
                        return;
                    }
                    if (sym == XKB_KEY_Return || sym == XKB_KEY_KP_Enter) {
                        g_state.jump.swallowedKeys.insert(e.keycode);
                        info.cancelled = true;
                        PHLWORKSPACE targetWs = nullptr;
                        if (g_state.grid.hoveredTile >= 0 && sc<size_t>(g_state.grid.hoveredTile) < g_state.grid.tiles.size())
                            targetWs = g_state.grid.tiles[sc<size_t>(g_state.grid.hoveredTile)].workspace.lock();
                        const auto gridMon = findMonitorById(g_state.grid.monitorId);
                        cmdOverviewWorkspaces("off", gridMon);
                        if (targetWs) {
                            const auto targetMon = targetWs->m_monitor.lock() ? targetWs->m_monitor.lock() : gridMon;
                            if (targetMon && gridMon && targetMon != gridMon)
                                Desktop::focusState()->rawMonitorFocus(targetMon);
                            if (targetMon && targetMon->m_activeWorkspace != targetWs)
                                targetMon->changeWorkspace(targetWs);
                            syncWorkspaceLayout(targetWs);
                            if (targetMon) {
                                markMonitorDirty(targetMon->m_id);
                                Monitor::Damage::monitor(targetMon);
                            }
                        }
                        return;
                    }
                }
                if (!g_state.grid.active && g_state.activeSubmap.empty() && e.state == WL_KEYBOARD_KEY_STATE_PRESSED) {
                    const auto mon = Desktop::focusState()->monitor();
                    const auto ws  = mon ? mon->m_activeWorkspace : nullptr;
                    if (mon && ws && ws->type() != Workspace::eWorkspaceType::SPECIAL && !mon->m_activeSpecialWorkspace) {
                        const auto mods      = Input::mgr()->getModsFromAllKBs();
                        const bool hasAnyMod = sc<bool>(mods & (Input::HL_MODIFIER_SHIFT | Input::HL_MODIFIER_CTRL | Input::HL_MODIFIER_ALT | Input::HL_MODIFIER_META));

                        // Single-workspace Overview keyboard confirmation (Enter) & exit (Escape).
                        if (auto it = g_state.workspaces.find(wsKey(ws)); it != g_state.workspaces.end() && it->second.overview) {
                            if (!hasAnyMod) {
                                const xkb_keysym_t sym = resolveKeysymForKeycode(e.keycode, /*withAsciiFallback=*/false);
                                if (sym == XKB_KEY_Return || sym == XKB_KEY_KP_Enter) {
                                    g_state.jump.swallowedKeys.insert(e.keycode);
                                    info.cancelled = true;

                                    PHLWINDOW targetWin = Desktop::focusState()->window();
                                    if (!targetWin || !targetWin->mapped() || !isWindowOnRegularWorkspace(targetWin, ws)) {
                                        targetWin = nullptr;
                                        if (auto* algo = findAlgoForWorkspace(ws)) {
                                            if (const auto fid = algo->model().focusedWindowId())
                                                targetWin = findWindowByStableId(*fid);
                                        } else if (auto* ls = findLeftscrollForWorkspace(ws)) {
                                            if (const auto fid = ls->model().focusedWindowId())
                                                targetWin = findWindowByStableId(*fid);
                                        }
                                    }

                                    // Sync layout model & unhide target BEFORE cmdOverview("off") so frame 0 of the exit
                                    // animation scrolls the camera directly to targetWin's exact 1.0x goal box.
                                    if (targetWin && targetWin->mapped()) {
                                        setWindowManagedHidden(targetWin, false);
                                        if (!targetWin->isFloating()) {
                                            if (auto* algo = findAlgoForWorkspace(ws)) {
                                                algo->model().focusWindow(targetWin->metadata().stableID());
                                                algo->model().clearActiveManualOffsetY();
                                            } else if (auto* ls = findLeftscrollForWorkspace(ws)) {
                                                ls->model().focusWindow(targetWin->metadata().stableID());
                                            }
                                        }
                                    }

                                    cmdOverview("off", mon);

                                    if (targetWin && targetWin->mapped() && isWindowOnRegularWorkspace(targetWin, ws)) {
                                        Desktop::focusState()->fullWindowFocus(targetWin, Desktop::FOCUS_REASON_KEYBIND);
                                        const CBox workBox = mon->logicalBoxMinusReserved();
                                        const CBox goalBox = windowGoalBoxGlobal(targetWin);
                                        const CBox visBox  = goalBox.intersection(workBox);
                                        const CBox warpBox = (visBox.width > 4.0 && visBox.height > 4.0) ? visBox : workBox;
                                        warpCursorToPoint(warpBox.pos() + warpBox.size() * 0.5, false);
                                    }
                                    markMonitorDirty(mon->m_id);
                                    Monitor::Damage::monitor(mon);
                                    return;
                                }
                                if (sym == XKB_KEY_Escape || e.keycode == kEvdevKeyEsc) {
                                    g_state.jump.swallowedKeys.insert(e.keycode);
                                    info.cancelled = true;
                                    cmdOverview("off", mon);
                                    return;
                                }
                            }
                            return;
                        }

                        // Continuous vsync-locked PDF-style vertical scrolling on Super+Up / Super+Down (strictly vertical stacks in `papyrus` scrolling mode).
                        const bool superOnly = sc<bool>(mods & Input::HL_MODIFIER_META) &&
                            !sc<bool>(mods & (Input::HL_MODIFIER_SHIFT | Input::HL_MODIFIER_CTRL | Input::HL_MODIFIER_ALT));
                        if (superOnly && !isMonitorInSpecialView(mon) && !presentedFullscreenWindow(ws)) {
                            const xkb_keysym_t sym = resolveKeysymForKeycode(e.keycode, /*withAsciiFallback=*/false);
                            if (sym == XKB_KEY_Up || sym == XKB_KEY_Down) {
                                const auto activeW     = Desktop::focusState()->window();
                                const bool activeFloat = activeW && activeW->isFloating() && activeW->m_workspace == ws;
                                auto*      algo        = findAlgoForWorkspace(ws);
                                if (!activeFloat && algo && !algo->model().isTreeMode() && !algo->model().transposed) {
                                    if (activeW && !activeW->isFloating() && activeW->m_workspace == ws) {
                                        const uint64_t sid = activeW->metadata().stableID();
                                        if (algo->model().focusedWindowId() != sid)
                                            algo->model().focusWindow(sid);
                                    }
                                    const bool  down = (sym == XKB_KEY_Down);
                                    const SRect area = algo->workAreaRect();
                                    if (area.h > 1.0 && algo->model().hasScrollableVerticalStack(area.h) && !algo->model().hasInnerVerticalSplitStep(down, false)) {
                                        g_state.jump.swallowedKeys.insert(e.keycode);
                                        info.cancelled = true;

                                        const auto [curOff, maxOffY] = algo->model().activeVerticalScrollBounds(area.h);
                                        if ((down && curOff >= maxOffY - 1.0) || (!down && curOff <= 1.0)) {
                                            resetVerticalScrollState();
                                            algo->applyVerticalScrollDelta(down ? 1.0 : -1.0, /*allowWrap=*/true, /*instantWarp=*/false);
                                            return;
                                        }

                                        const int    dir      = down ? 1 : -1;
                                        const double stepFrac = g_state.cfg.verticalScrollStep
                                            ? std::clamp(sc<double>(g_state.cfg.verticalScrollStep->value()), 0.05, 1.0)
                                            : 0.25;
                                        const double stepPx   = std::max(24.0, area.h * stepFrac);
                                        auto&        vs       = g_state.vscroll;
                                        if (!vs.active || vs.ws.lock() != ws || vs.dir != dir) {
                                            vs.velocityPx  = 0.0;
                                            vs.remTargetPx = 0.0;
                                            vs.lastTick    = {};
                                        }
                                        vs.active      = true;
                                        vs.held        = true;
                                        vs.dir         = dir;
                                        vs.heldKeycode = e.keycode;
                                        vs.ws          = ws;
                                        vs.monitorId   = mon->m_id;
                                        vs.remTargetPx += sc<double>(dir) * stepPx;
                                        mon->scheduleFrame(Aquamarine::IOutput::AQ_SCHEDULE_CLIENT_UNKNOWN);
                                        return;
                                    }
                                }
                            }
                        }
                    }
                }
                return;
            }

            if (e.state == WL_KEYBOARD_KEY_STATE_RELEASED) {
                if (g_state.jump.swallowedKeys.erase(e.keycode) > 0)
                    info.cancelled = true;
                return;
            }

            const xkb_keysym_t rawSym = resolveKeysymForKeycode(e.keycode, /*withAsciiFallback=*/false);

            // Never swallow modifier keys (keeps XKB depressed/locked/LED state in sync).
            if (isModifierKeysym(rawSym))
                return;

            // Let VT switches, XF86* media/brightness/system keys, and Ctrl/Alt/Super chords pass straight through to Hyprland.
            const auto mods        = Input::mgr()->getModsFromAllKBs();
            const bool hasChordMod = sc<bool>(mods & (Input::HL_MODIFIER_CTRL | Input::HL_MODIFIER_ALT | Input::HL_MODIFIER_META));
            if (isXf86OrVtKeysym(rawSym))
                return;
            if (hasChordMod && rawSym != XKB_KEY_Escape && e.keycode != kEvdevKeyEsc)
                return;

            const xkb_keysym_t sym = resolveKeysymForKeycode(e.keycode, /*withAsciiFallback=*/true);
            if (isModifierKeysym(sym) || isXf86OrVtKeysym(sym))
                return;

            g_state.jump.swallowedKeys.insert(e.keycode);
            info.cancelled = true;

            if (sym == XKB_KEY_Escape || e.keycode == kEvdevKeyEsc) {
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
                    const auto     targetWs    = t.workspace.lock();
                    const auto     targetWin   = t.window.lock();
                    const uint64_t tabGroupId  = t.tabGroupNodeId;
                    const size_t   tabIdx      = t.tabIndex;
                    const auto     monId       = g_state.jump.monitorId;
                    const auto     jumpMon     = findMonitorById(monId);

                    cancelJump(false);
                    if (g_state.grid.active)
                        cmdOverviewWorkspaces("off", findMonitorById(g_state.grid.monitorId));

                    if (targetWs) {
                        const auto targetMon = targetWs->m_monitor.lock() ? targetWs->m_monitor.lock() : jumpMon;
                        if (targetWs->type() != Workspace::eWorkspaceType::SPECIAL) {
                            if (auto it = g_state.workspaces.find(wsKey(targetWs)); it != g_state.workspaces.end()) {
                                it->second.overview    = false;
                                it->second.manualScale = 1.0f;
                                if (targetMon)
                                    startWorkspaceTransformAnim(targetWs, targetMon, it->second, true);
                            }
                        }
                        if (targetMon && targetMon != jumpMon)
                            Desktop::focusState()->rawMonitorFocus(targetMon);
                        if (targetMon) {
                            if (targetWs->type() == Workspace::eWorkspaceType::SPECIAL) {
                                if (targetMon->m_activeSpecialWorkspace != targetWs)
                                    targetMon->setSpecialWorkspace(targetWs);
                            } else {
                                if (targetMon->m_activeSpecialWorkspace)
                                    targetMon->setSpecialWorkspace(nullptr);
                                if (targetMon->m_activeWorkspace != targetWs)
                                    targetMon->changeWorkspace(targetWs);
                            }
                        }

                        if (tabGroupId != 0) {
                            if (auto* algo = findAlgoForWorkspace(targetWs))
                                algo->model().focusTab("", sc<int>(tabIdx + 1), false, tabGroupId);
                        }
                    }

                    if (targetWin) {
                        if (auto* algo = findAlgoForWorkspace(targetWs); algo && !targetWin->isFloating())
                            algo->model().focusWindow(targetWin->metadata().stableID());
                        else if (auto* ls = findLeftscrollForWorkspace(targetWs); ls && !targetWin->isFloating())
                            ls->model().focusWindow(targetWin->metadata().stableID());
                        syncWorkspaceLayout(targetWs);
                        setWindowManagedHidden(targetWin, false);
                        Desktop::focusState()->fullWindowFocus(targetWin, Desktop::FOCUS_REASON_KEYBIND);
                    } else {
                        syncWorkspaceLayout(targetWs);
                    }

                    damageMonitorById(monId);
                    if (targetWs) {
                        if (auto targetMon = targetWs->m_monitor.lock(); targetMon && targetMon->m_id != monId) {
                            markMonitorDirty(targetMon->m_id);
                            Monitor::Damage::monitor(targetMon);
                        }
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

    void releaseAllForwardedButtons() {
        if (g_state.forwardedButtonOwners.empty())
            return;
        const auto     owners = std::move(g_state.forwardedButtonOwners);
        const uint32_t nowMs  = steadyNowMs();
        g_state.forwardedButtonOwners.clear();

        for (const auto& [btn, owner] : owners) {
            auto surf = owner.surface.lock();
            if (!surf) {
                if (auto w = owner.window.lock(); w && w->mapped())
                    surf = w->resource();
            }
            if (!surf)
                continue;
            if (seatState().pointerFocus.lock() != surf)
                Seat::mgr()->setPointerFocus(surf, Vector2D{0.0, 0.0});
            Seat::mgr()->sendPointerButton(nowMs, btn, WL_POINTER_BUTTON_STATE_RELEASED);
            Seat::mgr()->sendPointerFrame();
        }
        Input::mgr()->simulateMouseMovement();
    }

    std::optional<STabHitResult> hitTestWorkspaceTabBar(const PHLWORKSPACE& ws, const Vector2D& worldGlobalPos) {
        if (!ws)
            return std::nullopt;
        if (presentedFullscreenWindow(ws))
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
            for (const auto& seg : bar.segments) {
                if (seg.rect.contains(worldGlobalPos.x, worldGlobalPos.y))
                    return STabHitResult{bar.groupNodeId, seg.childIndex, seg.windowId};
            }
        }
        return std::nullopt;
    }

    uint64_t hoveredTabGroupForMonitor(const PHLMONITOR& mon) {
        if (!mon)
            return 0;
        const auto ws = mon->m_activeSpecialWorkspace ? mon->m_activeSpecialWorkspace : mon->m_activeWorkspace;
        if (!ws)
            return 0;
        const Vector2D mousePos = Input::mgr()->getMouseCoordsInternal();
        Vector2D       worldPos = mousePos;
        const bool     inZoom   = (ws->type() != Workspace::eWorkspaceType::SPECIAL);
        if (inZoom) {
            if (auto it = g_state.workspaces.find(wsKey(ws)); it != g_state.workspaces.end() && it->second.curScale < 0.999f) {
                const Vector2D localMon = mousePos - mon->m_position;
                worldPos                = mon->m_position + (localMon - it->second.curTranslate) / sc<double>(it->second.curScale);
            }
        }
        if (hitsFloatingWindow(ws, mon, worldPos, /*includePinned=*/true))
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
        releaseAllForwardedButtons();
        g_state.jump.swallowedKeys.clear();
        g_state.swallowedButtons.clear();
        g_state.tabScrollAccum   = 0.0;
        g_state.tabScrollGroupId = 0;
        g_wheelState             = {};
        resetPanState();
        resetVerticalScrollState();
    }

} // namespace Papyrus
