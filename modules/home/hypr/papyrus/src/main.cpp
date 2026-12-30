#include "CommonArgs.hpp"
#include "PapyrusLayout.hpp"
#include "LeftscrollLayout.hpp"

#include <hyprland/src/layout/algorithm/tiled/dwindle/DwindleAlgorithm.hpp>
#include <hyprutils/utils/ScopeGuard.hpp>

extern "C" {
#include <lua.h>
#include <lauxlib.h>
}

#include <algorithm>
#include <array>
#include <cmath>
#include <format>
#include <limits>
#include <stdexcept>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#ifndef PAPYRUS_VERSION
#define PAPYRUS_VERSION "0.5.0"
#endif

namespace __attribute__((visibility("hidden"))) Papyrus {

    SPluginState g_state;

    namespace {
        PHLMONITOR activeMonitor() {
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

        PHLWORKSPACE activeWorkspaceForMonitor(const PHLMONITOR& mon) {
            if (!mon)
                return nullptr;
            return mon->m_activeSpecialWorkspace ? mon->m_activeSpecialWorkspace : mon->m_activeWorkspace;
        }

        bool isFocusedWindowFloating() {
            const auto w = Desktop::focusState()->window();
            return w && w->mapped() && w->isFloating();
        }

        void destroyUsXkbCache() {
            if (g_state.usXkbState) {
                xkb_state_unref(g_state.usXkbState);
                g_state.usXkbState = nullptr;
            }
            if (g_state.usXkbKeymap) {
                xkb_keymap_unref(g_state.usXkbKeymap);
                g_state.usXkbKeymap = nullptr;
            }
            if (g_state.usXkbContext) {
                xkb_context_unref(g_state.usXkbContext);
                g_state.usXkbContext = nullptr;
            }
        }

        void damageAllMonitors() {
            for (const auto& m : State::monitorState()->monitors()) {
                if (!m)
                    continue;
                markMonitorDirty(m->m_id);
                m->m_solitaryClient.reset();
                m->m_damage.damageEntire();
                Monitor::Damage::monitor(m);
            }
        }

        void resetGridState(bool schedulePrevCleanup) {
            const MONITORID prevMonId = g_state.grid.monitorId;
            const bool      wasActive = g_state.grid.active;

            g_state.grid.active            = false;
            g_state.grid.monitorId         = MONITOR_INVALID;
            g_state.grid.hoveredTile       = -1;
            g_state.grid.layoutDirty       = true;
            g_state.grid.animating         = false;
            g_state.grid.firstFramePending = false;
            g_state.grid.curScale          = 1.0f;
            g_state.grid.curAlpha          = 1.0f;
            g_state.grid.tiles.clear();
            releaseGridFramebuffers();

            if (schedulePrevCleanup && wasActive && prevMonId != MONITOR_INVALID) {
                if (auto prevMon = findMonitorById(prevMonId)) {
                    syncWorkspaceLayout(prevMon->m_activeWorkspace);
                    markMonitorDirty(prevMon->m_id);
                    scheduleCleanupFrames(prevMon, 3);
                }
            }
        }

        std::optional<State::Workspace::STarget> parseWorkspaceTarget(const std::string& rawSelector, const PHLMONITOR& fallbackMon) {
            const std::string sel = trim(rawSelector);
            if (sel.empty())
                return std::nullopt;
            const auto target = State::Workspace::resolver()->getWorkspaceTargetFromString(sel, fallbackMon ? std::optional<PHLMONITOR>(fallbackMon) : std::nullopt);
            if (!target.valid())
                return std::nullopt;
            return target;
        }

        // Lua helpers for optional options tables: strictly use lua_rawget so __index cannot longjmp past C++ destructors.
        void luaTableRawGet(lua_State* L, int idx, const char* key) {
            const int absIdx = lua_absindex(L, idx);
            lua_pushstring(L, key);
            lua_rawget(L, absIdx);
        }

        bool luaTableOptBool(lua_State* L, int idx, const char* key, bool def) {
            if (!lua_istable(L, idx))
                return def;
            luaTableRawGet(L, idx, key);
            bool res = def;
            if (lua_isboolean(L, -1))
                res = lua_toboolean(L, -1) != 0;
            lua_pop(L, 1);
            return res;
        }

        std::optional<bool> luaTableMaybeBool(lua_State* L, int idx, const char* key) {
            if (!lua_istable(L, idx))
                return std::nullopt;
            luaTableRawGet(L, idx, key);
            std::optional<bool> res;
            if (lua_isboolean(L, -1))
                res = lua_toboolean(L, -1) != 0;
            lua_pop(L, 1);
            return res;
        }

        std::string luaTableOptString(lua_State* L, int idx, const char* key, const char* def = "") {
            if (!lua_istable(L, idx))
                return def;
            luaTableRawGet(L, idx, key);
            const char* raw = (lua_type(L, -1) == LUA_TSTRING) ? lua_tostring(L, -1) : def;
            std::string res = raw ? raw : def;
            lua_pop(L, 1);
            return res;
        }

        std::optional<int> luaTableOptInt(lua_State* L, int idx, const char* key) {
            if (!lua_istable(L, idx))
                return std::nullopt;
            luaTableRawGet(L, idx, key);
            std::optional<int> res;
            if (lua_isinteger(L, -1)) {
                res = sc<int>(lua_tointeger(L, -1));
            } else if (lua_type(L, -1) == LUA_TNUMBER) {
                const double n = lua_tonumber(L, -1);
                if (std::isfinite(n))
                    res = sc<int>(std::round(n));
            }
            lua_pop(L, 1);
            return res;
        }

        const char* luaSafeOptString(lua_State* L, int idx, const char* def) {
            if (lua_gettop(L) < idx || lua_isnoneornil(L, idx))
                return def;
            return (lua_type(L, idx) == LUA_TSTRING) ? lua_tostring(L, idx) : def;
        }

        double luaSafeOptNumber(lua_State* L, int idx, double def) {
            if (lua_gettop(L) < idx || lua_isnoneornil(L, idx))
                return def;
            if (lua_type(L, idx) == LUA_TNUMBER) {
                const double v = lua_tonumber(L, idx);
                return std::isfinite(v) ? v : std::numeric_limits<double>::quiet_NaN();
            }
            return def;
        }

        // Lua callbacks under hl.plugin.papyrus.*
        int luaOverview(lua_State* L) {
            const char* op = luaSafeOptString(L, 1, "toggle");
            lua_pushboolean(L, cmdOverview(op) ? 1 : 0);
            return 1;
        }

        int luaOverviewWorkspaces(lua_State* L) {
            const char* op = luaSafeOptString(L, 1, "toggle");
            lua_pushboolean(L, cmdOverviewWorkspaces(op) ? 1 : 0);
            return 1;
        }

        int luaScale(lua_State* L) {
            const char*  op  = luaSafeOptString(L, 1, "reset");
            const double val = luaSafeOptNumber(L, 2, 0.0);
            if (!std::isfinite(val)) {
                lua_pushnumber(L, 1.0);
                return 1;
            }
            lua_pushnumber(L, cmdScaleWorkspace(op, sc<float>(val)));
            return 1;
        }

        int luaScaleContent(lua_State* L) {
            const char*  op  = luaSafeOptString(L, 1, "reset");
            const double val = luaSafeOptNumber(L, 2, 0.0);
            if (!std::isfinite(val)) {
                lua_pushnumber(L, 1.0);
                return 1;
            }
            lua_pushnumber(L, cmdScaleContent(op, sc<float>(val)));
            return 1;
        }

        int luaJump(lua_State* L) {
            const char* mode = luaSafeOptString(L, 1, "windows");
            lua_pushboolean(L, cmdJump(mode) ? 1 : 0);
            return 1;
        }

        int luaTrail(lua_State* L) {
            cmdTrail(luaSafeOptString(L, 1, "next"));
            return 0;
        }

        int luaTrailmark(lua_State* L) {
            cmdTrailmark(luaSafeOptString(L, 1, "toggle"));
            return 0;
        }

        int luaSelection(lua_State* L) {
            cmdSelection(luaSafeOptString(L, 1, "toggle"));
            return 0;
        }

        int luaSpace(lua_State* L) {
            const char* op   = luaSafeOptString(L, 1, "save");
            const char* slot = luaSafeOptString(L, 2, "1");
            cmdSpace(op, slot);
            return 0;
        }

        int luaFocusRing(lua_State* L) {
            cmdFocusRing(luaSafeOptString(L, 1, "prev"));
            return 0;
        }

        int luaIsActive(lua_State* L) {
            const auto mon = activeMonitor();
            lua_pushboolean(L, (mon && isMonitorInSpecialView(mon)) ? 1 : 0);
            return 1;
        }

        // Integrated hy3 Lua API under hl.plugin.papyrus.*
        int luaMakeGroup(lua_State* L) {
            const char*   layout = luaSafeOptString(L, 1, "tab");
            bool          toggle = false;
            eEphemeralArg eph    = eEphemeralArg::Default;
            if (lua_gettop(L) >= 2 && lua_istable(L, 2)) {
                toggle = luaTableOptBool(L, 2, "toggle", false);
                luaTableRawGet(L, 2, "ephemeral");
                if (lua_isboolean(L, -1) && lua_toboolean(L, -1)) {
                    eph = eEphemeralArg::Ephemeral;
                } else if (lua_type(L, -1) == LUA_TSTRING) {
                    const std::string_view s = lua_tostring(L, -1);
                    if (s == "force" || s == "force_ephemeral")
                        eph = eEphemeralArg::ForceEphemeral;
                    else if (s == "true" || s == "ephemeral")
                        eph = eEphemeralArg::Ephemeral;
                }
                lua_pop(L, 1);
            }
            lua_pushboolean(L, cmdMakeGroup(layout, toggle, eph) ? 1 : 0);
            return 1;
        }

        int luaChangeGroup(lua_State* L) {
            const char* op = luaSafeOptString(L, 1, "toggletab");
            lua_pushboolean(L, cmdChangeGroup(op) ? 1 : 0);
            return 1;
        }

        int luaSetEphemeral(lua_State* L) {
            const char* arg = "toggle";
            if (lua_gettop(L) >= 1) {
                if (lua_isboolean(L, 1))
                    arg = lua_toboolean(L, 1) ? "true" : "false";
                else if (lua_type(L, 1) == LUA_TSTRING)
                    arg = lua_tostring(L, 1);
            }
            lua_pushboolean(L, cmdSetEphemeral(arg) ? 1 : 0);
            return 1;
        }

        int luaChangeFocus(lua_State* L) {
            const char* op = luaSafeOptString(L, 1, "raise");
            lua_pushboolean(L, cmdChangeFocus(op) ? 1 : 0);
            return 1;
        }

        int luaFocusTab(lua_State* L) {
            std::string        dir;
            std::optional<int> idx;
            std::string        mouseMode = "ignore";
            bool               wrap      = false;

            if (lua_gettop(L) >= 1) {
                const int t1 = lua_type(L, 1);
                if (t1 == LUA_TTABLE) {
                    dir       = luaTableOptString(L, 1, "direction", "");
                    idx       = luaTableOptInt(L, 1, "index");
                    mouseMode = luaTableOptString(L, 1, "mouse", "ignore");
                    wrap      = luaTableOptBool(L, 1, "wrap", false);
                } else if (t1 == LUA_TNUMBER) {
                    const double n = lua_tonumber(L, 1);
                    if (std::isfinite(n))
                        idx = sc<int>(std::round(n));
                } else if (t1 == LUA_TSTRING) {
                    dir = lua_tostring(L, 1);
                    if (lua_gettop(L) >= 2 && lua_isboolean(L, 2))
                        wrap = lua_toboolean(L, 2) != 0;
                }
            }
            lua_pushboolean(L, cmdFocusTab(dir, idx, mouseMode, wrap) ? 1 : 0);
            return 1;
        }

        int luaLockTab(lua_State* L) {
            const std::string_view opStr = luaSafeOptString(L, 1, "toggle");
            eTabLockOp             op    = eTabLockOp::Toggle;
            if (opStr == "lock")
                op = eTabLockOp::Lock;
            else if (opStr == "unlock")
                op = eTabLockOp::Unlock;
            lua_pushboolean(L, cmdLockTab(op) ? 1 : 0);
            return 1;
        }

        int luaEqualize(lua_State* L) {
            bool recursive = false;
            if (lua_gettop(L) >= 1) {
                const int t1 = lua_type(L, 1);
                if (t1 == LUA_TTABLE) {
                    const std::string scope = luaTableOptString(L, 1, "scope", "group");
                    recursive               = (scope == "workspace" || scope == "all");
                    if (auto ws = luaTableMaybeBool(L, 1, "workspace"))
                        recursive = *ws;
                    if (auto rec = luaTableMaybeBool(L, 1, "recursive"))
                        recursive = *rec;
                } else if (t1 == LUA_TSTRING) {
                    const std::string_view s = lua_tostring(L, 1);
                    recursive                = (s == "workspace" || s == "recursive" || s == "all");
                } else if (t1 == LUA_TBOOLEAN) {
                    recursive = lua_toboolean(L, 1) != 0;
                }
            }
            lua_pushboolean(L, cmdEqualize(recursive) ? 1 : 0);
            return 1;
        }

        int luaExpand(lua_State* L) {
            const char* op = luaSafeOptString(L, 1, "expand");
            lua_pushboolean(L, cmdExpand(op) ? 1 : 0);
            return 1;
        }

        int luaKillActive(lua_State* /*L*/) {
            cmdKillActive();
            return 0;
        }

        int luaMoveToWorkspace(lua_State* L) {
            const char*         ws     = luaSafeOptString(L, 1, "");
            bool                follow = false;
            std::optional<bool> warp;
            if (lua_gettop(L) >= 2 && lua_istable(L, 2)) {
                follow = luaTableOptBool(L, 2, "follow", false);
                warp   = luaTableMaybeBool(L, 2, "warp");
            }
            lua_pushboolean(L, cmdMoveToWorkspace(ws, follow, warp) ? 1 : 0);
            return 1;
        }

        int luaToggleFocusLayer(lua_State* L) {
            bool warp = true;
            if (lua_gettop(L) >= 1) {
                if (lua_istable(L, 1))
                    warp = luaTableOptBool(L, 1, "warp", true);
                else if (lua_isboolean(L, 1))
                    warp = lua_toboolean(L, 1) != 0;
            }
            cmdToggleFocusLayer(warp);
            return 0;
        }

        int luaWarpCursor(lua_State* /*L*/) {
            cmdWarpCursor();
            return 0;
        }

        int luaDebugNodes(lua_State* L) {
            const std::string dump = cmdDebugNodes();
            lua_pushlstring(L, dump.c_str(), dump.size());
            return 1;
        }

        int luaLeftscrollDebugState(lua_State* L) {
            const auto ws = activeWorkspaceForMonitor(activeMonitor());
            if (auto* ls = findLeftscrollForWorkspace(ws)) {
                const std::string json = ls->debugStateJson();
                lua_pushlstring(L, json.data(), json.size());
                return 1;
            }
            lua_pushliteral(L, "{\"active\":false}");
            return 1;
        }

        int luaOverviewState(lua_State* L) {
            bool  overview = false;
            bool  anim     = false;
            float curScale = 1.0f;
            float tgtScale = 1.0f;
            if (const auto mon = activeMonitor()) {
                if (const auto ws = mon->m_activeWorkspace) {
                    if (auto it = g_state.workspaces.find(wsKey(ws)); it != g_state.workspaces.end()) {
                        overview = it->second.overview;
                        anim     = it->second.animating;
                        curScale = it->second.curScale;
                        tgtScale = it->second.targetScale;
                    }
                }
            }
            const std::string json = std::format("{{\"overview\":{},\"animating\":{},\"curScale\":{:.4f},\"targetScale\":{:.4f},\"gridActive\":{},\"gridAnimating\":{},\"jumpActive\":{}}}",
                                                 overview ? "true" : "false", anim ? "true" : "false", curScale, tgtScale, g_state.grid.active ? "true" : "false",
                                                 g_state.grid.animating ? "true" : "false", g_state.jump.active ? "true" : "false");
            lua_pushlstring(L, json.data(), json.size());
            return 1;
        }

        constexpr std::array<std::pair<const char*, PLUGIN_LUA_FN>, 26> kLuaFunctions = {{
            {"overview", luaOverview},
            {"overview_workspaces", luaOverviewWorkspaces},
            {"scale", luaScale},
            {"scale_content", luaScaleContent},
            {"jump", luaJump},
            {"trail", luaTrail},
            {"trailmark", luaTrailmark},
            {"selection", luaSelection},
            {"space", luaSpace},
            {"focus_ring", luaFocusRing},
            {"is_active", luaIsActive},
            {"make_group", luaMakeGroup},
            {"change_group", luaChangeGroup},
            {"set_ephemeral", luaSetEphemeral},
            {"change_focus", luaChangeFocus},
            {"focus_tab", luaFocusTab},
            {"lock_tab", luaLockTab},
            {"equalize", luaEqualize},
            {"expand", luaExpand},
            {"kill_active", luaKillActive},
            {"move_to_workspace", luaMoveToWorkspace},
            {"toggle_focus_layer", luaToggleFocusLayer},
            {"warp_cursor", luaWarpCursor},
            {"debug_nodes", luaDebugNodes},
            {"leftscroll_debug_state", luaLeftscrollDebugState},
            {"overview_state", luaOverviewState},
        }};

        CBox projectedWindowBoxForCursor(const PHLWINDOW& w) {
            const auto ws  = w->m_workspace ? w->m_workspace : windowPresentationWorkspace(w);
            const auto mon = w->m_monitor.lock() ? w->m_monitor.lock() : (ws ? ws->m_monitor.lock() : nullptr);
            if (ws && mon && ws->type() != Workspace::eWorkspaceType::SPECIAL) {
                if (auto it = g_state.workspaces.find(wsKey(ws)); it != g_state.workspaces.end() && it->second.curScale < 0.999f) {
                    const Vector2D pos  = w->position(Desktop::View::IGeometric::GEOMETRIC_CURRENT);
                    const Vector2D sz   = w->size(Desktop::View::IGeometric::GEOMETRIC_CURRENT);
                    const Vector2D pPos = (pos - mon->m_position) * sc<double>(it->second.curScale) + it->second.curTranslate + mon->m_position;
                    const Vector2D pSz  = sz * sc<double>(it->second.curScale);
                    return {pPos, pSz};
                }
            }
            const Vector2D pos = w->position(Desktop::View::IGeometric::GEOMETRIC_GOAL);
            const Vector2D sz  = w->size(Desktop::View::IGeometric::GEOMETRIC_GOAL);
            if (sz.x > 1.0 && sz.y > 1.0)
                return {pos, sz};
            return {w->position(Desktop::View::IGeometric::GEOMETRIC_CURRENT), w->size(Desktop::View::IGeometric::GEOMETRIC_CURRENT)};
        }

        bool isRawAlgoInPluginSets(const Layout::ITiledAlgorithm* raw) {
            if (!raw)
                return false;
            for (const auto* a : g_state.liveAlgos) {
                if (sc<const Layout::ITiledAlgorithm*>(a) == raw)
                    return true;
            }
            for (const auto* ls : g_state.liveLeftscrollAlgos) {
                if (sc<const Layout::ITiledAlgorithm*>(ls) == raw)
                    return true;
            }
            return false;
        }
    } // namespace

    SModelConfig loadModelConfig(const PHLWORKSPACE& ws, eWorkspaceMode mode) {
        SModelConfig c;
        if (g_state.cfg.defaultWidth)
            c.defaultWidth = std::clamp(sc<double>(g_state.cfg.defaultWidth->value()), 0.1, 1.0);
        if (g_state.cfg.defaultHeight)
            c.defaultHeight = std::clamp(sc<double>(g_state.cfg.defaultHeight->value()), 0.15, 1.0);
        if (g_state.cfg.widths)
            c.widths = parsePresetList(g_state.cfg.widths->value(), c.widths);
        if (g_state.cfg.heights)
            c.heights = parsePresetList(g_state.cfg.heights->value(), c.heights);
        if (g_state.cfg.centerHorizIfFits)
            c.centerHorizIfFits = g_state.cfg.centerHorizIfFits->value();
        if (g_state.cfg.centerVertIfFits)
            c.centerVertIfFits = g_state.cfg.centerVertIfFits->value();
        if (g_state.cfg.maximizeIfSingle)
            c.maximizeIfSingle = g_state.cfg.maximizeIfSingle->value();
        if (g_state.cfg.alignResetAuto)
            c.alignResetAuto = g_state.cfg.alignResetAuto->value();
        if (g_state.cfg.cycleSizeWrap)
            c.cycleSizeWrap = g_state.cfg.cycleSizeWrap->value();
        if (g_state.cfg.wrapFocus)
            c.wrapFocus = g_state.cfg.wrapFocus->value();
        if (g_state.cfg.verticalScrollStep)
            c.verticalScrollStep = std::clamp(sc<double>(g_state.cfg.verticalScrollStep->value()), 0.05, 1.0);
        if (g_state.cfg.verticalScrollSpeed)
            c.verticalScrollSpeed = std::clamp(sc<double>(g_state.cfg.verticalScrollSpeed->value()), 0.15, 3.0);

        // Integrated hy3 tree, tab bar & autotile config
        if (g_state.cfg.nodeCollapsePolicy) {
            const auto v          = std::clamp<int64_t>(g_state.cfg.nodeCollapsePolicy->value(), 0, 2);
            c.tree.collapsePolicy = sc<eCollapsePolicy>(v);
        }
        if (g_state.cfg.groupInset)
            c.tree.groupInset = std::max(0.0, sc<double>(g_state.cfg.groupInset->value()));
        if (g_state.cfg.tabFirstWindow)
            c.tree.tabFirstWindow = g_state.cfg.tabFirstWindow->value();
        if (g_state.cfg.tabsHeight)
            c.tree.tabBarHeight = std::clamp(sc<double>(g_state.cfg.tabsHeight->value()), 6.0, 64.0);
        if (g_state.cfg.tabsWidthRatio)
            c.tree.tabBarWidthRatio = std::clamp(sc<double>(g_state.cfg.tabsWidthRatio->value()), 0.1, 1.0);
        if (g_state.cfg.tabsCenterBar)
            c.tree.tabBarCenter = g_state.cfg.tabsCenterBar->value();
        if (g_state.cfg.tabsNestedWidthDecay)
            c.tree.tabBarNestedWidthDecay = std::clamp(sc<double>(g_state.cfg.tabsNestedWidthDecay->value()), 0.5, 1.0);
        if (g_state.cfg.tabsPadding)
            c.tree.tabBarPadding = std::clamp(sc<double>(g_state.cfg.tabsPadding->value()), 0.0, 32.0);
        if (g_state.cfg.tabsPaddingHoriz)
            c.tree.tabBarPaddingHoriz = sc<double>(g_state.cfg.tabsPaddingHoriz->value());
        if (g_state.cfg.tabsPaddingOuter)
            c.tree.tabBarPaddingOuter = g_state.cfg.tabsPaddingOuter->value();

        const bool        rawAutotile = g_state.cfg.autotileEnable ? g_state.cfg.autotileEnable->value() : false;
        const std::string wsSpec      = g_state.cfg.autotileWorkspaces ? g_state.cfg.autotileWorkspaces->value() : std::string("all");
        c.tree.autotileScrollingRoot  = g_state.cfg.autotileScrollingRoot ? g_state.cfg.autotileScrollingRoot->value() : false;

        bool wsAllowed = true;
        if (ws) {
            std::optional<int64_t> numId;
            if (const auto nid = ws->numberedID())
                numId = sc<int64_t>(*nid);
            wsAllowed = isAutotileWorkspaceAllowed(wsSpec, numId, ws->displayName(), ws->addressableName());
        }
        c.tree.autotileEnable = rawAutotile && wsAllowed;

        if (g_state.cfg.autotileEphemeral)
            c.tree.autotileEphemeral = g_state.cfg.autotileEphemeral->value();
        if (g_state.cfg.autotileTriggerW)
            c.tree.autotileTriggerW = sc<double>(g_state.cfg.autotileTriggerW->value());
        if (g_state.cfg.autotileTriggerH)
            c.tree.autotileTriggerH = sc<double>(g_state.cfg.autotileTriggerH->value());
        (void)mode;
        return c;
    }

    CPapyrusAlgorithm* findAlgoForWorkspace(const PHLWORKSPACE& ws) {
        if (!ws)
            return nullptr;
        if (auto it = g_state.algos.find(wsKey(ws)); it != g_state.algos.end())
            return it->second;
        // Eagerly register fresh instances that have not yet received a tiled target (empty/floating-only workspaces).
        for (auto* algo : g_state.liveAlgos) {
            if (algo && algo->ownerWorkspace() == ws) {
                algo->ensureRegistered();
                return algo;
            }
        }
        return nullptr;
    }

    CLeftscrollAlgorithm* findLeftscrollForWorkspace(const PHLWORKSPACE& ws) {
        if (!ws)
            return nullptr;
        if (auto it = g_state.leftscrollAlgos.find(wsKey(ws)); it != g_state.leftscrollAlgos.end())
            return it->second;
        for (auto* ls : g_state.liveLeftscrollAlgos) {
            if (ls && ls->ownerWorkspace() == ws) {
                ls->ensureRegistered();
                return ls;
            }
        }
        return nullptr;
    }

    CPapyrusAlgorithm* activeAlgo() {
        return findAlgoForWorkspace(activeWorkspaceForMonitor(activeMonitor()));
    }

    void notifyUser(const std::string& text) {
        if (g_state.cfg.notifications && !g_state.cfg.notifications->value())
            return;
        if (!g_state.handle)
            return;
        const CHyprColor col = g_state.cfg.indicatorColor ? CHyprColor(sc<uint64_t>(g_state.cfg.indicatorColor->value())) : CHyprColor{0.54f, 0.68f, 0.96f, 1.0f};
        HyprlandAPI::addNotification(g_state.handle, text, col, 1500.0f);
    }

    void warpCursorToPoint(const Vector2D& target, bool force) {
        static auto PNO_WARPS    = CConfigValue<Config::INTEGER>("cursor:no_warps");
        static auto PFOLLOWMOUSE = CConfigValue<Config::INTEGER>("input:follow_mouse");

        if (PNO_WARPS.good() && *PNO_WARPS && !force)
            return;
        Pointer::pointerController()->warpTo(target, force);
        if (PFOLLOWMOUSE.good() && *PFOLLOWMOUSE)
            Input::mgr()->simulateMouseMovement();
    }

    void warpCursorToWindow(const PHLWINDOW& w, bool force) {
        if (!w)
            return;
        const CBox     box = projectedWindowBoxForCursor(w);
        const Vector2D cur = Pointer::mgr()->position();
        if (box.containsPoint(cur))
            return;
        warpCursorToPoint(box.pos() + box.size() * 0.5, force);
    }

    float getContentScale(const PHLWINDOW& w) {
        if (!w || Fullscreen::controller()->isFullscreen(w))
            return 1.0f;
        const auto it = g_state.windowScales.find(w->metadata().stableID());
        return (it != g_state.windowScales.end()) ? it->second : 1.0f;
    }

    float setContentScale(const PHLWINDOW& w, const std::string& op, float value) {
        if (!w || !w->mapped())
            return 1.0f;
        // No-op cleanly on fullscreen windows so stored windowScales[sid] is preserved for exit.
        if (Fullscreen::controller()->isFullscreen(w))
            return 1.0f;

        const uint64_t sid = w->metadata().stableID();
        const float    cur = getContentScale(w);
        if (op != "reset" && !std::isfinite(value))
            return cur;
        float nxt = cur;

        if (op == "reset")
            nxt = 1.0f;
        else if (op == "exact")
            nxt = std::clamp(value, 0.4f, 2.0f);
        else if (op == "incr")
            nxt = std::clamp(std::round((cur + value) * 20.0f) / 20.0f, 0.4f, 2.0f);
        else
            return cur;

        if (std::abs(nxt - 1.0f) <= 0.005f) {
            nxt = 1.0f;
            g_state.windowScales.erase(sid);
            if (auto surf = w->wlSurface())
                surf->m_fillIgnoreSmall = false;
        } else {
            g_state.windowScales[sid] = nxt;
            if (auto surf = w->wlSurface())
                surf->m_fillIgnoreSmall = true;
        }

        w->sendWindowSize(true);
        if (auto mon = w->m_monitor.lock())
            markMonitorDirty(mon->m_id);
        Monitor::Damage::window(w, true);
        notifyUser(std::format("Papyrus: content scale {:.0f}%", nxt * 100.0f));
        return nxt;
    }

    bool isWorkspaceZoomed(const PHLWORKSPACE& ws) {
        if (!ws || ws->type() == Workspace::eWorkspaceType::SPECIAL)
            return false;
        const auto it = g_state.workspaces.find(wsKey(ws));
        if (it == g_state.workspaces.end())
            return false;
        return it->second.overview || it->second.manualScale < 0.999f || it->second.curScale < 0.999f;
    }

    bool isWorkspaceCameraHeld(const PHLWORKSPACE& ws) {
        if (!ws || ws->type() == Workspace::eWorkspaceType::SPECIAL)
            return false;
        const auto it = g_state.workspaces.find(wsKey(ws));
        if (it == g_state.workspaces.end())
            return false;
        return it->second.overview || it->second.manualScale < 0.999f;
    }

    bool isMonitorInSpecialView(const PHLMONITOR& mon) {
        if (!mon)
            return false;
        if (g_state.grid.active && g_state.grid.monitorId == mon->m_id)
            return true;
        if (g_state.jump.active && g_state.jump.monitorId == mon->m_id)
            return true;
        if (mon->m_activeSpecialWorkspace)
            return false;
        return isWorkspaceZoomed(mon->m_activeWorkspace);
    }

    void syncWorkspaceLayout(const PHLWORKSPACE& ws) {
        if (auto* algo = findAlgoForWorkspace(ws))
            algo->recalculate();
        else if (auto* ls = findLeftscrollForWorkspace(ws))
            ls->recalculate();
    }

    void damageMonitorById(MONITORID id) {
        markMonitorDirty(id);
        if (auto m = findMonitorById(id))
            Monitor::Damage::monitor(m);
    }

    void damageActiveMonitor() {
        if (auto mon = activeMonitor()) {
            markMonitorDirty(mon->m_id);
            Monitor::Damage::monitor(mon);
        }
    }

    void scheduleCleanupFrames(const PHLMONITOR& mon, int frames) {
        if (!mon)
            return;
        auto& cur = g_state.cleanupFrames[mon->m_id];
        cur       = std::max(cur, frames);
        markMonitorDirty(mon->m_id);
        mon->m_solitaryClient.reset();
        mon->m_damage.damageEntire();
#if PAPYRUS_NEW_API
        mon->requestFullFrames(frames);
#else
        mon->m_forceFullFrames = std::max(mon->m_forceFullFrames, frames);
#endif
        mon->scheduleFrame(Aquamarine::IOutput::AQ_SCHEDULE_CLIENT_UNKNOWN);
    }

    void resetPanState() {
        g_state.pan.active    = false;
        g_state.pan.monitorId = MONITOR_INVALID;
        g_state.pan.ws.reset();
    }

    void resetVerticalScrollState() {
        g_state.vscroll = {};
    }

    void triggerSmoothVerticalScrollStep(const PHLWORKSPACE& ws, bool down, bool visibleOnly) {
        (void)visibleOnly;
        auto* algo = findAlgoForWorkspace(ws);
        if (!algo || algo->model().isTreeMode() || algo->model().transposed)
            return;

        const SRect area = algo->workAreaRect();
        if (area.h <= 1.0)
            return;

        if (!algo->model().hasScrollableVerticalStack(area.h)) {
            algo->applyVerticalScrollDelta(down ? 1.0 : -1.0, /*allowWrap=*/true, /*instantWarp=*/false);
            return;
        }

        const auto [curOff, maxOffY] = algo->model().activeVerticalScrollBounds(area.h);
        if ((down && curOff >= maxOffY - 1.0) || (!down && curOff <= 1.0)) {
            resetVerticalScrollState();
            algo->applyVerticalScrollDelta(down ? 1.0 : -1.0, /*allowWrap=*/true, /*instantWarp=*/false);
            return;
        }

        const double stepFrac = g_state.cfg.verticalScrollStep ? std::clamp(sc<double>(g_state.cfg.verticalScrollStep->value()), 0.05, 1.0) : 0.25;
        const double stepPx   = std::max(24.0, area.h * stepFrac);
        const auto   mon      = ws ? (ws->m_monitor.lock() ? ws->m_monitor.lock() : activeMonitor()) : activeMonitor();

        static auto PANIMENABLED = CConfigValue<Config::INTEGER>("animations:enabled");
        if (!mon || (PANIMENABLED.good() && *PANIMENABLED == 0)) {
            resetVerticalScrollState();
            algo->applyVerticalScrollDelta(down ? stepPx : -stepPx, /*allowWrap=*/true, /*instantWarp=*/true);
            return;
        }

        const int dir = down ? 1 : -1;
        auto&     vs  = g_state.vscroll;
        if (!vs.active || vs.ws.lock() != ws || vs.dir != dir) {
            vs.velocityPx  = 0.0;
            vs.remTargetPx = 0.0;
            vs.lastTick    = {};
        }
        vs.active    = true;
        vs.held      = false;
        vs.dir       = dir;
        vs.ws        = ws;
        vs.monitorId = mon->m_id;
        vs.remTargetPx += sc<double>(dir) * stepPx;
        mon->scheduleFrame(Aquamarine::IOutput::AQ_SCHEDULE_CLIENT_UNKNOWN);
    }

    // --- Integrated hy3 commands ---
    bool cmdMakeGroup(const std::string& layout, bool toggle, eEphemeralArg ephArg, CPapyrusAlgorithm* targetAlgo) {
        if (!targetAlgo && isFocusedWindowFloating())
            return false;
        auto* algo = targetAlgo ? targetAlgo : activeAlgo();
        if (!algo)
            return false;
        if (!algo->model().makeGroup(layout, toggle, ephArg))
            return false;
        algo->recalculate();
        damageActiveMonitor();
        notifyUser("Papyrus: group " + layout);
        return true;
    }

    bool cmdChangeGroup(const std::string& op, CPapyrusAlgorithm* targetAlgo) {
        if (!targetAlgo && isFocusedWindowFloating())
            return false;
        auto* algo = targetAlgo ? targetAlgo : activeAlgo();
        if (!algo)
            return false;
        if (!algo->model().changeGroup(op))
            return false;
        algo->recalculate();
        damageActiveMonitor();
        return true;
    }

    bool cmdSetEphemeral(const std::string& arg, CPapyrusAlgorithm* targetAlgo) {
        if (!targetAlgo && isFocusedWindowFloating())
            return false;
        auto* algo = targetAlgo ? targetAlgo : activeAlgo();
        if (!algo)
            return false;
        if (!algo->model().setEphemeral(arg))
            return false;
        algo->recalculate();
        damageActiveMonitor();
        return true;
    }

    bool cmdChangeFocus(const std::string& op, CPapyrusAlgorithm* targetAlgo) {
        if (!targetAlgo && isFocusedWindowFloating())
            return false;
        auto* algo = targetAlgo ? targetAlgo : activeAlgo();
        if (!algo)
            return false;
        if (!algo->model().changeFocus(op))
            return false;
        algo->recalculate();
        damageActiveMonitor();
        return true;
    }

    bool cmdFocusTab(const std::string& dir, std::optional<int> oneBasedIndex, const std::string& mouseMode, bool wrap, CPapyrusAlgorithm* targetAlgo) {
        auto*      algo = targetAlgo ? targetAlgo : activeAlgo();
        const auto mon  = activeMonitor();
        if (!algo || !mon)
            return false;

        uint64_t explicitGroup = 0;
        if (mouseMode == "prioritize_hovered" || mouseMode == "require_hovered") {
            explicitGroup = hoveredTabGroupForMonitor(mon);
            if (mouseMode == "require_hovered" && explicitGroup == 0)
                return false;
        }
        if (!targetAlgo && explicitGroup == 0 && isFocusedWindowFloating())
            return false;

        auto sid = algo->model().focusTab(dir, oneBasedIndex, wrap, explicitGroup);
        if (!sid)
            return false;
        algo->recalculate();
        algo->focusWindowById(*sid, false);
        damageActiveMonitor();
        return true;
    }

    bool cmdLockTab(eTabLockOp op, CPapyrusAlgorithm* targetAlgo) {
        if (!targetAlgo && isFocusedWindowFloating())
            return false;
        auto* algo = targetAlgo ? targetAlgo : activeAlgo();
        if (!algo)
            return false;
        if (!algo->model().setTabLock(op))
            return false;
        algo->recalculate();
        damageActiveMonitor();
        notifyUser(algo->model().isActiveTabLocked() ? "Papyrus: tab locked" : "Papyrus: tab unlocked");
        return true;
    }

    bool cmdEqualize(bool recursive, CPapyrusAlgorithm* targetAlgo) {
        if (!targetAlgo && isFocusedWindowFloating())
            return false;
        auto* algo = targetAlgo ? targetAlgo : activeAlgo();
        if (!algo)
            return false;
        if (!algo->model().equalize(recursive))
            return false;
        algo->recalculate();
        damageActiveMonitor();
        return true;
    }

    bool cmdExpand(const std::string& op, CPapyrusAlgorithm* targetAlgo) {
        if (!targetAlgo && isFocusedWindowFloating())
            return false;
        auto* algo = targetAlgo ? targetAlgo : activeAlgo();
        if (!algo)
            return false;
        if (!algo->model().expand(op))
            return false;
        algo->recalculate();
        damageActiveMonitor();
        return true;
    }

    void cmdKillActive() {
        const auto activeW = Desktop::focusState()->window();
        if (!activeW || !activeW->mapped())
            return;
        if (activeW->isFloating() || windowOnSpecialWorkspace(activeW) || Fullscreen::controller()->isFullscreen(activeW)) {
            activeW->sendClose();
            return;
        }
        auto* algo = findAlgoForWorkspace(activeW->m_workspace);
        if (!algo) {
            activeW->sendClose();
            return;
        }
        const auto ids = algo->model().collectActiveNodeWindows();
        if (ids.empty()) {
            activeW->sendClose();
            return;
        }
        for (uint64_t sid : ids)
            algo->killSubtreeByWindowId(sid);
    }

    bool cmdMoveToWorkspace(const std::string& wsSelector, bool follow, std::optional<bool> warpOverride) {
        const auto mon     = activeMonitor();
        const auto activeW = Desktop::focusState()->window();
        if (!mon || !activeW || !activeW->mapped())
            return false;

        const auto originWs = activeW->m_workspace;
        if (!originWs)
            return false;

        const auto parsedTarget = parseWorkspaceTarget(wsSelector, mon);
        if (!parsedTarget)
            return false;

        std::vector<PHLWINDOW> candidates;
        if (activeW->isFloating() || windowOnSpecialWorkspace(activeW) || Fullscreen::controller()->isFullscreen(activeW)) {
            candidates.push_back(activeW);
        } else if (auto* algo = findAlgoForWorkspace(originWs)) {
            for (uint64_t sid : algo->model().collectActiveNodeWindows()) {
                if (auto w = findWindowByStableId(sid))
                    candidates.push_back(w);
            }
        } else {
            candidates.push_back(activeW);
        }

        // Filter movable windows BEFORE creating the target workspace so we never leak an empty workspace.
        std::vector<PHLWINDOW> toMove;
        for (const auto& w : candidates) {
            if ((w->m_state & Desktop::View::WINDOW_STATE_PINNED) && parsedTarget->type == Workspace::eWorkspaceType::SPECIAL)
                continue;
            toMove.push_back(w);
        }
        if (toMove.empty())
            return false;

#if PAPYRUS_NEW_API
        const auto targetWs = State::Workspace::state()->findOrCreate(*parsedTarget, mon, false);
#else
        auto targetWs = State::Workspace::state()->find(*parsedTarget);
        if (!targetWs)
            targetWs = State::Workspace::state()->create(*parsedTarget, mon, false);
#endif
        if (!targetWs || targetWs == originWs)
            return false;

        PHLWINDOW firstMoved = nullptr;
        for (const auto& w : toMove) {
            setWindowManagedHidden(w, false);
            Desktop::globalWindowController()->moveWindowToWorkspace(w, targetWs);
            if (!firstMoved)
                firstMoved = w;
        }
        targetWs->ready();

        syncWorkspaceLayout(originWs);
        syncWorkspaceLayout(targetWs);

        if (follow) {
            const auto targetMon = targetWs->m_monitor.lock() ? targetWs->m_monitor.lock() : mon;
            if (targetMon && targetMon != mon)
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
            if (firstMoved) {
                setWindowManagedHidden(firstMoved, false);
                Desktop::focusState()->fullWindowFocus(firstMoved, Desktop::FOCUS_REASON_KEYBIND);
                static auto PNO_WARPS = CConfigValue<Config::INTEGER>("cursor:no_warps");
                const bool  doWarp    = warpOverride.value_or(!(PNO_WARPS.good() && *PNO_WARPS));
                if (doWarp)
                    warpCursorToWindow(firstMoved, true);
            }
        }

        damageActiveMonitor();
        return true;
    }

    void cmdToggleFocusLayer(bool warp) {
        const auto mon     = activeMonitor();
        const auto ws      = activeWorkspaceForMonitor(mon);
        const auto activeW = Desktop::focusState()->window();
        if (!mon || !ws)
            return;

        PHLWINDOW target = nullptr;
        if (activeW && activeW->isFloating()) {
            // Switch to last focused tiled window in workspace (supporting both papyrus/papyrus-tree and leftscroll).
            if (auto* algo = findAlgoForWorkspace(ws)) {
                if (auto sid = algo->model().focusedWindowId())
                    target = findWindowByStableId(*sid);
            } else if (auto* ls = findLeftscrollForWorkspace(ws)) {
                if (auto sid = ls->model().focusedWindowId())
                    target = findWindowByStableId(*sid);
            }
            if (!target) {
                const auto& wins = Desktop::windowState()->windows();
                for (auto it = wins.rbegin(); it != wins.rend(); ++it) {
                    const auto& w = *it;
                    if (w && w->mapped() && !w->isHidden() && !w->isFloating() && w->m_workspace == ws) {
                        target = w;
                        break;
                    }
                }
            }
        } else {
            // Switch to topmost mapped floating window in workspace.
            const auto& wins = Desktop::windowState()->windows();
            for (auto it = wins.rbegin(); it != wins.rend(); ++it) {
                const auto& w = *it;
                if (w && w->mapped() && !w->isHidden() && w->isFloating() && w->m_workspace == ws) {
                    target = w;
                    break;
                }
            }
        }

        if (!target)
            return;
        setWindowManagedHidden(target, false);
        Desktop::focusState()->fullWindowFocus(target, Desktop::FOCUS_REASON_KEYBIND);
        if (warp)
            warpCursorToWindow(target, true);
        damageActiveMonitor();
    }

    void cmdWarpCursor() {
        const auto activeW = Desktop::focusState()->window();
        if (!activeW)
            return;
        const CBox box = projectedWindowBoxForCursor(activeW);
        warpCursorToPoint(box.pos() + box.size() * 0.5, true);
    }

    std::string cmdDebugNodes(CPapyrusAlgorithm* targetAlgo) {
        auto*       algo = targetAlgo ? targetAlgo : activeAlgo();
        std::string dump;
        if (algo) {
            dump = algo->model().debugNodes();
        } else {
            const auto ws = activeWorkspaceForMonitor(activeMonitor());
            if (auto* ls = findLeftscrollForWorkspace(ws))
                dump = "Mode: leftscroll\n" + ls->debugStateJson();
            else
                dump = "No active papyrus / papyrus-tree / leftscroll workspace";
        }
        hyprLogger()->log(Log::INFO, "papyrus", "\n{}", dump);
        return dump;
    }

    bool cmdOverview(const std::string& op, const PHLMONITOR& targetMon) {
        const auto mon = targetMon ? targetMon : activeMonitor();
        const auto ws  = mon ? mon->m_activeWorkspace : nullptr;
        if (!mon || !ws || ws->type() == Workspace::eWorkspaceType::SPECIAL)
            return false;

        const auto wsRef     = wsKey(ws);
        const auto existing  = g_state.workspaces.find(wsRef);
        const bool wasZoomed = (existing != g_state.workspaces.end()) && (existing->second.overview || existing->second.manualScale < 0.999f);

        bool want = wasZoomed;
        if (op == "on")
            want = true;
        else if (op == "off")
            want = false;
        else
            want = !wasZoomed;

        // Do not open overview underneath an active special workspace.
        if (want && mon->m_activeSpecialWorkspace)
            return false;

        releaseAllForwardedButtons();
        resetPanState();
        resetVerticalScrollState();
        g_state.clickTracker = {};

        // Cleanly dismiss opposing jump mode unless cmdJump itself is auto-opening overview right now.
        if (g_state.jump.active && !(want && g_state.jump.autoOpenedOverview && g_state.jump.monitorId == mon->m_id))
            cancelJump(false);

        // Cleanly tear down any active multi-workspace grid (including scheduling cleanup on a previous grid monitor).
        if (g_state.grid.active && (want || g_state.grid.monitorId == mon->m_id))
            resetGridState(g_state.grid.monitorId != mon->m_id);

        auto& st    = g_state.workspaces[wsRef];
        st.overview = want;
        if (!want)
            st.manualScale = 1.0f;

        if (!want)
            syncWorkspaceLayout(ws);
        startWorkspaceTransformAnim(ws, mon, st, !want);
        markMonitorDirty(mon->m_id);
        scheduleCleanupFrames(mon, 2);
        return want;
    }

    bool cmdOverviewWorkspaces(const std::string& op, const PHLMONITOR& targetMon) {
        PHLMONITOR mon = targetMon ? targetMon : activeMonitor();
        if (!targetMon && (op == "off" || op == "disable") && g_state.grid.active && g_state.grid.monitorId != MONITOR_INVALID) {
            if (auto gridMon = findMonitorById(g_state.grid.monitorId))
                mon = gridMon;
        }
        if (!mon)
            return false;

        const bool wasActiveHere = g_state.grid.active && g_state.grid.monitorId == mon->m_id;
        bool       want          = wasActiveHere;
        if (op == "on" || op == "enable")
            want = true;
        else if (op == "off" || op == "disable")
            want = false;
        else
            want = !wasActiveHere;

        // Do not open workspace grid underneath an active special workspace.
        if (want && mon->m_activeSpecialWorkspace)
            return false;

        releaseAllForwardedButtons();
        resetPanState();
        resetVerticalScrollState();
        g_state.clickTracker = {};

        // Cleanly dismiss opposing jump mode unless cmdJump itself is auto-opening grid right now.
        if (g_state.jump.active && !(want && g_state.jump.autoOpenedGrid && g_state.jump.monitorId == mon->m_id))
            cancelJump(false);

        const MONITORID prevGridMonId = g_state.grid.monitorId;
        const bool      wasGridActive = g_state.grid.active;

        if (want) {
            if (wasGridActive && prevGridMonId != MONITOR_INVALID && prevGridMonId != mon->m_id)
                resetGridState(true);

            // Reset opposing single-workspace overview state on this monitor cleanly.
            if (const auto activeWs = mon->m_activeWorkspace) {
                if (auto it = g_state.workspaces.find(wsKey(activeWs)); it != g_state.workspaces.end()) {
                    it->second.overview    = false;
                    it->second.manualScale = 1.0f;
                    it->second.curScale    = 1.0f;
                    it->second.curTranslate = {0.0, 0.0};
                    it->second.animating   = false;
                    g_state.workspaces.erase(it);
                }
            }

            g_state.grid.active            = true;
            g_state.grid.monitorId         = mon->m_id;
            g_state.grid.hoveredTile       = -1;
            g_state.grid.openTime          = std::chrono::steady_clock::now();
            g_state.grid.animating         = true;
            g_state.grid.firstFramePending = true;
            g_state.grid.curScale          = 0.94f;
            g_state.grid.curAlpha          = 0.15f;
            markGridDirty(true);
            rebuildWorkspaceGrid(mon);
            markMonitorDirty(mon->m_id);
            scheduleCleanupFrames(mon, 2);
        } else {
            resetGridState(false);
            if (wasGridActive && prevGridMonId != MONITOR_INVALID && prevGridMonId != mon->m_id) {
                if (auto prevMon = findMonitorById(prevGridMonId)) {
                    syncWorkspaceLayout(prevMon->m_activeWorkspace);
                    markMonitorDirty(prevMon->m_id);
                    scheduleCleanupFrames(prevMon, 3);
                }
            }
            syncWorkspaceLayout(mon->m_activeWorkspace);
            markMonitorDirty(mon->m_id);
            scheduleCleanupFrames(mon, 3);
        }
        return want;
    }

    float cmdScaleWorkspace(const std::string& op, float value) {
        const auto mon = activeMonitor();
        const auto ws  = mon ? mon->m_activeWorkspace : nullptr;
        if (!mon || !ws || ws->type() == Workspace::eWorkspaceType::SPECIAL)
            return 1.0f;
        if (op != "reset" && mon->m_activeSpecialWorkspace)
            return 1.0f;
        if (op != "reset" && !std::isfinite(value))
            return 1.0f;

        if (g_state.grid.active && g_state.grid.monitorId == mon->m_id)
            resetGridState(false);

        auto& st = g_state.workspaces[wsKey(ws)];
        if (op == "reset") {
            st.overview    = false;
            st.manualScale = 1.0f;
        } else if (op == "exact") {
            st.overview    = false;
            st.manualScale = std::clamp(value, 0.15f, 1.0f);
        } else if (op == "incr" || op == "increment") {
            const float base = st.overview ? st.curScale : st.manualScale;
            st.overview      = false;
            st.manualScale   = std::clamp(std::round((base + value) * 20.0f) / 20.0f, 0.15f, 1.0f);
        }

        const bool exiting = (st.manualScale >= 0.999f && !st.overview);
        if (exiting)
            syncWorkspaceLayout(ws);
        startWorkspaceTransformAnim(ws, mon, st, exiting);
        markMonitorDirty(mon->m_id);
        scheduleCleanupFrames(mon, 2);
        notifyUser(std::format("Papyrus: workspace scale {:.0f}%", st.targetScale * 100.0f));
        return st.targetScale;
    }

    float cmdScaleContent(const std::string& op, float value) {
        const auto w = Desktop::focusState()->window();
        if (!w)
            return 1.0f;
        return setContentScale(w, op, value);
    }

    void cancelJump(bool restoreView) {
        if (!g_state.jump.active)
            return;

        const auto monId              = g_state.jump.monitorId;
        const bool autoOpenedOverview = g_state.jump.autoOpenedOverview;
        const bool autoOpenedGrid     = g_state.jump.autoOpenedGrid;
        const auto originWs           = g_state.jump.originWorkspace.lock();

        g_state.jump.active             = false;
        g_state.jump.mode               = eJumpMode::NONE;
        g_state.jump.monitorId          = MONITOR_INVALID;
        g_state.jump.typedPrefix.clear();
        g_state.jump.targets.clear();
        g_state.jump.originWorkspace.reset();
        g_state.jump.autoOpenedOverview = false;
        g_state.jump.autoOpenedGrid     = false;

        if (restoreView) {
            if (autoOpenedGrid && g_state.grid.active && g_state.grid.monitorId == monId)
                resetGridState(false);

            if (autoOpenedOverview && originWs && originWs->type() != Workspace::eWorkspaceType::SPECIAL) {
                if (auto it = g_state.workspaces.find(wsKey(originWs)); it != g_state.workspaces.end()) {
                    it->second.overview    = false;
                    it->second.manualScale = 1.0f;
                    PHLMONITOR origMon     = originWs->m_monitor.lock();
                    if (!origMon)
                        origMon = findMonitorById(monId);
                    if (origMon)
                        startWorkspaceTransformAnim(originWs, origMon, it->second, true);
                }
            }
            if (originWs)
                syncWorkspaceLayout(originWs);
        }

        if (auto mon = findMonitorById(monId))
            scheduleCleanupFrames(mon, 3);
        damageMonitorById(monId);
    }

    bool cmdJump(const std::string& mode) {
        if (mode == "cancel" || mode == "off") {
            cancelJump(true);
            return false;
        }

        const auto mon = activeMonitor();
        const auto ws  = activeWorkspaceForMonitor(mon);
        if (!mon || !ws)
            return false;

        const bool onSpecial = (ws->type() == Workspace::eWorkspaceType::SPECIAL);
        if (onSpecial && (mode == "workspaces" || mode == "all"))
            return false;

        if (g_state.jump.active)
            cancelJump(true);

        releaseAllForwardedButtons();
        resetPanState();
        pruneDeadWorkflowIds();

        g_state.jump.active             = true;
        g_state.jump.monitorId          = mon->m_id;
        g_state.jump.originWorkspace    = ws;
        g_state.jump.typedPrefix.clear();
        g_state.jump.autoOpenedOverview = false;
        g_state.jump.autoOpenedGrid     = false;

        if (mode == "workspaces") {
            g_state.jump.mode = eJumpMode::WORKSPACES;
            if (!g_state.grid.active || g_state.grid.monitorId != mon->m_id) {
                g_state.jump.autoOpenedGrid = true;
                cmdOverviewWorkspaces("on", mon);
            }
        } else if (mode == "all") {
            g_state.jump.mode = eJumpMode::ALL;
            if (!g_state.grid.active || g_state.grid.monitorId != mon->m_id) {
                g_state.jump.autoOpenedGrid = true;
                cmdOverviewWorkspaces("on", mon);
            }
        } else if (mode == "floating") {
            g_state.jump.mode = eJumpMode::FLOATING;
        } else if (mode == "tabs") {
            g_state.jump.mode = eJumpMode::TABS;
            if (!onSpecial && !isWorkspaceZoomed(ws)) {
                if (auto* algo = findAlgoForWorkspace(ws)) {
                    const CBox workBox   = mon->logicalBoxMinusReserved();
                    bool       offscreen = false;
                    for (const auto& bar : algo->tabBars()) {
                        if (bar.barRect.x < workBox.x - 4.0 || bar.barRect.y < workBox.y - 4.0 ||
                            bar.barRect.x + bar.barRect.w > workBox.x + workBox.width + 4.0 ||
                            bar.barRect.y + bar.barRect.h > workBox.y + workBox.height + 4.0) {
                            offscreen = true;
                            break;
                        }
                    }
                    if (offscreen) {
                        g_state.jump.autoOpenedOverview = true;
                        cmdOverview("on", mon);
                    }
                }
            }
        } else if (mode == "trailmark") {
            g_state.jump.mode = eJumpMode::TRAILMARK;
            if (!onSpecial) {
                bool needsGrid = false;
                for (const auto& w : Desktop::windowState()->windows()) {
                    if (!w || !w->mapped() || windowOnSpecialWorkspace(w))
                        continue;
                    if (!isWindowInActiveTrail(w->metadata().stableID()))
                        continue;
                    if (w->m_workspace != ws && windowPresentationWorkspace(w) != ws) {
                        needsGrid = true;
                        break;
                    }
                }
                if (needsGrid) {
                    g_state.jump.autoOpenedGrid = true;
                    cmdOverviewWorkspaces("on", mon);
                } else if (!isWorkspaceZoomed(ws)) {
                    g_state.jump.autoOpenedOverview = true;
                    cmdOverview("on", mon);
                }
            }
        } else {
            g_state.jump.mode = (mode == "tiling") ? eJumpMode::TILING : eJumpMode::WINDOWS;
            if (!onSpecial && !isWorkspaceZoomed(ws)) {
                const auto bounds    = computeWorkspaceBoundsLocal(ws, mon);
                const CBox workBox   = mon->logicalBoxMinusReserved();
                const auto wPos      = workBox.pos() - mon->m_position;
                const auto wSz       = workBox.size();
                const bool offscreen =
                    bounds.valid && (bounds.minPt.x < wPos.x - 4.0 || bounds.minPt.y < wPos.y - 4.0 || bounds.maxPt.x > wPos.x + wSz.x + 4.0 || bounds.maxPt.y > wPos.y + wSz.y + 4.0);
                if (offscreen) {
                    g_state.jump.autoOpenedOverview = true;
                    cmdOverview("on", mon);
                }
            }
        }

        rebuildJumpTargets(mon);
        if (g_state.jump.targets.empty()) {
            cancelJump(true);
            return false;
        }

        markMonitorDirty(mon->m_id);
        Monitor::Damage::monitor(mon);
        return true;
    }

} // namespace Papyrus

APICALL EXPORT std::string PLUGIN_API_VERSION() {
    return HYPRLAND_API_VERSION;
}

APICALL EXPORT PLUGIN_DESCRIPTION_INFO PLUGIN_INIT(HANDLE handle) {
    Papyrus::g_state.handle = handle;

    const std::string serverHash = __hyprland_api_get_hash();
    const std::string clientHash = __hyprland_api_get_client_hash();
    if (serverHash != clientHash) {
        HyprlandAPI::addNotification(handle, "[papyrus] Hyprland ABI hash mismatch; rebuild papyrus against current Hyprland.", CHyprColor{1.0f, 0.35f, 0.2f, 1.0f}, 5000);
        Papyrus::g_state.handle = nullptr;
        throw std::runtime_error("[papyrus] Version mismatch");
    }

    bool                     committed      = false;
    bool                     regPapyrus     = false;
    bool                     regPapyrusTree = false;
    bool                     regLeftscroll  = false;
    bool                     hooksRender    = false;
    bool                     hooksInput     = false;
    std::vector<std::string> regLuaNames;

    Hyprutils::Utils::CScopeGuard rollback([&] {
        if (committed)
            return;
        Papyrus::g_state.onWindowActive.reset();
        Papyrus::g_state.onWindowDestroy.reset();
        Papyrus::g_state.onWindowClose.reset();
        Papyrus::g_state.onWorkspaceRemoved.reset();
        Papyrus::g_state.onMonitorRemoved.reset();
        Papyrus::g_state.onMonitorDestroy.reset();
        Papyrus::g_state.onConfigReloaded.reset();
        Papyrus::g_state.onSubmap.reset();

        if (hooksInput)
            Papyrus::removeInputHooks();
        if (hooksRender)
            Papyrus::removeRenderHooks();

        Papyrus::destroyUsXkbCache();

        for (auto it = regLuaNames.rbegin(); it != regLuaNames.rend(); ++it)
            HyprlandAPI::removeLuaFunction(handle, "papyrus", *it);
        if (regLeftscroll)
            HyprlandAPI::removeAlgo(handle, "leftscroll");
        if (regPapyrusTree)
            HyprlandAPI::removeAlgo(handle, "papyrus-tree");
        if (regPapyrus)
            HyprlandAPI::removeAlgo(handle, "papyrus");

        Papyrus::g_state.cfg    = {};
        Papyrus::g_state.handle = nullptr;
    });

    auto& cfg             = Papyrus::g_state.cfg;
    cfg.defaultWidth      = makeShared<Config::Values::CFloatValue>("plugin:papyrus:default_width", "Default column width fraction", 0.43f, Config::Values::SFloatValueOptions{.min = 0.1f, .max = 1.0f});
    cfg.defaultHeight     = makeShared<Config::Values::CFloatValue>("plugin:papyrus:default_height", "Default stacked vertical height fraction", 1.0f, Config::Values::SFloatValueOptions{.min = 0.15f, .max = 1.0f});
    cfg.widths            = makeShared<Config::Values::CStringValue>("plugin:papyrus:widths", "CSV column width presets", "0.333,0.43,0.5,0.667,0.8,1.0");
    cfg.heights           = makeShared<Config::Values::CStringValue>("plugin:papyrus:heights", "CSV vertical window height presets", "0.333,0.5,0.667,0.8,1.0");
    cfg.centerHorizIfFits  = makeShared<Config::Values::CBoolValue>("plugin:papyrus:center_horizontal_if_fits", "Center horizontal strip when it fits in viewport", false);
    cfg.centerVertIfFits   = makeShared<Config::Values::CBoolValue>("plugin:papyrus:center_vertical_if_fits", "Center vertical strip when it fits in viewport", false);
    cfg.maximizeIfSingle   = makeShared<Config::Values::CBoolValue>("plugin:papyrus:maximize_if_single", "Maximize solo window to 1.0 width", false);
    cfg.alignResetAuto     = makeShared<Config::Values::CBoolValue>("plugin:papyrus:align_reset_auto", "Reset sticky alignment on focus change", true);
    cfg.cycleSizeWrap      = makeShared<Config::Values::CBoolValue>("plugin:papyrus:cycle_size_wrap", "Wrap cycle_size across preset ends", true);
    cfg.wrapFocus          = makeShared<Config::Values::CBoolValue>("plugin:papyrus:wrap_focus", "Wrap focus across strip ends", false);
    cfg.verticalScrollStep  = makeShared<Config::Values::CFloatValue>("plugin:papyrus:vertical_scroll_step", "Vertical stack smooth glide step fraction of viewport height", 0.25f, Config::Values::SFloatValueOptions{.min = 0.05f, .max = 1.0f});
    cfg.verticalScrollSpeed = makeShared<Config::Values::CFloatValue>("plugin:papyrus:vertical_scroll_speed", "Continuous vertical stack hold scroll speed (viewport heights per second)", 0.85f, Config::Values::SFloatValueOptions{.min = 0.15f, .max = 3.0f});
    cfg.notifications     = makeShared<Config::Values::CBoolValue>("plugin:papyrus:notifications", "Show concise HUD notifications", true);
    cfg.padding           = makeShared<Config::Values::CFloatValue>("plugin:papyrus:padding", "Overview outer padding fraction", 0.04f, Config::Values::SFloatValueOptions{.min = 0.0f, .max = 0.25f});
    cfg.exitOnClick       = makeShared<Config::Values::CBoolValue>("plugin:papyrus:exit_on_click", "Exit overview immediately on single click", false);
    cfg.animSpeed         = makeShared<Config::Values::CFloatValue>("plugin:papyrus:anim_speed", "Overview zoom animation speed (higher = snappier)", 24.0f, Config::Values::SFloatValueOptions{.min = 2.0f, .max = 100.0f});
    cfg.animDurationMs    = makeShared<Config::Values::CIntValue>("plugin:papyrus:anim_duration_ms", "Optional exact uniform Overview/Grid animation duration in ms (0 = derive from anim_speed)", 0, Config::Values::SIntValueOptions{.min = 0, .max = 2000});
    cfg.showIndicators    = makeShared<Config::Values::CBoolValue>("plugin:papyrus:show_indicators", "Render top indicator bar, selection highlight, and trailmark dots", true);
    cfg.jumpKeys          = makeShared<Config::Values::CStringValue>("plugin:papyrus:jump_labels_keys", "Alphabet for on-canvas jump labels", "asdfghjklqwertyuiopzxcvbnm");
    cfg.jumpFont          = makeShared<Config::Values::CStringValue>("plugin:papyrus:jump_font", "Font family for jump badges and workspace headers", "Sans");
    cfg.jumpBgColor       = makeShared<Config::Values::CColorValue>("plugin:papyrus:jump_bg_color", "Jump badge background ARGB color", 0xEE181926);
    cfg.jumpFgColor       = makeShared<Config::Values::CColorValue>("plugin:papyrus:jump_fg_color", "Jump badge text ARGB color", 0xFFCAD3F5);
    cfg.jumpBorderColor   = makeShared<Config::Values::CColorValue>("plugin:papyrus:jump_border_color", "Jump badge border ARGB color", 0xFF8AADF4);
    cfg.indicatorColor    = makeShared<Config::Values::CColorValue>("plugin:papyrus:indicator_color", "Top indicator bar ARGB color", 0xEE8AADF4);
    cfg.selectionColor    = makeShared<Config::Values::CColorValue>("plugin:papyrus:selection_color", "Selected window border highlight ARGB color", 0xFFC6A0F6);
    cfg.trailmarkColor    = makeShared<Config::Values::CColorValue>("plugin:papyrus:trailmark_color", "Trailmark corner dot ARGB color", 0xFFA6DA95);

    // Integrated hy3 tree, tab bar & autotile config values
    cfg.nodeCollapsePolicy = makeShared<Config::Values::CIntValue>("plugin:papyrus:node_collapse_policy", "Nested group collapse policy (0=remove, 1=keep, 2=keep if parent tabbed)", 2, Config::Values::SIntValueOptions{.min = 0, .max = 2});
    cfg.groupInset         = makeShared<Config::Values::CIntValue>("plugin:papyrus:group_inset", "Single-child split group inset indicator (px)", 10, Config::Values::SIntValueOptions{.min = 0, .max = 64});
    cfg.tabFirstWindow     = makeShared<Config::Values::CBoolValue>("plugin:papyrus:tab_first_window", "Wrap first window on a workspace in a tab group", false);

    cfg.tabsHeight         = makeShared<Config::Values::CIntValue>("plugin:papyrus:tabs:height", "Tab bar height (px)", 22, Config::Values::SIntValueOptions{.min = 6, .max = 64});
    cfg.tabsWidthRatio       = makeShared<Config::Values::CFloatValue>("plugin:papyrus:tabs:width_ratio", "Fraction of window width covered by the top tab bar", 1.0f, Config::Values::SFloatValueOptions{.min = 0.1f, .max = 1.0f});
    cfg.tabsCenterBar        = makeShared<Config::Values::CBoolValue>("plugin:papyrus:tabs:center_bar", "Center the top tab bar horizontally when width_ratio < 1.0", true);
    cfg.tabsNestedWidthDecay = makeShared<Config::Values::CFloatValue>("plugin:papyrus:tabs:nested_width_decay", "Width multiplier applied to each nested inner tab bar depth", 0.82f, Config::Values::SFloatValueOptions{.min = 0.5f, .max = 1.0f});
    cfg.tabsPadding        = makeShared<Config::Values::CIntValue>("plugin:papyrus:tabs:padding", "Vertical padding below tab bar (px)", 6, Config::Values::SIntValueOptions{.min = 0, .max = 32});
    cfg.tabsPaddingHoriz   = makeShared<Config::Values::CIntValue>("plugin:papyrus:tabs:padding_horizontal", "Horizontal gap between tabs (-1 uses padding)", -1, Config::Values::SIntValueOptions{.min = -1, .max = 32});
    cfg.tabsPaddingOuter   = makeShared<Config::Values::CBoolValue>("plugin:papyrus:tabs:padding_outer", "Add outer horizontal padding on tab bar edges", true);
    cfg.tabsRadius         = makeShared<Config::Values::CIntValue>("plugin:papyrus:tabs:radius", "Tab segment corner radius (px)", 6, Config::Values::SIntValueOptions{.min = 0, .max = 24});
    cfg.tabsBorderWidth    = makeShared<Config::Values::CIntValue>("plugin:papyrus:tabs:border_width", "Tab segment border width (px)", 2, Config::Values::SIntValueOptions{.min = 0, .max = 8});
    cfg.tabsRenderText     = makeShared<Config::Values::CBoolValue>("plugin:papyrus:tabs:render_text", "Render window titles inside tab segments", false);
    cfg.tabsTextCenter     = makeShared<Config::Values::CBoolValue>("plugin:papyrus:tabs:text_center", "Center tab title text", true);
    cfg.tabsTextFont       = makeShared<Config::Values::CStringValue>("plugin:papyrus:tabs:text_font", "Font family for tab bar titles", "Sans");
    cfg.tabsTextHeight     = makeShared<Config::Values::CIntValue>("plugin:papyrus:tabs:text_height", "Tab title text height (pt)", 8, Config::Values::SIntValueOptions{.min = 6, .max = 32});
    cfg.tabsTextPadding    = makeShared<Config::Values::CIntValue>("plugin:papyrus:tabs:text_padding", "Tab title horizontal padding (px)", 3, Config::Values::SIntValueOptions{.min = 0, .max = 24});
    cfg.tabsOpacity        = makeShared<Config::Values::CFloatValue>("plugin:papyrus:tabs:opacity", "Tab bar opacity multiplier", 1.0f, Config::Values::SFloatValueOptions{.min = 0.0f, .max = 1.0f});

    cfg.tabsColActive             = makeShared<Config::Values::CColorValue>("plugin:papyrus:tabs:colors:active", "Active tab fill color", 0x558AADF4);
    cfg.tabsColActiveBorder       = makeShared<Config::Values::CColorValue>("plugin:papyrus:tabs:colors:active_border", "Active tab border color", 0xEE8AADF4);
    cfg.tabsColActiveText         = makeShared<Config::Values::CColorValue>("plugin:papyrus:tabs:colors:active_text", "Active tab text color", 0xFFCAD3F5);
    cfg.tabsColActiveAltMon       = makeShared<Config::Values::CColorValue>("plugin:papyrus:tabs:colors:active_alt_monitor", "Active tab fill on unfocused monitor", 0x40606060);
    cfg.tabsColActiveAltMonBorder = makeShared<Config::Values::CColorValue>("plugin:papyrus:tabs:colors:active_alt_monitor_border", "Active tab border on unfocused monitor", 0xEE808080);
    cfg.tabsColActiveAltMonText   = makeShared<Config::Values::CColorValue>("plugin:papyrus:tabs:colors:active_alt_monitor_text", "Active tab text on unfocused monitor", 0xFFCAD3F5);
    cfg.tabsColFocused            = makeShared<Config::Values::CColorValue>("plugin:papyrus:tabs:colors:focused", "Focused tab fill in unfocused container", 0x60494D64);
    cfg.tabsColFocusedBorder      = makeShared<Config::Values::CColorValue>("plugin:papyrus:tabs:colors:focused_border", "Focused tab border in unfocused container", 0xCC6E738D);
    cfg.tabsColFocusedText        = makeShared<Config::Values::CColorValue>("plugin:papyrus:tabs:colors:focused_text", "Focused tab text in unfocused container", 0xFFB8C0E0);
    cfg.tabsColInactive           = makeShared<Config::Values::CColorValue>("plugin:papyrus:tabs:colors:inactive", "Inactive tab fill color", 0x40363A4F);
    cfg.tabsColInactiveBorder     = makeShared<Config::Values::CColorValue>("plugin:papyrus:tabs:colors:inactive_border", "Inactive tab border color", 0xAA5B6078);
    cfg.tabsColInactiveText       = makeShared<Config::Values::CColorValue>("plugin:papyrus:tabs:colors:inactive_text", "Inactive tab text color", 0xFFA5ADCB);
    cfg.tabsColUrgent             = makeShared<Config::Values::CColorValue>("plugin:papyrus:tabs:colors:urgent", "Urgent tab fill color", 0x66ED8796);
    cfg.tabsColUrgentBorder       = makeShared<Config::Values::CColorValue>("plugin:papyrus:tabs:colors:urgent_border", "Urgent tab border color", 0xEEED8796);
    cfg.tabsColUrgentText         = makeShared<Config::Values::CColorValue>("plugin:papyrus:tabs:colors:urgent_text", "Urgent tab text color", 0xFFFFFFFF);
    cfg.tabsColLocked             = makeShared<Config::Values::CColorValue>("plugin:papyrus:tabs:colors:locked", "Locked tab fill color", 0x55EED49F);
    cfg.tabsColLockedBorder       = makeShared<Config::Values::CColorValue>("plugin:papyrus:tabs:colors:locked_border", "Locked tab border color", 0xEEEED49F);
    cfg.tabsColLockedText         = makeShared<Config::Values::CColorValue>("plugin:papyrus:tabs:colors:locked_text", "Locked tab text color", 0xFFCAD3F5);
    cfg.tabsColConsecutiveAccents = makeShared<Config::Values::CStringValue>("plugin:papyrus:tabs:colors:consecutive_accents", "CSV hex RGB accents for consecutive tabs (index >= 1)", "");

    cfg.autotileEnable        = makeShared<Config::Values::CBoolValue>("plugin:papyrus:autotile:enable", "Enable hy3-style autotiling splits", true);
    cfg.autotileEphemeral     = makeShared<Config::Values::CBoolValue>("plugin:papyrus:autotile:ephemeral_groups", "Make autotile-created groups ephemeral", true);
    cfg.autotileTriggerW      = makeShared<Config::Values::CIntValue>("plugin:papyrus:autotile:trigger_width", "Auto-split vertically below width (px; -1=never, 0=always)", 600, Config::Values::SIntValueOptions{.min = -1, .max = 8192});
    cfg.autotileTriggerH      = makeShared<Config::Values::CIntValue>("plugin:papyrus:autotile:trigger_height", "Auto-split horizontally below height (px; -1=never, 0=always)", 200, Config::Values::SIntValueOptions{.min = -1, .max = 8192});
    cfg.autotileWorkspaces    = makeShared<Config::Values::CStringValue>("plugin:papyrus:autotile:workspaces", "Workspace filter for autotile (all, 4,5,6, or not:1,2,3)", "all");
    cfg.autotileScrollingRoot = makeShared<Config::Values::CBoolValue>("plugin:papyrus:autotile:scrolling_root", "Allow autotile on scrolling root columns", false);

    // Integrated Niri-inspired leftscroll config values
    cfg.leftscrollDefaultWidth = makeShared<Config::Values::CFloatValue>("plugin:papyrus:leftscroll:default_width", "Default new column width fraction", 0.4f, Config::Values::SFloatValueOptions{.min = 0.05f, .max = 1.0f});
    cfg.leftscrollMinWidth     = makeShared<Config::Values::CFloatValue>("plugin:papyrus:leftscroll:min_width", "Minimum column width fraction", 0.1f, Config::Values::SFloatValueOptions{.min = 0.05f, .max = 1.0f});
    cfg.leftscrollMaxWidth     = makeShared<Config::Values::CFloatValue>("plugin:papyrus:leftscroll:max_width", "Maximum column width fraction", 1.0f, Config::Values::SFloatValueOptions{.min = 0.05f, .max = 1.0f});
    cfg.leftscrollWidthStep    = makeShared<Config::Values::CFloatValue>("plugin:papyrus:leftscroll:width_step", "Column width step for resize +/-", 0.05f, Config::Values::SFloatValueOptions{.min = 0.01f, .max = 0.5f});
    cfg.leftscrollWidths       = makeShared<Config::Values::CStringValue>("plugin:papyrus:leftscroll:widths", "CSV column width presets for resize +conf/-conf", "0.333,0.5,0.667,1.0");
    cfg.leftscrollWrapFocus    = makeShared<Config::Values::CBoolValue>("plugin:papyrus:leftscroll:wrap_focus", "Wrap focus across strip and column ends", false);
    cfg.leftscrollFallbackGaps = makeShared<Config::Values::CIntValue>("plugin:papyrus:leftscroll:fallback_gaps", "Fallback gap width (px) when general:gaps_in is unavailable", 4, Config::Values::SIntValueOptions{.min = 0, .max = 128});

    auto regCfg = [&](const auto& v) {
        if (!v || !HyprlandAPI::addConfigValueV2(handle, v)) {
            Papyrus::hyprLogger()->log(Log::ERR, "papyrus", "[papyrus] Failed to register config value '{}'", v ? v->name() : "<null>");
            throw std::runtime_error("[papyrus] Failed to register config value");
        }
    };
    regCfg(cfg.defaultWidth);
    regCfg(cfg.defaultHeight);
    regCfg(cfg.widths);
    regCfg(cfg.heights);
    regCfg(cfg.centerHorizIfFits);
    regCfg(cfg.centerVertIfFits);
    regCfg(cfg.maximizeIfSingle);
    regCfg(cfg.alignResetAuto);
    regCfg(cfg.cycleSizeWrap);
    regCfg(cfg.wrapFocus);
    regCfg(cfg.verticalScrollStep);
    regCfg(cfg.verticalScrollSpeed);
    regCfg(cfg.notifications);
    regCfg(cfg.padding);
    regCfg(cfg.exitOnClick);
    regCfg(cfg.animSpeed);
    regCfg(cfg.animDurationMs);
    regCfg(cfg.showIndicators);
    regCfg(cfg.jumpKeys);
    regCfg(cfg.jumpFont);
    regCfg(cfg.jumpBgColor);
    regCfg(cfg.jumpFgColor);
    regCfg(cfg.jumpBorderColor);
    regCfg(cfg.indicatorColor);
    regCfg(cfg.selectionColor);
    regCfg(cfg.trailmarkColor);
    regCfg(cfg.nodeCollapsePolicy);
    regCfg(cfg.groupInset);
    regCfg(cfg.tabFirstWindow);
    regCfg(cfg.tabsHeight);
    regCfg(cfg.tabsWidthRatio);
    regCfg(cfg.tabsCenterBar);
    regCfg(cfg.tabsNestedWidthDecay);
    regCfg(cfg.tabsPadding);
    regCfg(cfg.tabsPaddingHoriz);
    regCfg(cfg.tabsPaddingOuter);
    regCfg(cfg.tabsRadius);
    regCfg(cfg.tabsBorderWidth);
    regCfg(cfg.tabsRenderText);
    regCfg(cfg.tabsTextCenter);
    regCfg(cfg.tabsTextFont);
    regCfg(cfg.tabsTextHeight);
    regCfg(cfg.tabsTextPadding);
    regCfg(cfg.tabsOpacity);
    regCfg(cfg.tabsColActive);
    regCfg(cfg.tabsColActiveBorder);
    regCfg(cfg.tabsColActiveText);
    regCfg(cfg.tabsColActiveAltMon);
    regCfg(cfg.tabsColActiveAltMonBorder);
    regCfg(cfg.tabsColActiveAltMonText);
    regCfg(cfg.tabsColFocused);
    regCfg(cfg.tabsColFocusedBorder);
    regCfg(cfg.tabsColFocusedText);
    regCfg(cfg.tabsColInactive);
    regCfg(cfg.tabsColInactiveBorder);
    regCfg(cfg.tabsColInactiveText);
    regCfg(cfg.tabsColUrgent);
    regCfg(cfg.tabsColUrgentBorder);
    regCfg(cfg.tabsColUrgentText);
    regCfg(cfg.tabsColLocked);
    regCfg(cfg.tabsColLockedBorder);
    regCfg(cfg.tabsColLockedText);
    regCfg(cfg.tabsColConsecutiveAccents);
    regCfg(cfg.autotileEnable);
    regCfg(cfg.autotileEphemeral);
    regCfg(cfg.autotileTriggerW);
    regCfg(cfg.autotileTriggerH);
    regCfg(cfg.autotileWorkspaces);
    regCfg(cfg.autotileScrollingRoot);
    regCfg(cfg.leftscrollDefaultWidth);
    regCfg(cfg.leftscrollMinWidth);
    regCfg(cfg.leftscrollMaxWidth);
    regCfg(cfg.leftscrollWidthStep);
    regCfg(cfg.leftscrollWidths);
    regCfg(cfg.leftscrollWrapFocus);
    regCfg(cfg.leftscrollFallbackGaps);

    // Register all three native tiled layout algorithms: `papyrus` (2D Tree-in-Strip), `papyrus-tree` (Fixed-Viewport i3/hy3), and `leftscroll` (Niri 1D left-aligned).
    if (!HyprlandAPI::addTiledAlgo(handle, "papyrus", &typeid(Papyrus::CPapyrusAlgorithm), [] { return makeUnique<Papyrus::CPapyrusAlgorithm>(Papyrus::eWorkspaceMode::Scrolling); })) {
        HyprlandAPI::addNotification(handle, "[papyrus] Failed to register tiled layout algorithm 'papyrus'.", CHyprColor{1.0f, 0.3f, 0.2f, 1.0f}, 5000);
        throw std::runtime_error("[papyrus] Failed to register papyrus algorithm");
    }
    regPapyrus = true;

    if (!HyprlandAPI::addTiledAlgo(handle, "papyrus-tree", &typeid(Papyrus::CPapyrusTreeAlgorithm), [] { return makeUnique<Papyrus::CPapyrusTreeAlgorithm>(); })) {
        HyprlandAPI::addNotification(handle, "[papyrus] Failed to register tiled layout algorithm 'papyrus-tree'.", CHyprColor{1.0f, 0.3f, 0.2f, 1.0f}, 5000);
        throw std::runtime_error("[papyrus] Failed to register papyrus-tree algorithm");
    }
    regPapyrusTree = true;

    if (!HyprlandAPI::addTiledAlgo(handle, "leftscroll", &typeid(Papyrus::CLeftscrollAlgorithm), [] { return makeUnique<Papyrus::CLeftscrollAlgorithm>(); })) {
        HyprlandAPI::addNotification(handle, "[papyrus] Failed to register tiled layout algorithm 'leftscroll'.", CHyprColor{1.0f, 0.3f, 0.2f, 1.0f}, 5000);
        throw std::runtime_error("[papyrus] Failed to register leftscroll algorithm");
    }
    regLeftscroll = true;

    if (!Papyrus::installRenderHooks()) {
        HyprlandAPI::addNotification(handle, "[papyrus] Failed to hook Hyprland renderer.", CHyprColor{1.0f, 0.3f, 0.2f, 1.0f}, 5000);
        throw std::runtime_error("[papyrus] Failed to install render hooks");
    }
    hooksRender = true;

    Papyrus::installInputHooks();
    hooksInput = true;

    // Register Lua API: hl.plugin.papyrus.*
    regLuaNames.reserve(Papyrus::kLuaFunctions.size());
    for (const auto& [name, fn] : Papyrus::kLuaFunctions) {
        if (!HyprlandAPI::addLuaFunction(handle, "papyrus", name, fn)) {
            Papyrus::hyprLogger()->log(Log::ERR, "papyrus", "[papyrus] Failed to register Lua function 'hl.plugin.papyrus.{}'", name);
            throw std::runtime_error(std::format("[papyrus] Failed to register Lua function '{}'", name));
        }
        regLuaNames.emplace_back(name);
    }

    // Lifecycle & focus listeners.
    Papyrus::g_state.onSubmap = Event::bus()->m_events.keybinds.submap.listen([](const std::string& submap) {
        Papyrus::g_state.activeSubmap = submap;
        if (!submap.empty())
            Papyrus::resetVerticalScrollState();
    });

    Papyrus::g_state.onWindowActive = Event::bus()->m_events.window.active.listen([](PHLWINDOW w, Desktop::eFocusReason reason) {
        if (!w || !w->mapped())
            return;
        if (auto* algo = Papyrus::findAlgoForWorkspace(w->m_workspace))
            algo->onWindowFocused(w, reason);
        if (auto* ls = Papyrus::findLeftscrollForWorkspace(w->m_workspace))
            ls->onWindowFocused(w);
        if (Papyrus::g_state.grid.active) {
            Papyrus::markGridDirty(true);
            Papyrus::markMonitorDirty(Papyrus::g_state.grid.monitorId);
        }
        if (auto mon = w->m_monitor.lock())
            Papyrus::markMonitorDirty(mon->m_id);
        Papyrus::damageActiveMonitor();
    });

    Papyrus::g_state.onWindowDestroy = Event::bus()->m_events.window.destroy.listen([](PHLWINDOWREF wRef) {
        if (wRef.valid()) {
            if (const auto* rawW = wRef.get()) {
                const uint64_t sid = rawW->metadata().stableID();
                Papyrus::g_state.windowScales.erase(sid);
                Papyrus::g_state.managedHiddenWindows.erase(sid);
                Papyrus::g_state.workflow.onWindowDestroyed(sid);
            }
        }
        if (Papyrus::g_state.grid.active) {
            Papyrus::markGridDirty(true);
            Papyrus::markMonitorDirty(Papyrus::g_state.grid.monitorId);
        }
    });

    Papyrus::g_state.onWindowClose = Event::bus()->m_events.window.close.listen([](PHLWINDOW w) {
        if (w) {
            const uint64_t sid = w->metadata().stableID();
            Papyrus::g_state.windowScales.erase(sid);
            Papyrus::g_state.managedHiddenWindows.erase(sid);
            Papyrus::g_state.workflow.onWindowDestroyed(sid);
            if (Papyrus::g_state.vscroll.active && Papyrus::g_state.vscroll.ws.lock() == w->m_workspace)
                Papyrus::resetVerticalScrollState();
        }
        Papyrus::pruneDeadWorkflowIds();
        if (Papyrus::g_state.grid.active) {
            Papyrus::markGridDirty(true);
            Papyrus::markMonitorDirty(Papyrus::g_state.grid.monitorId);
        }
        Papyrus::damageActiveMonitor();
    });

    Papyrus::g_state.onWorkspaceRemoved = Event::bus()->m_events.workspace.removed.listen([](PHLWORKSPACEREF wsRef) {
        if (Papyrus::hasWeakRef(wsRef)) {
            Papyrus::g_state.workspaces.erase(wsRef);
            Papyrus::g_state.algos.erase(wsRef);
            Papyrus::g_state.leftscrollAlgos.erase(wsRef);
            for (auto* algo : Papyrus::g_state.liveAlgos) {
                if (algo)
                    algo->clearRegisteredWs(wsRef);
            }
            for (auto* ls : Papyrus::g_state.liveLeftscrollAlgos) {
                if (ls)
                    ls->clearRegisteredWs(wsRef);
            }
            if (Papyrus::g_state.pan.active && Papyrus::hasWeakRef(Papyrus::g_state.pan.ws) && Papyrus::g_state.pan.ws == wsRef)
                Papyrus::resetPanState();
            if (Papyrus::g_state.vscroll.active && Papyrus::hasWeakRef(Papyrus::g_state.vscroll.ws) && Papyrus::g_state.vscroll.ws == wsRef)
                Papyrus::resetVerticalScrollState();
        }
        if (Papyrus::g_state.grid.active) {
            Papyrus::markGridDirty(true);
            Papyrus::markMonitorDirty(Papyrus::g_state.grid.monitorId);
        }
    });

    auto onMonitorGone = [](PHLMONITOR mon) {
        if (!mon)
            return;
        if (Papyrus::g_state.jump.active && Papyrus::g_state.jump.monitorId == mon->m_id)
            Papyrus::cancelJump(false);
        if (Papyrus::g_state.grid.active && Papyrus::g_state.grid.monitorId == mon->m_id)
            Papyrus::resetGridState(false);
        if (Papyrus::g_state.pan.active && Papyrus::g_state.pan.monitorId == mon->m_id)
            Papyrus::resetPanState();
        if (Papyrus::g_state.vscroll.active && Papyrus::g_state.vscroll.monitorId == mon->m_id)
            Papyrus::resetVerticalScrollState();
        Papyrus::g_state.cleanupFrames.erase(mon->m_id);
        Papyrus::g_state.monitorDirty.erase(mon->m_id);
    };
    Papyrus::g_state.onMonitorRemoved = Event::bus()->m_events.monitor.removed.listen(onMonitorGone);
    Papyrus::g_state.onMonitorDestroy = Event::bus()->m_events.monitor.destroyMon.listen(onMonitorGone);

    Papyrus::g_state.onConfigReloaded = Event::bus()->m_events.config.reloaded.listen([]() {
        // Snapshot pointers so refreshConfig()->ensureRegistered() cannot invalidate set iterators.
        std::vector<Papyrus::CPapyrusAlgorithm*> snapshot(Papyrus::g_state.liveAlgos.begin(), Papyrus::g_state.liveAlgos.end());
        for (auto* algo : snapshot) {
            if (algo && Papyrus::g_state.liveAlgos.contains(algo))
                algo->refreshConfig();
        }
        std::vector<Papyrus::CLeftscrollAlgorithm*> lsSnapshot(Papyrus::g_state.liveLeftscrollAlgos.begin(), Papyrus::g_state.liveLeftscrollAlgos.end());
        for (auto* ls : lsSnapshot) {
            if (ls && Papyrus::g_state.liveLeftscrollAlgos.contains(ls))
                ls->refreshConfig();
        }
        Papyrus::g_state.clearTextCache();
        if (Papyrus::g_state.grid.active)
            Papyrus::markGridDirty(true);
        if (Papyrus::g_state.jump.active) {
            if (auto jMon = Papyrus::findMonitorById(Papyrus::g_state.jump.monitorId)) {
                Papyrus::g_state.jump.typedPrefix.clear();
                Papyrus::rebuildJumpTargets(jMon);
                if (Papyrus::g_state.jump.targets.empty())
                    Papyrus::cancelJump(true);
            }
        }
        Papyrus::damageAllMonitors();
    });

    committed = true;
    return {"papyrus", "Unified 2D scrolling + hy3 recursive tree + Niri leftscroll layout (GPU overview, workspace grid, Stylix tab bars, jump labels, autotile, trails, selection, spaces)", "nix-dots", PAPYRUS_VERSION};
}

APICALL EXPORT void PLUGIN_EXIT() {
    HANDLE const handle = Papyrus::g_state.handle;

    // 1. Release any held forwarded pointer buttons and cancel all interactive views/modes.
    Papyrus::releaseAllForwardedButtons();
    Papyrus::resetPanState();
    Papyrus::resetVerticalScrollState();
    Papyrus::g_state.activeSubmap.clear();
    Papyrus::cancelJump(false);
    Papyrus::resetGridState(false);
    Papyrus::g_state.workspaces.clear();
    Papyrus::g_state.clickTracker   = {};
    Papyrus::g_state.inOverviewPass = false;
    Papyrus::g_state.inGridSubpass  = false;
    Papyrus::g_state.overviewWorkspace.reset();
    Papyrus::g_state.gridWorkspace.reset();

    // 2. Disconnect all event listeners and remove input + render hooks BEFORE restoring window sizes.
    Papyrus::g_state.onWindowActive.reset();
    Papyrus::g_state.onWindowDestroy.reset();
    Papyrus::g_state.onWindowClose.reset();
    Papyrus::g_state.onWorkspaceRemoved.reset();
    Papyrus::g_state.onMonitorRemoved.reset();
    Papyrus::g_state.onMonitorDestroy.reset();
    Papyrus::g_state.onConfigReloaded.reset();
    Papyrus::g_state.onSubmap.reset();
    Papyrus::removeInputHooks();
    Papyrus::removeRenderHooks();

    // 3. Restore content-scaled windows now that hkSendWindowSize is unhooked.
    for (const auto& w : Desktop::windowState()->windows()) {
        if (!w)
            continue;
        const uint64_t sid = w->metadata().stableID();
        if (Papyrus::g_state.windowScales.erase(sid) > 0) {
            if (auto surf = w->wlSurface())
                surf->m_fillIgnoreSmall = false;
            w->sendWindowSize(true);
            Monitor::Damage::window(w, true);
        }
    }
    Papyrus::g_state.windowScales.clear();

    // 4. Unhide ONLY windows tracked in managedHiddenWindows (never unhide native Hyprland group / monocle windows).
    {
        std::vector<Papyrus::CPapyrusAlgorithm*> algoSnap(Papyrus::g_state.liveAlgos.begin(), Papyrus::g_state.liveAlgos.end());
        for (auto* algo : algoSnap) {
            if (algo)
                algo->unhideAllManagedWindows();
        }
        if (!Papyrus::g_state.managedHiddenWindows.empty()) {
            const auto remaining = Papyrus::g_state.managedHiddenWindows;
            for (const auto& w : Desktop::windowState()->windows()) {
                if (!w)
                    continue;
                if (remaining.contains(w->metadata().stableID()))
                    Papyrus::setWindowManagedHidden(w, false);
            }
            Papyrus::g_state.managedHiddenWindows.clear();
        }
    }

    // 5. Remove registered tiled layout algorithms while g_state.cfg / liveAlgos / liveLeftscrollAlgos are still intact.
    if (handle) {
        HyprlandAPI::removeAlgo(handle, "leftscroll");
        HyprlandAPI::removeAlgo(handle, "papyrus-tree");
        HyprlandAPI::removeAlgo(handle, "papyrus");
    }

    // 6. Sweep any remaining monitorless workspaces still holding a plugin tiled algorithm before DSO unmap.
    for (const auto& ws : State::Workspace::state()->workspacesCopy()) {
        if (!ws)
            continue;
        const auto space = ws->space();
        const auto algo  = space ? space->algorithm() : nullptr;
        if (!algo)
            continue;
        if (Papyrus::isRawAlgoInPluginSets(algo->tiledAlgo().get()))
            algo->updateTiledAlgo(makeUnique<Layout::Tiled::CDwindleAlgorithm>());
    }

    // 7. Clear remaining plugin state, caches, US XKB fallback, Lua bindings, damage all monitors, and clear handle.
    Papyrus::g_state.algos.clear();
    Papyrus::g_state.liveAlgos.clear();
    Papyrus::g_state.leftscrollAlgos.clear();
    Papyrus::g_state.liveLeftscrollAlgos.clear();
    Papyrus::g_state.workflow = {};
    Papyrus::g_state.suppressFocusRingPush = false;
    Papyrus::g_state.cleanupFrames.clear();
    Papyrus::g_state.monitorDirty.clear();
    Papyrus::g_state.clearTextCache();
    Papyrus::releaseGridFramebuffers();
    Papyrus::g_state.cfg = {};
    Papyrus::destroyUsXkbCache();

    if (handle) {
        for (const auto& [name, _] : Papyrus::kLuaFunctions)
            HyprlandAPI::removeLuaFunction(handle, "papyrus", name);
    }

    Papyrus::damageAllMonitors();
    Papyrus::g_state.handle = nullptr;
}
