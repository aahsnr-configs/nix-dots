#include "PapyrusLayout.hpp"
#include "LeftscrollLayout.hpp"

extern "C" {
#include <lua.h>
#include <lauxlib.h>
}

#include <algorithm>
#include <cctype>
#include <cmath>
#include <format>
#include <sstream>
#include <string>

namespace __attribute__((visibility("hidden"))) Papyrus {

    SPluginState g_state;

    namespace {
        PHLMONITOR activeMonitor() {
            return Desktop::focusState()->monitor();
        }

        std::string trim(std::string s) {
            const auto first = s.find_first_not_of(" \t\r\n");
            if (first == std::string::npos)
                return {};
            const auto last = s.find_last_not_of(" \t\r\n");
            return s.substr(first, last - first + 1);
        }

        std::pair<std::string, std::string> splitFirst(const std::string& raw) {
            const auto s   = trim(raw);
            const auto sep = s.find_first_of(" \t");
            if (sep == std::string::npos)
                return {s, ""};
            return {s.substr(0, sep), trim(s.substr(sep + 1))};
        }

        std::vector<std::string> splitTokensCsv(const std::string& raw) {
            std::vector<std::string> out;
            std::string              cleaned = raw;
            for (char& ch : cleaned) {
                if (ch == ',')
                    ch = ' ';
            }
            std::istringstream iss(cleaned);
            std::string        tok;
            while (iss >> tok)
                out.push_back(tok);
            return out;
        }

        std::vector<double> parsePresetList(const std::string& csv, const std::vector<double>& fallback) {
            std::vector<double> out;
            std::stringstream   ss(csv);
            std::string         tok;
            while (std::getline(ss, tok, ',')) {
                tok = trim(tok);
                if (tok.empty())
                    continue;
                try {
                    const double v = std::stod(tok);
                    if (std::isfinite(v) && v >= 0.05 && v <= 1.0)
                        out.push_back(v);
                } catch (...) {}
            }
            return out.empty() ? fallback : out;
        }

        bool isAutotileWorkspaceAllowed(const PHLWORKSPACE& ws, const std::string& spec) {
            const std::string s = trim(spec);
            if (s.empty() || s == "all")
                return true;
            if (!ws)
                return true;

            bool        negate = false;
            std::string body   = s;
            if (body.starts_with("not:")) {
                negate = true;
                body   = trim(body.substr(4));
            }

            const auto        numId = ws->numberedID();
            const std::string name  = ws->displayName();
            const std::string addr  = ws->addressableName();

            bool matched = false;
            for (const auto& tok : splitTokensCsv(body)) {
                if (tok == name || tok == addr) {
                    matched = true;
                    break;
                }
                if (numId.has_value()) {
                    try {
                        if (std::stoll(tok) == sc<long long>(*numId)) {
                            matched = true;
                            break;
                        }
                    } catch (...) {}
                }
            }
            return negate ? !matched : matched;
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

        // Lua helpers for optional options tables (all plain-table lookups, safe against longjmp).
        bool luaTableOptBool(lua_State* L, int idx, const char* key, bool def) {
            if (!lua_istable(L, idx))
                return def;
            lua_getfield(L, idx, key);
            bool res = def;
            if (lua_isboolean(L, -1))
                res = lua_toboolean(L, -1) != 0;
            lua_pop(L, 1);
            return res;
        }

        std::optional<bool> luaTableMaybeBool(lua_State* L, int idx, const char* key) {
            if (!lua_istable(L, idx))
                return std::nullopt;
            lua_getfield(L, idx, key);
            std::optional<bool> res;
            if (lua_isboolean(L, -1))
                res = lua_toboolean(L, -1) != 0;
            lua_pop(L, 1);
            return res;
        }

        std::string luaTableOptString(lua_State* L, int idx, const char* key, const char* def = "") {
            if (!lua_istable(L, idx))
                return def;
            lua_getfield(L, idx, key);
            const char* raw = (lua_type(L, -1) == LUA_TSTRING) ? lua_tostring(L, -1) : def;
            std::string res = raw ? raw : def;
            lua_pop(L, 1);
            return res;
        }

        std::optional<int> luaTableOptInt(lua_State* L, int idx, const char* key) {
            if (!lua_istable(L, idx))
                return std::nullopt;
            lua_getfield(L, idx, key);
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
                lua_getfield(L, 2, "ephemeral");
                if (lua_isboolean(L, -1) && lua_toboolean(L, -1))
                    eph = eEphemeralArg::Ephemeral;
                else if (lua_type(L, -1) == LUA_TSTRING) {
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
            PHLWORKSPACE ws = nullptr;
            if (const auto mon = activeMonitor())
                ws = mon->m_activeSpecialWorkspace ? mon->m_activeSpecialWorkspace : mon->m_activeWorkspace;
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
                    if (auto it = g_state.workspaces.find(wsPtr(ws)); it != g_state.workspaces.end()) {
                        overview = it->second.overview;
                        anim     = it->second.animating;
                        curScale = it->second.curScale;
                        tgtScale = it->second.targetScale;
                    }
                }
            }
            const std::string json = std::format("{{\"overview\":{},\"animating\":{},\"curScale\":{:.4f},\"targetScale\":{:.4f},\"gridActive\":{},\"gridAnimating\":{}}}",
                                                 overview ? "true" : "false", anim ? "true" : "false", curScale, tgtScale, g_state.grid.active ? "true" : "false",
                                                 g_state.grid.animating ? "true" : "false");
            lua_pushlstring(L, json.data(), json.size());
            return 1;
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

        // Integrated hy3 tree, tab bar & autotile config
        if (g_state.cfg.nodeCollapsePolicy) {
            const auto v = std::clamp<int64_t>(g_state.cfg.nodeCollapsePolicy->value(), 0, 2);
            c.tree.collapsePolicy = sc<eCollapsePolicy>(v);
        }
        if (g_state.cfg.groupInset)
            c.tree.groupInset = std::max(0.0, sc<double>(g_state.cfg.groupInset->value()));
        if (g_state.cfg.tabFirstWindow)
            c.tree.tabFirstWindow = g_state.cfg.tabFirstWindow->value();
        if (g_state.cfg.tabsHeight)
            c.tree.tabBarHeight = std::clamp(sc<double>(g_state.cfg.tabsHeight->value()), 6.0, 64.0);
        if (g_state.cfg.tabsPadding)
            c.tree.tabBarPadding = std::clamp(sc<double>(g_state.cfg.tabsPadding->value()), 0.0, 32.0);
        if (g_state.cfg.tabsPaddingHoriz)
            c.tree.tabBarPaddingHoriz = sc<double>(g_state.cfg.tabsPaddingHoriz->value());
        if (g_state.cfg.tabsPaddingOuter)
            c.tree.tabBarPaddingOuter = g_state.cfg.tabsPaddingOuter->value();

        const bool rawAutotile = g_state.cfg.autotileEnable ? g_state.cfg.autotileEnable->value() : false;
        const std::string wsSpec = g_state.cfg.autotileWorkspaces ? g_state.cfg.autotileWorkspaces->value() : std::string("all");
        c.tree.autotileScrollingRoot = g_state.cfg.autotileScrollingRoot ? g_state.cfg.autotileScrollingRoot->value() : false;
        c.tree.autotileEnable        = rawAutotile && isAutotileWorkspaceAllowed(ws, wsSpec);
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
        if (auto it = g_state.algos.find(wsPtr(ws)); it != g_state.algos.end())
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
        if (auto it = g_state.leftscrollAlgos.find(wsPtr(ws)); it != g_state.leftscrollAlgos.end())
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
        const auto mon = activeMonitor();
        const auto ws  = mon ? mon->m_activeWorkspace : nullptr;
        return findAlgoForWorkspace(ws);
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

    static CBox projectedWindowBoxForCursor(const PHLWINDOW& w) {
        const auto ws  = w->m_workspace ? w->m_workspace : w->presentation().workspace();
        const auto mon = w->m_monitor.lock() ? w->m_monitor.lock() : (ws ? ws->m_monitor.lock() : nullptr);
        if (ws && mon) {
            if (auto it = g_state.workspaces.find(wsPtr(ws)); it != g_state.workspaces.end() && it->second.curScale < 0.999f) {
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

        const uint64_t sid = w->metadata().stableID();
        float          cur = getContentScale(w);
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
        Monitor::Damage::window(w, true);
        notifyUser(std::format("Papyrus: content scale {:.0f}%", nxt * 100.0f));
        return nxt;
    }

    bool isWorkspaceZoomed(const PHLWORKSPACE& ws) {
        if (!ws || ws->type() == Workspace::eWorkspaceType::SPECIAL)
            return false;
        const auto it = g_state.workspaces.find(wsPtr(ws));
        if (it == g_state.workspaces.end())
            return false;
        return it->second.overview || it->second.manualScale < 0.999f || it->second.curScale < 0.999f;
    }

    bool isWorkspaceCameraHeld(const PHLWORKSPACE& ws) {
        if (!ws || ws->type() == Workspace::eWorkspaceType::SPECIAL)
            return false;
        const auto it = g_state.workspaces.find(wsPtr(ws));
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
        return isWorkspaceZoomed(mon->m_activeWorkspace);
    }

    void syncWorkspaceLayout(const PHLWORKSPACE& ws) {
        if (auto* algo = findAlgoForWorkspace(ws))
            algo->recalculate();
        else if (auto* ls = findLeftscrollForWorkspace(ws))
            ls->recalculate();
    }

    void damageMonitorById(MONITORID id) {
        for (const auto& m : State::monitorState()->monitors()) {
            if (m && m->m_id == id) {
                Monitor::Damage::monitor(m);
                return;
            }
        }
    }

    void damageActiveMonitor() {
        if (auto mon = activeMonitor())
            Monitor::Damage::monitor(mon);
    }

    void scheduleCleanupFrames(const PHLMONITOR& mon, int frames) {
        if (!mon)
            return;
        auto& cur = g_state.cleanupFrames[mon->m_id];
        cur       = std::max(cur, frames);
        mon->m_solitaryClient.reset();
        mon->m_damage.damageEntire();
        mon->requestFullFrames(frames);
        mon->scheduleFrame(Aquamarine::IOutput::AQ_SCHEDULE_CLIENT_UNKNOWN);
    }

    void resetPanState() {
        g_state.pan.active    = false;
        g_state.pan.monitorId = MONITOR_INVALID;
        g_state.pan.ws.reset();
    }

    // --- Integrated hy3 commands ---
    bool cmdMakeGroup(const std::string& layout, bool toggle, eEphemeralArg ephArg, CPapyrusAlgorithm* targetAlgo) {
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

        auto sid = algo->model().focusTab(dir, oneBasedIndex, wrap, explicitGroup);
        if (!sid)
            return false;
        algo->recalculate();
        algo->focusWindowById(*sid, false);
        damageActiveMonitor();
        return true;
    }

    bool cmdLockTab(eTabLockOp op, CPapyrusAlgorithm* targetAlgo) {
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
        if (activeW->isFloating() || activeW->onSpecialWorkspace() || Fullscreen::controller()->isFullscreen(activeW)) {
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
        if (activeW->isFloating() || activeW->onSpecialWorkspace() || Fullscreen::controller()->isFullscreen(activeW)) {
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

        const auto targetWs = State::Workspace::state()->findOrCreate(*parsedTarget, mon, false);
        if (!targetWs || targetWs == originWs)
            return false;

        PHLWINDOW firstMoved = nullptr;
        for (const auto& w : toMove) {
            if (w->isHidden())
                w->setHidden(false);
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
                } else if (targetMon->m_activeWorkspace != targetWs) {
                    targetMon->changeWorkspace(targetWs);
                }
            }
            if (firstMoved) {
                if (firstMoved->isHidden())
                    firstMoved->setHidden(false);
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
        const auto ws      = mon ? (mon->m_activeSpecialWorkspace ? mon->m_activeSpecialWorkspace : mon->m_activeWorkspace) : nullptr;
        const auto activeW = Desktop::focusState()->window();
        if (!mon || !ws)
            return;

        PHLWINDOW target = nullptr;
        if (activeW && activeW->isFloating()) {
            // Switch to last focused tiled window in workspace.
            if (auto* algo = findAlgoForWorkspace(ws)) {
                if (auto sid = algo->model().focusedWindowId())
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
        if (target->isHidden())
            target->setHidden(false);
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
            const auto mon = activeMonitor();
            const auto ws  = mon ? (mon->m_activeSpecialWorkspace ? mon->m_activeSpecialWorkspace : mon->m_activeWorkspace) : nullptr;
            if (auto* ls = findLeftscrollForWorkspace(ws))
                dump = "Mode: leftscroll\n" + ls->debugStateJson();
            else
                dump = "No active papyrus / papyrus-tree / leftscroll workspace";
        }
        Log::logger()->log(Log::INFO, "papyrus", "\n{}", dump);
        return dump;
    }

    bool cmdOverview(const std::string& op) {
        const auto mon = activeMonitor();
        const auto ws  = mon ? mon->m_activeWorkspace : nullptr;
        if (!mon || !ws || ws->type() == Workspace::eWorkspaceType::SPECIAL)
            return false;

        resetPanState();
        g_state.clickTracker = {};

        if (g_state.grid.active && g_state.grid.monitorId == mon->m_id) {
            g_state.grid.active = false;
            g_state.grid.tiles.clear();
            releaseGridFramebuffers();
        }

        auto& st   = g_state.workspaces[wsPtr(ws)];
        bool  want = st.overview;
        if (op == "on")
            want = true;
        else if (op == "off")
            want = false;
        else
            want = !(st.overview || st.manualScale < 0.999f);

        st.overview = want;
        if (!want)
            st.manualScale = 1.0f;

        if (!want)
            syncWorkspaceLayout(ws);
        startWorkspaceTransformAnim(ws, mon, st, !want);
        scheduleCleanupFrames(mon, 2);
        return want;
    }

    bool cmdOverviewWorkspaces(const std::string& op) {
        const auto mon = activeMonitor();
        if (!mon)
            return false;

        resetPanState();
        g_state.clickTracker = {};

        const bool wasActive = g_state.grid.active && g_state.grid.monitorId == mon->m_id;
        bool       want      = wasActive;
        if (op == "on" || op == "enable")
            want = true;
        else if (op == "off" || op == "disable")
            want = false;
        else
            want = !wasActive;

        g_state.grid.active      = want;
        g_state.grid.monitorId   = want ? mon->m_id : MONITOR_INVALID;
        g_state.grid.hoveredTile = -1;

        if (want) {
            g_state.grid.openTime          = std::chrono::steady_clock::now();
            g_state.grid.animating         = true;
            g_state.grid.firstFramePending = true;
            g_state.grid.curScale          = 0.94f;
            g_state.grid.curAlpha          = 0.15f;
            markGridDirty(true);
            rebuildWorkspaceGrid(mon);
        } else {
            g_state.grid.animating = false;
            g_state.grid.curScale  = 1.0f;
            g_state.grid.curAlpha  = 1.0f;
            g_state.grid.tiles.clear();
            releaseGridFramebuffers();
            syncWorkspaceLayout(mon->m_activeWorkspace);
        }
        scheduleCleanupFrames(mon, 2);
        return want;
    }

    float cmdScaleWorkspace(const std::string& op, float value) {
        const auto mon = activeMonitor();
        const auto ws  = mon ? mon->m_activeWorkspace : nullptr;
        if (!mon || !ws || ws->type() == Workspace::eWorkspaceType::SPECIAL)
            return 1.0f;
        if (op != "reset" && !std::isfinite(value))
            return 1.0f;

        auto& st = g_state.workspaces[wsPtr(ws)];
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
        g_state.jump.typedPrefix.clear();
        g_state.jump.targets.clear();
        g_state.jump.originWorkspace.reset();
        g_state.jump.autoOpenedOverview = false;
        g_state.jump.autoOpenedGrid     = false;

        if (restoreView) {
            if (autoOpenedGrid && g_state.grid.active && g_state.grid.monitorId == monId) {
                g_state.grid.active = false;
                g_state.grid.tiles.clear();
                releaseGridFramebuffers();
            }
            if (autoOpenedOverview && originWs) {
                if (auto it = g_state.workspaces.find(wsPtr(originWs)); it != g_state.workspaces.end()) {
                    it->second.overview    = false;
                    it->second.manualScale = 1.0f;
                    PHLMONITOR origMon     = originWs->m_monitor.lock();
                    if (!origMon) {
                        for (const auto& m : State::monitorState()->monitors()) {
                            if (m && m->m_id == monId) {
                                origMon = m;
                                break;
                            }
                        }
                    }
                    if (origMon)
                        startWorkspaceTransformAnim(originWs, origMon, it->second, true);
                }
            }
            if (originWs)
                syncWorkspaceLayout(originWs);
        }
        for (const auto& m : State::monitorState()->monitors()) {
            if (m && m->m_id == monId) {
                scheduleCleanupFrames(m, 3);
                break;
            }
        }
        damageMonitorById(monId);
    }

    bool cmdJump(const std::string& mode) {
        if (mode == "cancel" || mode == "off") {
            cancelJump(true);
            return false;
        }

        const auto mon = activeMonitor();
        const auto ws  = mon ? mon->m_activeWorkspace : nullptr;
        if (!mon || !ws)
            return false;

        if (g_state.jump.active)
            cancelJump(true);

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
                cmdOverviewWorkspaces("on");
            }
        } else if (mode == "all") {
            g_state.jump.mode = eJumpMode::ALL;
            if (!g_state.grid.active || g_state.grid.monitorId != mon->m_id) {
                g_state.jump.autoOpenedGrid = true;
                cmdOverviewWorkspaces("on");
            }
        } else if (mode == "floating") {
            g_state.jump.mode = eJumpMode::FLOATING;
        } else if (mode == "tabs") {
            g_state.jump.mode = eJumpMode::TABS;
            if (!isWorkspaceZoomed(ws)) {
                if (auto* algo = findAlgoForWorkspace(ws)) {
                    const CBox workBox = mon->logicalBoxMinusReserved();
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
                        cmdOverview("on");
                    }
                }
            }
        } else if (mode == "trailmark") {
            g_state.jump.mode = eJumpMode::TRAILMARK;
            bool needsGrid    = false;
            for (const auto& w : Desktop::windowState()->windows()) {
                if (!w || !w->mapped() || w->presentation().onSpecialWorkspace())
                    continue;
                if (!isWindowInActiveTrail(w->metadata().stableID()))
                    continue;
                if (w->m_workspace != ws && w->presentation().workspace() != ws) {
                    needsGrid = true;
                    break;
                }
            }
            if (needsGrid) {
                g_state.jump.autoOpenedGrid = true;
                cmdOverviewWorkspaces("on");
            } else if (!isWorkspaceZoomed(ws)) {
                g_state.jump.autoOpenedOverview = true;
                cmdOverview("on");
            }
        } else {
            g_state.jump.mode = (mode == "tiling") ? eJumpMode::TILING : eJumpMode::WINDOWS;
            if (!isWorkspaceZoomed(ws)) {
                const auto bounds  = computeWorkspaceBoundsLocal(ws, mon);
                const CBox workBox = mon->logicalBoxMinusReserved();
                const auto wPos    = workBox.pos() - mon->m_position;
                const auto wSz     = workBox.size();
                const bool offscreen =
                    bounds.valid && (bounds.minPt.x < wPos.x - 4.0 || bounds.minPt.y < wPos.y - 4.0 || bounds.maxPt.x > wPos.x + wSz.x + 4.0 || bounds.maxPt.y > wPos.y + wSz.y + 4.0);
                if (offscreen) {
                    g_state.jump.autoOpenedOverview = true;
                    cmdOverview("on");
                }
            }
        }

        rebuildJumpTargets(mon);
        if (g_state.jump.targets.empty()) {
            cancelJump(true);
            return false;
        }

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
        throw std::runtime_error("[papyrus] Version mismatch");
    }

    auto& cfg             = Papyrus::g_state.cfg;
    cfg.defaultWidth      = makeShared<Config::Values::CFloatValue>("plugin:papyrus:default_width", "Default column width fraction", 0.43f, Config::Values::SFloatValueOptions{.min = 0.1f, .max = 1.0f});
    cfg.defaultHeight     = makeShared<Config::Values::CFloatValue>("plugin:papyrus:default_height", "Default stacked vertical height fraction", 1.0f, Config::Values::SFloatValueOptions{.min = 0.15f, .max = 1.0f});
    cfg.widths            = makeShared<Config::Values::CStringValue>("plugin:papyrus:widths", "CSV column width presets", "0.333,0.43,0.5,0.667,0.8,1.0");
    cfg.heights           = makeShared<Config::Values::CStringValue>("plugin:papyrus:heights", "CSV vertical window height presets", "0.333,0.5,0.667,0.8,1.0");
    cfg.centerHorizIfFits = makeShared<Config::Values::CBoolValue>("plugin:papyrus:center_horizontal_if_fits", "Center horizontal strip when it fits in viewport", true);
    cfg.centerVertIfFits  = makeShared<Config::Values::CBoolValue>("plugin:papyrus:center_vertical_if_fits", "Center vertical strip when it fits in viewport", true);
    cfg.maximizeIfSingle  = makeShared<Config::Values::CBoolValue>("plugin:papyrus:maximize_if_single", "Maximize solo window to 1.0 width", false);
    cfg.alignResetAuto    = makeShared<Config::Values::CBoolValue>("plugin:papyrus:align_reset_auto", "Reset sticky alignment on focus change", true);
    cfg.cycleSizeWrap     = makeShared<Config::Values::CBoolValue>("plugin:papyrus:cycle_size_wrap", "Wrap cycle_size across preset ends", true);
    cfg.wrapFocus         = makeShared<Config::Values::CBoolValue>("plugin:papyrus:wrap_focus", "Wrap focus across strip ends", false);
    cfg.notifications     = makeShared<Config::Values::CBoolValue>("plugin:papyrus:notifications", "Show concise HUD notifications", true);
    cfg.padding           = makeShared<Config::Values::CFloatValue>("plugin:papyrus:padding", "Overview outer padding fraction", 0.04f, Config::Values::SFloatValueOptions{.min = 0.0f, .max = 0.25f});
    cfg.exitOnClick       = makeShared<Config::Values::CBoolValue>("plugin:papyrus:exit_on_click", "Exit overview immediately on single click", false);
    cfg.animSpeed         = makeShared<Config::Values::CFloatValue>("plugin:papyrus:anim_speed", "Overview zoom animation speed (higher = snappier)", 24.0f, Config::Values::SFloatValueOptions{.min = 2.0f, .max = 100.0f});
    cfg.showIndicators    = makeShared<Config::Values::CBoolValue>("plugin:papyrus:show_indicators", "Render insertion edge bar, selection highlight, and trailmark dots", true);
    cfg.jumpKeys          = makeShared<Config::Values::CStringValue>("plugin:papyrus:jump_labels_keys", "Alphabet for on-canvas jump labels", "asdfghjklqwertyuiopzxcvbnm");
    cfg.jumpFont          = makeShared<Config::Values::CStringValue>("plugin:papyrus:jump_font", "Font family for jump badges and workspace headers", "Sans");
    cfg.jumpBgColor       = makeShared<Config::Values::CColorValue>("plugin:papyrus:jump_bg_color", "Jump badge background ARGB color", 0xEE181926);
    cfg.jumpFgColor       = makeShared<Config::Values::CColorValue>("plugin:papyrus:jump_fg_color", "Jump badge text ARGB color", 0xFFCAD3F5);
    cfg.jumpBorderColor   = makeShared<Config::Values::CColorValue>("plugin:papyrus:jump_border_color", "Jump badge border ARGB color", 0xFF8AADF4);
    cfg.indicatorColor    = makeShared<Config::Values::CColorValue>("plugin:papyrus:indicator_color", "Insertion edge indicator ARGB color", 0xEE8AADF4);
    cfg.selectionColor    = makeShared<Config::Values::CColorValue>("plugin:papyrus:selection_color", "Selected window border highlight ARGB color", 0xFFC6A0F6);
    cfg.trailmarkColor    = makeShared<Config::Values::CColorValue>("plugin:papyrus:trailmark_color", "Trailmark corner dot ARGB color", 0xFFA6DA95);

    // Integrated hy3 tree, tab bar & autotile config values
    cfg.nodeCollapsePolicy = makeShared<Config::Values::CIntValue>("plugin:papyrus:node_collapse_policy", "Nested group collapse policy (0=remove, 1=keep, 2=keep if parent tabbed)", 2, Config::Values::SIntValueOptions{.min = 0, .max = 2});
    cfg.groupInset         = makeShared<Config::Values::CIntValue>("plugin:papyrus:group_inset", "Single-child split group inset indicator (px)", 10, Config::Values::SIntValueOptions{.min = 0, .max = 64});
    cfg.tabFirstWindow     = makeShared<Config::Values::CBoolValue>("plugin:papyrus:tab_first_window", "Wrap first window on a workspace in a tab group", false);

    cfg.tabsHeight         = makeShared<Config::Values::CIntValue>("plugin:papyrus:tabs:height", "Tab bar height (px)", 22, Config::Values::SIntValueOptions{.min = 6, .max = 64});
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

    auto regCfg = [&](const auto& v) { HyprlandAPI::addConfigValueV2(handle, v); };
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
    regCfg(cfg.notifications);
    regCfg(cfg.padding);
    regCfg(cfg.exitOnClick);
    regCfg(cfg.animSpeed);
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

    if (!HyprlandAPI::addTiledAlgo(handle, "papyrus-tree", &typeid(Papyrus::CPapyrusTreeAlgorithm), [] { return makeUnique<Papyrus::CPapyrusTreeAlgorithm>(); })) {
        HyprlandAPI::removeAlgo(handle, "papyrus");
        HyprlandAPI::addNotification(handle, "[papyrus] Failed to register tiled layout algorithm 'papyrus-tree'.", CHyprColor{1.0f, 0.3f, 0.2f, 1.0f}, 5000);
        throw std::runtime_error("[papyrus] Failed to register papyrus-tree algorithm");
    }

    if (!HyprlandAPI::addTiledAlgo(handle, "leftscroll", &typeid(Papyrus::CLeftscrollAlgorithm), [] { return makeUnique<Papyrus::CLeftscrollAlgorithm>(); })) {
        HyprlandAPI::removeAlgo(handle, "papyrus-tree");
        HyprlandAPI::removeAlgo(handle, "papyrus");
        HyprlandAPI::addNotification(handle, "[papyrus] Failed to register tiled layout algorithm 'leftscroll'.", CHyprColor{1.0f, 0.3f, 0.2f, 1.0f}, 5000);
        throw std::runtime_error("[papyrus] Failed to register leftscroll algorithm");
    }

    if (!Papyrus::installRenderHooks()) {
        HyprlandAPI::removeAlgo(handle, "leftscroll");
        HyprlandAPI::removeAlgo(handle, "papyrus-tree");
        HyprlandAPI::removeAlgo(handle, "papyrus");
        HyprlandAPI::addNotification(handle, "[papyrus] Failed to hook Hyprland renderer.", CHyprColor{1.0f, 0.3f, 0.2f, 1.0f}, 5000);
        throw std::runtime_error("[papyrus] Failed to install render hooks");
    }

    Papyrus::installInputHooks();

    // Lifecycle & focus listeners.
    Papyrus::g_state.onWindowActive = Event::bus()->m_events.window.active.listen([](PHLWINDOW w, Desktop::eFocusReason reason) {
        if (!w || !w->mapped())
            return;
        if (!w->onSpecialWorkspace()) {
            if (auto* algo = Papyrus::findAlgoForWorkspace(w->m_workspace))
                algo->onWindowFocused(w, reason);
        }
        if (auto* ls = Papyrus::findLeftscrollForWorkspace(w->m_workspace))
            ls->onWindowFocused(w);
        if (Papyrus::g_state.grid.active)
            Papyrus::markGridDirty(true);
        Papyrus::damageActiveMonitor();
    });
    Papyrus::g_state.onWindowDestroy = Event::bus()->m_events.window.destroy.listen([](PHLWINDOWREF wRef) {
        if (auto w = wRef.lock()) {
            const uint64_t sid = w->metadata().stableID();
            Papyrus::g_state.windowScales.erase(sid);
            Papyrus::g_state.selection.erase(sid);
        }
        if (Papyrus::g_state.grid.active)
            Papyrus::markGridDirty(true);
    });
    Papyrus::g_state.onWindowClose = Event::bus()->m_events.window.close.listen([](PHLWINDOW w) {
        if (w) {
            const uint64_t sid = w->metadata().stableID();
            Papyrus::g_state.windowScales.erase(sid);
            Papyrus::g_state.selection.erase(sid);
        }
        Papyrus::pruneDeadWorkflowIds();
        if (Papyrus::g_state.grid.active)
            Papyrus::markGridDirty(true);
        Papyrus::damageActiveMonitor();
    });
    Papyrus::g_state.onWorkspaceRemoved = Event::bus()->m_events.workspace.removed.listen([](PHLWORKSPACEREF wsRef) {
        if (auto ws = wsRef.lock()) {
            auto* ptr = Papyrus::wsPtr(ws);
            Papyrus::g_state.workspaces.erase(ptr);
            Papyrus::g_state.algos.erase(ptr);
            Papyrus::g_state.leftscrollAlgos.erase(ptr);
            if (Papyrus::g_state.pan.active && Papyrus::g_state.pan.ws.lock() == ws)
                Papyrus::resetPanState();
        }
        if (Papyrus::g_state.grid.active)
            Papyrus::markGridDirty(true);
    });
    auto onMonitorGone = [](PHLMONITOR mon) {
        if (!mon)
            return;
        if (Papyrus::g_state.jump.active && Papyrus::g_state.jump.monitorId == mon->m_id)
            Papyrus::cancelJump(false);
        if (Papyrus::g_state.grid.active && Papyrus::g_state.grid.monitorId == mon->m_id) {
            Papyrus::g_state.grid.active    = false;
            Papyrus::g_state.grid.monitorId = MONITOR_INVALID;
            Papyrus::g_state.grid.tiles.clear();
            Papyrus::releaseGridFramebuffers();
        }
        if (Papyrus::g_state.pan.active && Papyrus::g_state.pan.monitorId == mon->m_id)
            Papyrus::resetPanState();
        Papyrus::g_state.lastFrameTime.erase(mon->m_id);
        Papyrus::g_state.cleanupFrames.erase(mon->m_id);
    };
    Papyrus::g_state.onMonitorRemoved = Event::bus()->m_events.monitor.removed.listen(onMonitorGone);
    Papyrus::g_state.onMonitorDestroy = Event::bus()->m_events.monitor.destroyMon.listen(onMonitorGone);
    Papyrus::g_state.onConfigReloaded = Event::bus()->m_events.config.reloaded.listen([]() {
        // Snapshot pointers so refreshConfig()->ensureRegistered() cannot invalidate map iterators.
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
        Papyrus::g_state.textCache.clear();
        if (Papyrus::g_state.grid.active)
            Papyrus::markGridDirty(true);
        Papyrus::damageActiveMonitor();
    });

    // Lua API: hl.plugin.papyrus.*
    HyprlandAPI::addLuaFunction(handle, "papyrus", "overview", Papyrus::luaOverview);
    HyprlandAPI::addLuaFunction(handle, "papyrus", "overview_workspaces", Papyrus::luaOverviewWorkspaces);
    HyprlandAPI::addLuaFunction(handle, "papyrus", "scale", Papyrus::luaScale);
    HyprlandAPI::addLuaFunction(handle, "papyrus", "scale_content", Papyrus::luaScaleContent);
    HyprlandAPI::addLuaFunction(handle, "papyrus", "jump", Papyrus::luaJump);
    HyprlandAPI::addLuaFunction(handle, "papyrus", "trail", Papyrus::luaTrail);
    HyprlandAPI::addLuaFunction(handle, "papyrus", "trailmark", Papyrus::luaTrailmark);
    HyprlandAPI::addLuaFunction(handle, "papyrus", "selection", Papyrus::luaSelection);
    HyprlandAPI::addLuaFunction(handle, "papyrus", "space", Papyrus::luaSpace);
    HyprlandAPI::addLuaFunction(handle, "papyrus", "focus_ring", Papyrus::luaFocusRing);
    HyprlandAPI::addLuaFunction(handle, "papyrus", "is_active", Papyrus::luaIsActive);
    HyprlandAPI::addLuaFunction(handle, "papyrus", "make_group", Papyrus::luaMakeGroup);
    HyprlandAPI::addLuaFunction(handle, "papyrus", "change_group", Papyrus::luaChangeGroup);
    HyprlandAPI::addLuaFunction(handle, "papyrus", "set_ephemeral", Papyrus::luaSetEphemeral);
    HyprlandAPI::addLuaFunction(handle, "papyrus", "change_focus", Papyrus::luaChangeFocus);
    HyprlandAPI::addLuaFunction(handle, "papyrus", "focus_tab", Papyrus::luaFocusTab);
    HyprlandAPI::addLuaFunction(handle, "papyrus", "lock_tab", Papyrus::luaLockTab);
    HyprlandAPI::addLuaFunction(handle, "papyrus", "equalize", Papyrus::luaEqualize);
    HyprlandAPI::addLuaFunction(handle, "papyrus", "expand", Papyrus::luaExpand);
    HyprlandAPI::addLuaFunction(handle, "papyrus", "kill_active", Papyrus::luaKillActive);
    HyprlandAPI::addLuaFunction(handle, "papyrus", "move_to_workspace", Papyrus::luaMoveToWorkspace);
    HyprlandAPI::addLuaFunction(handle, "papyrus", "toggle_focus_layer", Papyrus::luaToggleFocusLayer);
    HyprlandAPI::addLuaFunction(handle, "papyrus", "warp_cursor", Papyrus::luaWarpCursor);
    HyprlandAPI::addLuaFunction(handle, "papyrus", "debug_nodes", Papyrus::luaDebugNodes);
    HyprlandAPI::addLuaFunction(handle, "papyrus", "leftscroll_debug_state", Papyrus::luaLeftscrollDebugState);
    HyprlandAPI::addLuaFunction(handle, "papyrus", "overview_state", Papyrus::luaOverviewState);

    // Hyprland dispatchers: papyrus:*
    HyprlandAPI::addDispatcherV2(handle, "papyrus:overview", [](std::string args) -> SDispatchResult {
        const auto [op, _] = Papyrus::splitFirst(args);
        Papyrus::cmdOverview(op.empty() ? "toggle" : op);
        return {};
    });
    HyprlandAPI::addDispatcherV2(handle, "papyrus:overview_workspaces", [](std::string args) -> SDispatchResult {
        const auto [op, _] = Papyrus::splitFirst(args);
        Papyrus::cmdOverviewWorkspaces(op.empty() ? "toggle" : op);
        return {};
    });
    HyprlandAPI::addDispatcherV2(handle, "papyrus:scale", [](std::string args) -> SDispatchResult {
        const auto [op, rest] = Papyrus::splitFirst(args);
        float val             = 0.0f;
        try {
            if (!rest.empty())
                val = std::stof(rest);
        } catch (...) {
            return {};
        }
        if (!std::isfinite(val))
            return {};
        Papyrus::cmdScaleWorkspace(op.empty() ? "reset" : op, val);
        return {};
    });
    HyprlandAPI::addDispatcherV2(handle, "papyrus:scale_content", [](std::string args) -> SDispatchResult {
        const auto [op, rest] = Papyrus::splitFirst(args);
        float val             = 0.0f;
        try {
            if (!rest.empty())
                val = std::stof(rest);
        } catch (...) {
            return {};
        }
        if (!std::isfinite(val))
            return {};
        Papyrus::cmdScaleContent(op.empty() ? "reset" : op, val);
        return {};
    });
    HyprlandAPI::addDispatcherV2(handle, "papyrus:jump", [](std::string args) -> SDispatchResult {
        const auto [mode, _] = Papyrus::splitFirst(args);
        Papyrus::cmdJump(mode.empty() ? "windows" : mode);
        return {};
    });
    HyprlandAPI::addDispatcherV2(handle, "papyrus:trail", [](std::string args) -> SDispatchResult {
        const auto [op, _] = Papyrus::splitFirst(args);
        Papyrus::cmdTrail(op.empty() ? "next" : op);
        return {};
    });
    HyprlandAPI::addDispatcherV2(handle, "papyrus:trailmark", [](std::string args) -> SDispatchResult {
        const auto [op, _] = Papyrus::splitFirst(args);
        Papyrus::cmdTrailmark(op.empty() ? "toggle" : op);
        return {};
    });
    HyprlandAPI::addDispatcherV2(handle, "papyrus:selection", [](std::string args) -> SDispatchResult {
        const auto [op, _] = Papyrus::splitFirst(args);
        Papyrus::cmdSelection(op.empty() ? "toggle" : op);
        return {};
    });
    HyprlandAPI::addDispatcherV2(handle, "papyrus:space", [](std::string args) -> SDispatchResult {
        const auto [op, slot] = Papyrus::splitFirst(args);
        Papyrus::cmdSpace(op.empty() ? "save" : op, slot);
        return {};
    });
    HyprlandAPI::addDispatcherV2(handle, "papyrus:focus_ring", [](std::string args) -> SDispatchResult {
        const auto [op, _] = Papyrus::splitFirst(args);
        Papyrus::cmdFocusRing(op.empty() ? "prev" : op);
        return {};
    });
    HyprlandAPI::addDispatcherV2(handle, "papyrus:makegroup", [](std::string args) -> SDispatchResult {
        const auto toks = Papyrus::splitTokensCsv(args);
        if (toks.empty())
            return {};
        bool                   toggle = false;
        Papyrus::eEphemeralArg eph    = Papyrus::eEphemeralArg::Default;
        for (size_t i = 1; i < toks.size(); ++i) {
            if (toks[i] == "toggle")
                toggle = true;
            else if (toks[i] == "ephemeral")
                eph = Papyrus::eEphemeralArg::Ephemeral;
            else if (toks[i] == "force_ephemeral")
                eph = Papyrus::eEphemeralArg::ForceEphemeral;
        }
        Papyrus::cmdMakeGroup(toks[0], toggle, eph);
        return {};
    });
    HyprlandAPI::addDispatcherV2(handle, "papyrus:changegroup", [](std::string args) -> SDispatchResult {
        const auto [op, _] = Papyrus::splitFirst(args);
        Papyrus::cmdChangeGroup(op.empty() ? "toggletab" : op);
        return {};
    });
    HyprlandAPI::addDispatcherV2(handle, "papyrus:setephemeral", [](std::string args) -> SDispatchResult {
        const auto [op, _] = Papyrus::splitFirst(args);
        Papyrus::cmdSetEphemeral(op.empty() ? "toggle" : op);
        return {};
    });
    HyprlandAPI::addDispatcherV2(handle, "papyrus:changefocus", [](std::string args) -> SDispatchResult {
        const auto [op, _] = Papyrus::splitFirst(args);
        Papyrus::cmdChangeFocus(op.empty() ? "raise" : op);
        return {};
    });
    HyprlandAPI::addDispatcherV2(handle, "papyrus:focustab", [](std::string args) -> SDispatchResult {
        const auto         toks = Papyrus::splitTokensCsv(args);
        std::string        dir;
        std::optional<int> idx;
        std::string        mouseMode = "ignore";
        bool               wrap      = false;
        for (size_t i = 0; i < toks.size(); ++i) {
            const auto& t = toks[i];
            if (t == "l" || t == "left")
                dir = "l";
            else if (t == "r" || t == "right")
                dir = "r";
            else if (t == "index" && i + 1 < toks.size()) {
                try {
                    idx = std::stoi(toks[++i]);
                } catch (...) {}
            } else if (t == "prioritize_hovered" || t == "require_hovered")
                mouseMode = t;
            else if (t == "wrap")
                wrap = true;
        }
        Papyrus::cmdFocusTab(dir, idx, mouseMode, wrap);
        return {};
    });
    HyprlandAPI::addDispatcherV2(handle, "papyrus:locktab", [](std::string args) -> SDispatchResult {
        const auto [opStr, _] = Papyrus::splitFirst(args);
        Papyrus::eTabLockOp op = Papyrus::eTabLockOp::Toggle;
        if (opStr == "lock")
            op = Papyrus::eTabLockOp::Lock;
        else if (opStr == "unlock")
            op = Papyrus::eTabLockOp::Unlock;
        Papyrus::cmdLockTab(op);
        return {};
    });
    HyprlandAPI::addDispatcherV2(handle, "papyrus:equalize", [](std::string args) -> SDispatchResult {
        const auto [op, _] = Papyrus::splitFirst(args);
        Papyrus::cmdEqualize(op == "workspace" || op == "recursive" || op == "all");
        return {};
    });
    HyprlandAPI::addDispatcherV2(handle, "papyrus:expand", [](std::string args) -> SDispatchResult {
        const auto [op, _] = Papyrus::splitFirst(args);
        Papyrus::cmdExpand(op.empty() ? "expand" : op);
        return {};
    });
    HyprlandAPI::addDispatcherV2(handle, "papyrus:killactive", [](std::string) -> SDispatchResult {
        Papyrus::cmdKillActive();
        return {};
    });
    HyprlandAPI::addDispatcherV2(handle, "papyrus:movetoworkspace", [](std::string args) -> SDispatchResult {
        const auto toks = Papyrus::splitTokensCsv(args);
        if (toks.empty())
            return {};
        bool                follow = false;
        std::optional<bool> warp;
        for (size_t i = 1; i < toks.size(); ++i) {
            if (toks[i] == "follow")
                follow = true;
            else if (toks[i] == "warp")
                warp = true;
            else if (toks[i] == "nowarp")
                warp = false;
        }
        Papyrus::cmdMoveToWorkspace(toks[0], follow, warp);
        return {};
    });
    HyprlandAPI::addDispatcherV2(handle, "papyrus:togglefocuslayer", [](std::string args) -> SDispatchResult {
        const auto [op, _] = Papyrus::splitFirst(args);
        Papyrus::cmdToggleFocusLayer(op != "nowarp");
        return {};
    });
    HyprlandAPI::addDispatcherV2(handle, "papyrus:warpcursor", [](std::string) -> SDispatchResult {
        Papyrus::cmdWarpCursor();
        return {};
    });
    HyprlandAPI::addDispatcherV2(handle, "papyrus:debugnodes", [](std::string) -> SDispatchResult {
        (void)Papyrus::cmdDebugNodes();
        return {};
    });

    return {"papyrus", "Unified 2D scrolling + hy3 recursive tree + Niri leftscroll layout (GPU overview, workspace grid, Stylix tab bars, jump labels, autotile, trails, selection, spaces)", "nix-dots", "0.4.1"};
}

APICALL EXPORT void PLUGIN_EXIT() {
    Papyrus::resetPanState();
    Papyrus::cancelJump(true);
    Papyrus::g_state.grid.active = false;
    Papyrus::g_state.grid.tiles.clear();
    Papyrus::g_state.workspaces.clear();

    // Unhide every window managed by any active papyrus / papyrus-tree instance before unloading!
    for (auto* algo : Papyrus::g_state.liveAlgos) {
        if (algo)
            algo->unhideAllManagedWindows();
    }
    for (const auto& w : Desktop::windowState()->windows()) {
        if (w && w->mapped() && w->isHidden())
            w->setHidden(false);
    }

    Papyrus::g_state.algos.clear();
    Papyrus::g_state.liveAlgos.clear();
    Papyrus::g_state.leftscrollAlgos.clear();
    Papyrus::g_state.liveLeftscrollAlgos.clear();
    Papyrus::g_state.selection.clear();
    Papyrus::g_state.trails       = {{}};
    Papyrus::g_state.activeTrail  = 0;
    Papyrus::g_state.trailCursor  = 0;
    Papyrus::g_state.clickTracker = {};
    Papyrus::g_state.inOverviewPass = false;
    Papyrus::g_state.inGridSubpass  = false;
    Papyrus::g_state.overviewWorkspace.reset();
    Papyrus::g_state.gridWorkspace.reset();
    Papyrus::g_state.textCache.clear();
    Papyrus::g_state.cfg = {};
    Papyrus::g_state.lastFrameTime.clear();
    Papyrus::g_state.cleanupFrames.clear();
    Papyrus::releaseGridFramebuffers();

    for (const auto& w : Desktop::windowState()->windows()) {
        if (!w)
            continue;
        if (Papyrus::g_state.windowScales.contains(w->metadata().stableID())) {
            if (auto surf = w->wlSurface())
                surf->m_fillIgnoreSmall = false;
            Papyrus::g_state.windowScales.erase(w->metadata().stableID());
            w->sendWindowSize(true);
        }
    }
    Papyrus::g_state.windowScales.clear();

    Papyrus::g_state.onWindowActive.reset();
    Papyrus::g_state.onWindowDestroy.reset();
    Papyrus::g_state.onWindowClose.reset();
    Papyrus::g_state.onWorkspaceRemoved.reset();
    Papyrus::g_state.onMonitorRemoved.reset();
    Papyrus::g_state.onMonitorDestroy.reset();
    Papyrus::g_state.onConfigReloaded.reset();
    Papyrus::removeInputHooks();
    Papyrus::removeRenderHooks();
    Papyrus::damageActiveMonitor();
    HyprlandAPI::removeLuaFunction(Papyrus::g_state.handle, "papyrus", "overview_state");
    HyprlandAPI::removeLuaFunction(Papyrus::g_state.handle, "papyrus", "leftscroll_debug_state");
    HyprlandAPI::removeAlgo(Papyrus::g_state.handle, "leftscroll");
    HyprlandAPI::removeAlgo(Papyrus::g_state.handle, "papyrus-tree");
    HyprlandAPI::removeAlgo(Papyrus::g_state.handle, "papyrus");
}
