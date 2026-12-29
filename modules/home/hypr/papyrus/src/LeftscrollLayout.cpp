#include "LeftscrollLayout.hpp"
#include "CommonArgs.hpp"
#include "LayoutCommon.hpp"

#include <algorithm>
#include <cmath>
#include <sstream>
#include <string>
#include <unordered_set>
#include <vector>

namespace __attribute__((visibility("hidden"))) Papyrus {

    namespace {
        Leftscroll::SModelConfig loadLeftscrollModelConfig() {
            Leftscroll::SModelConfig out;
            const auto&              c = g_state.cfg;
            if (c.leftscrollDefaultWidth)
                out.defaultWidth = static_cast<double>(c.leftscrollDefaultWidth->value());
            if (c.leftscrollMinWidth)
                out.minWidth = static_cast<double>(c.leftscrollMinWidth->value());
            if (c.leftscrollMaxWidth)
                out.maxWidth = static_cast<double>(c.leftscrollMaxWidth->value());
            if (c.leftscrollWidthStep)
                out.widthStep = static_cast<double>(c.leftscrollWidthStep->value());
            if (c.leftscrollWidths)
                out.widthPresets = parsePresetList(c.leftscrollWidths->value(), out.widthPresets);
            if (c.leftscrollWrapFocus)
                out.wrapFocus = c.leftscrollWrapFocus->value();
            if (c.leftscrollFallbackGaps)
                out.fallbackGaps = static_cast<double>(std::max<int64_t>(0, c.leftscrollFallbackGaps->value()));
            return out;
        }
    } // namespace

    CLeftscrollAlgorithm::CLeftscrollAlgorithm() : m_model(loadLeftscrollModelConfig()) {
        g_state.liveLeftscrollAlgos.insert(this);
    }

    CLeftscrollAlgorithm::~CLeftscrollAlgorithm() {
        g_state.liveLeftscrollAlgos.erase(this);
        LayoutCommon::unregisterAlgo(this, m_registeredWs, g_state.leftscrollAlgos);
    }

    PHLWORKSPACE CLeftscrollAlgorithm::ownerWorkspace() const {
        return LayoutCommon::ownerWorkspace(m_parent);
    }

    void CLeftscrollAlgorithm::ensureRegistered() {
        const auto ws = ownerWorkspace();
        if (LayoutCommon::ensureRegistered(this, ws, m_registeredWs, g_state.leftscrollAlgos, g_state.algos))
            m_model.cfg = loadLeftscrollModelConfig();
    }

    void CLeftscrollAlgorithm::clearRegisteredWs(const PHLWORKSPACEREF& wsRef) {
        if (hasWeakRef(m_registeredWs) && m_registeredWs == wsRef)
            m_registeredWs.reset();
    }

    Leftscroll::SRect CLeftscrollAlgorithm::workAreaRect() const {
        const SRect r = LayoutCommon::workAreaRect(m_parent);
        return {r.x, r.y, r.w, r.h};
    }

    Config::CCssGapData CLeftscrollAlgorithm::currentGapsData() const {
        return LayoutCommon::currentGapsData(ownerWorkspace(), m_model.cfg.fallbackGaps);
    }

    double CLeftscrollAlgorithm::currentGaps() const {
        const auto g = currentGapsData();
        return std::max(0.0, (g.m_left + g.m_right) * 0.5);
    }

    uint64_t CLeftscrollAlgorithm::targetId(const SP<Layout::ITarget>& t) const {
        return LayoutCommon::targetId(t);
    }

    void CLeftscrollAlgorithm::focusWindowById(uint64_t sid, bool warp) {
        LayoutCommon::focusWindowById(m_targets, sid, warp);
    }

    void CLeftscrollAlgorithm::refreshConfig() {
        m_model.cfg = loadLeftscrollModelConfig();
        recalculate();
    }

    void CLeftscrollAlgorithm::syncFromSpace() {
        ensureRegistered();
        syncTargetsFromSpace();
    }

    void CLeftscrollAlgorithm::panBy(double dx) {
        ensureRegistered();
        m_model.panCamera(dx, workAreaRect().w);
        applyPlacements(false);
    }

    void CLeftscrollAlgorithm::finishPanSnap() {
        ensureRegistered();
        if (auto sid = m_model.snapAfterPan(workAreaRect().w))
            focusWindowById(*sid);
        recalculate();
    }

    void CLeftscrollAlgorithm::syncTargetsFromSpace() {
        const auto parent = m_parent.lock();
        const auto space  = parent ? parent->space() : nullptr;
        if (!space)
            return;

        std::vector<uint64_t>        liveIds;
        std::unordered_set<uint64_t> liveSet;
        for (const auto& tRef : space->targets()) {
            auto t = tRef.lock();
            if (!t || t->floating())
                continue;
            const uint64_t sid = targetId(t);
            if (sid == 0)
                continue;
            liveIds.push_back(sid);
            liveSet.insert(sid);
            m_targets[sid] = t;
        }

        for (auto it = m_targets.begin(); it != m_targets.end();) {
            if (!liveSet.contains(it->first))
                it = m_targets.erase(it);
            else
                ++it;
        }

        m_model.reconcileTargets(liveIds, liveSet);
    }

    void CLeftscrollAlgorithm::newTarget(SP<Layout::ITarget> target) {
        ensureRegistered();
        const uint64_t sid = targetId(target);
        if (sid == 0)
            return;

        m_targets[sid] = target;
        m_model.insertWindow(sid);
        recalculate();
    }

    void CLeftscrollAlgorithm::movedTarget(SP<Layout::ITarget> target, std::optional<Vector2D> focalPoint) {
        ensureRegistered();
        if (!target)
            return;
        const uint64_t sid = targetId(target);
        if (sid == 0)
            return;

        if (auto w = target->window())
            setWindowManagedHidden(w, false);

        m_targets[sid] = target;
        if (focalPoint.has_value())
            m_model.dropAtPoint(sid, focalPoint->x, focalPoint->y, workAreaRect());
        else
            m_model.insertWindow(sid);
        recalculate();
    }

    void CLeftscrollAlgorithm::removeTarget(SP<Layout::ITarget> target) {
        ensureRegistered();
        const uint64_t sid = targetId(target);
        if (sid == 0) {
            const auto purged = LayoutCommon::purgeTargetAndExpired(m_targets, target);
            for (uint64_t deadSid : purged) {
                g_state.managedHiddenWindows.erase(deadSid);
                m_model.removeWindow(deadSid);
            }
            if (!purged.empty())
                recalculate();
            return;
        }

        m_lastRemovedTarget     = target;
        m_lastRemovedNeighborId = m_model.getNextCandidate(sid);
        m_targets.erase(sid);
        m_model.removeWindow(sid);
        recalculate();
    }

    void CLeftscrollAlgorithm::resizeTarget(const Vector2D& delta, SP<Layout::ITarget> target, Layout::eRectCorner corner) {
        ensureRegistered();
        const uint64_t sid = targetId(target);
        if (sid == 0)
            return;
        const double signedDx = Layout::edgeLeft(corner) ? -delta.x : delta.x;
        if (m_model.resizeTargetByPixels(sid, signedDx, workAreaRect().w))
            recalculate();
    }

    void CLeftscrollAlgorithm::applyPlacements(bool syncTargets) {
        ensureRegistered();
        if (syncTargets)
            syncTargetsFromSpace();

        const auto ws = ownerWorkspace();
        if (LayoutCommon::hasCoveringFullscreen(ws))
            return;

        const bool                holdCamera = isWorkspaceCameraHeld(ws) || (g_state.pan.active && g_state.pan.ws.lock() == ws);
        const Config::CCssGapData gapsIn     = currentGapsData();
        const auto                placements = m_model.computePlacements(workAreaRect(), currentGaps(), !holdCamera);

        for (const auto& [sid, p] : placements) {
            auto it = m_targets.find(sid);
            if (it == m_targets.end())
                continue;
            if (auto t = it->second.lock()) {
                if (t->floating())
                    continue;
                auto w = t->window();
                if (w && Fullscreen::controller()->isFullscreen(w)) {
                    setWindowManagedHidden(w, false);
                    continue;
                }

                // All tiled windows in leftscroll are visible: clear any leftover hidden state (e.g. after switching from papyrus tabs).
                if (w && (w->isHidden() || g_state.managedHiddenWindows.contains(sid)))
                    setWindowManagedHidden(w, false);

                Layout::STargetBox tbox;
                tbox.logicalBox = CBox{p.rect.x, p.rect.y, p.rect.w, p.rect.h};
                const double gl = p.gapLeft ? gapsIn.m_left : 0.0;
                const double gt = p.gapTop ? gapsIn.m_top : 0.0;
                const double gr = p.gapRight ? gapsIn.m_right : 0.0;
                const double gb = p.gapBottom ? gapsIn.m_bottom : 0.0;
#if PAPYRUS_NEW_API
                tbox.visualGaps = SBoxExtents{{gl, gt}, {gr, gb}};
#else
                tbox.visualBox = CBox{
                    p.rect.x + gl,
                    p.rect.y + gt,
                    std::max(1.0, p.rect.w - gl - gr),
                    std::max(1.0, p.rect.h - gt - gb),
                };
#endif
                t->setPositionGlobal(tbox);
            }
        }
    }

    void CLeftscrollAlgorithm::recalculate([[maybe_unused]] Layout::eRecalculateReason reason) {
        applyPlacements(true);
    }

    SP<Layout::ITarget> CLeftscrollAlgorithm::getNextCandidate(SP<Layout::ITarget> old) {
        ensureRegistered();
        auto resolve = [&](uint64_t sid) -> SP<Layout::ITarget> {
            if (auto it = m_targets.find(sid); it != m_targets.end()) {
                if (auto t = it->second.lock(); t && t->window() && t->window()->mapped())
                    return t;
            }
            return nullptr;
        };

        if (old && m_lastRemovedTarget.lock() == old && m_lastRemovedNeighborId.has_value()) {
            if (auto cand = resolve(*m_lastRemovedNeighborId))
                return cand;
        }
        const uint64_t sid  = targetId(old);
        const auto     next = (sid != 0) ? m_model.getNextCandidate(sid) : m_model.focusedWindowId();
        if (!next)
            return nullptr;
        return resolve(*next);
    }

    void CLeftscrollAlgorithm::swapTargets(SP<Layout::ITarget> a, SP<Layout::ITarget> b) {
        ensureRegistered();
        const uint64_t sa = targetId(a);
        const uint64_t sb = targetId(b);
        if (sa == 0 || sb == 0)
            return;
        if (m_model.swapWindows(sa, sb))
            recalculate();
    }

    void CLeftscrollAlgorithm::moveTargetInDirection(SP<Layout::ITarget> t, Math::eDirection dir, [[maybe_unused]] bool silent) {
        ensureRegistered();
        const uint64_t sid = targetId(t);
        if (sid != 0)
            m_model.focusWindow(sid);

        bool changed = false;
        switch (dir) {
            case Math::DIRECTION_LEFT: changed = m_model.moveCol(-1); break;
            case Math::DIRECTION_RIGHT: changed = m_model.moveCol(1); break;
            case Math::DIRECTION_UP: changed = m_model.moveWinInCol(-1); break;
            case Math::DIRECTION_DOWN: changed = m_model.moveWinInCol(1); break;
            default: break;
        }
        if (changed)
            recalculate();
    }

    std::optional<Vector2D> CLeftscrollAlgorithm::predictSizeForNewTarget() {
        ensureRegistered();
        const Leftscroll::SRect pred = m_model.predictNextSize(workAreaRect());
        if (pred.w > 1.0 && pred.h > 1.0)
            return Vector2D{pred.w, pred.h};
        return std::nullopt;
    }

    void CLeftscrollAlgorithm::onWindowFocused(const PHLWINDOW& w) {
        if (!w || w->isFloating())
            return;
        ensureRegistered();
        const uint64_t sid = w->metadata().stableID();
        if (sid == 0)
            return;

        if (w->isHidden())
            setWindowManagedHidden(w, false);

        const auto res = m_model.focusWindow(sid, !g_state.suppressFocusRingPush);
        if (!res.found)
            return;

        // Always refit camera on focus even when `!res.colChanged` (e.g. returning from floating or after pan).
        const auto ws = ownerWorkspace();
        if (ws && ws->visible())
            recalculate();
    }

    Config::ErrorResult CLeftscrollAlgorithm::layoutMsg(const std::string_view& sv) {
        ensureRegistered();
        syncTargetsFromSpace();

        const auto ws          = ownerWorkspace();
        const auto activeW     = Desktop::focusState()->window();
        const bool activeFloat = activeW && activeW->isFloating() && activeW->m_workspace == ws;
        if (activeW && !activeW->isFloating() && activeW->m_workspace == ws) {
            const uint64_t sid = activeW->metadata().stableID();
            if (m_model.focusedWindowId() != sid)
                m_model.focusWindow(sid);
        }

        const auto [cmd, rest] = splitCmd(sv);
        const Leftscroll::SRect area = workAreaRect();

        if (cmd.empty() || cmd == "sync") {
            applyPlacements(false);
            return {};
        }

        if (activeFloat &&
            (cmd == "move" || cmd == "movecol" || cmd == "movewin" || cmd == "resize" || cmd == "colresize" || cmd == "resize_dir" || cmd == "cycle_size" ||
             cmd == "set_size" || cmd == "toggle_size" || cmd == "consume" || cmd == "admit" || cmd == "expel" || cmd == "consume_or_expel")) {
            return {};
        }

        if (cmd == "focus") {
            const auto toks = splitTokensCsv(rest);
            if (toks.empty())
                return Config::configError("leftscroll: focus expects l, r, u, d, first, or last");
            const std::string dir = normalizeDir(toks[0]);
            bool              warp = false;
            for (size_t i = 1; i < toks.size(); ++i) {
                if (toks[i] == "warp")
                    warp = true;
            }
            std::optional<uint64_t> targetSid;
            if (dir == "l")
                targetSid = m_model.focusCol(-1);
            else if (dir == "r")
                targetSid = m_model.focusCol(1);
            else if (dir == "u")
                targetSid = m_model.focusInCol(-1);
            else if (dir == "d")
                targetSid = m_model.focusInCol(1);
            else if (dir == "first" || dir == "beg" || dir == "beginning")
                targetSid = m_model.focusFirst();
            else if (dir == "last" || dir == "end")
                targetSid = m_model.focusLast();
            else
                return Config::configError("leftscroll: focus expects l, r, u, d, first, or last");

            // Position windows first so compositor focus and optional cursor warp land on the updated geometry.
            applyPlacements(false);
            if (targetSid)
                focusWindowById(*targetSid, warp);
            damageActiveMonitor();
            return {};
        }

        if (cmd == "move") {
            const auto toks = splitTokensCsv(rest);
            if (toks.empty())
                return Config::configError("leftscroll: move expects l, r, u, d, beg, or end");
            const std::string dir = normalizeDir(toks[0]);
            if (dir == "l")
                m_model.moveCol(-1);
            else if (dir == "r")
                m_model.moveCol(1);
            else if (dir == "u")
                m_model.moveWinInCol(-1);
            else if (dir == "d")
                m_model.moveWinInCol(1);
            else if (dir == "beg" || dir == "beginning" || dir == "first")
                m_model.moveColEdge(false);
            else if (dir == "end" || dir == "last")
                m_model.moveColEdge(true);
            else
                return Config::configError("leftscroll: move expects l, r, u, d, beg, or end");
            applyPlacements(false);
            damageActiveMonitor();
            return {};
        }

        if (cmd == "movecol") {
            const std::string dir = normalizeDir(rest);
            if (dir == "l")
                m_model.moveCol(-1);
            else if (dir == "r")
                m_model.moveCol(1);
            else if (dir == "beg" || dir == "beginning" || dir == "first")
                m_model.moveColEdge(false);
            else if (dir == "end" || dir == "last")
                m_model.moveColEdge(true);
            else
                return Config::configError("leftscroll: movecol expects l, r, beg, or end");
            applyPlacements(false);
            return {};
        }

        if (cmd == "movewin") {
            const std::string dir = normalizeDir(rest);
            if (dir == "u")
                m_model.moveWinInCol(-1);
            else if (dir == "d")
                m_model.moveWinInCol(1);
            else
                return Config::configError("leftscroll: movewin expects u or d");
            applyPlacements(false);
            return {};
        }

        if (cmd == "resize" || cmd == "colresize") {
            const auto [ok, err] = m_model.resizeFocused(rest);
            if (!ok)
                return Config::configError(err);
            applyPlacements(false);
            return {};
        }

        if (cmd == "resize_dir") {
            const auto [dirRaw, stepStr] = splitCmd(rest);
            const std::string dir        = normalizeDir(dirRaw);
            double            step       = std::isfinite(m_model.cfg.widthStep) ? m_model.cfg.widthStep : 0.05;
            if (!stepStr.empty()) {
                const auto parsed = parseStrictDouble(stepStr);
                if (!parsed)
                    return Config::configError("leftscroll: resize_dir got non-numeric step '" + stepStr + "'");
                step = *parsed;
            }
            if (dir == "l") {
                if (!m_model.columns.empty()) {
                    const size_t ci = std::min(m_model.focusedCol, m_model.columns.size() - 1);
                    m_model.setSize(m_model.columns[ci].width - step);
                }
            } else if (dir == "r") {
                if (!m_model.columns.empty()) {
                    const size_t ci = std::min(m_model.focusedCol, m_model.columns.size() - 1);
                    m_model.setSize(m_model.columns[ci].width + step);
                }
            } else if (dir == "u" || dir == "d") {
                // Uniform vertical stack in leftscroll: accept silently for bind parity.
                return {};
            } else {
                return Config::configError("leftscroll: resize_dir expects l, r, u, or d");
            }
            applyPlacements(false);
            return {};
        }

        if (cmd == "cycle_size") {
            const auto [tok1, tok2] = splitCmd(rest);
            bool forward            = true;
            if (tok1 == "v" || tok1 == "vertical")
                return {};
            const std::string& dirTok = (tok1 == "h" || tok1 == "horizontal") ? tok2 : tok1;
            if (dirTok == "prev" || dirTok == "-conf")
                forward = false;
            m_model.cycleSize(forward);
            applyPlacements(false);
            return {};
        }

        if (cmd == "set_size") {
            const auto [tok1, tok2] = splitCmd(rest);
            if (tok1 == "v" || tok1 == "vertical")
                return {};
            const std::string& valStr = (tok1 == "h" || tok1 == "horizontal") ? tok2 : tok1;
            const auto         parsed = parseStrictDouble(valStr);
            if (!parsed)
                return Config::configError("leftscroll: set_size expects [h] <fraction>");
            m_model.setSize(*parsed);
            applyPlacements(false);
            return {};
        }

        if (cmd == "toggle_size") {
            const auto            toks  = splitTokensCsv(rest);
            const std::string     scope = toks.empty() ? "this" : toks[0];
            std::optional<double> wOpt;
            if (toks.size() >= 2) {
                wOpt = parseStrictDouble(toks[1]);
                if (!wOpt)
                    return Config::configError("leftscroll: toggle_size requires finite dimensions");
            }
            if (toks.size() >= 3 && !parseStrictDouble(toks[2]).has_value())
                return Config::configError("leftscroll: toggle_size requires finite dimensions");
            m_model.toggleSize(scope, wOpt);
            applyPlacements(false);
            return {};
        }

        if (cmd == "fit" || cmd == "fit_size") {
            std::string body = rest;
            if (cmd == "fit_size") {
                const auto [axis, afterAxis] = splitCmd(rest);
                if (axis == "v" || axis == "vertical")
                    return {};
                body = (axis == "h" || axis == "horizontal") ? afterAxis : rest;
            }
            const auto [sub, modeStr] = splitCmd(body);
            const bool equal          = (modeStr == "equal");
            if (!m_model.fit(sub, equal, area.w, currentGaps()))
                return Config::configError("leftscroll: fit expects active, visible, all, toend, tobeg, expand, or restore");
            applyPlacements(false);
            return {};
        }

        if (cmd == "align") {
            m_model.align(rest.empty() ? "cycle" : rest, area.w);
            applyPlacements(false);
            return {};
        }

        if (cmd == "center") {
            m_model.centerCamera(area.w);
            applyPlacements(false);
            return {};
        }

        if (cmd == "inhibit_scroll") {
            const bool locked = m_model.setInhibitScroll(rest);
            notifyUser(locked ? "Papyrus leftscroll: camera locked" : "Papyrus leftscroll: camera unlocked");
            applyPlacements(false);
            return {};
        }

        if (cmd == "consume" || cmd == "admit") {
            m_model.consume();
            applyPlacements(false);
            return {};
        }

        if (cmd == "expel") {
            const auto prevFocus = m_model.focusedWindowId();
            const bool expelled  = m_model.expel();
            applyPlacements(false);
            if (expelled) {
                const auto nextFocus = m_model.focusedWindowId();
                if (nextFocus && nextFocus != prevFocus)
                    focusWindowById(*nextFocus);
            }
            return {};
        }

        if (cmd == "consume_or_expel") {
            m_model.consumeOrExpel();
            applyPlacements(false);
            return {};
        }

        if (cmd == "space") {
            const auto [op, slot] = splitCmd(rest);
            cmdSpace(op, slot, nullptr, this);
            return {};
        }

        if (cmd == "focus_ring") {
            cmdFocusRing(rest.empty() ? "prev" : rest, nullptr, this);
            return {};
        }

        if (cmd == "overview" || cmd == "scale_workspace") {
            const auto [op, valStr] = splitCmd(rest);
            if (cmd == "overview" || op == "overview") {
                cmdOverview((cmd == "overview" && !op.empty()) ? op : "toggle");
            } else {
                float v = 0.0f;
                if (!valStr.empty()) {
                    const auto parsed = parseStrictFloat(valStr);
                    if (!parsed)
                        return Config::configError("leftscroll: scale_workspace requires a finite number");
                    v = *parsed;
                }
                cmdScaleWorkspace(op.empty() ? "reset" : op, v);
            }
            return {};
        }

        if (cmd == "scale_workspaces") {
            cmdOverviewWorkspaces(rest.empty() ? "toggle" : rest);
            return {};
        }

        if (cmd == "scale_content") {
            const auto [op, valStr] = splitCmd(rest);
            float v                 = 0.0f;
            if (!valStr.empty()) {
                const auto parsed = parseStrictFloat(valStr);
                if (!parsed)
                    return Config::configError("leftscroll: scale_content requires a finite number");
                v = *parsed;
            }
            cmdScaleContent(op.empty() ? "reset" : op, v);
            return {};
        }

        if (cmd == "jump") {
            cmdJump(rest.empty() ? "windows" : rest);
            return {};
        }

        if (cmd == "trail") {
            cmdTrail(rest);
            return {};
        }

        if (cmd == "trailmark") {
            cmdTrailmark(rest);
            return {};
        }

        if (cmd == "selection") {
            cmdSelection(rest);
            return {};
        }

        if (cmd == "killactive") {
            cmdKillActive();
            return {};
        }

        if (cmd == "togglefocuslayer") {
            cmdToggleFocusLayer(rest != "nowarp");
            return {};
        }

        if (cmd == "warpcursor") {
            cmdWarpCursor();
            return {};
        }

        if (cmd == "movetoworkspace") {
            const auto toks = splitTokensCsv(rest);
            if (!toks.empty()) {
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
                cmdMoveToWorkspace(toks[0], follow, warp);
            }
            return {};
        }

        if (cmd == "debugnodes") {
            notifyUser("Papyrus leftscroll state logged");
            (void)cmdDebugNodes(nullptr);
            return {};
        }

        return Config::configError("leftscroll: unknown command '" + cmd + "'");
    }

    std::string CLeftscrollAlgorithm::debugStateJson() const {
        const char* alignStr = "auto";
        switch (m_model.alignX) {
            case Leftscroll::eAlign::Beginning: alignStr = "beginning"; break;
            case Leftscroll::eAlign::Center: alignStr = "center"; break;
            case Leftscroll::eAlign::End: alignStr = "end"; break;
            case Leftscroll::eAlign::Auto: break;
        }
        std::ostringstream oss;
        oss << "{\"focusedCol\":" << m_model.focusedCol << ",\"offset\":" << m_model.offset << ",\"defaultWidth\":" << m_model.cfg.defaultWidth
            << ",\"wrapFocus\":" << (m_model.cfg.wrapFocus ? "true" : "false") << ",\"alignX\":\"" << alignStr
            << "\",\"inhibitScroll\":" << (m_model.inhibitScroll ? "true" : "false") << ",\"columns\":[";
        for (size_t ci = 0; ci < m_model.columns.size(); ++ci) {
            if (ci > 0)
                oss << ",";
            const auto& col = m_model.columns[ci];
            oss << "{\"width\":" << col.width << ",\"focus\":" << col.focus << ",\"ids\":[";
            for (size_t ri = 0; ri < col.ids.size(); ++ri) {
                if (ri > 0)
                    oss << ",";
                oss << col.ids[ri];
            }
            oss << "]}";
        }
        oss << "]}";
        return oss.str();
    }

} // namespace Papyrus
