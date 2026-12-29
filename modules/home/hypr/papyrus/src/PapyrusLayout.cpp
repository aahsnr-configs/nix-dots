#include "PapyrusLayout.hpp"
#include "CommonArgs.hpp"
#include "LayoutCommon.hpp"

#include <algorithm>
#include <cmath>
#include <string>
#include <vector>

namespace __attribute__((visibility("hidden"))) Papyrus {

    CPapyrusAlgorithm::CPapyrusAlgorithm(eWorkspaceMode mode) : m_model(loadModelConfig(nullptr, mode), mode) {
        g_state.liveAlgos.insert(this);
    }

    CPapyrusAlgorithm::~CPapyrusAlgorithm() {
        unhideAllManagedWindows();
        g_state.liveAlgos.erase(this);
        LayoutCommon::unregisterAlgo(this, m_registeredWs, g_state.algos);
    }

    PHLWORKSPACE CPapyrusAlgorithm::ownerWorkspace() const {
        return LayoutCommon::ownerWorkspace(m_parent);
    }

    void CPapyrusAlgorithm::ensureRegistered() {
        const auto ws = ownerWorkspace();
        if (LayoutCommon::ensureRegistered(this, ws, m_registeredWs, g_state.algos, g_state.leftscrollAlgos))
            m_model.cfg = loadModelConfig(ws, m_model.workspaceMode);
    }

    void CPapyrusAlgorithm::clearRegisteredWs(const PHLWORKSPACEREF& wsRef) {
        if (hasWeakRef(m_registeredWs) && m_registeredWs == wsRef)
            m_registeredWs.reset();
    }

    void CPapyrusAlgorithm::unhideAllManagedWindows() {
        for (const auto& [sid, tRef] : m_targets) {
            if (!g_state.managedHiddenWindows.contains(sid))
                continue;
            if (auto t = tRef.lock()) {
                if (auto w = t->window())
                    setWindowManagedHidden(w, false);
            } else if (auto w = findWindowByStableId(sid)) {
                setWindowManagedHidden(w, false);
            } else {
                g_state.managedHiddenWindows.erase(sid);
            }
        }
    }

    SRect CPapyrusAlgorithm::workAreaRect() const {
        return LayoutCommon::workAreaRect(m_parent);
    }

    Config::CCssGapData CPapyrusAlgorithm::currentGapsData() const {
        return LayoutCommon::currentGapsData(ownerWorkspace(), m_model.cfg.fallbackGaps);
    }

    double CPapyrusAlgorithm::currentGaps() const {
        const auto g = currentGapsData();
        return std::max(0.0, m_model.transposed ? (g.m_top + g.m_bottom) * 0.5 : (g.m_left + g.m_right) * 0.5);
    }

    uint64_t CPapyrusAlgorithm::targetId(const SP<Layout::ITarget>& t) const {
        return LayoutCommon::targetId(t);
    }

    void CPapyrusAlgorithm::focusWindowById(uint64_t sid, bool warp) {
        LayoutCommon::focusWindowById(m_targets, sid, warp);
    }

    void CPapyrusAlgorithm::killSubtreeByWindowId(uint64_t sid) {
        if (auto w = findWindowByStableId(sid))
            w->sendClose();
    }

    void CPapyrusAlgorithm::refreshConfig() {
        const auto newCfg = loadModelConfig(ownerWorkspace(), m_model.workspaceMode);
        m_model.cfg       = newCfg;
        if (!m_model.mode.centerHorizOverridden)
            m_model.mode.centerHoriz = newCfg.centerHorizIfFits;
        if (!m_model.mode.centerVertOverridden)
            m_model.mode.centerVert = newCfg.centerVertIfFits;
        recalculate();
    }

    void CPapyrusAlgorithm::syncFromSpace() {
        ensureRegistered();
        syncTargetsFromSpace();
    }

    void CPapyrusAlgorithm::syncTargetsFromSpace() {
        const auto parent = m_parent.lock();
        const auto space  = parent ? parent->space() : nullptr;
        if (!space)
            return;

        std::unordered_set<uint64_t> live;
        for (const auto& tRef : space->targets()) {
            auto t = tRef.lock();
            if (!t || t->floating())
                continue;
            const uint64_t sid = targetId(t);
            if (sid == 0)
                continue;
            live.insert(sid);
            m_targets[sid] = t;
            if (!m_model.findWindow(sid).has_value())
                m_model.insertWindow(sid);
        }

        std::vector<uint64_t> toRemove;
        for (const auto& [sid, _] : m_targets) {
            if (!live.contains(sid))
                toRemove.push_back(sid);
        }
        for (uint64_t sid : toRemove) {
            if (g_state.managedHiddenWindows.contains(sid)) {
                if (auto w = findWindowByStableId(sid))
                    setWindowManagedHidden(w, false);
                else
                    g_state.managedHiddenWindows.erase(sid);
            }
            m_targets.erase(sid);
            m_model.removeWindow(sid);
        }
    }

    void CPapyrusAlgorithm::newTarget(SP<Layout::ITarget> target) {
        ensureRegistered();
        const uint64_t sid = targetId(target);
        if (sid == 0)
            return;

        if (!m_model.mode.focusOnOpen) {
            PHLWINDOW prevW = Desktop::focusState()->window();
            // If rapid spawns fire before focus settles, preserve the original user-focused window (tiled OR floating).
            if (prevW && m_noFocusIds.contains(prevW->metadata().stableID()) && !m_noFocusQueue.empty())
                prevW = m_noFocusQueue.back().prevWindow.lock();
            if (!prevW) {
                if (const auto prevTid = m_model.focusedWindowId())
                    prevW = findWindowByStableId(*prevTid);
            }
            if (m_noFocusQueue.size() >= 16) {
                m_noFocusIds.erase(m_noFocusQueue.front().newWindowId);
                m_noFocusQueue.pop_front();
            }
            m_noFocusQueue.push_back({sid, prevW});
            m_noFocusIds.insert(sid);
        } else {
            m_noFocusQueue.clear();
            m_noFocusIds.clear();
        }

        m_targets[sid] = target;
        m_model.insertWindow(sid);
        recalculate();
    }

    void CPapyrusAlgorithm::movedTarget(SP<Layout::ITarget> target, std::optional<Vector2D> focalPoint) {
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
            m_model.dropAtPoint(sid, focalPoint->x, focalPoint->y, workAreaRect(), LayoutCommon::toModelGaps(currentGapsData()));
        else
            m_model.insertWindow(sid);
        recalculate();
    }

    void CPapyrusAlgorithm::removeTarget(SP<Layout::ITarget> target) {
        ensureRegistered();
        const uint64_t sid = targetId(target);
        if (sid == 0) {
            const auto purged = LayoutCommon::purgeTargetAndExpired(m_targets, target);
            for (uint64_t deadSid : purged) {
                m_noFocusIds.erase(deadSid);
                std::erase_if(m_noFocusQueue, [&](const SNoFocusRestore& r) { return r.newWindowId == deadSid; });
                g_state.managedHiddenWindows.erase(deadSid);
                m_model.removeWindow(deadSid);
            }
            if (!purged.empty())
                recalculate();
            return;
        }

        if (target) {
            if (auto w = target->window())
                setWindowManagedHidden(w, false);
            else
                g_state.managedHiddenWindows.erase(sid);
        } else {
            g_state.managedHiddenWindows.erase(sid);
        }

        m_lastRemovedTarget     = target;
        m_lastRemovedNeighborId = m_model.getNextCandidate(sid);
        if (m_noFocusIds.erase(sid) > 0)
            std::erase_if(m_noFocusQueue, [&](const SNoFocusRestore& r) { return r.newWindowId == sid; });

        m_targets.erase(sid);
        m_model.removeWindow(sid);
        recalculate();
    }

    void CPapyrusAlgorithm::resizeTarget(const Vector2D& delta, SP<Layout::ITarget> target, Layout::eRectCorner corner) {
        ensureRegistered();
        const uint64_t sid = targetId(target);
        if (sid == 0)
            return;

        const SRect area = workAreaRect();
        if (area.w <= 1.0 || area.h <= 1.0)
            return;

        const bool fromLeft = Layout::edgeLeft(corner);
        const bool fromTop  = Layout::edgeTop(corner);
        if (std::abs(delta.x) > 0.1)
            m_model.resizeDelta(true, (fromLeft ? -delta.x : delta.x) / area.w, sid, fromLeft);
        if (std::abs(delta.y) > 0.1)
            m_model.resizeDelta(false, (fromTop ? -delta.y : delta.y) / area.h, sid, fromTop);
        recalculate();
    }

    void CPapyrusAlgorithm::applyPlacements(bool syncTargets, bool buildTabBars, bool instantWarp) {
        ensureRegistered();
        if (syncTargets)
            syncTargetsFromSpace();

        if (m_model.empty()) {
            m_model.lastTabBars.clear();
            m_model.lastRaisedNodeRect.reset();
            return;
        }

        const auto ws = ownerWorkspace();
        if (LayoutCommon::hasCoveringFullscreen(ws)) {
            m_model.lastTabBars.clear();
            m_model.lastRaisedNodeRect.reset();
            return;
        }

        const bool                holdCamera = isWorkspaceCameraHeld(ws) || (g_state.pan.active && g_state.pan.ws.lock() == ws);
        const Config::CCssGapData gapsIn     = currentGapsData();
        const auto                placements = m_model.computeDetailedPlacements(workAreaRect(), LayoutCommon::toModelGaps(gapsIn), holdCamera, buildTabBars);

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

                if (w) {
                    if (p.hidden)
                        setWindowManagedHidden(w, true);
                    else if (w->isHidden() || g_state.managedHiddenWindows.contains(sid))
                        setWindowManagedHidden(w, false);
                }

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
                if (instantWarp && !m_model.isTreeMode()) {
                    if (const auto loc = m_model.findWindow(sid); loc && loc->first == m_model.focusedStrip)
                        t->warpPositionSize();
                }
            }
        }
    }

    void CPapyrusAlgorithm::recalculate([[maybe_unused]] Layout::eRecalculateReason reason) {
        applyPlacements(true, true);
    }

    SP<Layout::ITarget> CPapyrusAlgorithm::getNextCandidate(SP<Layout::ITarget> old) {
        ensureRegistered();
        // Pure read-only candidate lookup: never mutate window hidden state here.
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

    void CPapyrusAlgorithm::swapTargets(SP<Layout::ITarget> a, SP<Layout::ITarget> b) {
        ensureRegistered();
        const uint64_t sa = targetId(a);
        const uint64_t sb = targetId(b);
        if (sa == 0 || sb == 0)
            return;
        m_model.swapWindows(sa, sb);
        recalculate();
    }

    void CPapyrusAlgorithm::moveTargetInDirection(SP<Layout::ITarget> t, Math::eDirection dir, [[maybe_unused]] bool silent) {
        ensureRegistered();
        const uint64_t sid = targetId(t);
        if (sid != 0)
            m_model.focusWindow(sid);
        const std::string d = LayoutCommon::dirToString(dir);
        if (!d.empty()) {
            m_model.moveDir(d, false);
            recalculate();
        }
    }

    std::optional<Vector2D> CPapyrusAlgorithm::predictSizeForNewTarget() {
        ensureRegistered();
        const SRect pred = m_model.predictNextSize(workAreaRect());
        if (pred.w > 1.0 && pred.h > 1.0)
            return Vector2D{pred.w, pred.h};
        return std::nullopt;
    }

    void CPapyrusAlgorithm::onWindowFocused(const PHLWINDOW& w, Desktop::eFocusReason reason) {
        if (!w || w->isFloating())
            return;
        ensureRegistered();
        const uint64_t sid = w->metadata().stableID();

        if (m_noFocusIds.erase(sid) > 0) {
            PHLWINDOW prevW = nullptr;
            for (auto it = m_noFocusQueue.begin(); it != m_noFocusQueue.end(); ++it) {
                if (it->newWindowId == sid) {
                    prevW = it->prevWindow.lock();
                    m_noFocusQueue.erase(it);
                    break;
                }
            }
            if (reason == Desktop::FOCUS_REASON_NEW_WINDOW && prevW && prevW != w && prevW->mapped()) {
                const auto ws = ownerWorkspace();
                if (prevW->isFloating() && prevW->m_workspace == ws) {
                    Desktop::focusState()->fullWindowFocus(prevW, Desktop::FOCUS_REASON_KEYBIND);
                    return;
                }
                const uint64_t prevSid = prevW->metadata().stableID();
                if (prevSid != 0 && prevSid != sid && m_model.findWindow(prevSid).has_value()) {
                    focusWindowById(prevSid);
                    return;
                }
            }
        }

        const auto ws          = ownerWorkspace();
        const bool fromPointer = (reason == Desktop::FOCUS_REASON_FFM || (reason & Desktop::FOCUS_REASON_CLICK) != 0) && !isWorkspaceZoomed(ws);
        if (fromPointer && !m_model.isTreeMode() && !m_model.transposed) {
            if (const auto loc = m_model.findWindow(sid); loc && loc->first < m_model.strips.size() && m_model.strips[loc->first].windows.size() > 1) {
                if (m_model.verticalVisibleOverlap(sid, workAreaRect().h) <= 0.5)
                    return;
            }
        }

        const bool wasHidden = w->isHidden();
        if (wasHidden)
            setWindowManagedHidden(w, false);
        const bool changed = m_model.focusWindow(sid, !g_state.suppressFocusRingPush, fromPointer);
        if (changed || wasHidden)
            recalculate();
    }

    void CPapyrusAlgorithm::panBy(double dx, double dy) {
        ensureRegistered();
        const SRect area = workAreaRect();
        m_model.panCamera(dx, dy, area.w, area.h);
        // Pure camera pan: skip O(N) space reconciliation and tab-bar subtree allocations.
        applyPlacements(false, false);
    }

    void CPapyrusAlgorithm::finishPanSnap() {
        ensureRegistered();
        const SRect area = workAreaRect();
        if (auto sid = m_model.snapAfterPan(area.w, area.h))
            focusWindowById(*sid);
        recalculate();
    }

    SVerticalScrollResult CPapyrusAlgorithm::applyVerticalScrollDelta(double deltaPx, bool allowWrap, bool instantWarp) {
        ensureRegistered();
        const SRect area = workAreaRect();
        const auto  res  = m_model.scrollVerticalDelta(deltaPx, area.h, allowWrap, false);
        if (res.movedCamera || res.focusedId.has_value()) {
            applyPlacements(false, true, instantWarp && !res.wrapped);
            if (res.focusedId.has_value())
                focusWindowById(*res.focusedId, false);
            damageActiveMonitor();
        }
        return res;
    }

    Config::ErrorResult CPapyrusAlgorithm::layoutMsg(const std::string_view& sv) {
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
        const SRect  area      = workAreaRect();
        const double gaps      = currentGaps();

        if (activeFloat &&
            (cmd == "move" || cmd == "movecol" || cmd == "movewin" || cmd == "cycle_size" || cmd == "set_size" || cmd == "resize" || cmd == "colresize" ||
             cmd == "resize_dir" || cmd == "toggle_size" || cmd == "admit" || cmd == "consume" || cmd == "expel" || cmd == "promote" || cmd == "consume_or_expel" ||
             cmd == "pin" || cmd == "makegroup" || cmd == "changegroup" || cmd == "setephemeral" || cmd == "locktab" || cmd == "equalize" || cmd == "expand")) {
            return {};
        }

        if (cmd.empty() || cmd == "sync") {
            applyPlacements(false, true);
            return {};
        }

        if (cmd == "set_mode") {
            if (m_model.isTreeMode())
                return {};
            if (!m_model.setMode(rest))
                return Config::configError("papyrus: invalid set_mode token in '" + rest + "'");
            std::string posName = "after";
            switch (m_model.mode.insertPos) {
                case eInsertPos::Before: posName = "before"; break;
                case eInsertPos::End: posName = "end"; break;
                case eInsertPos::Beg: posName = "beg"; break;
                case eInsertPos::After: posName = "after"; break;
            }
            notifyUser(std::string("Papyrus: insert ") + (m_model.mode.insertVertical ? "↓ vertical" : "→ horizontal") + " (" + posName + ")");
            applyPlacements(false, true);
            damageActiveMonitor();
            return {};
        }

        if (cmd == "focus") {
            const auto toks = splitTokensCsv(rest);
            if (toks.empty())
                return Config::configError("papyrus: focus expects l, r, u, d, first, or last");
            const std::string dir = normalizeDir(toks[0]);
            if (dir != "l" && dir != "r" && dir != "u" && dir != "d" && dir != "first" && dir != "last" && dir != "beginning" && dir != "beg" && dir != "end")
                return Config::configError("papyrus: focus expects l, r, u, d, first, or last");
            bool visibleOnly = false;
            bool warp        = false;
            for (size_t i = 1; i < toks.size(); ++i) {
                if (toks[i] == "visible")
                    visibleOnly = true;
                else if (toks[i] == "warp")
                    warp = true;
            }
            if (!m_model.isTreeMode() && !m_model.transposed && (dir == "u" || dir == "d")) {
                if (isWorkspaceCameraHeld(ws)) {
                    if (auto sid = m_model.focusVerticalWrapped(dir == "d", visibleOnly)) {
                        applyPlacements(false, true);
                        focusWindowById(*sid, warp);
                        damageActiveMonitor();
                    }
                } else if (m_model.hasScrollableVerticalStack(area.h) && !m_model.hasInnerVerticalSplitStep(dir == "d", visibleOnly)) {
                    triggerSmoothVerticalScrollStep(ws, dir == "d", visibleOnly);
                } else {
                    const auto res = m_model.scrollVerticalStep(dir == "d", area.w, area.h, visibleOnly);
                    if (res.movedCamera || res.focusedId.has_value()) {
                        applyPlacements(false, true);
                        if (res.focusedId.has_value())
                            focusWindowById(*res.focusedId, warp);
                        damageActiveMonitor();
                    }
                }
                return {};
            }
            if (auto sid = m_model.focusDir(dir, visibleOnly)) {
                applyPlacements(false, true);
                focusWindowById(*sid, warp);
                damageActiveMonitor();
            }
            return {};
        }

        if (cmd == "move") {
            const auto toks = splitTokensCsv(rest);
            if (toks.empty())
                return Config::configError("papyrus: move expects l, r, u, d, beg, or end");
            const std::string dir = normalizeDir(toks[0]);
            if (dir != "l" && dir != "r" && dir != "u" && dir != "d" && dir != "beginning" && dir != "beg" && dir != "first" && dir != "end" && dir != "last")
                return Config::configError("papyrus: move expects l, r, u, d, beg, or end");
            bool nomode      = false;
            bool once        = false;
            bool visibleOnly = false;
            for (size_t i = 1; i < toks.size(); ++i) {
                if (toks[i] == "nomode")
                    nomode = true;
                else if (toks[i] == "once")
                    once = true;
                else if (toks[i] == "visible")
                    visibleOnly = true;
            }
            m_model.moveDir(dir, nomode, once, visibleOnly);
            applyPlacements(false, true);
            damageActiveMonitor();
            return {};
        }

        if (cmd == "movecol") {
            const std::string dir = normalizeDir(rest);
            if (dir != "l" && dir != "r" && dir != "beg" && dir != "beginning" && dir != "first" && dir != "end" && dir != "last")
                return Config::configError("papyrus: movecol expects l, r, beg, or end");
            m_model.moveDir(dir, false);
            applyPlacements(false, true);
            return {};
        }

        if (cmd == "movewin") {
            const std::string dir = normalizeDir(rest);
            if (dir != "u" && dir != "d")
                return Config::configError("papyrus: movewin expects u or d");
            m_model.moveDir(dir, false);
            applyPlacements(false, true);
            return {};
        }

        if (cmd == "makegroup") {
            const auto toks = splitTokensCsv(rest);
            if (toks.empty())
                return Config::configError("papyrus: makegroup expects h, v, tab, or opposite");
            bool          toggle = false;
            eEphemeralArg eph    = eEphemeralArg::Default;
            for (size_t i = 1; i < toks.size(); ++i) {
                if (toks[i] == "toggle")
                    toggle = true;
                else if (toks[i] == "ephemeral")
                    eph = eEphemeralArg::Ephemeral;
                else if (toks[i] == "force_ephemeral")
                    eph = eEphemeralArg::ForceEphemeral;
            }
            cmdMakeGroup(toks[0], toggle, eph, this);
            return {};
        }

        if (cmd == "changegroup") {
            cmdChangeGroup(rest.empty() ? "toggletab" : rest, this);
            return {};
        }

        if (cmd == "setephemeral") {
            cmdSetEphemeral(rest.empty() ? "toggle" : rest, this);
            return {};
        }

        if (cmd == "changefocus") {
            cmdChangeFocus(rest.empty() ? "raise" : rest, this);
            return {};
        }

        if (cmd == "focustab") {
            const auto         toks = splitTokensCsv(rest);
            std::string        dir;
            std::optional<int> idx;
            std::string        mouseMode = "ignore";
            bool               wrap      = false;
            for (size_t i = 0; i < toks.size(); ++i) {
                const auto& t = toks[i];
                if (t == "l" || t == "left" || t == "r" || t == "right")
                    dir = normalizeDir(t);
                else if (t == "index" && i + 1 < toks.size()) {
                    if (auto parsed = parseStrictInt64(toks[++i]))
                        idx = static_cast<int>(*parsed);
                } else if (t == "prioritize_hovered" || t == "require_hovered")
                    mouseMode = t;
                else if (t == "wrap")
                    wrap = true;
            }
            cmdFocusTab(dir, idx, mouseMode, wrap, this);
            return {};
        }

        if (cmd == "locktab") {
            eTabLockOp op = eTabLockOp::Toggle;
            if (rest == "lock")
                op = eTabLockOp::Lock;
            else if (rest == "unlock")
                op = eTabLockOp::Unlock;
            cmdLockTab(op, this);
            return {};
        }

        if (cmd == "equalize") {
            cmdEqualize(rest == "workspace" || rest == "recursive" || rest == "all", this);
            return {};
        }

        if (cmd == "expand") {
            cmdExpand(rest.empty() ? "expand" : rest, this);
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
            notifyUser("Papyrus nodes logged");
            (void)cmdDebugNodes(this);
            return {};
        }

        if (cmd == "cycle_size") {
            const auto [axis, dir] = splitCmd(rest);
            const bool horiz       = (axis != "v" && axis != "vertical");
            const bool forward     = (dir != "prev" && dir != "-conf");
            m_model.cycleSize(horiz, forward);
            applyPlacements(false, true);
            return {};
        }

        if (cmd == "set_size") {
            const auto [axis, valStr] = splitCmd(rest);
            const bool horiz          = (axis != "v" && axis != "vertical");
            const auto parsed         = parseStrictDouble(valStr);
            if (!parsed)
                return Config::configError("papyrus: set_size expects h|v <fraction>");
            m_model.setSize(horiz, *parsed);
            applyPlacements(false, true);
            return {};
        }

        if (cmd == "resize" || cmd == "colresize") {
            if (rest == "+conf" || rest == "next")
                m_model.cycleSize(true, true);
            else if (rest == "-conf" || rest == "prev")
                m_model.cycleSize(true, false);
            else if (rest == "+")
                m_model.resizeDelta(true, m_model.cfg.sizeStep);
            else if (rest == "-")
                m_model.resizeDelta(true, -m_model.cfg.sizeStep);
            else {
                const auto parsed = parseStrictDouble(rest);
                if (!parsed)
                    return Config::configError("papyrus: resize got non-numeric argument '" + rest + "'");
                if (!rest.empty() && (rest[0] == '+' || rest[0] == '-'))
                    m_model.resizeDelta(true, *parsed);
                else
                    m_model.setSize(true, *parsed);
            }
            applyPlacements(false, true);
            return {};
        }

        if (cmd == "resize_dir") {
            const auto [dirRaw, stepStr] = splitCmd(rest);
            const std::string dir        = normalizeDir(dirRaw);
            double            step       = m_model.cfg.sizeStep;
            if (!stepStr.empty()) {
                const auto parsed = parseStrictDouble(stepStr);
                if (!parsed)
                    return Config::configError("papyrus: resize_dir got non-numeric step '" + stepStr + "'");
                step = *parsed;
            }
            if (dir == "l")
                m_model.resizeDelta(true, -step);
            else if (dir == "r")
                m_model.resizeDelta(true, step);
            else if (dir == "u")
                m_model.resizeDelta(false, -step);
            else if (dir == "d")
                m_model.resizeDelta(false, step);
            else
                return Config::configError("papyrus: resize_dir expects l, r, u, or d");
            applyPlacements(false, true);
            return {};
        }

        if (cmd == "toggle_size") {
            const auto            toks  = splitTokensCsv(rest);
            const std::string     scope = toks.empty() ? "this" : toks[0];
            std::optional<double> wOpt, hOpt;
            if (toks.size() >= 2) {
                wOpt = parseStrictDouble(toks[1]);
                if (!wOpt)
                    return Config::configError("papyrus: toggle_size requires finite dimensions");
            }
            if (toks.size() >= 3) {
                hOpt = parseStrictDouble(toks[2]);
                if (!hOpt)
                    return Config::configError("papyrus: toggle_size requires finite dimensions");
            }
            m_model.toggleSize(scope, wOpt, hOpt);
            applyPlacements(false, true);
            return {};
        }

        if (cmd == "fit" || cmd == "fit_v" || cmd == "fit_size") {
            bool        horiz = (cmd != "fit_v");
            std::string body  = rest;
            if (cmd == "fit_size") {
                const auto [axis, afterAxis] = splitCmd(rest);
                horiz                        = (axis != "v" && axis != "vertical");
                body                         = afterAxis;
            }
            const auto [sub, modeStr] = splitCmd(body);
            const bool equal          = (modeStr == "equal");
            if (!m_model.fitSize(horiz, sub, equal, area.w, area.h, gaps))
                return Config::configError("papyrus: fit expects active, visible, all, toend, tobeg, expand, or restore");
            applyPlacements(false, true);
            return {};
        }

        if (cmd == "align" || cmd == "align_v" || cmd == "center") {
            const bool        forceV = (cmd == "align_v");
            const std::string arg    = (cmd == "center") ? "center" : (rest.empty() ? "cycle" : rest);
            m_model.align(arg, forceV, m_model.transposed ? area.h : area.w);
            applyPlacements(false, true);
            return {};
        }

        if (cmd == "admit" || cmd == "consume") {
            const int offset = (cmd == "admit" && (rest == "prev" || rest == "l")) ? -1 : 1;
            m_model.admit(offset);
            applyPlacements(false, true);
            damageActiveMonitor();
            return {};
        }

        if (cmd == "expel") {
            const auto prevFocus = m_model.focusedWindowId();
            m_model.expel();
            applyPlacements(false, true);
            const auto nextFocus = m_model.focusedWindowId();
            if (nextFocus && nextFocus != prevFocus)
                focusWindowById(*nextFocus);
            damageActiveMonitor();
            return {};
        }

        if (cmd == "promote") {
            m_model.promote();
            applyPlacements(false, true);
            damageActiveMonitor();
            return {};
        }

        if (cmd == "consume_or_expel") {
            m_model.consumeOrExpel();
            applyPlacements(false, true);
            damageActiveMonitor();
            return {};
        }

        if (cmd == "pin") {
            if (m_model.isTreeMode())
                return {};
            m_model.pin(rest);
            notifyUser("Papyrus: pin " + (rest.empty() ? std::string("toggle") : rest));
            applyPlacements(false, true);
            return {};
        }

        if (cmd == "transpose" || cmd == "layout_transpose") {
            m_model.transpose();
            notifyUser(m_model.isTreeMode() ? "Papyrus: flipped split axis" : (m_model.transposed ? "Papyrus: vertical rows" : "Papyrus: horizontal columns"));
            applyPlacements(false, true);
            damageActiveMonitor();
            return {};
        }

        if (cmd == "inhibit_scroll") {
            if (m_model.isTreeMode())
                return {};
            if (rest == "on" || rest == "1" || rest == "true")
                m_model.inhibitScroll = true;
            else if (rest == "off" || rest == "0" || rest == "false")
                m_model.inhibitScroll = false;
            else
                m_model.inhibitScroll = !m_model.inhibitScroll;
            notifyUser(m_model.inhibitScroll ? "Papyrus: camera locked" : "Papyrus: camera unlocked");
            applyPlacements(false, true);
            return {};
        }

        if (cmd == "space") {
            const auto [op, slot] = splitCmd(rest);
            cmdSpace(op, slot, this);
            return {};
        }

        if (cmd == "focus_ring") {
            cmdFocusRing(rest.empty() ? "prev" : rest, this);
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
                        return Config::configError("papyrus: scale_workspace requires a finite number");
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
                    return Config::configError("papyrus: scale_content requires a finite number");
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

        return Config::configError("papyrus: unknown layout command '" + cmd + "'");
    }

} // namespace Papyrus
