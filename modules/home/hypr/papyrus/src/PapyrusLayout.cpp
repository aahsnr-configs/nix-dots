#include "PapyrusLayout.hpp"

#include <algorithm>
#include <cmath>
#include <sstream>
#include <string>

namespace __attribute__((visibility("hidden"))) Papyrus {

    namespace {
        std::pair<std::string, std::string> splitCmd(const std::string_view& sv) {
            std::string s(sv);
            const auto  first = s.find_first_not_of(" \t\r\n");
            if (first == std::string::npos)
                return {"", ""};
            const auto last = s.find_last_not_of(" \t\r\n");
            s               = s.substr(first, last - first + 1);
            const auto sep  = s.find_first_of(" \t");
            if (sep == std::string::npos)
                return {s, ""};
            std::string rest = s.substr(sep + 1);
            const auto  rf   = rest.find_first_not_of(" \t");
            return {s.substr(0, sep), (rf == std::string::npos) ? "" : rest.substr(rf)};
        }

        std::vector<std::string> splitTokens(const std::string& raw) {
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

        std::string dirToString(Math::eDirection d) {
            switch (d) {
                case Math::DIRECTION_LEFT: return "l";
                case Math::DIRECTION_RIGHT: return "r";
                case Math::DIRECTION_UP: return "u";
                case Math::DIRECTION_DOWN: return "d";
                default: return "";
            }
        }

        std::string normalizeDir(const std::string& d) {
            if (d == "l" || d == "left")
                return "l";
            if (d == "r" || d == "right")
                return "r";
            if (d == "u" || d == "up")
                return "u";
            if (d == "d" || d == "down")
                return "d";
            return d;
        }
    } // namespace

    CPapyrusAlgorithm::CPapyrusAlgorithm(eWorkspaceMode mode) : m_model(loadModelConfig(nullptr, mode), mode) {
        g_state.liveAlgos.insert(this);
    }

    CPapyrusAlgorithm::~CPapyrusAlgorithm() {
        unhideAllManagedWindows();
        g_state.liveAlgos.erase(this);
        if (m_registeredWs != nullptr) {
            auto it = g_state.algos.find(m_registeredWs);
            if (it != g_state.algos.end() && it->second == this)
                g_state.algos.erase(it);
        }
    }

    PHLWORKSPACE CPapyrusAlgorithm::ownerWorkspace() const {
        const auto parent = m_parent.lock();
        const auto space  = parent ? parent->space() : nullptr;
        return space ? space->workspace() : nullptr;
    }

    void CPapyrusAlgorithm::ensureRegistered() {
        const auto               ws  = ownerWorkspace();
        Workspace::CHLWorkspace* ptr = wsPtr(ws);
        if (!ptr || ptr == m_registeredWs)
            return;
        if (m_registeredWs != nullptr) {
            auto it = g_state.algos.find(m_registeredWs);
            if (it != g_state.algos.end() && it->second == this)
                g_state.algos.erase(it);
        }
        m_registeredWs     = ptr;
        g_state.algos[ptr] = this;
        m_model.cfg        = loadModelConfig(ws, m_model.workspaceMode);
    }

    void CPapyrusAlgorithm::unhideAllManagedWindows() {
        for (const auto& [sid, tRef] : m_targets) {
            if (auto t = tRef.lock()) {
                if (auto w = t->window(); w && w->isHidden())
                    w->setHidden(false);
            } else if (auto w = findWindowByStableId(sid); w && w->isHidden()) {
                w->setHidden(false);
            }
        }
    }

    SRect CPapyrusAlgorithm::workAreaRect() const {
        const auto parent = m_parent.lock();
        const auto space  = parent ? parent->space() : nullptr;
        if (!space)
            return {0.0, 0.0, 1920.0, 1080.0};
        const CBox& box = space->workArea();
        return {box.x, box.y, box.width, box.height};
    }

    Config::CCssGapData CPapyrusAlgorithm::currentGapsData() const {
        if (const auto ws = ownerWorkspace()) {
            if (const auto rule = Config::workspaceRuleMgr()->getWorkspaceRuleFor(ws); rule && rule->m_gapsIn.has_value())
                return *rule->m_gapsIn;
        }
        static auto PGAPSINDATA = CConfigValue<Config::IComplexConfigValue>("general:gaps_in");
        if (auto* const ptr = sc<Config::CCssGapData*>(PGAPSINDATA.ptr()))
            return *ptr;
        return Config::CCssGapData(m_model.cfg.fallbackGaps);
    }

    double CPapyrusAlgorithm::currentGaps() const {
        const auto g = currentGapsData();
        return std::max(0.0, m_model.transposed ? (g.m_top + g.m_bottom) * 0.5 : (g.m_left + g.m_right) * 0.5);
    }

    uint64_t CPapyrusAlgorithm::targetId(const SP<Layout::ITarget>& t) const {
        if (!t)
            return 0;
        const auto w = t->window();
        return w ? w->metadata().stableID() : 0;
    }

    void CPapyrusAlgorithm::focusWindowById(uint64_t sid, bool warp) {
        PHLWINDOW targetW = nullptr;
        if (auto it = m_targets.find(sid); it != m_targets.end()) {
            if (auto t = it->second.lock())
                targetW = t->window();
        }
        if (!targetW)
            targetW = findWindowByStableId(sid);
        if (!targetW)
            return;

        if (targetW->isHidden())
            targetW->setHidden(false);
        Desktop::focusState()->fullWindowFocus(targetW, Desktop::FOCUS_REASON_KEYBIND);
        if (warp)
            warpCursorToWindow(targetW, true);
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

        // Remove stale entries no longer in the tiled space.
        std::vector<uint64_t> toRemove;
        for (const auto& [sid, _] : m_targets) {
            if (!live.contains(sid))
                toRemove.push_back(sid);
        }
        for (uint64_t sid : toRemove) {
            if (auto w = findWindowByStableId(sid); w && w->isHidden())
                w->setHidden(false);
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
            m_prevFocusedBeforeNoFocus = m_model.focusedWindowId();
            m_suppressAutoFocusId      = sid;
        } else {
            m_suppressAutoFocusId.reset();
            m_prevFocusedBeforeNoFocus.reset();
        }

        m_targets[sid] = target;
        m_model.insertWindow(sid);
        recalculate();
    }

    void CPapyrusAlgorithm::movedTarget(SP<Layout::ITarget> target, std::optional<Vector2D> focalPoint) {
        ensureRegistered();
        const uint64_t sid = targetId(target);
        if (sid == 0)
            return;

        if (auto w = target->window(); w && w->isHidden())
            w->setHidden(false);

        m_targets[sid] = target;
        if (focalPoint.has_value())
            m_model.dropAtPoint(sid, focalPoint->x, focalPoint->y, workAreaRect(), currentGaps());
        else
            m_model.insertWindow(sid);
        recalculate();
    }

    void CPapyrusAlgorithm::removeTarget(SP<Layout::ITarget> target) {
        ensureRegistered();
        const uint64_t sid = targetId(target);
        if (sid == 0)
            return;

        if (auto w = target->window(); w && w->isHidden())
            w->setHidden(false);

        m_lastRemovedTarget     = target;
        m_lastRemovedNeighborId = m_model.getNextCandidate(sid);
        if (m_suppressAutoFocusId && *m_suppressAutoFocusId == sid)
            m_suppressAutoFocusId.reset();
        if (m_prevFocusedBeforeNoFocus && *m_prevFocusedBeforeNoFocus == sid)
            m_prevFocusedBeforeNoFocus.reset();

        m_targets.erase(sid);
        m_model.removeWindow(sid);
        recalculate();
    }

    void CPapyrusAlgorithm::resizeTarget(const Vector2D& delta, SP<Layout::ITarget> target, Layout::eRectCorner /*corner*/) {
        ensureRegistered();
        const uint64_t sid = targetId(target);
        if (sid == 0)
            return;

        const SRect area = workAreaRect();
        if (area.w <= 1.0 || area.h <= 1.0)
            return;

        if (std::abs(delta.x) > 0.1)
            m_model.resizeDelta(true, delta.x / area.w, sid);
        if (std::abs(delta.y) > 0.1)
            m_model.resizeDelta(false, delta.y / area.h, sid);
        recalculate();
    }

    void CPapyrusAlgorithm::recalculate(Layout::eRecalculateReason /*reason*/) {
        ensureRegistered();
        syncTargetsFromSpace();
        if (m_model.empty()) {
            m_model.lastTabBars.clear();
            m_model.lastRaisedNodeRect.reset();
            return;
        }

        const auto ws = ownerWorkspace();
        // Let Hyprland's default fullscreen handler manage covering fullscreen/maximized windows uninterrupted.
        if (ws) {
            if (const auto fsWin = Fullscreen::controller()->getFullscreenWindow(ws, true); fsWin && !Fullscreen::controller()->layoutManagedFS(fsWin)) {
                if (fsWin->isHidden())
                    fsWin->setHidden(false);
                return;
            }
        }

        const bool                holdCamera = isWorkspaceCameraHeld(ws) || (g_state.pan.active && g_state.pan.ws.lock() == ws);
        const Config::CCssGapData gapsIn     = currentGapsData();
        const auto                placements = m_model.computeDetailedPlacements(workAreaRect(), currentGaps(), holdCamera);

        for (const auto& [sid, p] : placements) {
            auto it = m_targets.find(sid);
            if (it == m_targets.end())
                continue;
            if (auto t = it->second.lock()) {
                if (t->floating())
                    continue;
                auto w = t->window();
                if (w && Fullscreen::controller()->isFullscreen(w)) {
                    if (w->isHidden())
                        w->setHidden(false);
                    continue;
                }

                if (w && w->isHidden() != p.hidden)
                    w->setHidden(p.hidden);

                Layout::STargetBox tbox;
                tbox.logicalBox = CBox{p.rect.x, p.rect.y, p.rect.w, p.rect.h};
                tbox.visualGaps = SBoxExtents{
                    {p.gapLeft ? gapsIn.m_left : 0.0, p.gapTop ? gapsIn.m_top : 0.0},
                    {p.gapRight ? gapsIn.m_right : 0.0, p.gapBottom ? gapsIn.m_bottom : 0.0},
                };
                t->setPositionGlobal(tbox);
            }
        }
    }

    SP<Layout::ITarget> CPapyrusAlgorithm::getNextCandidate(SP<Layout::ITarget> old) {
        ensureRegistered();
        auto resolveUnhidden = [&](uint64_t sid) -> SP<Layout::ITarget> {
            if (auto it = m_targets.find(sid); it != m_targets.end()) {
                if (auto t = it->second.lock(); t && t->window() && t->window()->mapped()) {
                    if (t->window()->isHidden())
                        t->window()->setHidden(false);
                    return t;
                }
            }
            return nullptr;
        };

        if (old && m_lastRemovedTarget.lock() == old && m_lastRemovedNeighborId.has_value()) {
            if (auto cand = resolveUnhidden(*m_lastRemovedNeighborId))
                return cand;
        }
        const uint64_t sid  = targetId(old);
        const auto     next = (sid != 0) ? m_model.getNextCandidate(sid) : m_model.focusedWindowId();
        if (!next)
            return nullptr;
        return resolveUnhidden(*next);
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

    void CPapyrusAlgorithm::moveTargetInDirection(SP<Layout::ITarget> t, Math::eDirection dir, bool /*silent*/) {
        ensureRegistered();
        const uint64_t sid = targetId(t);
        if (sid != 0)
            m_model.focusWindow(sid);
        const std::string d = dirToString(dir);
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

        if (m_suppressAutoFocusId && *m_suppressAutoFocusId == sid) {
            m_suppressAutoFocusId.reset();
            const auto prev = m_prevFocusedBeforeNoFocus;
            m_prevFocusedBeforeNoFocus.reset();
            if (reason == Desktop::FOCUS_REASON_NEW_WINDOW && prev && *prev != sid && m_model.findWindow(*prev).has_value()) {
                focusWindowById(*prev);
                return;
            }
        }

        const bool wasHidden = w->isHidden();
        if (wasHidden)
            w->setHidden(false);
        const bool changed = m_model.focusWindow(sid);
        if (changed || wasHidden)
            recalculate();
    }

    void CPapyrusAlgorithm::panBy(double dx, double dy) {
        ensureRegistered();
        const SRect area = workAreaRect();
        m_model.panCamera(dx, dy, area.w, area.h);
        recalculate();
    }

    void CPapyrusAlgorithm::finishPanSnap() {
        ensureRegistered();
        const SRect area = workAreaRect();
        if (auto sid = m_model.snapAfterPan(area.w, area.h))
            focusWindowById(*sid);
        recalculate();
    }

    Config::ErrorResult CPapyrusAlgorithm::layoutMsg(const std::string_view& sv) {
        ensureRegistered();
        syncTargetsFromSpace();

        const auto activeW     = Desktop::focusState()->window();
        const bool activeFloat = activeW && activeW->isFloating() && activeW->m_workspace == ownerWorkspace();
        if (activeW && !activeW->isFloating() && activeW->m_workspace == ownerWorkspace()) {
            // Preserve raised group focus when the focused leaf did not change!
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
            recalculate();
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
            recalculate();
            damageActiveMonitor();
            return {};
        }

        if (cmd == "focus") {
            const auto toks = splitTokens(rest);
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
            if (auto sid = m_model.focusDir(dir, visibleOnly)) {
                recalculate();
                focusWindowById(*sid, warp);
                damageActiveMonitor();
            }
            return {};
        }

        if (cmd == "move") {
            const auto toks = splitTokens(rest);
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
            recalculate();
            damageActiveMonitor();
            return {};
        }

        if (cmd == "movecol") {
            const std::string dir = normalizeDir(rest);
            if (dir != "l" && dir != "r" && dir != "beg" && dir != "beginning" && dir != "first" && dir != "end" && dir != "last")
                return Config::configError("papyrus: movecol expects l, r, beg, or end");
            m_model.moveDir(dir, false);
            recalculate();
            return {};
        }

        if (cmd == "movewin") {
            const std::string dir = normalizeDir(rest);
            if (dir != "u" && dir != "d")
                return Config::configError("papyrus: movewin expects u or d");
            m_model.moveDir(dir, false);
            recalculate();
            return {};
        }

        if (cmd == "makegroup") {
            const auto toks = splitTokens(rest);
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
            const auto         toks = splitTokens(rest);
            std::string        dir;
            std::optional<int> idx;
            std::string        mouseMode = "ignore";
            bool               wrap      = false;
            for (size_t i = 0; i < toks.size(); ++i) {
                const auto& t = toks[i];
                if (t == "l" || t == "left" || t == "r" || t == "right")
                    dir = normalizeDir(t);
                else if (t == "index" && i + 1 < toks.size()) {
                    try {
                        idx = std::stoi(toks[++i]);
                    } catch (...) {}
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
            const auto toks = splitTokens(rest);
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
            recalculate();
            return {};
        }

        if (cmd == "set_size") {
            const auto [axis, valStr] = splitCmd(rest);
            const bool horiz          = (axis != "v" && axis != "vertical");
            try {
                const double v = std::stod(valStr);
                if (!std::isfinite(v))
                    return Config::configError("papyrus: set_size requires a finite fraction");
                m_model.setSize(horiz, v);
            } catch (...) {
                return Config::configError("papyrus: set_size expects h|v <fraction>");
            }
            recalculate();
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
                try {
                    const double v = std::stod(rest);
                    if (!std::isfinite(v))
                        return Config::configError("papyrus: resize requires a finite argument");
                    if (!rest.empty() && (rest[0] == '+' || rest[0] == '-'))
                        m_model.resizeDelta(true, v);
                    else
                        m_model.setSize(true, v);
                } catch (...) {
                    return Config::configError("papyrus: resize got non-numeric argument '" + rest + "'");
                }
            }
            recalculate();
            return {};
        }

        if (cmd == "resize_dir") {
            const auto [dirRaw, stepStr] = splitCmd(rest);
            const std::string dir        = normalizeDir(dirRaw);
            double            step       = m_model.cfg.sizeStep;
            if (!stepStr.empty()) {
                try {
                    step = std::stod(stepStr);
                    if (!std::isfinite(step))
                        return Config::configError("papyrus: resize_dir requires a finite step");
                } catch (...) {
                    return Config::configError("papyrus: resize_dir got non-numeric step '" + stepStr + "'");
                }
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
            recalculate();
            return {};
        }

        if (cmd == "toggle_size") {
            std::istringstream iss(rest);
            std::string        scope;
            double             w = 1.0, h = 1.0;
            iss >> scope;
            if (scope.empty())
                scope = "this";
            std::optional<double> wOpt, hOpt;
            if (iss >> w) {
                if (!std::isfinite(w))
                    return Config::configError("papyrus: toggle_size requires finite dimensions");
                wOpt = w;
            }
            if (iss >> h) {
                if (!std::isfinite(h))
                    return Config::configError("papyrus: toggle_size requires finite dimensions");
                hOpt = h;
            }
            m_model.toggleSize(scope, wOpt, hOpt);
            recalculate();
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
            recalculate();
            return {};
        }

        if (cmd == "align" || cmd == "align_v" || cmd == "center") {
            const bool        forceV = (cmd == "align_v");
            const std::string arg    = (cmd == "center") ? "center" : (rest.empty() ? "cycle" : rest);
            m_model.align(arg, forceV, m_model.transposed ? area.h : area.w);
            recalculate();
            return {};
        }

        if (cmd == "admit" || cmd == "consume") {
            const int offset = (cmd == "admit" && (rest == "prev" || rest == "l")) ? -1 : 1;
            m_model.admit(offset);
            recalculate();
            damageActiveMonitor();
            return {};
        }

        if (cmd == "expel") {
            m_model.expel();
            recalculate();
            damageActiveMonitor();
            return {};
        }

        if (cmd == "promote") {
            m_model.promote();
            recalculate();
            damageActiveMonitor();
            return {};
        }

        if (cmd == "consume_or_expel") {
            m_model.consumeOrExpel();
            recalculate();
            damageActiveMonitor();
            return {};
        }

        if (cmd == "pin") {
            if (m_model.isTreeMode())
                return {};
            m_model.pin(rest);
            notifyUser("Papyrus: pin " + (rest.empty() ? std::string("toggle") : rest));
            recalculate();
            return {};
        }

        if (cmd == "transpose" || cmd == "layout_transpose") {
            m_model.transpose();
            notifyUser(m_model.isTreeMode() ? "Papyrus: flipped split axis" : (m_model.transposed ? "Papyrus: vertical rows" : "Papyrus: horizontal columns"));
            recalculate();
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
            recalculate();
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
                try {
                    if (!valStr.empty())
                        v = std::stof(valStr);
                } catch (...) {
                    return Config::configError("papyrus: scale_workspace requires a finite number");
                }
                if (!std::isfinite(v))
                    return Config::configError("papyrus: scale_workspace requires a finite number");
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
            try {
                if (!valStr.empty())
                    v = std::stof(valStr);
            } catch (...) {
                return Config::configError("papyrus: scale_content requires a finite number");
            }
            if (!std::isfinite(v))
                return Config::configError("papyrus: scale_content requires a finite number");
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
