#include "LeftscrollLayout.hpp"

#include <algorithm>
#include <cmath>
#include <sstream>
#include <string>
#include <vector>

namespace __attribute__((visibility("hidden"))) Papyrus {

    namespace {
        std::string trimLs(const std::string& s) {
            const auto first = s.find_first_not_of(" \t\r\n");
            if (first == std::string::npos)
                return {};
            const auto last = s.find_last_not_of(" \t\r\n");
            return s.substr(first, last - first + 1);
        }

        std::pair<std::string, std::string> splitLsCmd(const std::string_view& sv) {
            const std::string s   = trimLs(std::string(sv));
            const auto        sep = s.find_first_of(" \t");
            if (sep == std::string::npos)
                return {s, ""};
            return {s.substr(0, sep), trimLs(s.substr(sep + 1))};
        }

        std::string normalizeLsDir(const std::string& raw) {
            const std::string d = trimLs(raw);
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

        std::vector<double> parseLsPresetList(const std::string& csv, const std::vector<double>& fallback) {
            std::vector<double> out;
            std::stringstream   ss(csv);
            std::string         tok;
            while (std::getline(ss, tok, ',')) {
                tok = trimLs(tok);
                if (tok.empty())
                    continue;
                try {
                    size_t       pos = 0;
                    const double v   = std::stod(tok, &pos);
                    if (pos == tok.size() && std::isfinite(v) && v >= 0.05 && v <= 1.0)
                        out.push_back(v);
                } catch (...) {}
            }
            return out.empty() ? fallback : out;
        }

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
                out.widthPresets = parseLsPresetList(c.leftscrollWidths->value(), out.widthPresets);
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
        if (m_registeredWs != nullptr) {
            auto it = g_state.leftscrollAlgos.find(m_registeredWs);
            if (it != g_state.leftscrollAlgos.end() && it->second == this)
                g_state.leftscrollAlgos.erase(it);
        }
    }

    PHLWORKSPACE CLeftscrollAlgorithm::ownerWorkspace() const {
        const auto parent = m_parent.lock();
        const auto space  = parent ? parent->space() : nullptr;
        return space ? space->workspace() : nullptr;
    }

    void CLeftscrollAlgorithm::ensureRegistered() {
        const auto               ws  = ownerWorkspace();
        Workspace::CHLWorkspace* ptr = wsPtr(ws);
        if (!ptr || ptr == m_registeredWs)
            return;
        if (m_registeredWs != nullptr) {
            auto it = g_state.leftscrollAlgos.find(m_registeredWs);
            if (it != g_state.leftscrollAlgos.end() && it->second == this)
                g_state.leftscrollAlgos.erase(it);
        }
        m_registeredWs               = ptr;
        g_state.leftscrollAlgos[ptr] = this;
        m_model.cfg                  = loadLeftscrollModelConfig();
    }

    Leftscroll::SRect CLeftscrollAlgorithm::workAreaRect() const {
        const auto parent = m_parent.lock();
        const auto space  = parent ? parent->space() : nullptr;
        if (!space)
            return {0.0, 0.0, 1920.0, 1080.0};
        const CBox& box = space->workArea();
        return {box.x, box.y, box.width, box.height};
    }

    Config::CCssGapData CLeftscrollAlgorithm::currentGapsData() const {
        if (const auto ws = ownerWorkspace()) {
            if (const auto rule = Config::workspaceRuleMgr()->getWorkspaceRuleFor(ws); rule && rule->m_gapsIn.has_value())
                return *rule->m_gapsIn;
        }
        static auto PGAPSINDATA = CConfigValue<Config::IComplexConfigValue>("general:gaps_in");
        if (auto* const ptr = sc<Config::CCssGapData*>(PGAPSINDATA.ptr()))
            return *ptr;
        return Config::CCssGapData(static_cast<int64_t>(std::llround(m_model.cfg.fallbackGaps)));
    }

    double CLeftscrollAlgorithm::currentGaps() const {
        const auto g = currentGapsData();
        return std::max(0.0, (g.m_left + g.m_right) * 0.5);
    }

    uint64_t CLeftscrollAlgorithm::targetId(const SP<Layout::ITarget>& t) const {
        if (!t)
            return 0;
        const auto w = t->window();
        return w ? w->metadata().stableID() : 0;
    }

    void CLeftscrollAlgorithm::focusWindowById(uint64_t sid, bool warp) {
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

    void CLeftscrollAlgorithm::refreshConfig() {
        m_model.cfg = loadLeftscrollModelConfig();
        recalculate();
    }

    void CLeftscrollAlgorithm::panBy(double dx) {
        ensureRegistered();
        m_model.panCamera(dx, workAreaRect().w);
        recalculate();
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

        std::vector<uint64_t> toRemove;
        for (const auto& [sid, _] : m_targets) {
            if (!liveSet.contains(sid))
                toRemove.push_back(sid);
        }
        for (uint64_t sid : toRemove)
            m_targets.erase(sid);

        m_model.reconcileTargets(liveIds);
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
        const uint64_t sid = targetId(target);
        if (sid == 0)
            return;

        if (auto w = target->window(); w && w->isHidden())
            w->setHidden(false);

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
        if (sid == 0)
            return;

        m_lastRemovedTarget     = target;
        m_lastRemovedNeighborId = m_model.getNextCandidate(sid);
        m_targets.erase(sid);
        m_model.removeWindow(sid);
        recalculate();
    }

    void CLeftscrollAlgorithm::resizeTarget(const Vector2D& delta, SP<Layout::ITarget> target, Layout::eRectCorner /*corner*/) {
        ensureRegistered();
        const uint64_t sid = targetId(target);
        if (sid == 0)
            return;
        if (m_model.resizeTargetByPixels(sid, delta.x, workAreaRect().w))
            recalculate();
    }

    void CLeftscrollAlgorithm::recalculate(Layout::eRecalculateReason /*reason*/) {
        ensureRegistered();
        syncTargetsFromSpace();

        const auto ws = ownerWorkspace();
        if (ws) {
            if (const auto fsWin = Fullscreen::controller()->getFullscreenWindow(ws, true); fsWin && !Fullscreen::controller()->layoutManagedFS(fsWin)) {
                if (fsWin->isHidden())
                    fsWin->setHidden(false);
                return;
            }
        }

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
                if (auto w = t->window(); w && Fullscreen::controller()->isFullscreen(w)) {
                    if (w->isHidden())
                        w->setHidden(false);
                    continue;
                }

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

    void CLeftscrollAlgorithm::moveTargetInDirection(SP<Layout::ITarget> t, Math::eDirection dir, bool /*silent*/) {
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

        const auto res = m_model.focusWindow(sid);
        if (!res.found)
            return;

        if (res.colChanged) {
            const auto ws = ownerWorkspace();
            if (ws && ws->visible())
                recalculate();
        }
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

        const auto [cmd, rest] = splitLsCmd(sv);
        if (cmd.empty() || cmd == "sync") {
            recalculate();
            return {};
        }

        if (activeFloat && (cmd == "movecol" || cmd == "movewin" || cmd == "resize" || cmd == "consume" || cmd == "expel" || cmd == "consume_or_expel"))
            return {};

        if (cmd == "focus") {
            const std::string       dir = normalizeLsDir(rest);
            std::optional<uint64_t> targetSid;
            if (dir == "l")
                targetSid = m_model.focusCol(-1);
            else if (dir == "r")
                targetSid = m_model.focusCol(1);
            else if (dir == "u")
                targetSid = m_model.focusInCol(-1);
            else if (dir == "d")
                targetSid = m_model.focusInCol(1);
            else
                return Config::configError("leftscroll: focus expects l, r, u, or d");

            if (targetSid)
                focusWindowById(*targetSid);
            recalculate();
            return {};
        }

        if (cmd == "movecol") {
            const std::string dir = normalizeLsDir(rest);
            if (dir == "l")
                m_model.moveCol(-1);
            else if (dir == "r")
                m_model.moveCol(1);
            else
                return Config::configError("leftscroll: movecol expects l or r");
            recalculate();
            return {};
        }

        if (cmd == "movewin") {
            const std::string dir = normalizeLsDir(rest);
            if (dir == "u")
                m_model.moveWinInCol(-1);
            else if (dir == "d")
                m_model.moveWinInCol(1);
            else
                return Config::configError("leftscroll: movewin expects u or d");
            recalculate();
            return {};
        }

        if (cmd == "resize") {
            const auto [ok, err] = m_model.resizeFocused(rest);
            if (!ok)
                return Config::configError(err);
            recalculate();
            return {};
        }

        if (cmd == "consume") {
            m_model.consume();
            recalculate();
            return {};
        }

        if (cmd == "expel") {
            const auto prevFocus = m_model.focusedWindowId();
            if (m_model.expel()) {
                const auto nextFocus = m_model.focusedWindowId();
                if (nextFocus && nextFocus != prevFocus)
                    focusWindowById(*nextFocus);
            }
            recalculate();
            return {};
        }

        if (cmd == "consume_or_expel") {
            m_model.consumeOrExpel();
            recalculate();
            return {};
        }

        if (cmd == "center") {
            const Leftscroll::SRect area = workAreaRect();
            m_model.centerCamera(area.w);
            recalculate();
            return {};
        }

        return Config::configError("leftscroll: unknown command '" + cmd + "'");
    }

    std::string CLeftscrollAlgorithm::debugStateJson() const {
        std::ostringstream oss;
        oss << "{\"focusedCol\":" << m_model.focusedCol << ",\"offset\":" << m_model.offset << ",\"defaultWidth\":" << m_model.cfg.defaultWidth
            << ",\"wrapFocus\":" << (m_model.cfg.wrapFocus ? "true" : "false") << ",\"columns\":[";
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
