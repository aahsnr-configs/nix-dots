#include "PapyrusLayout.hpp"

#include <algorithm>
#include <format>
#include <string>
#include <unordered_set>

namespace __attribute__((visibility("hidden"))) Papyrus {

    namespace {
        std::unordered_set<uint64_t> collectLiveStableIds() {
            std::unordered_set<uint64_t> live;
            for (const auto& w : Desktop::windowState()->windows()) {
                // Keep hidden background tab windows alive in trails and selections!
                if (w && w->mapped())
                    live.insert(w->metadata().stableID());
            }
            return live;
        }
    } // namespace

    PHLWINDOW findWindowByStableId(uint64_t sid) {
        for (const auto& w : Desktop::windowState()->windows()) {
            if (w && w->mapped() && w->metadata().stableID() == sid)
                return w;
        }
        return nullptr;
    }

    bool isWindowInActiveTrail(uint64_t sid) {
        if (g_state.trails.empty() || g_state.activeTrail >= g_state.trails.size())
            return false;
        const auto& t = g_state.trails[g_state.activeTrail];
        return std::find(t.begin(), t.end(), sid) != t.end();
    }

    void pruneDeadWorkflowIds() {
        const auto live = collectLiveStableIds();
        if (g_state.trails.empty())
            g_state.trails.emplace_back();

        for (auto& t : g_state.trails) {
            std::erase_if(t, [&](uint64_t id) { return !live.contains(id); });
        }
        if (g_state.activeTrail >= g_state.trails.size())
            g_state.activeTrail = g_state.trails.size() - 1;

        std::erase_if(g_state.selection, [&](uint64_t id) { return !live.contains(id); });
    }

    void cmdTrail(const std::string& op) {
        pruneDeadWorkflowIds();
        if (g_state.trails.empty())
            g_state.trails.emplace_back();

        if (op == "new") {
            g_state.trails.emplace_back();
            g_state.activeTrail = g_state.trails.size() - 1;
            g_state.trailCursor = 0;
            notifyUser(std::format("Trail #{} created", g_state.activeTrail + 1));
        } else if (op == "next") {
            g_state.activeTrail = (g_state.activeTrail + 1) % g_state.trails.size();
            g_state.trailCursor = 0;
            notifyUser(std::format("Trail #{} ({} marks)", g_state.activeTrail + 1, g_state.trails[g_state.activeTrail].size()));
        } else if (op == "prev") {
            g_state.activeTrail = (g_state.activeTrail == 0) ? (g_state.trails.size() - 1) : (g_state.activeTrail - 1);
            g_state.trailCursor = 0;
            notifyUser(std::format("Trail #{} ({} marks)", g_state.activeTrail + 1, g_state.trails[g_state.activeTrail].size()));
        } else if (op == "clear") {
            g_state.trails[g_state.activeTrail].clear();
            g_state.trailCursor = 0;
            notifyUser(std::format("Trail #{} cleared", g_state.activeTrail + 1));
        } else if (op == "delete") {
            if (g_state.trails.size() > 1) {
                g_state.trails.erase(g_state.trails.begin() + sc<std::ptrdiff_t>(g_state.activeTrail));
                if (g_state.activeTrail >= g_state.trails.size())
                    g_state.activeTrail = g_state.trails.size() - 1;
            } else {
                g_state.trails[0].clear();
            }
            g_state.trailCursor = 0;
            notifyUser(std::format("Active trail: #{}", g_state.activeTrail + 1));
        } else if (op == "to_selection") {
            const auto& t = g_state.trails[g_state.activeTrail];
            for (uint64_t sid : t)
                g_state.selection.insert(sid);
            notifyUser(std::format("Added {} trailmark(s) to selection", t.size()));
        }
        damageActiveMonitor();
    }

    void cmdTrailmark(const std::string& op) {
        pruneDeadWorkflowIds();
        auto& t = g_state.trails[g_state.activeTrail];

        if (op == "jump") {
            cmdJump("trailmark");
            return;
        }

        if (op == "toggle") {
            const auto w = Desktop::focusState()->window();
            if (!w || !w->mapped())
                return;
            const uint64_t sid = w->metadata().stableID();
            auto           it  = std::find(t.begin(), t.end(), sid);
            if (it != t.end()) {
                t.erase(it);
                notifyUser(std::format("Trail #{}: removed mark ({} left)", g_state.activeTrail + 1, t.size()));
            } else {
                t.push_back(sid);
                g_state.trailCursor = t.size() - 1;
                notifyUser(std::format("Trail #{}: marked ({} total)", g_state.activeTrail + 1, t.size()));
            }
            damageActiveMonitor();
            return;
        }

        if (op == "next" || op == "prev") {
            if (t.empty()) {
                notifyUser(std::format("Trail #{}: empty", g_state.activeTrail + 1));
                return;
            }
            const auto     activeW  = Desktop::focusState()->window();
            const uint64_t activeId = activeW ? activeW->metadata().stableID() : 0;
            const bool     fwd      = (op == "next");
            auto           advance  = [&]() {
                if (fwd)
                    g_state.trailCursor = (g_state.trailCursor + 1) % t.size();
                else
                    g_state.trailCursor = (g_state.trailCursor == 0) ? (t.size() - 1) : (g_state.trailCursor - 1);
            };
            advance();
            if (t.size() > 1 && activeId != 0 && t[g_state.trailCursor] == activeId)
                advance();

            if (auto targetW = findWindowByStableId(t[g_state.trailCursor])) {
                const auto targetWs = targetW->m_workspace ? targetW->m_workspace : targetW->presentation().workspace();
                if (targetWs) {
                    if (auto mon = targetWs->m_monitor.lock()) {
                        if (Desktop::focusState()->monitor() != mon)
                            Desktop::focusState()->rawMonitorFocus(mon);
                        if (targetWs->type() == Workspace::eWorkspaceType::SPECIAL) {
                            if (mon->m_activeSpecialWorkspace != targetWs)
                                mon->setSpecialWorkspace(targetWs);
                        } else if (mon->m_activeWorkspace != targetWs) {
                            mon->changeWorkspace(targetWs);
                        }
                    }
                }
                if (targetW->isHidden())
                    targetW->setHidden(false);
                Desktop::focusState()->fullWindowFocus(targetW, Desktop::FOCUS_REASON_KEYBIND);
                syncWorkspaceLayout(targetWs);
            }
        }
    }

    void cmdSelection(const std::string& op) {
        pruneDeadWorkflowIds();

        if (op == "toggle") {
            const auto w = Desktop::focusState()->window();
            if (!w || !w->mapped())
                return;
            const uint64_t sid = w->metadata().stableID();
            if (g_state.selection.contains(sid))
                g_state.selection.erase(sid);
            else
                g_state.selection.insert(sid);
            notifyUser(std::format("Selection: {} window(s)", g_state.selection.size()));
        } else if (op == "workspace") {
            const auto mon = Desktop::focusState()->monitor();
            const auto ws  = mon ? mon->m_activeWorkspace : nullptr;
            if (!ws)
                return;
            for (const auto& w : Desktop::windowState()->windows()) {
                if (w && w->mapped() && !w->isHidden() && w->presentation().workspace() == ws)
                    g_state.selection.insert(w->metadata().stableID());
            }
            notifyUser(std::format("Selection: {} window(s)", g_state.selection.size()));
        } else if (op == "move") {
            const auto mon = Desktop::focusState()->monitor();
            const auto ws  = mon ? mon->m_activeWorkspace : nullptr;
            if (!ws)
                return;
            size_t                                     moved = 0;
            std::vector<PHLWORKSPACE>                  affectedSrc;
            std::unordered_set<Workspace::CHLWorkspace*> seenSrc;
            for (uint64_t sid : g_state.selection) {
                auto w = findWindowByStableId(sid);
                if (!w || w->m_workspace == ws)
                    continue;
                if ((w->m_state & Desktop::View::WINDOW_STATE_PINNED) && ws->type() == Workspace::eWorkspaceType::SPECIAL)
                    continue;
                if (auto oldWs = w->m_workspace; oldWs && seenSrc.insert(wsPtr(oldWs)).second)
                    affectedSrc.push_back(oldWs);
                if (w->isHidden())
                    w->setHidden(false);
                Desktop::globalWindowController()->moveWindowToWorkspace(w, ws);
                ++moved;
            }
            g_state.selection.clear();
            for (const auto& srcWs : affectedSrc)
                syncWorkspaceLayout(srcWs);
            syncWorkspaceLayout(ws);
            notifyUser(std::format("Moved {} selected window(s) to WS {}", moved, ws->displayName()));
        } else if (op == "to_trail") {
            auto&  t     = g_state.trails[g_state.activeTrail];
            size_t added = 0;
            for (uint64_t sid : g_state.selection) {
                if (std::find(t.begin(), t.end(), sid) == t.end()) {
                    t.push_back(sid);
                    ++added;
                }
            }
            notifyUser(std::format("Added {} window(s) to Trail #{}", added, g_state.activeTrail + 1));
        } else if (op == "reset") {
            g_state.selection.clear();
            notifyUser("Selection cleared");
        }
        damageActiveMonitor();
    }

    void cmdSpace(const std::string& op, const std::string& slot, CPapyrusAlgorithm* targetAlgo) {
        auto* algo = targetAlgo ? targetAlgo : activeAlgo();
        if (!algo)
            return;
        const std::string key = slot.empty() ? "1" : slot;
        if (op == "save") {
            algo->model().saveSpace(key);
            notifyUser("Papyrus: saved space '" + key + "'");
        } else if (op == "restore" || op == "load") {
            if (algo->model().restoreSpace(key)) {
                algo->recalculate();
                notifyUser("Papyrus: restored space '" + key + "'");
            } else {
                notifyUser("Papyrus: no saved space '" + key + "'");
            }
        } else if (op == "delete") {
            if (algo->model().deleteSpace(key))
                notifyUser("Papyrus: deleted space '" + key + "'");
        }
    }

    void cmdFocusRing(const std::string& op, CPapyrusAlgorithm* targetAlgo) {
        auto* algo = targetAlgo ? targetAlgo : activeAlgo();
        if (!algo)
            return;
        if (auto sid = algo->model().focusRingStep(op)) {
            if (auto w = findWindowByStableId(*sid)) {
                if (w->isHidden())
                    w->setHidden(false);
                Desktop::focusState()->fullWindowFocus(w, Desktop::FOCUS_REASON_KEYBIND);
                algo->recalculate();
            }
        }
    }

} // namespace Papyrus
