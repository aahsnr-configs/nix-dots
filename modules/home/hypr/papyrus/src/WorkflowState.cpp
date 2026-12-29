#include "PapyrusLayout.hpp"
#include "LeftscrollLayout.hpp"

#include <algorithm>
#include <format>
#include <string>
#include <unordered_set>
#include <vector>

namespace __attribute__((visibility("hidden"))) Papyrus {

    namespace {
        std::unordered_set<uint64_t> collectLiveStableIds() {
            std::unordered_set<uint64_t> live;
            for (const auto& w : Desktop::windowState()->windows()) {
                // Keep hidden background tab windows alive in trails and selections.
                if (w && w->mapped())
                    live.insert(w->metadata().stableID());
            }
            return live;
        }

        PHLWORKSPACE activeMonitorWorkspace() {
            const auto mon = Desktop::focusState()->monitor();
            if (!mon)
                return nullptr;
            return mon->m_activeSpecialWorkspace ? mon->m_activeSpecialWorkspace : mon->m_activeWorkspace;
        }

        struct SFocusRingPushGuard {
            bool prev;
            SFocusRingPushGuard() : prev(g_state.suppressFocusRingPush) {
                g_state.suppressFocusRingPush = true;
            }
            ~SFocusRingPushGuard() {
                g_state.suppressFocusRingPush = prev;
            }
        };
    } // namespace

    PHLWINDOW findWindowByStableId(uint64_t sid) {
        for (const auto& w : Desktop::windowState()->windows()) {
            if (w && w->mapped() && w->metadata().stableID() == sid)
                return w;
        }
        return nullptr;
    }

    bool isWindowInActiveTrail(uint64_t sid) {
        return g_state.workflow.isInActiveTrail(sid);
    }

    void pruneDeadWorkflowIds() {
        g_state.workflow.pruneDeadIds(collectLiveStableIds());
    }

    void cmdTrail(const std::string& op) {
        pruneDeadWorkflowIds();

        if (op == "new") {
            const size_t idx = g_state.workflow.newTrail();
            notifyUser(std::format("Trail #{} created", idx + 1));
        } else if (op == "next") {
            const size_t idx = g_state.workflow.stepTrail(1);
            notifyUser(std::format("Trail #{} ({} marks)", idx + 1, g_state.workflow.activeTrailSize()));
        } else if (op == "prev") {
            const size_t idx = g_state.workflow.stepTrail(-1);
            notifyUser(std::format("Trail #{} ({} marks)", idx + 1, g_state.workflow.activeTrailSize()));
        } else if (op == "clear") {
            const size_t idx = g_state.workflow.clearTrail();
            notifyUser(std::format("Trail #{} cleared", idx + 1));
        } else if (op == "delete") {
            const size_t idx = g_state.workflow.deleteTrail();
            notifyUser(std::format("Active trail: #{}", idx + 1));
        } else if (op == "to_selection") {
            const size_t n = g_state.workflow.trailToSelection();
            notifyUser(std::format("Added {} trailmark(s) to selection", n));
        }
        damageActiveMonitor();
    }

    void cmdTrailmark(const std::string& op) {
        pruneDeadWorkflowIds();

        if (op == "jump") {
            cmdJump("trailmark");
            return;
        }

        if (op == "toggle") {
            const auto w = Desktop::focusState()->window();
            if (!w || !w->mapped())
                return;
            const auto res = g_state.workflow.toggleTrailmark(w->metadata().stableID());
            if (res.added)
                notifyUser(std::format("Trail #{}: marked ({} total)", res.trailIndex + 1, res.markCount));
            else
                notifyUser(std::format("Trail #{}: removed mark ({} left)", res.trailIndex + 1, res.markCount));
            damageActiveMonitor();
            return;
        }

        if (op == "next" || op == "prev") {
            const auto     activeW  = Desktop::focusState()->window();
            const uint64_t activeId = activeW ? activeW->metadata().stableID() : 0;
            const auto     nextSid  = g_state.workflow.stepTrailmark(op == "next", activeId);
            if (!nextSid) {
                notifyUser(std::format("Trail #{}: empty", g_state.workflow.activeTrail + 1));
                return;
            }

            if (auto targetW = findWindowByStableId(*nextSid)) {
                const auto targetWs = targetW->m_workspace ? targetW->m_workspace : windowPresentationWorkspace(targetW);
                if (targetWs) {
                    if (auto mon = targetWs->m_monitor.lock()) {
                        if (Desktop::focusState()->monitor() != mon)
                            Desktop::focusState()->rawMonitorFocus(mon);
                        if (targetWs->type() == Workspace::eWorkspaceType::SPECIAL) {
                            if (mon->m_activeSpecialWorkspace != targetWs)
                                mon->setSpecialWorkspace(targetWs);
                        } else {
                            if (mon->m_activeSpecialWorkspace)
                                mon->setSpecialWorkspace(nullptr);
                            if (mon->m_activeWorkspace != targetWs)
                                mon->changeWorkspace(targetWs);
                        }
                    }
                }

                // Switch model focus & recalculate once BEFORE compositor focus so hidden tabs unhide cleanly without double recalculate.
                if (auto* algo = findAlgoForWorkspace(targetWs)) {
                    if (!targetW->isFloating())
                        algo->model().focusWindow(*nextSid);
                    algo->recalculate();
                    setWindowManagedHidden(targetW, false);
                    Desktop::focusState()->fullWindowFocus(targetW, Desktop::FOCUS_REASON_KEYBIND);
                } else if (auto* ls = findLeftscrollForWorkspace(targetWs)) {
                    if (!targetW->isFloating())
                        ls->model().focusWindow(*nextSid);
                    ls->recalculate();
                    setWindowManagedHidden(targetW, false);
                    Desktop::focusState()->fullWindowFocus(targetW, Desktop::FOCUS_REASON_KEYBIND);
                } else {
                    setWindowManagedHidden(targetW, false);
                    Desktop::focusState()->fullWindowFocus(targetW, Desktop::FOCUS_REASON_KEYBIND);
                }
                damageActiveMonitor();
            }
        }
    }

    void cmdSelection(const std::string& op) {
        pruneDeadWorkflowIds();

        if (op == "toggle") {
            const auto w = Desktop::focusState()->window();
            if (!w || !w->mapped())
                return;
            g_state.workflow.toggleSelection(w->metadata().stableID());
            notifyUser(std::format("Selection: {} window(s)", g_state.workflow.selection.size()));
        } else if (op == "workspace") {
            const auto ws = activeMonitorWorkspace();
            if (!ws)
                return;
            std::vector<uint64_t> ids;
            for (const auto& w : Desktop::windowState()->windows()) {
                if (!w || !w->mapped())
                    continue;
                const auto winWs = w->m_workspace ? w->m_workspace : windowPresentationWorkspace(w);
                if (winWs != ws)
                    continue;
                const uint64_t sid = w->metadata().stableID();
                // Include both visible windows and Papyrus-managed hidden background tabs on this workspace.
                if (!w->isHidden() || g_state.managedHiddenWindows.contains(sid))
                    ids.push_back(sid);
            }
            g_state.workflow.addSelection(ids);
            notifyUser(std::format("Selection: {} window(s)", g_state.workflow.selection.size()));
        } else if (op == "move") {
            const auto ws = activeMonitorWorkspace();
            if (!ws)
                return;
            size_t                              moved = 0;
            std::vector<PHLWORKSPACE>           affectedSrc;
            std::unordered_set<PHLWORKSPACEREF> seenSrc;
            const std::vector<uint64_t>         selectedIds(g_state.workflow.selection.begin(), g_state.workflow.selection.end());
            for (uint64_t sid : selectedIds) {
                auto w = findWindowByStableId(sid);
                if (!w || w->m_workspace == ws)
                    continue;
                if ((w->m_state & Desktop::View::WINDOW_STATE_PINNED) && ws->type() == Workspace::eWorkspaceType::SPECIAL)
                    continue;
                if (auto oldWs = w->m_workspace; oldWs && seenSrc.insert(wsKey(oldWs)).second)
                    affectedSrc.push_back(oldWs);
                setWindowManagedHidden(w, false);
                Desktop::globalWindowController()->moveWindowToWorkspace(w, ws);
                ++moved;
            }
            g_state.workflow.clearSelection();
            for (const auto& srcWs : affectedSrc)
                syncWorkspaceLayout(srcWs);
            syncWorkspaceLayout(ws);
            notifyUser(std::format("Moved {} selected window(s) to WS {}", moved, ws->displayName()));
        } else if (op == "to_trail") {
            const size_t added = g_state.workflow.selectionToTrail();
            notifyUser(std::format("Added {} window(s) to Trail #{}", added, g_state.workflow.activeTrail + 1));
        } else if (op == "reset") {
            g_state.workflow.clearSelection();
            notifyUser("Selection cleared");
        }
        damageActiveMonitor();
    }

    void cmdSpace(const std::string& op, const std::string& slot, CPapyrusAlgorithm* targetAlgo, CLeftscrollAlgorithm* targetLeftscroll) {
        CPapyrusAlgorithm*    algo = targetAlgo;
        CLeftscrollAlgorithm* ls   = targetLeftscroll;
        if (!algo && !ls) {
            const auto ws = activeMonitorWorkspace();
            algo          = findAlgoForWorkspace(ws);
            if (!algo)
                ls = findLeftscrollForWorkspace(ws);
        }

        const std::string key = slot.empty() ? "1" : slot;
        if (algo) {
            if (op == "save") {
                algo->syncFromSpace();
                algo->model().saveSpace(key);
                notifyUser("Papyrus: saved space '" + key + "'");
            } else if (op == "restore" || op == "load") {
                algo->syncFromSpace();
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
            return;
        }

        if (ls) {
            if (op == "save") {
                ls->syncFromSpace();
                ls->model().saveSpace(key);
                notifyUser("Papyrus leftscroll: saved space '" + key + "'");
            } else if (op == "restore" || op == "load") {
                ls->syncFromSpace();
                if (ls->model().restoreSpace(key)) {
                    ls->recalculate();
                    notifyUser("Papyrus leftscroll: restored space '" + key + "'");
                } else {
                    notifyUser("Papyrus leftscroll: no saved space '" + key + "'");
                }
            } else if (op == "delete") {
                if (ls->model().deleteSpace(key))
                    notifyUser("Papyrus leftscroll: deleted space '" + key + "'");
            }
        }
    }

    void cmdFocusRing(const std::string& op, CPapyrusAlgorithm* targetAlgo, CLeftscrollAlgorithm* targetLeftscroll) {
        CPapyrusAlgorithm*    algo = targetAlgo;
        CLeftscrollAlgorithm* ls   = targetLeftscroll;
        if (!algo && !ls) {
            const auto ws = activeMonitorWorkspace();
            algo          = findAlgoForWorkspace(ws);
            if (!algo)
                ls = findLeftscrollForWorkspace(ws);
        }

        if (algo) {
            if (auto sid = algo->model().focusRingStep(op)) {
                if (auto w = findWindowByStableId(*sid)) {
                    SFocusRingPushGuard guard;
                    algo->recalculate();
                    setWindowManagedHidden(w, false);
                    Desktop::focusState()->fullWindowFocus(w, Desktop::FOCUS_REASON_KEYBIND);
                    damageActiveMonitor();
                }
            }
            return;
        }

        if (ls) {
            if (auto sid = ls->model().focusRingStep(op)) {
                if (auto w = findWindowByStableId(*sid)) {
                    SFocusRingPushGuard guard;
                    ls->recalculate();
                    setWindowManagedHidden(w, false);
                    Desktop::focusState()->fullWindowFocus(w, Desktop::FOCUS_REASON_KEYBIND);
                    damageActiveMonitor();
                }
            }
        }
    }

} // namespace Papyrus
