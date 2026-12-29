#include "WorkflowCore.hpp"

#include <algorithm>
#include <cstddef>

namespace __attribute__((visibility("hidden"))) Papyrus {

    void CWorkflowCore::ensureInvariants() {
        if (trails.empty())
            trails.emplace_back();
        if (activeTrail >= trails.size())
            activeTrail = trails.size() - 1;
        clampCursor();
    }

    void CWorkflowCore::clampCursor() {
        if (trails.empty() || activeTrail >= trails.size()) {
            trailCursor = 0;
            return;
        }
        const auto& t = trails[activeTrail];
        if (t.empty())
            trailCursor = 0;
        else if (trailCursor >= t.size())
            trailCursor = t.size() - 1;
    }

    void CWorkflowCore::pruneDeadIds(const std::unordered_set<uint64_t>& liveIds) {
        if (trails.empty())
            trails.emplace_back();
        if (activeTrail >= trails.size())
            activeTrail = trails.size() - 1;

        for (size_t ti = 0; ti < trails.size(); ++ti) {
            auto& t = trails[ti];
            if (ti == activeTrail) {
                const size_t          origCursor    = trailCursor;
                size_t                removedBefore = 0;
                std::vector<uint64_t> kept;
                kept.reserve(t.size());
                for (size_t i = 0; i < t.size(); ++i) {
                    if (liveIds.contains(t[i]))
                        kept.push_back(t[i]);
                    else if (i < origCursor)
                        ++removedBefore;
                }
                t           = std::move(kept);
                trailCursor = t.empty() ? 0 : std::min(origCursor - removedBefore, t.size() - 1);
            } else {
                std::erase_if(t, [&](uint64_t id) { return !liveIds.contains(id); });
            }
        }

        std::erase_if(selection, [&](uint64_t id) { return !liveIds.contains(id); });
        clampCursor();
    }

    void CWorkflowCore::onWindowDestroyed(uint64_t sid) {
        if (sid == 0)
            return;
        selection.erase(sid);
        if (trails.empty()) {
            trails.emplace_back();
            activeTrail = 0;
            trailCursor = 0;
            return;
        }
        if (activeTrail >= trails.size())
            activeTrail = trails.size() - 1;

        for (size_t ti = 0; ti < trails.size(); ++ti) {
            auto& t = trails[ti];
            if (ti == activeTrail) {
                const size_t          origCursor    = trailCursor;
                size_t                removedBefore = 0;
                std::vector<uint64_t> kept;
                kept.reserve(t.size());
                for (size_t i = 0; i < t.size(); ++i) {
                    if (t[i] != sid)
                        kept.push_back(t[i]);
                    else if (i < origCursor)
                        ++removedBefore;
                }
                t           = std::move(kept);
                trailCursor = t.empty() ? 0 : std::min(origCursor - removedBefore, t.size() - 1);
            } else {
                std::erase(t, sid);
            }
        }
        clampCursor();
    }

    bool CWorkflowCore::isInActiveTrail(uint64_t sid) const {
        if (sid == 0 || trails.empty() || activeTrail >= trails.size())
            return false;
        const auto& t = trails[activeTrail];
        return std::find(t.begin(), t.end(), sid) != t.end();
    }

    bool CWorkflowCore::isSelected(uint64_t sid) const {
        return sid != 0 && selection.contains(sid);
    }

    size_t CWorkflowCore::activeTrailSize() const {
        if (trails.empty() || activeTrail >= trails.size())
            return 0;
        return trails[activeTrail].size();
    }

    size_t CWorkflowCore::newTrail() {
        ensureInvariants();
        trails.emplace_back();
        activeTrail = trails.size() - 1;
        trailCursor = 0;
        return activeTrail;
    }

    size_t CWorkflowCore::stepTrail(int delta) {
        ensureInvariants();
        const size_t n = trails.size();
        if (delta > 0)
            activeTrail = (activeTrail + static_cast<size_t>(delta)) % n;
        else if (delta < 0) {
            const size_t step = static_cast<size_t>(-delta) % n;
            activeTrail       = (activeTrail + n - step) % n;
        }
        trailCursor = 0;
        return activeTrail;
    }

    size_t CWorkflowCore::clearTrail() {
        ensureInvariants();
        trails[activeTrail].clear();
        trailCursor = 0;
        return activeTrail;
    }

    size_t CWorkflowCore::deleteTrail() {
        ensureInvariants();
        if (trails.size() > 1) {
            trails.erase(trails.begin() + static_cast<std::ptrdiff_t>(activeTrail));
            if (activeTrail >= trails.size())
                activeTrail = trails.size() - 1;
        } else {
            trails[0].clear();
        }
        trailCursor = 0;
        return activeTrail;
    }

    size_t CWorkflowCore::trailToSelection() {
        ensureInvariants();
        const auto& t = trails[activeTrail];
        for (uint64_t sid : t) {
            if (sid != 0)
                selection.insert(sid);
        }
        return t.size();
    }

    STrailmarkToggleResult CWorkflowCore::toggleTrailmark(uint64_t sid) {
        ensureInvariants();
        if (sid == 0)
            return {false, activeTrail, trails[activeTrail].size()};
        auto& t  = trails[activeTrail];
        auto  it = std::find(t.begin(), t.end(), sid);
        if (it != t.end()) {
            const size_t idx = static_cast<size_t>(it - t.begin());
            t.erase(it);
            if (idx < trailCursor && trailCursor > 0)
                --trailCursor;
            clampCursor();
            return {false, activeTrail, t.size()};
        }
        t.push_back(sid);
        trailCursor = t.size() - 1;
        return {true, activeTrail, t.size()};
    }

    std::optional<uint64_t> CWorkflowCore::stepTrailmark(bool forward, uint64_t activeId) {
        ensureInvariants();
        const auto& t = trails[activeTrail];
        if (t.empty())
            return std::nullopt;
        clampCursor();

        auto advance = [&]() {
            if (forward)
                trailCursor = (trailCursor + 1) % t.size();
            else
                trailCursor = (trailCursor == 0) ? (t.size() - 1) : (trailCursor - 1);
        };

        advance();
        if (t.size() > 1 && activeId != 0 && t[trailCursor] == activeId)
            advance();
        clampCursor();
        return t[trailCursor];
    }

    bool CWorkflowCore::toggleSelection(uint64_t sid) {
        if (sid == 0)
            return false;
        if (selection.contains(sid)) {
            selection.erase(sid);
            return false;
        }
        selection.insert(sid);
        return true;
    }

    size_t CWorkflowCore::addSelection(const std::vector<uint64_t>& ids) {
        size_t added = 0;
        for (uint64_t sid : ids) {
            if (sid != 0 && selection.insert(sid).second)
                ++added;
        }
        return added;
    }

    size_t CWorkflowCore::selectionToTrail() {
        ensureInvariants();
        std::vector<uint64_t> sorted(selection.begin(), selection.end());
        std::sort(sorted.begin(), sorted.end());
        auto&  t     = trails[activeTrail];
        size_t added = 0;
        for (uint64_t sid : sorted) {
            if (sid != 0 && std::find(t.begin(), t.end(), sid) == t.end()) {
                t.push_back(sid);
                ++added;
            }
        }
        clampCursor();
        return added;
    }

    void CWorkflowCore::clearSelection() {
        selection.clear();
    }

} // namespace Papyrus
