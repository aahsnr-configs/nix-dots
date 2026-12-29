#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <unordered_set>
#include <vector>

namespace __attribute__((visibility("hidden"))) Papyrus {

    struct STrailmarkToggleResult {
        bool   added      = false;
        size_t trailIndex = 0; // 0-based active trail index
        size_t markCount  = 0;
    };

    // Pure, Hyprland-free state machine for cross-workspace trails, trailmarks, and selections.
    class CWorkflowCore {
      public:
        std::vector<std::vector<uint64_t>> trails      = {{}};
        size_t                             activeTrail = 0;
        size_t                             trailCursor = 0;
        std::unordered_set<uint64_t>       selection;

        void                    ensureInvariants();
        void                    clampCursor();
        void                    pruneDeadIds(const std::unordered_set<uint64_t>& liveIds);
        void                    onWindowDestroyed(uint64_t sid);

        bool                    isInActiveTrail(uint64_t sid) const;
        bool                    isSelected(uint64_t sid) const;
        size_t                  activeTrailSize() const;

        size_t                  newTrail();
        size_t                  stepTrail(int delta);
        size_t                  clearTrail();
        size_t                  deleteTrail();
        size_t                  trailToSelection();

        STrailmarkToggleResult  toggleTrailmark(uint64_t sid);
        std::optional<uint64_t> stepTrailmark(bool forward, uint64_t activeId = 0);

        bool                    toggleSelection(uint64_t sid);
        size_t                  addSelection(const std::vector<uint64_t>& ids);
        size_t                  selectionToTrail();
        void                    clearSelection();
    };

} // namespace Papyrus
