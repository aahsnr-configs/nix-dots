#pragma once

#include "State.hpp"

#include <deque>
#include <optional>
#include <unordered_map>
#include <unordered_set>
#include <vector>

namespace __attribute__((visibility("hidden"))) Papyrus {

    class CPapyrusAlgorithm : public Layout::ITiledAlgorithm {
      public:
        explicit CPapyrusAlgorithm(eWorkspaceMode mode = eWorkspaceMode::Scrolling);
        ~CPapyrusAlgorithm() override;

        void                    newTarget(SP<Layout::ITarget> target) override;
        void                    movedTarget(SP<Layout::ITarget> target, std::optional<Vector2D> focalPoint = std::nullopt) override;
        void                    removeTarget(SP<Layout::ITarget> target) override;
        void                    resizeTarget(const Vector2D& delta, SP<Layout::ITarget> target, Layout::eRectCorner corner = Layout::CORNER_NONE) override;
        void                    recalculate(Layout::eRecalculateReason reason = Layout::RECALCULATE_REASON_UNKNOWN) override;
        SP<Layout::ITarget>     getNextCandidate(SP<Layout::ITarget> old) override;
        void                    swapTargets(SP<Layout::ITarget> a, SP<Layout::ITarget> b) override;
        void                    moveTargetInDirection(SP<Layout::ITarget> t, Math::eDirection dir, bool silent) override;
        Config::ErrorResult     layoutMsg(const std::string_view& sv) override;
        std::optional<Vector2D> predictSizeForNewTarget() override;

        std::optional<std::string> layoutName() const override {
            return m_model.isTreeMode() ? std::string("papyrus-tree") : std::string("papyrus");
        }

        // Direct in-process hooks called by RenderHooks / InputHooks / WorkflowState.
        CPapyrusModel& model() {
            return m_model;
        }
        const CPapyrusModel& model() const {
            return m_model;
        }
        const std::vector<STabBarLayout>& tabBars() const {
            return m_model.lastTabBars;
        }
        const std::optional<SRect>& raisedNodeRect() const {
            return m_model.lastRaisedNodeRect;
        }

        void         ensureRegistered();
        void         clearRegisteredWs(const PHLWORKSPACEREF& wsRef);
        PHLWORKSPACE ownerWorkspace() const;
        void         refreshConfig();
        void         syncFromSpace();
        void         onWindowFocused(const PHLWINDOW& w, Desktop::eFocusReason reason = Desktop::FOCUS_REASON_UNKNOWN);
        void                  panBy(double dx, double dy);
        void                  finishPanSnap();
        SVerticalScrollResult applyVerticalScrollDelta(double deltaPx, bool allowWrap, bool instantWarp);
        SRect                 workAreaRect() const;
        void         unhideAllManagedWindows();
        void         focusWindowById(uint64_t sid, bool warp = false);
        void         killSubtreeByWindowId(uint64_t sid);

      private:
        struct SNoFocusRestore {
            uint64_t     newWindowId = 0;
            PHLWINDOWREF prevWindow;
        };

        CPapyrusModel                                     m_model;
        std::unordered_map<uint64_t, WP<Layout::ITarget>> m_targets;
        PHLWORKSPACEREF                                   m_registeredWs;
        WP<Layout::ITarget>                               m_lastRemovedTarget;
        std::optional<uint64_t>                           m_lastRemovedNeighborId;
        std::deque<SNoFocusRestore>                       m_noFocusQueue;
        std::unordered_set<uint64_t>                      m_noFocusIds;

        Config::CCssGapData currentGapsData() const;
        double              currentGaps() const;
        uint64_t            targetId(const SP<Layout::ITarget>& t) const;
        void                syncTargetsFromSpace();
        void                applyPlacements(bool syncTargets, bool buildTabBars, bool instantWarp = false);
    };

    // Distinct concrete subclass so HyprlandAPI::addTiledAlgo registers a unique std::type_info for `papyrus-tree`.
    class CPapyrusTreeAlgorithm final : public CPapyrusAlgorithm {
      public:
        CPapyrusTreeAlgorithm() : CPapyrusAlgorithm(eWorkspaceMode::Tree) {}
    };

} // namespace Papyrus
