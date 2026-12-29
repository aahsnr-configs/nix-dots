#pragma once

#include "LeftscrollModel.hpp"
#include "State.hpp"

#include <optional>
#include <string>
#include <unordered_map>

namespace __attribute__((visibility("hidden"))) Papyrus {

    class CLeftscrollAlgorithm final : public Layout::ITiledAlgorithm {
      public:
        CLeftscrollAlgorithm();
        ~CLeftscrollAlgorithm() override;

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
            return std::string("leftscroll");
        }

        Leftscroll::CLeftscrollModel& model() {
            return m_model;
        }
        const Leftscroll::CLeftscrollModel& model() const {
            return m_model;
        }

        void              ensureRegistered();
        void              clearRegisteredWs(const PHLWORKSPACEREF& wsRef);
        PHLWORKSPACE      ownerWorkspace() const;
        void              refreshConfig();
        void              syncFromSpace();
        void              onWindowFocused(const PHLWINDOW& w);
        void              panBy(double dx);
        void              finishPanSnap();
        Leftscroll::SRect workAreaRect() const;
        void              focusWindowById(uint64_t sid, bool warp = false);
        std::string       debugStateJson() const;

      private:
        Leftscroll::CLeftscrollModel                      m_model;
        std::unordered_map<uint64_t, WP<Layout::ITarget>> m_targets;
        PHLWORKSPACEREF                                   m_registeredWs;
        WP<Layout::ITarget>                               m_lastRemovedTarget;
        std::optional<uint64_t>                           m_lastRemovedNeighborId;

        Config::CCssGapData currentGapsData() const;
        double              currentGaps() const;
        uint64_t            targetId(const SP<Layout::ITarget>& t) const;
        void                syncTargetsFromSpace();
        void                applyPlacements(bool syncTargets);
    };

} // namespace Papyrus
