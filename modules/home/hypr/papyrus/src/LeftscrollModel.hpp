#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <string>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <vector>

namespace __attribute__((visibility("hidden"))) Papyrus {
    namespace Leftscroll {

    struct SRect {
        double x = 0.0;
        double y = 0.0;
        double w = 0.0;
        double h = 0.0;
    };

    struct SPlacement {
        SRect rect;
        bool  gapLeft   = false;
        bool  gapRight  = false;
        bool  gapTop    = false;
        bool  gapBottom = false;
    };

    enum class eAlign : uint8_t {
        Auto = 0,
        Beginning,
        Center,
        End,
    };

    struct SModelConfig {
        double              defaultWidth   = 0.4;
        double              minWidth       = 0.1;
        double              maxWidth       = 1.0;
        double              widthStep      = 0.05;
        std::vector<double> widthPresets   = {0.333, 0.5, 0.667, 1.0};
        bool                wrapFocus      = false;
        double              fallbackGaps   = 4.0;
        size_t              focusRingLimit = 32;
    };

    uint64_t allocColumnFitId();

    struct SColumn {
        std::vector<uint64_t> ids;
        double                width = 0.4;
        size_t                focus = 0;
        uint64_t              fitId = 0;
        std::optional<double> savedToggleW;

        SColumn() : fitId(allocColumnFitId()) {}
        SColumn(std::vector<uint64_t> winIds, double colWidth, size_t colFocus = 0) :
            ids(std::move(winIds)), width(colWidth), focus(colFocus), fitId(allocColumnFitId()) {}
    };

    struct SWindowLocation {
        size_t col = 0;
        size_t row = 0;
    };

    struct SFocusResult {
        bool found      = false;
        bool colChanged = false;
        bool rowChanged = false;
    };

    struct SFitState {
        std::string                          tag;
        std::unordered_map<uint64_t, double> widths;
        double                               offset = 0.0;
        eAlign                               alignX = eAlign::Auto;
    };

    struct SSpaceSnapshot {
        std::vector<SColumn> columns;
        double               offset        = 0.0;
        eAlign               alignX        = eAlign::Auto;
        bool                 inhibitScroll = false;
    };

    class CLeftscrollModel {
      public:
        std::vector<SColumn>                            columns;
        size_t                                          focusedCol      = 0;
        double                                          offset          = 0.0;
        eAlign                                          alignX          = eAlign::Auto;
        bool                                            inhibitScroll   = false;
        std::optional<SFitState>                        savedFit;
        std::unordered_map<std::string, SSpaceSnapshot> spaces;
        std::vector<uint64_t>                           focusRing;
        size_t                                          focusRingCursor = 0;
        SModelConfig                                    cfg;

        explicit CLeftscrollModel(SModelConfig config = {});

        double                                   sanitizedMinWidth() const;
        double                                   sanitizedMaxWidth() const;
        double                                   clampWidth(double w) const;

        std::optional<SWindowLocation>           findWindow(uint64_t id) const;
        std::optional<uint64_t>                  focusedWindowId() const;

        bool                                     insertWindow(uint64_t id);
        bool                                     dropAtPoint(uint64_t id, double px, double py, const SRect& area);
        std::optional<uint64_t>                  getNextCandidate(uint64_t removedId) const;
        bool                                     removeWindow(uint64_t id);
        void                                     reconcileTargets(const std::vector<uint64_t>& liveIds);
        void                                     reconcileTargets(const std::vector<uint64_t>& liveIds, const std::unordered_set<uint64_t>& liveSet);

        SFocusResult                             focusWindow(uint64_t id, bool recordFocusRing = true);
        void                                     pushFocusRing(uint64_t id);
        void                                     removeFromFocusRing(uint64_t id);
        std::optional<uint64_t>                  focusRingStep(const std::string& op);

        double                                   tapeX(double areaW, size_t colIdx) const;
        double                                   tapeWidth(double areaW) const;
        void                                     fitCamera(double areaW, double gapsIn);
        void                                     centerCamera(double areaW);
        void                                     panCamera(double dx, double areaW);
        std::optional<uint64_t>                  snapAfterPan(double areaW);
        std::unordered_map<uint64_t, SPlacement> computePlacements(const SRect& area, double gapsIn, bool fitCameraFlag = true);

        std::optional<uint64_t>                  focusCol(int dir);
        std::optional<uint64_t>                  focusInCol(int dir);
        std::optional<uint64_t>                  focusFirst();
        std::optional<uint64_t>                  focusLast();
        bool                                     moveCol(int dir);
        bool                                     moveColEdge(bool toEnd);
        bool                                     moveWinInCol(int dir);
        bool                                     swapWindows(uint64_t a, uint64_t b);

        std::pair<bool, std::string>             resizeFocused(const std::string& rawArg);
        bool                                     resizeTargetByPixels(uint64_t id, double deltaX, double areaW);
        bool                                     cycleSize(bool forward);
        bool                                     setSize(double frac);
        void                                     toggleSize(const std::string& scope, std::optional<double> wOpt);
        bool                                     fit(const std::string& sub, bool equal, double areaW, double gapsIn);
        void                                     align(const std::string& arg, double areaW);
        bool                                     setInhibitScroll(const std::string& arg);

        bool                                     consume();
        bool                                     expel();
        bool                                     consumeOrExpel();

        void                                     saveSpace(const std::string& slot);
        bool                                     restoreSpace(const std::string& slot);
        bool                                     deleteSpace(const std::string& slot);

        SRect                                    predictNextSize(const SRect& area) const;

      private:
        void saveFitState(const std::string& tag);
        bool restoreFitState();
        std::vector<double> effectivePresets() const;
    };

    } // namespace Leftscroll
} // namespace Papyrus
