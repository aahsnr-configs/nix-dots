#pragma once

#include "PapyrusTree.hpp"

#include <cstddef>
#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <unordered_map>
#include <utility>
#include <vector>

namespace __attribute__((visibility("hidden"))) Papyrus {

    enum class eWorkspaceMode : uint8_t {
        Scrolling = 0, // `papyrus`: 2D scrolling strip with recursive tree per slot
        Tree,          // `papyrus-tree`: fixed-viewport i3/hy3 recursive tree
    };

    enum class ePin : uint8_t {
        None = 0,
        Beginning,
        End,
    };

    enum class eAlign : uint8_t {
        Auto = 0,
        Beginning,
        Center,
        End,
    };

    enum class eInsertPos : uint8_t {
        After = 0,
        Before,
        End,
        Beg,
    };

    enum class eFitPolicy : uint8_t {
        NoFit = 0,
        FitSplit,
        FitFraction,
    };

    struct SModeFlags {
        bool       insertVertical        = false;
        eInsertPos insertPos             = eInsertPos::After;
        eFitPolicy fitPolicy             = eFitPolicy::NoFit;
        bool       focusOnOpen           = true;
        bool       centerHoriz           = false;
        bool       centerVert            = false;
        bool       centerHorizOverridden = false;
        bool       centerVertOverridden  = false;
    };

    struct SModelConfig {
        double              defaultWidth       = 0.43;
        double              defaultHeight      = 1.0;
        double              minWidth           = 0.1;
        double              maxWidth           = 1.0;
        double              minHeight          = 0.15;
        double              maxHeight          = 1.0;
        double              sizeStep            = 0.05;
        double              verticalScrollStep  = 0.25;
        double              verticalScrollSpeed = 0.85;
        double              maxPinnedFrac      = 0.7;
        double              fallbackGaps       = 4.0;
        bool                centerHorizIfFits  = false;
        bool                centerVertIfFits   = false;
        bool                maximizeIfSingle   = false;
        bool                alignResetAuto     = true;
        bool                cycleSizeWrap      = true;
        bool                wrapFocus          = false;
        size_t              focusRingLimit     = 32;
        std::vector<double> widths             = {0.333, 0.43, 0.5, 0.667, 0.8, 1.0};
        std::vector<double> heights            = {0.333, 0.5, 0.667, 0.8, 1.0};
        STreeConfig         tree;
    };

    uint64_t allocFitSlotId();

    struct SWindowSlot {
        uint64_t              id        = 0; // synced with tree.focusedWindowId
        uint64_t              fitSlotId = 0; // stable across tab wrap/unwrap & tab switches
        double                height    = 1.0;
        std::optional<double> savedToggleH;
        CPapyrusTree          tree;

        SWindowSlot();
        explicit SWindowSlot(uint64_t winId, double h = 1.0, std::optional<double> savedH = std::nullopt);

        static SWindowSlot fromNode(std::unique_ptr<SNode> node, double h = 1.0);
        void               syncId();
    };

    struct SFitState {
        std::string                          tag;
        std::unordered_map<uint64_t, double> sizes;
        double                               offset = 0.0;
        eAlign                               align  = eAlign::Auto;
    };

    using SFitHState = SFitState;
    using SFitVState = SFitState;

    struct SStrip {
        std::vector<SWindowSlot> windows;
        double                   width         = 0.43;
        size_t                   focusIdx      = 0;
        double                   offsetY       = 0.0;
        bool                     manualOffsetY = false;
        eAlign                   alignY        = eAlign::Auto;
        ePin                     pin           = ePin::None;
        std::optional<double>    savedToggleW;
        std::optional<SFitState> savedFitV;
    };

    struct SVerticalScrollResult {
        bool                    movedCamera = false;
        bool                    wrapped     = false;
        bool                    hitEdge     = false;
        std::optional<uint64_t> focusedId;
    };

    struct SSpaceSnapshot {
        eWorkspaceMode      workspaceMode = eWorkspaceMode::Scrolling;
        bool                transposed    = false;
        SModeFlags          mode;
        eAlign              alignX  = eAlign::Auto;
        double              offsetX = 0.0;
        std::vector<SStrip> strips;
        CPapyrusTree        rootTree;
    };

    struct SPartitionItem {
        size_t idx  = 0;
        double size = 0.43;
    };

    struct SPartitionResult {
        std::vector<SPartitionItem> pinnedStart;
        std::vector<SPartitionItem> unpinned;
        std::vector<SPartitionItem> pinnedEnd;
        double                      startPx    = 0.0;
        double                      endPx      = 0.0;
        double                      scrollSpan = 1.0;
    };

    class CPapyrusModel {
      public:
        struct SSpanPos {
            double pos  = 0.0;
            double span = 0.0;
            size_t idx  = 0;
        };

        struct SWindowLoc {
            size_t stripIdx = 0;
            size_t slotIdx  = 0;
        };

        SModelConfig                                    cfg;
        eWorkspaceMode                                  workspaceMode = eWorkspaceMode::Scrolling;
        CPapyrusTree                                    rootTree;
        bool                                            transposed    = false;
        SModeFlags                                      mode;
        std::vector<SStrip>                             strips;
        size_t                                          focusedStrip  = 0;
        double                                          offsetX       = 0.0;
        eAlign                                          alignX        = eAlign::Auto;
        bool                                            inhibitScroll = false;
        std::optional<SFitState>                        savedFitH;
        std::unordered_map<std::string, SSpaceSnapshot> spaces;
        std::vector<uint64_t>                           focusRing;
        size_t                                          focusRingCursor = 0;

        // Cached visual outputs updated on every computeDetailedPlacements() call.
        std::vector<STabBarLayout>                      lastTabBars;
        std::optional<SRect>                            lastRaisedNodeRect;

        explicit CPapyrusModel(const SModelConfig& c = {}, eWorkspaceMode wm = eWorkspaceMode::Scrolling);

        bool isTreeMode() const {
            return workspaceMode == eWorkspaceMode::Tree;
        }

        static double              clampVal(double v, double lo, double hi);
        static std::vector<double> rescaleValues(const std::vector<double>& vals, double minVal, double maxVal, bool equalMode);
        static double              cyclePreset(double cur, const std::vector<double>& presets, double minVal, double maxVal, bool forward, bool wrap);
        static eTreeInsertPos      toTreeInsertPos(eInsertPos p);

        bool                       empty() const;
        size_t                     windowCount() const;
        std::vector<uint64_t>      collectAllWindows() const;
        CPapyrusTree*              activeTree();
        const CPapyrusTree*        activeTreeConst() const;
        void                       syncActiveSlotId();

        std::optional<std::pair<size_t, size_t>> findWindow(uint64_t id) const;
        std::optional<uint64_t>                  focusedWindowId() const;
        std::vector<uint64_t>                    collectActiveNodeWindows() const;
        bool                                     hasRaisedGroupFocus() const;

        void                                     pushFocusRing(uint64_t id);
        void                                     removeFromFocusRing(uint64_t id);
        std::optional<uint64_t>                  focusRingStep(const std::string& op);

        std::pair<size_t, size_t>                unpinnedBounds() const;
        void                                     reorderPartitions();
        void                                     setFocusedStrip(size_t newIdx);
        bool                                     focusWindow(uint64_t id, bool recordFocusRing = true, bool preserveVerticalScroll = false);
        void                                     applyAutoFitPolicy();

        void                                     insertWindow(uint64_t id, std::optional<size_t> forcedStrip = std::nullopt, std::optional<size_t> forcedRow = std::nullopt);
        std::optional<uint64_t>                  removeWindow(uint64_t id);
        std::optional<uint64_t>                  getNextCandidate(uint64_t oldId) const;

        bool                                     makeGroup(const std::string& layoutStr, bool toggle = false, eEphemeralArg ephArg = eEphemeralArg::Default);
        bool                                     changeGroup(const std::string& op);
        bool                                     setEphemeral(const std::string& arg);
        bool                                     setTabLock(eTabLockOp op);
        bool                                     isActiveTabLocked() const;
        bool                                     changeFocus(const std::string& op);
        std::optional<uint64_t>                  focusTab(const std::string& dir, std::optional<int> oneBasedIndex, bool wrap, uint64_t explicitGroupNodeId = 0,
                                                          bool preserveVerticalScroll = false);
        bool                                     equalize(bool recursive);
        bool                                     expand(const std::string& op);
        std::string                              debugNodes() const;

        SPartitionResult                         partitionStrips(double areaPrimary) const;
        std::pair<double, std::vector<SSpanPos>> unpinnedMetrics(const SPartitionResult& part) const;
        static std::pair<double, std::vector<SSpanPos>> stripSecondaryMetrics(const SStrip& st, double areaSecondary);
        static double                            solveCamera1D(double curOff, double tapeSpan, double viewSpan, double itemPos, double itemSpan, eAlign align,
                                                               bool centerIfFits, bool holdCamera, double gaps);

        std::unordered_map<uint64_t, SPlacement> computeDetailedPlacements(const SRect& workArea, const SGaps& innerGaps, bool holdCamera = false, bool buildTabBars = true);
        std::unordered_map<uint64_t, SPlacement> computeDetailedPlacements(const SRect& workArea, double gaps, bool holdCamera = false, bool buildTabBars = true);
        std::unordered_map<uint64_t, SRect>      computePlacements(const SRect& workArea, double gaps, bool holdCamera = false);
        SRect                                    predictNextSize(const SRect& workArea) const;

        std::optional<uint64_t>                  focusDir(const std::string& dir, bool visibleOnly = false);
        bool                                     hasScrollableVerticalStack(double areaH) const;
        bool                                     hasInnerVerticalSplitStep(bool down, bool visibleOnly = false) const;
        std::pair<double, double>                activeVerticalScrollBounds(double areaH) const;
        double                                   verticalVisibleOverlap(uint64_t id, double areaH) const;
        bool                                     isPointInOffscreenVerticalGap(double px, double py, const SRect& workArea) const;
        void                                     clearActiveManualOffsetY();
        SVerticalScrollResult                    scrollVerticalDelta(double deltaPx, double areaH, bool allowWrap = false, bool visibleOnly = false);
        SVerticalScrollResult                    scrollVerticalStep(bool down, double areaW, double areaH, bool visibleOnly = false);
        std::optional<uint64_t>                  focusVerticalWrapped(bool down, bool visibleOnly = false);
        void                                     moveDir(const std::string& dir, bool nomode = false, bool once = false, bool visibleOnly = false);
        void                                     swapWindows(uint64_t a, uint64_t b);
        void                                     admit(int offset);
        void                                     expel();
        void                                     promote();
        void                                     consumeOrExpel();

        void                                     cycleSize(bool horizontal, bool forward);
        void                                     setSize(bool horizontal, double frac);
        void                                     resizeDelta(bool horizontal, double delta, std::optional<uint64_t> targetId = std::nullopt, bool fromLeadingEdge = false);
        void                                     toggleSize(const std::string& scope, std::optional<double> wOpt, std::optional<double> hOpt);
        bool                                     fitSize(bool horizontal, const std::string& sub, bool equal, double areaW, double areaH, double gaps);
        void                                     align(const std::string& arg, bool forceVertical = false, double areaPrimary = 1920.0);
        void                                     pin(const std::string& arg);
        void                                     transpose();
        bool                                     setMode(const std::string& args);

        void                                     panCamera(double dx, double dy, double areaW, double areaH);
        std::optional<uint64_t>                  snapAfterPan(double areaW, double areaH);
        void                                     dropAtPoint(uint64_t id, double px, double py, const SRect& workArea, const SGaps& innerGaps);
        void                                     dropAtPoint(uint64_t id, double px, double py, const SRect& workArea, double gaps);

        void                                     saveSpace(const std::string& slot);
        bool                                     restoreSpace(const std::string& slot);
        bool                                     deleteSpace(const std::string& slot);

        void                                     invalidateIndex() const {
            m_locIndexDirty = true;
        }

      private:
        mutable std::unordered_map<uint64_t, SWindowLoc> m_locIndex;
        mutable bool                                     m_locIndexDirty = true;
        mutable eWorkspaceMode                           m_locIndexMode  = eWorkspaceMode::Scrolling;

        void   ensureIndex() const;
        static void indexSubtree(const SNode* n, size_t si, size_t wi, std::unordered_map<uint64_t, SWindowLoc>& out);
        bool   focusWindowImpl(uint64_t id, bool recordFocusRing, bool resetAlign, bool preserveVerticalScroll = false);
        size_t insertDetachedStrip(SStrip&& ns, ePin srcPin, size_t afterIdx);
        bool   tryDropOntoTabBar(uint64_t id, double px, double py, const std::vector<STabBarLayout>& tabBarsSnap);

        static uint64_t slotFitKey(const SWindowSlot& slot);
    };

} // namespace Papyrus
