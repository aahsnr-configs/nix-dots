#pragma once

#include <cstddef>
#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <vector>

namespace __attribute__((visibility("hidden"))) Papyrus {

    struct SRect {
        double x = 0.0;
        double y = 0.0;
        double w = 0.0;
        double h = 0.0;

        bool contains(double px, double py) const {
            return px >= x && px <= x + w && py >= y && py <= y + h;
        }
    };

    struct SGaps {
        double left   = 0.0;
        double top    = 0.0;
        double right  = 0.0;
        double bottom = 0.0;

        static constexpr SGaps uniform(double v) {
            return {v, v, v, v};
        }
    };

    struct SPlacement {
        SRect rect;
        bool  gapLeft   = false;
        bool  gapRight  = false;
        bool  gapTop    = false;
        bool  gapBottom = false;
        bool  hidden    = false;
    };

    enum class eGroupLayout : uint8_t {
        SplitH = 0,
        SplitV,
        Tabbed,
    };

    enum class eNodeKind : uint8_t {
        Window = 0,
        Group,
    };

    enum class eEphemeral : uint8_t {
        Off = 0,
        Staged,
        Active,
    };

    enum class eEphemeralArg : uint8_t {
        Default = 0,
        Ephemeral,
        ForceEphemeral,
    };

    enum class eCollapsePolicy : uint8_t {
        RemoveAll          = 0,
        KeepAll            = 1,
        KeepIfParentTabbed = 2,
    };

    enum class eTabLockOp : uint8_t {
        Toggle = 0,
        Lock,
        Unlock,
    };

    enum class eMoveNodeResult : uint8_t {
        Moved = 0,
        AtBoundary,
    };

    enum class eTreeInsertPos : uint8_t {
        After = 0,
        Before,
        Beg,
        End,
    };

    struct STreeConfig {
        eCollapsePolicy collapsePolicy        = eCollapsePolicy::KeepIfParentTabbed;
        double          groupInset            = 10.0;
        bool            tabFirstWindow        = false;
        double          tabBarHeight           = 22.0;
        double          tabBarWidthRatio       = 1.0;
        bool            tabBarCenter           = false;
        double          tabBarNestedWidthDecay = 0.82;
        double          tabBarPadding          = 6.0;
        double          tabBarPaddingHoriz    = -1.0; // <0 uses tabBarPadding
        bool            tabBarPaddingOuter    = true;
        bool            autotileEnable        = false;
        bool            autotileEphemeral     = true;
        double          autotileTriggerW      = 600.0; // -1 = never, 0 = always, >0 = px threshold
        double          autotileTriggerH      = 200.0; // -1 = never, 0 = always, >0 = px threshold
        bool            autotileScrollingRoot = false;
        double          minRatio              = 0.08;
    };

    struct STabSegment {
        uint64_t              windowId   = 0;
        size_t                childIndex = 0; // original index in parent SNode::children
        std::vector<uint64_t> subtreeWindowIds;
        SRect                 rect;
        bool                  active      = false;
        bool                  isGroup     = false;
        eGroupLayout          childLayout = eGroupLayout::SplitH;
    };

    struct STabBarLayout {
        uint64_t                 groupNodeId      = 0;
        SRect                    barRect;
        size_t                   tabDepth         = 0;
        bool                     locked           = false;
        bool                     containerFocused = false;
        std::vector<STabSegment> segments;
    };

    struct SNode {
        uint64_t                            nodeId           = 0;
        eNodeKind                           kind             = eNodeKind::Window;
        uint64_t                            windowId         = 0;
        eGroupLayout                        layout           = eGroupLayout::SplitH;
        eGroupLayout                        prevNonTabLayout = eGroupLayout::SplitH;
        double                              sizeRatio        = 1.0;
        eEphemeral                          ephemeral        = eEphemeral::Off;
        bool                                locked           = false;
        size_t                              focusedChild     = 0;
        SNode*                              parent           = nullptr;
        std::vector<std::unique_ptr<SNode>> children;
        SRect                               lastRect;
        bool                                lastHidden = false;

        bool isWindow() const {
            return kind == eNodeKind::Window;
        }
        bool isGroup() const {
            return kind == eNodeKind::Group;
        }
        bool isSplit() const {
            return isGroup() && (layout == eGroupLayout::SplitH || layout == eGroupLayout::SplitV);
        }
        bool isTabbed() const {
            return isGroup() && layout == eGroupLayout::Tabbed;
        }

        SNode*                 activeChild() const;
        std::unique_ptr<SNode> clone(SNode* newParent = nullptr) const;
    };

    uint64_t allocTreeNodeId();

    // Pure C++23 recursive i3/hy3-style node tree used both inside each Papyrus
    // scrolling slot (Tree-in-Strip) and as the workspace root in `papyrus-tree` mode.
    class CPapyrusTree {
      public:
        std::unique_ptr<SNode> root;
        uint64_t               focusedWindowId      = 0;
        uint64_t               raisedNodeId         = 0; // 0 => focused leaf; non-zero => selected ancestor group
        uint64_t               expandAnchorWindowId = 0;
        int                    expandLevel          = 0;
        bool                   rootIsFixedContainer = false;

        CPapyrusTree() = default;
        CPapyrusTree(const CPapyrusTree& other);
        CPapyrusTree& operator=(const CPapyrusTree& other);
        CPapyrusTree(CPapyrusTree&&) noexcept            = default;
        CPapyrusTree& operator=(CPapyrusTree&&) noexcept = default;

        static CPapyrusTree           fromSingleWindow(uint64_t winId);
        static std::unique_ptr<SNode> makeWindowNode(uint64_t winId, SNode* parent = nullptr);
        static std::unique_ptr<SNode> makeGroupNode(eGroupLayout layout, SNode* parent = nullptr, eEphemeral eph = eEphemeral::Off);

        bool empty() const {
            return root == nullptr;
        }
        bool isSingleBareWindow() const {
            return root != nullptr && root->isWindow();
        }
        void clearRaisedFocus() {
            raisedNodeId = 0;
        }
        void resetExpand() {
            expandLevel          = 0;
            expandAnchorWindowId = 0;
        }

        size_t                  windowCount() const;
        void                    collectAllWindows(std::vector<uint64_t>& out) const;
        static void             collectSubtreeWindows(const SNode* n, std::vector<uint64_t>& out);

        SNode*                  findWindowNode(uint64_t winId) const;
        SNode*                  findNodeById(uint64_t nodeId) const;
        bool                    containsWindow(uint64_t winId) const;
        uint64_t                representativeWindow(const SNode* n) const;
        SNode*                  focusedLeaf() const;
        SNode*                  activeNode() const;
        std::optional<SRect>    raisedNodeRect() const;

        bool                    focusWindow(uint64_t winId);
        bool                    wantsNewWindowInSubtree(bool fixedRoot) const;
        bool                    shouldAutotileBareScrollingRoot(const STreeConfig& cfg) const;

        bool                    insertWindow(uint64_t winId, const STreeConfig& cfg, bool allowAutotile, bool focusOnOpen = true,
                                             eTreeInsertPos insertPos = eTreeInsertPos::After);
        bool                    insertWindowIntoTabGroup(uint64_t groupNodeId, uint64_t winId, size_t insertIdx, bool focusInserted = true);
        std::optional<uint64_t> removeWindow(uint64_t winId, const STreeConfig& cfg);
        std::unique_ptr<SNode>  extractNode(uint64_t nodeId, const STreeConfig& cfg);
        bool                    insertSubtreeIntoNode(SNode* dst, std::unique_ptr<SNode> sub, bool atFront, bool focusInserted = true);
        bool                    insertSubtree(std::unique_ptr<SNode> sub, bool atFront, bool focusInserted = true);

        std::optional<uint64_t> getNextCandidate(uint64_t oldId) const;

        bool                    makeGroup(const std::string& layoutStr, bool toggle, eEphemeralArg ephArg);
        bool                    changeGroup(const std::string& op);
        bool                    setEphemeral(const std::string& arg, const STreeConfig& cfg);
        bool                    setTabLock(eTabLockOp op);
        bool                    isActiveTabLocked() const;
        bool                    changeFocus(const std::string& op);
        std::optional<uint64_t> focusTab(const std::string& dir, std::optional<int> oneBasedIndex, bool wrap, uint64_t explicitGroupNodeId = 0);
        std::optional<uint64_t> moveFocus(const std::string& dir, bool visibleOnly = false);
        uint64_t                focusFromEntryEdge(const std::string& dir);
        eMoveNodeResult         moveNode(const std::string& dir, bool once, bool visibleOnly, const STreeConfig& cfg);
        bool                    resizeNode(bool horizontal, double deltaFrac, const STreeConfig& cfg, std::optional<uint64_t> targetWindowId = std::nullopt,
                                           bool fromLeadingEdge = false);
        bool                    equalize(bool recursive);
        bool                    expand(const std::string& op);
        uint64_t                findVisibleWindowAt(double px, double py, uint64_t ignoreWinId = 0) const;

        void                    computePlacements(const SRect& box, bool outerGapL, bool outerGapR, bool outerGapT, bool outerGapB, const SGaps& innerGaps,
                                                  const STreeConfig& cfg, bool treeOnFocusedPath, std::unordered_map<uint64_t, SPlacement>& outPlacements,
                                                  std::vector<STabBarLayout>* outTabBars) const;
        void                    computePlacements(const SRect& box, bool outerGapL, bool outerGapR, bool outerGapT, bool outerGapB, const SGaps& innerGaps,
                                                  const STreeConfig& cfg, bool treeOnFocusedPath, std::unordered_map<uint64_t, SPlacement>& outPlacements,
                                                  std::vector<STabBarLayout>& outTabBars) const;
        void                    computePlacements(const SRect& box, bool outerGapL, bool outerGapR, bool outerGapT, bool outerGapB, double innerGap,
                                                  const STreeConfig& cfg, bool treeOnFocusedPath, std::unordered_map<uint64_t, SPlacement>& outPlacements,
                                                  std::vector<STabBarLayout>& outTabBars) const;

        std::string             debugDump(int indent = 0) const;

      private:
        void                             copyFrom(const CPapyrusTree& other);
        static size_t                    countWindows(const SNode* n);
        static SNode*                    findWindowRec(SNode* n, uint64_t winId);
        static SNode*                    findNodeIdRec(SNode* n, uint64_t nodeId);
        static size_t                    childIndex(const SNode* parent, const SNode* child);
        static std::pair<double, double> estimateNodeSize(const SNode* n, const STreeConfig& cfg);
        static uint64_t                  findVisibleAtRec(const SNode* n, double px, double py, uint64_t ignoreWinId);
        static void                      markFocusPathToRoot(SNode* leaf);
        static SNode*                    nearestTabbedGroup(SNode* start);
        static SNode*                    findInsertionParent(SNode* anchor);
        static SNode*                    descendFromEdge(SNode* n, const std::string& dir);
        const SNode*                     resolveExpandedCoverGroup() const;
        SNode*                           wrapNode(SNode* target, eGroupLayout layout, eEphemeral eph);
        void                             unwrapSingleChildGroup(SNode* g);
        void                             collapseFrom(SNode* start, const STreeConfig& cfg);
        static void                      equalizeRec(SNode* n);
        void                             layoutRec(SNode* n, const SRect& box, bool gapL, bool gapR, bool gapT, bool gapB, const SGaps& innerGaps, bool hidden,
                                                   bool onFocusedPath, bool expandingToLeaf, const SNode* expandedCoverGroup,
                                                   const std::unordered_set<const SNode*>& expandPath, const STreeConfig& cfg,
                                                   std::unordered_map<uint64_t, SPlacement>& outPlacements, std::vector<STabBarLayout>* outTabBars,
                                                   size_t tabDepth = 0) const;
    };

} // namespace Papyrus
