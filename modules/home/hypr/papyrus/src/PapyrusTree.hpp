#pragma once

#include <algorithm>
#include <cmath>
#include <cstdint>
#include <limits>
#include <memory>
#include <optional>
#include <sstream>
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
        eCollapsePolicy collapsePolicy       = eCollapsePolicy::KeepIfParentTabbed;
        double          groupInset           = 10.0;
        bool            tabFirstWindow       = false;
        double          tabBarHeight         = 22.0;
        double          tabBarPadding        = 6.0;
        double          tabBarPaddingHoriz   = -1.0; // <0 uses tabBarPadding
        bool            tabBarPaddingOuter   = true;
        bool            autotileEnable       = false;
        bool            autotileEphemeral    = true;
        double          autotileTriggerW     = 600.0; // -1 = never, 0 = always, >0 = px threshold
        double          autotileTriggerH     = 200.0; // -1 = never, 0 = always, >0 = px threshold
        bool            autotileScrollingRoot = false;
        double          minRatio             = 0.08;
    };

    struct STabSegment {
        uint64_t              windowId = 0;
        std::vector<uint64_t> subtreeWindowIds;
        SRect                 rect;
        bool                  active      = false;
        bool                  isGroup     = false;
        eGroupLayout          childLayout = eGroupLayout::SplitH;
    };

    struct STabBarLayout {
        uint64_t                 groupNodeId      = 0;
        SRect                    barRect;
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

        SNode* activeChild() const {
            if (!isGroup() || children.empty())
                return nullptr;
            return children[std::min(focusedChild, children.size() - 1)].get();
        }

        std::unique_ptr<SNode> clone(SNode* newParent = nullptr) const {
            auto out              = std::make_unique<SNode>();
            out->nodeId           = nodeId;
            out->kind             = kind;
            out->windowId         = windowId;
            out->layout           = layout;
            out->prevNonTabLayout = prevNonTabLayout;
            out->sizeRatio        = sizeRatio;
            out->ephemeral        = ephemeral;
            out->locked           = locked;
            out->focusedChild     = focusedChild;
            out->parent           = newParent;
            out->lastRect         = lastRect;
            out->lastHidden       = lastHidden;
            out->children.reserve(children.size());
            for (const auto& ch : children)
                out->children.push_back(ch->clone(out.get()));
            return out;
        }
    };

    inline uint64_t& nextTreeNodeIdCounter() {
        static uint64_t counter = 1;
        return counter;
    }

    inline uint64_t allocTreeNodeId() {
        return nextTreeNodeIdCounter()++;
    }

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
        CPapyrusTree(const CPapyrusTree& other) {
            copyFrom(other);
        }
        CPapyrusTree& operator=(const CPapyrusTree& other) {
            if (this != &other)
                copyFrom(other);
            return *this;
        }
        CPapyrusTree(CPapyrusTree&&) noexcept            = default;
        CPapyrusTree& operator=(CPapyrusTree&&) noexcept = default;

        static CPapyrusTree fromSingleWindow(uint64_t winId) {
            CPapyrusTree t;
            t.root            = makeWindowNode(winId, nullptr);
            t.focusedWindowId = winId;
            return t;
        }

        static std::unique_ptr<SNode> makeWindowNode(uint64_t winId, SNode* parent = nullptr) {
            auto n      = std::make_unique<SNode>();
            n->nodeId   = allocTreeNodeId();
            n->kind     = eNodeKind::Window;
            n->windowId = winId;
            n->parent   = parent;
            return n;
        }

        static std::unique_ptr<SNode> makeGroupNode(eGroupLayout layout, SNode* parent = nullptr, eEphemeral eph = eEphemeral::Off) {
            auto n              = std::make_unique<SNode>();
            n->nodeId           = allocTreeNodeId();
            n->kind             = eNodeKind::Group;
            n->layout           = layout;
            n->prevNonTabLayout = (layout == eGroupLayout::SplitV) ? eGroupLayout::SplitV : eGroupLayout::SplitH;
            n->ephemeral        = eph;
            n->parent           = parent;
            return n;
        }

        bool empty() const {
            return root == nullptr;
        }

        size_t windowCount() const {
            return countWindows(root.get());
        }

        bool isSingleBareWindow() const {
            return root != nullptr && root->isWindow();
        }

        void collectAllWindows(std::vector<uint64_t>& out) const {
            collectSubtreeWindows(root.get(), out);
        }

        static void collectSubtreeWindows(const SNode* n, std::vector<uint64_t>& out) {
            if (!n)
                return;
            if (n->isWindow()) {
                out.push_back(n->windowId);
                return;
            }
            for (const auto& ch : n->children)
                collectSubtreeWindows(ch.get(), out);
        }

        SNode* findWindowNode(uint64_t winId) const {
            return findWindowRec(root.get(), winId);
        }

        SNode* findNodeById(uint64_t nodeId) const {
            if (nodeId == 0)
                return nullptr;
            return findNodeIdRec(root.get(), nodeId);
        }

        bool containsWindow(uint64_t winId) const {
            return findWindowNode(winId) != nullptr;
        }

        uint64_t representativeWindow(const SNode* n) const {
            if (!n)
                return 0;
            if (n->isWindow())
                return n->windowId;
            if (const SNode* ch = n->activeChild())
                return representativeWindow(ch);
            for (const auto& c : n->children) {
                if (uint64_t id = representativeWindow(c.get()); id != 0)
                    return id;
            }
            return 0;
        }

        // Focused leaf window node (guaranteed non-null if tree is non-empty).
        SNode* focusedLeaf() const {
            if (!root)
                return nullptr;
            if (focusedWindowId != 0) {
                if (SNode* f = findWindowNode(focusedWindowId))
                    return f;
            }
            const uint64_t rep = representativeWindow(root.get());
            return rep != 0 ? findWindowNode(rep) : nullptr;
        }

        // Currently selected node (either raised group ancestor or focused leaf).
        SNode* activeNode() const {
            if (raisedNodeId != 0) {
                if (SNode* r = findNodeById(raisedNodeId))
                    return r;
            }
            return focusedLeaf();
        }

        std::optional<SRect> raisedNodeRect() const {
            if (raisedNodeId == 0)
                return std::nullopt;
            if (SNode* r = findNodeById(raisedNodeId)) {
                if (r->lastRect.w > 1.0 && r->lastRect.h > 1.0)
                    return r->lastRect;
            }
            return std::nullopt;
        }

        void clearRaisedFocus() {
            raisedNodeId = 0;
        }

        void resetExpand() {
            expandLevel          = 0;
            expandAnchorWindowId = 0;
        }

        bool focusWindow(uint64_t winId) {
            SNode* leaf = findWindowNode(winId);
            if (!leaf)
                return false;
            const bool changed = (focusedWindowId != winId) || (raisedNodeId != 0);
            focusedWindowId    = winId;
            raisedNodeId       = 0;
            if (expandLevel > 0 && expandAnchorWindowId != winId)
                resetExpand();
            markFocusPathToRoot(leaf);
            return changed;
        }

        // Returns true if this tree's active insertion target is inside a group that should
        // accept newly spawned windows directly (e.g. an unlocked Tabbed group or explicit Split group).
        bool wantsNewWindowInSubtree(bool fixedRoot) const {
            if (!root)
                return fixedRoot;
            if (fixedRoot)
                return true;
            if (root->isWindow())
                return false;
            SNode* target = findInsertionParent(activeNode());
            return target != nullptr;
        }

        // Returns true if a bare single-window scrolling root column should autotile vertically inside itself.
        bool shouldAutotileBareScrollingRoot(const STreeConfig& cfg) const {
            if (!cfg.autotileEnable || !cfg.autotileScrollingRoot || !isSingleBareWindow())
                return false;
            const SRect& r = root->lastRect;
            if (cfg.autotileTriggerW < 0.0)
                return false;
            if (cfg.autotileTriggerW == 0.0)
                return true;
            if (r.w <= 1.0)
                return false;
            const double projW = r.w * 0.5;
            if (projW >= cfg.autotileTriggerW)
                return false;
            if (cfg.autotileTriggerH > 0.0 && r.h > 1.0 && (r.h * 0.5) < cfg.autotileTriggerH)
                return false;
            return true;
        }

        // Insert a new window into this tree (honoring locked tabs, autotile, tab_first_window, and focusOnOpen).
        bool insertWindow(uint64_t winId, const STreeConfig& cfg, bool allowAutotile, bool focusOnOpen = true, eTreeInsertPos insertPos = eTreeInsertPos::After) {
            if (winId == 0 || containsWindow(winId))
                return false;

            if (!root) {
                if (rootIsFixedContainer) {
                    const eGroupLayout rootLay = cfg.tabFirstWindow ? eGroupLayout::Tabbed : eGroupLayout::SplitH;
                    root                       = makeGroupNode(rootLay, nullptr, eEphemeral::Off);
                    auto leaf                  = makeWindowNode(winId, root.get());
                    root->children.push_back(std::move(leaf));
                    root->focusedChild = 0;
                } else {
                    root = makeWindowNode(winId, nullptr);
                }
                focusedWindowId = winId;
                raisedNodeId    = 0;
                return true;
            }

            if (root->isWindow()) {
                // Convert bare leaf into a group when explicitly inserted into this subtree.
                const bool   bareAutoV = allowAutotile && shouldAutotileBareScrollingRoot(cfg);
                const auto   rootLay   = bareAutoV ? eGroupLayout::SplitV : eGroupLayout::SplitH;
                const auto   rootEph   = (bareAutoV && cfg.autotileEphemeral) ? eEphemeral::Active : eEphemeral::Off;
                auto         oldLeaf   = std::move(root);
                root                   = makeGroupNode(rootLay, nullptr, rootEph);
                root->lastRect         = oldLeaf->lastRect;
                oldLeaf->parent        = root.get();
                root->children.push_back(std::move(oldLeaf));
                root->focusedChild = 0;
            }

            SNode* anchor = activeNode();
            if (!anchor)
                anchor = root.get();

            // Climb out of locked tab groups so new windows open as siblings outside the locked tab container.
            SNode* insertionParent = findInsertionParent(anchor);
            if (!insertionParent) {
                // Root itself is a locked Tabbed group: wrap root in a SplitH parent.
                auto oldRoot    = std::move(root);
                root            = makeGroupNode(eGroupLayout::SplitH, nullptr, eEphemeral::Off);
                root->lastRect  = oldRoot->lastRect;
                oldRoot->parent = root.get();
                root->children.push_back(std::move(oldRoot));
                root->focusedChild = 0;
                insertionParent    = root.get();
                anchor             = root->children[0].get();
            }

            // Ensure `directAnchor` is a direct child of `insertionParent` even when `anchor == insertionParent` (raised group).
            SNode* directAnchor = (anchor == insertionParent) ? insertionParent->activeChild() : anchor;
            while (directAnchor && directAnchor->parent != insertionParent)
                directAnchor = directAnchor->parent;

            // Optional hy3-style autotile: split perpendicular when adding another sibling would squish below trigger threshold.
            if (allowAutotile && cfg.autotileEnable && directAnchor && insertionParent->isSplit()) {
                const bool parentH   = (insertionParent->layout == eGroupLayout::SplitH);
                const bool parentV   = (insertionParent->layout == eGroupLayout::SplitV);
                const bool singleFix = (rootIsFixedContainer && insertionParent == root.get() && insertionParent->children.size() == 1);
                double     sumRatio  = 0.0;
                for (const auto& ch : insertionParent->children)
                    sumRatio += std::max(cfg.minRatio, ch->sizeRatio);
                const auto [estW, estH] = estimateNodeSize(insertionParent, cfg);

                bool doSplit = false;
                if (parentH && cfg.autotileTriggerW >= 0.0) {
                    if (cfg.autotileTriggerW == 0.0) {
                        doSplit = !singleFix;
                    } else if (estW > 1.0) {
                        const double projectedW = estW / (sumRatio + 1.0);
                        if (projectedW < cfg.autotileTriggerW)
                            doSplit = true;
                    }
                } else if (parentV && cfg.autotileTriggerH >= 0.0) {
                    if (cfg.autotileTriggerH == 0.0) {
                        doSplit = !singleFix;
                    } else if (estH > 1.0) {
                        const double projectedH = estH / (sumRatio + 1.0);
                        if (projectedH < cfg.autotileTriggerH)
                            doSplit = true;
                    }
                }
                if (doSplit) {
                    const eGroupLayout subLay = parentH ? eGroupLayout::SplitV : eGroupLayout::SplitH;
                    if (singleFix) {
                        // On a 1-window fixed root with narrow viewport, retype root directly instead of adding a ghost wrapper.
                        insertionParent->layout           = subLay;
                        insertionParent->prevNonTabLayout = subLay;
                    } else {
                        const eEphemeral eph     = cfg.autotileEphemeral ? eEphemeral::Active : eEphemeral::Off;
                        SNode*           wrapped = wrapNode(directAnchor, subLay, eph);
                        if (wrapped) {
                            insertionParent = wrapped;
                            directAnchor    = wrapped->children.empty() ? nullptr : wrapped->children[0].get();
                        }
                    }
                }
            }

            size_t insertIdx = insertionParent->children.size();
            switch (insertPos) {
                case eTreeInsertPos::Beg: insertIdx = 0; break;
                case eTreeInsertPos::End: insertIdx = insertionParent->children.size(); break;
                case eTreeInsertPos::Before:
                    if (directAnchor)
                        insertIdx = childIndex(insertionParent, directAnchor);
                    else
                        insertIdx = 0;
                    break;
                case eTreeInsertPos::After:
                default:
                    if (directAnchor)
                        insertIdx = std::min(childIndex(insertionParent, directAnchor) + 1, insertionParent->children.size());
                    else
                        insertIdx = insertionParent->children.size();
                    break;
            }

            auto   newLeaf = makeWindowNode(winId, insertionParent);
            SNode* leafPtr = newLeaf.get();
            insertionParent->children.insert(insertionParent->children.begin() + static_cast<std::ptrdiff_t>(insertIdx), std::move(newLeaf));

            if (insertionParent->ephemeral == eEphemeral::Staged && insertionParent->children.size() > 1)
                insertionParent->ephemeral = eEphemeral::Active;

            if (focusOnOpen) {
                focusedWindowId = winId;
                raisedNodeId    = 0;
                resetExpand();
                markFocusPathToRoot(leafPtr);
            } else if (insertIdx <= insertionParent->focusedChild) {
                insertionParent->focusedChild += 1;
            }
            return true;
        }

        // Remove window by ID, apply ephemeral unwrap + node_collapse_policy, and pick next focus candidate.
        std::optional<uint64_t> removeWindow(uint64_t winId, const STreeConfig& cfg) {
            SNode* leaf = findWindowNode(winId);
            if (!leaf)
                return focusedWindowId != 0 ? std::optional<uint64_t>(focusedWindowId) : std::nullopt;

            if (expandAnchorWindowId == winId)
                resetExpand();

            if (leaf == root.get()) {
                root.reset();
                focusedWindowId = 0;
                raisedNodeId    = 0;
                return std::nullopt;
            }

            SNode* parent = leaf->parent;
            if (!parent) {
                root.reset();
                focusedWindowId = 0;
                raisedNodeId    = 0;
                return std::nullopt;
            }

            const size_t idx = childIndex(parent, leaf);
            if (raisedNodeId == leaf->nodeId)
                raisedNodeId = 0;
            parent->children.erase(parent->children.begin() + static_cast<std::ptrdiff_t>(idx));

            if (!parent->children.empty()) {
                if (idx < parent->focusedChild)
                    --parent->focusedChild;
                else if (parent->focusedChild >= parent->children.size())
                    parent->focusedChild = parent->children.size() - 1;
            } else {
                parent->focusedChild = 0;
            }

            collapseFrom(parent, cfg);

            if (!root) {
                focusedWindowId = 0;
                raisedNodeId    = 0;
                return std::nullopt;
            }

            if (focusedWindowId == winId || !containsWindow(focusedWindowId)) {
                focusedWindowId = representativeWindow(root.get());
                raisedNodeId    = 0;
            } else if (raisedNodeId != 0 && !findNodeById(raisedNodeId)) {
                raisedNodeId = 0;
            }
            if (SNode* f = findWindowNode(focusedWindowId))
                markFocusPathToRoot(f);
            return focusedWindowId != 0 ? std::optional<uint64_t>(focusedWindowId) : std::nullopt;
        }

        // Extract a subtree (used by hybrid boundary move / expel / promote).
        std::unique_ptr<SNode> extractNode(uint64_t nodeId, const STreeConfig& cfg) {
            SNode* n = findNodeById(nodeId);
            if (!n)
                return nullptr;

            resetExpand();
            if (n == root.get()) {
                auto out        = std::move(root);
                out->parent     = nullptr;
                focusedWindowId = 0;
                raisedNodeId    = 0;
                return out;
            }

            SNode* parent = n->parent;
            const size_t idx = childIndex(parent, n);
            auto extracted   = std::move(parent->children[idx]);
            extracted->parent = nullptr;
            parent->children.erase(parent->children.begin() + static_cast<std::ptrdiff_t>(idx));

            if (!parent->children.empty()) {
                if (idx < parent->focusedChild)
                    --parent->focusedChild;
                else if (parent->focusedChild >= parent->children.size())
                    parent->focusedChild = parent->children.size() - 1;
            } else {
                parent->focusedChild = 0;
            }

            collapseFrom(parent, cfg);
            if (!root) {
                focusedWindowId = 0;
                raisedNodeId    = 0;
            } else {
                if (!containsWindow(focusedWindowId)) {
                    focusedWindowId = representativeWindow(root.get());
                    raisedNodeId    = 0;
                } else if (raisedNodeId != 0 && !findNodeById(raisedNodeId)) {
                    raisedNodeId = 0;
                }
                if (SNode* f = findWindowNode(focusedWindowId))
                    markFocusPathToRoot(f);
            }
            return extracted;
        }

        // Insert a pre-built subtree directly into a specific group node (or active insertion parent when dst == nullptr).
        bool insertSubtreeIntoNode(SNode* dst, std::unique_ptr<SNode> sub, bool atFront, bool focusInserted = true) {
            if (!sub)
                return false;
            const uint64_t rep = representativeWindow(sub.get());
            if (rep == 0)
                return false;

            if (!root) {
                if (rootIsFixedContainer && sub->isWindow()) {
                    root        = makeGroupNode(eGroupLayout::SplitH, nullptr, eEphemeral::Off);
                    sub->parent = root.get();
                    root->children.push_back(std::move(sub));
                    root->focusedChild = 0;
                } else {
                    root         = std::move(sub);
                    root->parent = nullptr;
                }
                focusedWindowId = rep;
                raisedNodeId    = 0;
                if (SNode* f = findWindowNode(rep))
                    markFocusPathToRoot(f);
                return true;
            }

            if (root->isWindow()) {
                auto oldRoot    = std::move(root);
                root            = makeGroupNode(eGroupLayout::SplitH, nullptr, eEphemeral::Off);
                oldRoot->parent = root.get();
                root->children.push_back(std::move(oldRoot));
                root->focusedChild = 0;
            }

            if (!dst || !dst->isGroup())
                dst = findInsertionParent(activeNode());
            if (!dst) {
                auto oldRoot    = std::move(root);
                root            = makeGroupNode(eGroupLayout::SplitH, nullptr, eEphemeral::Off);
                oldRoot->parent = root.get();
                root->children.push_back(std::move(oldRoot));
                root->focusedChild = 0;
                dst                = root.get();
            }

            sub->parent      = dst;
            const size_t pos = atFront ? 0 : dst->children.size();
            SNode* rawSub    = sub.get();
            dst->children.insert(dst->children.begin() + static_cast<std::ptrdiff_t>(pos), std::move(sub));
            if (dst->ephemeral == eEphemeral::Staged && dst->children.size() > 1)
                dst->ephemeral = eEphemeral::Active;

            if (focusInserted) {
                focusedWindowId = rep;
                raisedNodeId    = 0;
                markFocusPathToRoot(findWindowNode(rep) ? findWindowNode(rep) : rawSub);
            } else if (pos <= dst->focusedChild) {
                dst->focusedChild += 1;
            }
            return true;
        }

        // Insert a pre-built subtree into this tree.
        bool insertSubtree(std::unique_ptr<SNode> sub, bool atFront, bool focusInserted = true) {
            return insertSubtreeIntoNode(nullptr, std::move(sub), atFront, focusInserted);
        }

        std::optional<uint64_t> getNextCandidate(uint64_t oldId) const {
            SNode* leaf = findWindowNode(oldId);
            if (!leaf)
                return focusedWindowId != 0 ? std::optional<uint64_t>(focusedWindowId) : std::nullopt;
            for (SNode* cur = leaf; cur && cur->parent; cur = cur->parent) {
                SNode* p = cur->parent;
                if (p->children.size() > 1) {
                    const size_t idx    = childIndex(p, cur);
                    const size_t nextIx = (idx + 1 < p->children.size()) ? (idx + 1) : (idx - 1);
                    if (uint64_t rep = representativeWindow(p->children[nextIx].get()); rep != 0 && rep != oldId)
                        return rep;
                }
            }
            return std::nullopt;
        }

        // hy3:makegroup <h | v | tab | opposite>, [toggle], [ephemeral | force_ephemeral]
        bool makeGroup(const std::string& layoutStr, bool toggle, eEphemeralArg ephArg) {
            SNode* target = activeNode();
            if (!target)
                return false;

            const bool   isOpposite = (layoutStr == "opposite");
            eGroupLayout wanted     = eGroupLayout::SplitH;
            if (layoutStr == "h" || layoutStr == "horizontal")
                wanted = eGroupLayout::SplitH;
            else if (layoutStr == "v" || layoutStr == "vertical")
                wanted = eGroupLayout::SplitV;
            else if (layoutStr == "tab" || layoutStr == "tabbed")
                wanted = eGroupLayout::Tabbed;
            else if (isOpposite) {
                SNode* p = target->parent;
                if (p && p->layout == eGroupLayout::SplitH)
                    wanted = eGroupLayout::SplitV;
                else if (p && p->layout == eGroupLayout::SplitV)
                    wanted = eGroupLayout::SplitH;
                else
                    wanted = eGroupLayout::SplitV;
            } else {
                return false;
            }

            // `toggle`: unwrap single-child parent when matching `wanted` (or when toggling `opposite` on a single-child split opposite its grandparent).
            if (toggle && target->parent && target->parent->children.size() == 1) {
                SNode* p = target->parent;
                if (rootIsFixedContainer && p == root.get()) {
                    if (p->layout == wanted) {
                        if (wanted == eGroupLayout::Tabbed) {
                            p->layout = p->prevNonTabLayout;
                            p->locked = false;
                            return true;
                        }
                        if (wanted == eGroupLayout::SplitV) {
                            p->layout           = eGroupLayout::SplitH;
                            p->prevNonTabLayout = eGroupLayout::SplitH;
                            return true;
                        }
                        return false; // avoid double-wrapping single-child SplitH fixed root
                    }
                } else {
                    const bool oppositeMatch = isOpposite && p->isSplit() && (!p->parent || !p->parent->isSplit() || p->parent->layout != p->layout);
                    if (p->layout == wanted || oppositeMatch) {
                        unwrapSingleChildGroup(p);
                        if (raisedNodeId != 0 && !findNodeById(raisedNodeId))
                            raisedNodeId = 0;
                        return true;
                    }
                }
            }

            // `force_ephemeral`: converts an existing single-child parent group to staged ephemeral.
            if (ephArg == eEphemeralArg::ForceEphemeral && target->parent && target->parent->children.size() == 1 && target->parent->layout == wanted &&
                !(rootIsFixedContainer && target->parent == root.get())) {
                target->parent->ephemeral = eEphemeral::Staged;
                return true;
            }

            // In fixed root mode, if root only has 1 window and is not tabbed, retyping root directly avoids pointless double nesting.
            if (rootIsFixedContainer && !root->isTabbed() && target->parent == root.get() && root->children.size() == 1 && ephArg == eEphemeralArg::Default &&
                root->layout != wanted && target->isWindow()) {
                if (wanted == eGroupLayout::Tabbed && root->isSplit())
                    root->prevNonTabLayout = root->layout;
                root->layout = wanted;
                if (wanted != eGroupLayout::Tabbed)
                    root->prevNonTabLayout = wanted;
                return true;
            }

            const eEphemeral eph = (ephArg == eEphemeralArg::Default) ? eEphemeral::Off : eEphemeral::Staged;
            SNode*           g   = wrapNode(target, wanted, eph);
            if (!g)
                return false;
            markFocusPathToRoot(focusedLeaf());
            return true;
        }

        // hy3:changegroup <h | v | tab | untab | toggletab | opposite>
        bool changeGroup(const std::string& op) {
            SNode* node = activeNode();
            if (!node)
                return false;

            // If we have a single bare window in a scrolling slot and user calls `tab`/`toggletab`/`h`/`v`, wrap it!
            if (node == root.get() && node->isWindow()) {
                if (op == "tab" || op == "tabbed" || op == "toggletab") {
                    wrapNode(node, eGroupLayout::Tabbed, eEphemeral::Off);
                    return true;
                }
                if (op == "h" || op == "horizontal" || op == "v" || op == "vertical") {
                    wrapNode(node, (op == "v" || op == "vertical") ? eGroupLayout::SplitV : eGroupLayout::SplitH, eEphemeral::Off);
                    return true;
                }
                return false;
            }

            SNode* g = node->isGroup() ? node : node->parent;
            if (!g || !g->isGroup())
                return false;

            if (op == "h" || op == "horizontal") {
                g->layout           = eGroupLayout::SplitH;
                g->prevNonTabLayout = eGroupLayout::SplitH;
                g->locked           = false;
            } else if (op == "v" || op == "vertical") {
                g->layout           = eGroupLayout::SplitV;
                g->prevNonTabLayout = eGroupLayout::SplitV;
                g->locked           = false;
            } else if (op == "tab" || op == "tabbed") {
                if (!g->isTabbed())
                    g->prevNonTabLayout = g->layout;
                g->layout = eGroupLayout::Tabbed;
            } else if (op == "untab") {
                if (!g->isTabbed())
                    return false;
                g->layout = g->prevNonTabLayout;
                g->locked = false;
                // Unwrap bare single-window non-fixed root after untabbing so scrolling slot stays clean.
                if (!rootIsFixedContainer && g == root.get() && g->children.size() == 1 && g->children[0]->isWindow())
                    unwrapSingleChildGroup(g);
            } else if (op == "toggletab") {
                if (g->isTabbed()) {
                    g->layout = g->prevNonTabLayout;
                    g->locked = false;
                    if (!rootIsFixedContainer && g == root.get() && g->children.size() == 1 && g->children[0]->isWindow())
                        unwrapSingleChildGroup(g);
                } else {
                    g->prevNonTabLayout = g->layout;
                    g->layout           = eGroupLayout::Tabbed;
                }
            } else if (op == "opposite") {
                if (g->isTabbed())
                    return false;
                g->layout           = (g->layout == eGroupLayout::SplitH) ? eGroupLayout::SplitV : eGroupLayout::SplitH;
                g->prevNonTabLayout = g->layout;
            } else {
                return false;
            }
            return true;
        }

        // hy3:setephemeral <true | false | toggle>
        bool setEphemeral(const std::string& arg, const STreeConfig& cfg) {
            SNode* node = activeNode();
            if (!node)
                return false;
            SNode* g = node->isGroup() ? node : node->parent;
            if (!g || !g->isGroup() || (rootIsFixedContainer && g == root.get()))
                return false;

            bool enable = false;
            if (arg == "true" || arg == "1" || arg == "on")
                enable = true;
            else if (arg == "false" || arg == "0" || arg == "off")
                enable = false;
            else if (arg.empty() || arg == "toggle")
                enable = (g->ephemeral == eEphemeral::Off);
            else
                return false;

            if (!enable) {
                g->ephemeral = eEphemeral::Off;
                return true;
            }

            if (g->children.size() <= 1) {
                g->ephemeral = eEphemeral::Active;
                collapseFrom(g, cfg);
            } else {
                g->ephemeral = eEphemeral::Active;
            }
            return true;
        }

        // hy3:locktab [toggle | lock | unlock]
        bool setTabLock(eTabLockOp op) {
            SNode* g = nearestTabbedGroup(activeNode());
            if (!g)
                return false;
            if (op == eTabLockOp::Lock)
                g->locked = true;
            else if (op == eTabLockOp::Unlock)
                g->locked = false;
            else
                g->locked = !g->locked;
            return true;
        }

        bool isActiveTabLocked() const {
            SNode* g = nearestTabbedGroup(activeNode());
            return g && g->locked;
        }

        // hy3:changefocus <top | bottom | raise | lower | tab | tabnode>
        bool changeFocus(const std::string& op) {
            SNode* leaf = focusedLeaf();
            if (!leaf)
                return false;

            SNode* cur = activeNode();
            if (!cur)
                cur = leaf;

            if (op == "bottom") {
                raisedNodeId = 0;
                return true;
            }
            if (op == "top") {
                if (root && root->isGroup())
                    raisedNodeId = root->nodeId;
                else
                    raisedNodeId = 0;
                return true;
            }
            if (op == "raise") {
                if (cur->parent) {
                    raisedNodeId = cur->parent->nodeId;
                    return true;
                }
                return false;
            }
            if (op == "lower") {
                if (cur == leaf) {
                    raisedNodeId = 0;
                    return false;
                }
                SNode* ch = cur->activeChild();
                if (!ch || ch == leaf || ch->isWindow())
                    raisedNodeId = 0;
                else
                    raisedNodeId = ch->nodeId;
                return true;
            }
            if (op == "tab") {
                SNode* g = cur->isTabbed() ? nearestTabbedGroup(cur->parent) : nearestTabbedGroup(cur);
                if (!g && cur->isTabbed())
                    g = cur;
                if (!g)
                    return false;
                raisedNodeId = g->nodeId;
                return true;
            }
            if (op == "tabnode") {
                // Raise focus to the direct child of the nearest enclosing tabbed group.
                for (SNode* n = cur; n && n->parent; n = n->parent) {
                    if (n->parent->isTabbed()) {
                        raisedNodeId = (n == leaf) ? 0 : n->nodeId;
                        return true;
                    }
                }
                return false;
            }
            return false;
        }

        // hy3:focustab (by direction l/r or 1-based index, optionally targeting a specific tab group)
        std::optional<uint64_t> focusTab(const std::string& dir, std::optional<int> oneBasedIndex, bool wrap, uint64_t explicitGroupNodeId = 0) {
            SNode* g = nullptr;
            if (explicitGroupNodeId != 0) {
                SNode* cand = findNodeById(explicitGroupNodeId);
                if (cand && cand->isTabbed())
                    g = cand;
            }
            if (!g)
                g = nearestTabbedGroup(activeNode());
            if (!g || g->children.empty())
                return std::nullopt;

            const int n   = static_cast<int>(g->children.size());
            int       nxt = static_cast<int>(std::min(g->focusedChild, g->children.size() - 1));
            if (oneBasedIndex.has_value()) {
                nxt = std::clamp(*oneBasedIndex - 1, 0, n - 1);
            } else if (dir == "l" || dir == "left") {
                --nxt;
                nxt = wrap ? ((nxt % n) + n) % n : std::clamp(nxt, 0, n - 1);
            } else if (dir == "r" || dir == "right") {
                ++nxt;
                nxt = wrap ? ((nxt % n) + n) % n : std::clamp(nxt, 0, n - 1);
            } else {
                return std::nullopt;
            }

            g->focusedChild = static_cast<size_t>(nxt);
            const uint64_t rep = representativeWindow(g->children[g->focusedChild].get());
            if (rep != 0) {
                focusedWindowId = rep;
                raisedNodeId    = 0;
                if (expandLevel > 0 && expandAnchorWindowId != rep)
                    resetExpand();
                if (SNode* leaf = findWindowNode(rep))
                    markFocusPathToRoot(leaf);
                return rep;
            }
            return std::nullopt;
        }

        // Directional focus navigation inside this tree.
        // Returns std::nullopt when hitting the outer boundary (allowing Hybrid mode to cross slots/columns).
        std::optional<uint64_t> moveFocus(const std::string& dir, bool visibleOnly = false) {
            if (dir != "l" && dir != "r" && dir != "u" && dir != "d")
                return std::nullopt;
            SNode* start = activeNode();
            if (!start)
                return std::nullopt;

            const bool horiz = (dir == "l" || dir == "r");
            const bool pos   = (dir == "r" || dir == "d");
            const int  step  = pos ? 1 : -1;

            for (SNode* cur = start; cur && cur->parent; cur = cur->parent) {
                SNode* p = cur->parent;
                const bool matchesAxis =
                    (horiz && (p->layout == eGroupLayout::SplitH || (!visibleOnly && p->layout == eGroupLayout::Tabbed))) ||
                    (!horiz && p->layout == eGroupLayout::SplitV);
                if (!matchesAxis)
                    continue;

                const int idx = static_cast<int>(childIndex(p, cur));
                const int nxt = idx + step;
                if (nxt < 0 || nxt >= static_cast<int>(p->children.size()))
                    continue;

                p->focusedChild    = static_cast<size_t>(nxt);
                SNode* entered     = descendFromEdge(p->children[static_cast<size_t>(nxt)].get(), dir);
                const uint64_t rep = representativeWindow(entered);
                if (rep != 0) {
                    focusedWindowId = rep;
                    raisedNodeId    = 0;
                    if (expandLevel > 0 && expandAnchorWindowId != rep)
                        resetExpand();
                    if (SNode* leaf = findWindowNode(rep))
                        markFocusPathToRoot(leaf);
                    return rep;
                }
            }
            return std::nullopt;
        }

        // Directional entry when crossing INTO this tree from an adjacent scrolling slot/column.
        uint64_t focusFromEntryEdge(const std::string& dir) {
            if (!root)
                return 0;
            SNode*         target = descendFromEdge(root.get(), dir);
            const uint64_t rep    = representativeWindow(target);
            if (rep != 0) {
                focusedWindowId = rep;
                raisedNodeId    = 0;
                if (expandLevel > 0 && expandAnchorWindowId != rep)
                    resetExpand();
                if (SNode* leaf = findWindowNode(rep))
                    markFocusPathToRoot(leaf);
            }
            return rep;
        }

        // hy3:movewindow <l|r|u|d>, [once], [visible]
        eMoveNodeResult moveNode(const std::string& dir, bool once, bool visibleOnly, const STreeConfig& cfg) {
            if (dir != "l" && dir != "r" && dir != "u" && dir != "d")
                return eMoveNodeResult::AtBoundary;
            SNode* moving = activeNode();
            if (!moving || !moving->parent)
                return eMoveNodeResult::AtBoundary;

            const bool horiz = (dir == "l" || dir == "r");
            const bool pos   = (dir == "r" || dir == "d");
            const int  step  = pos ? 1 : -1;

            SNode* p = moving->parent;
            const bool parentMatchesAxis =
                (horiz && (p->layout == eGroupLayout::SplitH || (!visibleOnly && p->layout == eGroupLayout::Tabbed))) ||
                (!horiz && p->layout == eGroupLayout::SplitV);

            if (parentMatchesAxis) {
                const int idx = static_cast<int>(childIndex(p, moving));
                const int nxt = idx + step;
                if (nxt >= 0 && nxt < static_cast<int>(p->children.size())) {
                    SNode* neighbor = p->children[static_cast<size_t>(nxt)].get();
                    // If neighbor is an unlocked group and `!once`, descend into neighbor's entry edge.
                    if (!once && neighbor->isGroup() && !(neighbor->isTabbed() && neighbor->locked)) {
                        auto extracted   = std::move(p->children[static_cast<size_t>(idx)]);
                        p->children.erase(p->children.begin() + idx);
                        const size_t dstPos = pos ? 0 : neighbor->children.size();
                        extracted->parent   = neighbor;
                        SNode* rawMoved     = extracted.get();
                        neighbor->children.insert(neighbor->children.begin() + static_cast<std::ptrdiff_t>(dstPos), std::move(extracted));
                        if (neighbor->ephemeral == eEphemeral::Staged && neighbor->children.size() > 1)
                            neighbor->ephemeral = eEphemeral::Active;
                        neighbor->focusedChild = dstPos;
                        collapseFrom(p, cfg);
                        markFocusPathToRoot(focusedLeaf() ? focusedLeaf() : rawMoved);
                        return eMoveNodeResult::Moved;
                    }
                    // Otherwise swap with immediate sibling.
                    std::swap(p->children[static_cast<size_t>(idx)], p->children[static_cast<size_t>(nxt)]);
                    p->focusedChild = static_cast<size_t>(nxt);
                    return eMoveNodeResult::Moved;
                }
            }

            // Climb out of current group toward the first matching ancestor axis.
            for (SNode* anc = p; anc && anc->parent; anc = anc->parent) {
                SNode* gp = anc->parent;
                const bool gpMatches =
                    (horiz && (gp->layout == eGroupLayout::SplitH || (!visibleOnly && gp->layout == eGroupLayout::Tabbed))) ||
                    (!horiz && gp->layout == eGroupLayout::SplitV);
                if (!gpMatches)
                    continue;

                const size_t ancIdx = childIndex(gp, anc);
                const size_t srcIdx = childIndex(p, moving);
                auto         extracted = std::move(p->children[srcIdx]);
                p->children.erase(p->children.begin() + static_cast<std::ptrdiff_t>(srcIdx));
                if (!p->children.empty() && p->focusedChild >= p->children.size())
                    p->focusedChild = p->children.size() - 1;

                const size_t insertIdx = pos ? (ancIdx + 1) : ancIdx;
                const uint64_t gpId    = gp->nodeId;
                extracted->parent      = gp;
                SNode* rawMoved        = extracted.get();
                gp->children.insert(gp->children.begin() + static_cast<std::ptrdiff_t>(insertIdx), std::move(extracted));
                gp->focusedChild = insertIdx;
                collapseFrom(p, cfg);
                if (SNode* liveGp = findNodeById(gpId); liveGp && liveGp->ephemeral == eEphemeral::Staged && liveGp->children.size() > 1)
                    liveGp->ephemeral = eEphemeral::Active;
                markFocusPathToRoot(focusedLeaf() ? focusedLeaf() : rawMoved);
                return eMoveNodeResult::Moved;
            }

            // In fixed-viewport `papyrus-tree` mode, moving past root along perpendicular axis creates a new root split (i3/hy3 behavior).
            if (rootIsFixedContainer && root && root->isGroup() && !root->children.empty() && root->children.size() > 1) {
                const eGroupLayout needAxis = horiz ? eGroupLayout::SplitH : eGroupLayout::SplitV;
                if (root->layout != needAxis) {
                    const size_t srcIdx    = childIndex(p, moving);
                    auto         extracted = std::move(p->children[srcIdx]);
                    p->children.erase(p->children.begin() + static_cast<std::ptrdiff_t>(srcIdx));
                    if (!p->children.empty() && p->focusedChild >= p->children.size())
                        p->focusedChild = p->children.size() - 1;
                    collapseFrom(p, cfg);

                    auto oldRoot = std::move(root);
                    if (oldRoot && oldRoot->isGroup() && oldRoot->children.size() == 1 && !oldRoot->isTabbed()) {
                        auto sole = std::move(oldRoot->children[0]);
                        if (raisedNodeId == oldRoot->nodeId)
                            raisedNodeId = 0;
                        sole->parent = nullptr;
                        oldRoot      = std::move(sole);
                    }
                    root              = makeGroupNode(needAxis, nullptr, eEphemeral::Off);
                    oldRoot->parent   = root.get();
                    extracted->parent = root.get();
                    SNode* rawMoved   = extracted.get();
                    if (pos) {
                        root->children.push_back(std::move(oldRoot));
                        root->children.push_back(std::move(extracted));
                        root->focusedChild = 1;
                    } else {
                        root->children.push_back(std::move(extracted));
                        root->children.push_back(std::move(oldRoot));
                        root->focusedChild = 0;
                    }
                    markFocusPathToRoot(focusedLeaf() ? focusedLeaf() : rawMoved);
                    return eMoveNodeResult::Moved;
                }
            }

            return eMoveNodeResult::AtBoundary;
        }

        // Resize focused node along horizontal or vertical split axis (`deltaFrac` in -1..1).
        bool resizeNode(bool horizontal, double deltaFrac, const STreeConfig& cfg, std::optional<uint64_t> targetWindowId = std::nullopt) {
            SNode* start = targetWindowId ? findWindowNode(*targetWindowId) : activeNode();
            if (!start)
                return false;

            const eGroupLayout needAxis = horizontal ? eGroupLayout::SplitH : eGroupLayout::SplitV;
            for (SNode* cur = start; cur && cur->parent; cur = cur->parent) {
                SNode* p = cur->parent;
                if (p->layout != needAxis || p->children.size() < 2)
                    continue;
                const size_t idx    = childIndex(p, cur);
                const size_t sibIdx = (idx + 1 < p->children.size()) ? (idx + 1) : (idx - 1);
                double       sum    = 0.0;
                for (const auto& c : p->children)
                    sum += std::max(cfg.minRatio, c->sizeRatio);
                const double deltaRatio = deltaFrac * sum;
                const double totalPair  = p->children[idx]->sizeRatio + p->children[sibIdx]->sizeRatio;
                const double minR       = std::min(std::max(cfg.minRatio, 0.05 * sum), totalPair * 0.45);
                const double nextCur    = std::clamp(p->children[idx]->sizeRatio + deltaRatio, minR, std::max(minR, totalPair - minR));
                p->children[idx]->sizeRatio    = nextCur;
                p->children[sibIdx]->sizeRatio = std::max(minR, totalPair - nextCur);
                return true;
            }
            return false;
        }

        // hy3:equalize [group | workspace]
        bool equalize(bool recursive) {
            if (!root)
                return false;
            if (recursive) {
                equalizeRec(root.get());
                return true;
            }
            SNode* node = activeNode();
            if (!node)
                return false;
            SNode* g = node->isGroup() ? node : node->parent;
            if (!g || !g->isSplit())
                return false;
            for (auto& ch : g->children)
                ch->sizeRatio = 1.0;
            return true;
        }

        // hy3:expand <expand | shrink | base>
        bool expand(const std::string& op) {
            SNode* leaf = focusedLeaf();
            if (!leaf)
                return false;

            if (op == "base") {
                resetExpand();
                return true;
            }

            int maxDepth = 0;
            for (SNode* p = leaf->parent; p != nullptr; p = p->parent)
                ++maxDepth;

            if (expandAnchorWindowId != leaf->windowId) {
                expandAnchorWindowId = leaf->windowId;
                expandLevel          = 0;
            }
            expandLevel = std::min(expandLevel, maxDepth);

            if (op == "shrink") {
                if (expandLevel > 0)
                    --expandLevel;
                if (expandLevel == 0)
                    expandAnchorWindowId = 0;
                return true;
            }
            if (op == "expand") {
                if (expandLevel < maxDepth)
                    ++expandLevel;
                return expandLevel > 0;
            }
            return false;
        }

        // Deterministically find the visible leaf window containing (px, py) via tree walk.
        uint64_t findVisibleWindowAt(double px, double py, uint64_t ignoreWinId = 0) const {
            return findVisibleAtRec(root.get(), px, py, ignoreWinId);
        }

        // Compute recursive geometry for all windows & tab bars inside `box`.
        void computePlacements(const SRect& box, bool outerGapL, bool outerGapR, bool outerGapT, bool outerGapB, double innerGap, const STreeConfig& cfg, bool treeOnFocusedPath,
                               std::unordered_map<uint64_t, SPlacement>& outPlacements, std::vector<STabBarLayout>& outTabBars) const {
            if (!root || box.w <= 1.0 || box.h <= 1.0)
                return;

            const SNode* expandedCoverGroup = resolveExpandedCoverGroup();
            const SNode* expandLeaf         = (expandLevel > 0 && expandAnchorWindowId != 0) ? findWindowNode(expandAnchorWindowId) : nullptr;
            layoutRec(root.get(), box, outerGapL, outerGapR, outerGapT, outerGapB, innerGap, false, treeOnFocusedPath, false, expandedCoverGroup, expandLeaf, cfg, outPlacements,
                      outTabBars);
        }

        std::string debugDump(int indent = 0) const {
            std::ostringstream oss;
            dumpRec(root.get(), indent, oss);
            return oss.str();
        }

      private:
        void copyFrom(const CPapyrusTree& other) {
            root                 = other.root ? other.root->clone(nullptr) : nullptr;
            focusedWindowId      = other.focusedWindowId;
            raisedNodeId         = other.raisedNodeId;
            expandAnchorWindowId = other.expandAnchorWindowId;
            expandLevel          = other.expandLevel;
            rootIsFixedContainer = other.rootIsFixedContainer;
        }

        static size_t countWindows(const SNode* n) {
            if (!n)
                return 0;
            if (n->isWindow())
                return 1;
            size_t total = 0;
            for (const auto& c : n->children)
                total += countWindows(c.get());
            return total;
        }

        static SNode* findWindowRec(SNode* n, uint64_t winId) {
            if (!n)
                return nullptr;
            if (n->isWindow())
                return (n->windowId == winId) ? n : nullptr;
            for (const auto& c : n->children) {
                if (SNode* hit = findWindowRec(c.get(), winId))
                    return hit;
            }
            return nullptr;
        }

        static SNode* findNodeIdRec(SNode* n, uint64_t nodeId) {
            if (!n)
                return nullptr;
            if (n->nodeId == nodeId)
                return n;
            for (const auto& c : n->children) {
                if (SNode* hit = findNodeIdRec(c.get(), nodeId))
                    return hit;
            }
            return nullptr;
        }

        static size_t childIndex(const SNode* parent, const SNode* child) {
            if (!parent)
                return 0;
            for (size_t i = 0; i < parent->children.size(); ++i) {
                if (parent->children[i].get() == child)
                    return i;
            }
            return 0;
        }

        static std::pair<double, double> estimateNodeSize(const SNode* n, const STreeConfig& cfg) {
            if (!n)
                return {0.0, 0.0};
            if (n->lastRect.w > 1.0 && n->lastRect.h > 1.0)
                return {n->lastRect.w, n->lastRect.h};
            if (!n->parent)
                return {0.0, 0.0};
            const auto [pw, ph] = estimateNodeSize(n->parent, cfg);
            if (pw <= 1.0 || ph <= 1.0)
                return {0.0, 0.0};
            if (n->parent->isTabbed())
                return {pw, std::max(16.0, ph - std::max(4.0, cfg.tabBarHeight) - std::max(0.0, cfg.tabBarPadding))};
            double sum = 0.0;
            for (const auto& ch : n->parent->children)
                sum += std::max(cfg.minRatio, ch->sizeRatio);
            const double frac = (sum > 0.0) ? (std::max(cfg.minRatio, n->sizeRatio) / sum) : 1.0;
            if (n->parent->layout == eGroupLayout::SplitH)
                return {pw * frac, ph};
            return {pw, ph * frac};
        }

        static uint64_t findVisibleAtRec(const SNode* n, double px, double py, uint64_t ignoreWinId) {
            if (!n || n->lastHidden)
                return 0;
            if (n->isWindow())
                return (n->windowId != ignoreWinId && n->lastRect.contains(px, py)) ? n->windowId : 0;
            for (const auto& ch : n->children) {
                if (uint64_t hit = findVisibleAtRec(ch.get(), px, py, ignoreWinId); hit != 0)
                    return hit;
            }
            return 0;
        }

        static void markFocusPathToRoot(SNode* leaf) {
            for (SNode* cur = leaf; cur && cur->parent; cur = cur->parent)
                cur->parent->focusedChild = childIndex(cur->parent, cur);
        }

        static SNode* nearestTabbedGroup(SNode* start) {
            for (SNode* cur = start; cur != nullptr; cur = cur->parent) {
                if (cur->isTabbed())
                    return cur;
            }
            return nullptr;
        }

        // Climbs above locked Tabbed groups to find the group that should accept a new sibling.
        static SNode* findInsertionParent(SNode* anchor) {
            if (!anchor)
                return nullptr;
            SNode* g = anchor->isGroup() ? anchor : anchor->parent;
            while (g) {
                if (g->isTabbed() && g->locked) {
                    g = g->parent;
                    continue;
                }
                return g;
            }
            return nullptr;
        }

        static SNode* descendFromEdge(SNode* n, const std::string& dir) {
            while (n && n->isGroup() && !n->children.empty()) {
                if (n->isTabbed()) {
                    n = n->activeChild();
                } else if ((n->layout == eGroupLayout::SplitH && dir == "r") || (n->layout == eGroupLayout::SplitV && dir == "d")) {
                    n->focusedChild = 0;
                    n               = n->children.front().get();
                } else if ((n->layout == eGroupLayout::SplitH && dir == "l") || (n->layout == eGroupLayout::SplitV && dir == "u")) {
                    n->focusedChild = n->children.size() - 1;
                    n               = n->children.back().get();
                } else {
                    n = n->activeChild();
                }
            }
            return n;
        }

        static bool isAncestorOrSelf(const SNode* anc, const SNode* descendant) {
            for (const SNode* cur = descendant; cur != nullptr; cur = cur->parent) {
                if (cur == anc)
                    return true;
            }
            return false;
        }

        const SNode* resolveExpandedCoverGroup() const {
            if (expandLevel <= 0 || expandAnchorWindowId == 0)
                return nullptr;
            const SNode* cur = findWindowNode(expandAnchorWindowId);
            if (!cur)
                return nullptr;
            const SNode* cover = nullptr;
            int          steps = 0;
            while (cur->parent && steps < expandLevel) {
                cur   = cur->parent;
                cover = cur;
                ++steps;
            }
            return cover;
        }

        SNode* wrapNode(SNode* target, eGroupLayout layout, eEphemeral eph) {
            if (!target)
                return nullptr;
            auto group      = makeGroupNode(layout, target->parent, eph);
            group->sizeRatio = target->sizeRatio;
            SNode* groupPtr = group.get();

            if (target == root.get()) {
                auto moved        = std::move(root);
                moved->parent     = groupPtr;
                moved->sizeRatio  = 1.0;
                group->children.push_back(std::move(moved));
                group->focusedChild = 0;
                root                = std::move(group);
                return groupPtr;
            }

            SNode*       parent = target->parent;
            const size_t idx    = childIndex(parent, target);
            auto         moved  = std::move(parent->children[idx]);
            moved->parent       = groupPtr;
            moved->sizeRatio    = 1.0;
            group->children.push_back(std::move(moved));
            group->focusedChild  = 0;
            parent->children[idx] = std::move(group);
            return groupPtr;
        }

        void unwrapSingleChildGroup(SNode* g) {
            if (!g || !g->isGroup() || g->children.size() != 1)
                return;
            if (raisedNodeId == g->nodeId)
                raisedNodeId = 0;
            auto child       = std::move(g->children[0]);
            child->sizeRatio = g->sizeRatio;
            if (g == root.get()) {
                child->parent = nullptr;
                root          = std::move(child);
                return;
            }
            SNode*       parent = g->parent;
            const size_t idx    = childIndex(parent, g);
            child->parent       = parent;
            parent->children[idx] = std::move(child);
        }

        void collapseFrom(SNode* start, const STreeConfig& cfg) {
            SNode* cur = start;
            while (cur) {
                SNode*     nextParent  = cur->parent;
                const bool isFixedRoot = (rootIsFixedContainer && cur == root.get());

                if (cur->children.empty()) {
                    if (cur == root.get()) {
                        root.reset();
                        return;
                    }
                    const size_t idx = childIndex(nextParent, cur);
                    if (raisedNodeId == cur->nodeId)
                        raisedNodeId = 0;
                    nextParent->children.erase(nextParent->children.begin() + static_cast<std::ptrdiff_t>(idx));
                    if (!nextParent->children.empty()) {
                        if (idx < nextParent->focusedChild)
                            --nextParent->focusedChild;
                        else if (nextParent->focusedChild >= nextParent->children.size())
                            nextParent->focusedChild = nextParent->children.size() - 1;
                    } else {
                        nextParent->focusedChild = 0;
                    }
                    cur = nextParent;
                    continue;
                }

                if (cur->children.size() == 1 && !isFixedRoot) {
                    const bool soleChildIsGroup = cur->children[0]->isGroup();
                    bool       shouldCollapse   = false;
                    if (cur->isTabbed() && cur->locked) {
                        shouldCollapse = false;
                    } else if (cur->ephemeral == eEphemeral::Active) {
                        shouldCollapse = true;
                    } else if (soleChildIsGroup) {
                        if (cfg.collapsePolicy == eCollapsePolicy::RemoveAll)
                            shouldCollapse = true;
                        else if (cfg.collapsePolicy == eCollapsePolicy::KeepIfParentTabbed)
                            shouldCollapse = !(cur->parent && cur->parent->isTabbed());
                    } else if (!cur->isTabbed() && cur == root.get() && !rootIsFixedContainer) {
                        // In a scrolling slot, collapse a single-window split back to a bare window unless explicitly staged.
                        if (cur->ephemeral != eEphemeral::Staged)
                            shouldCollapse = true;
                    }

                    if (shouldCollapse) {
                        unwrapSingleChildGroup(cur);
                        cur = nextParent;
                        continue;
                    }
                }
                cur = nextParent;
            }
        }

        static void equalizeRec(SNode* n) {
            if (!n || !n->isGroup())
                return;
            for (auto& ch : n->children) {
                ch->sizeRatio = 1.0;
                equalizeRec(ch.get());
            }
        }

        void layoutRec(SNode* n, const SRect& box, bool gapL, bool gapR, bool gapT, bool gapB, double innerGap, bool hidden, bool onFocusedPath, bool expandingToLeaf,
                       const SNode* expandedCoverGroup, const SNode* expandLeaf, const STreeConfig& cfg, std::unordered_map<uint64_t, SPlacement>& outPlacements,
                       std::vector<STabBarLayout>& outTabBars) const {
            if (!n)
                return;
            n->lastRect   = box;
            n->lastHidden = hidden;

            if (n->isWindow()) {
                outPlacements[n->windowId] = SPlacement{
                    .rect      = box,
                    .gapLeft   = gapL,
                    .gapRight  = gapR,
                    .gapTop    = gapT,
                    .gapBottom = gapB,
                    .hidden    = hidden,
                };
                return;
            }

            if (n->children.empty())
                return;

            const size_t focIdx = std::min(n->focusedChild, n->children.size() - 1);

            // If this group is at or inside the `expand` cover target, give the expanded leaf's branch the full box and hide siblings.
            const bool nowExpanding = expandingToLeaf || (expandedCoverGroup && n == expandedCoverGroup);
            if (nowExpanding && expandLeaf && isAncestorOrSelf(n, expandLeaf)) {
                for (size_t i = 0; i < n->children.size(); ++i) {
                    SNode* ch = n->children[i].get();
                    if (isAncestorOrSelf(ch, expandLeaf)) {
                        layoutRec(ch, box, gapL, gapR, gapT, gapB, innerGap, hidden, onFocusedPath, true, nullptr, expandLeaf, cfg, outPlacements, outTabBars);
                    } else {
                        layoutRec(ch, box, gapL, gapR, gapT, gapB, innerGap, true, false, false, nullptr, expandLeaf, cfg, outPlacements, outTabBars);
                    }
                }
                return;
            }

            if (n->isTabbed()) {
                const double barH   = std::max(4.0, cfg.tabBarHeight);
                const double padV   = std::max(0.0, cfg.tabBarPadding);
                const double padH   = (cfg.tabBarPaddingHoriz >= 0.0) ? cfg.tabBarPaddingHoriz : padV;
                const double gIn    = std::max(0.0, innerGap);
                const double barInL = gapL ? gIn : 0.0;
                const double barInR = gapR ? gIn : 0.0;
                const double barInT = gapT ? gIn : 0.0;
                const double barX   = box.x + barInL;
                const double barY   = box.y + barInT;
                const double barW   = std::max(8.0, box.w - barInL - barInR);
                const double offY   = std::min(barInT + barH + padV, std::max(0.0, box.h - 24.0));

                if (!hidden) {
                    STabBarLayout bar;
                    bar.groupNodeId      = n->nodeId;
                    bar.barRect          = {barX, barY, barW, barH};
                    bar.locked           = n->locked;
                    bar.containerFocused = onFocusedPath;

                    const size_t cnt      = n->children.size();
                    const double outerPad = cfg.tabBarPaddingOuter ? padH : 0.0;
                    const double segGap   = (cnt > 1) ? padH * static_cast<double>(cnt - 1) : 0.0;
                    const double usableW  = std::max(4.0, barW - 2.0 * outerPad - segGap);
                    const double segW     = usableW / static_cast<double>(cnt);
                    double       curX     = barX + outerPad;

                    bar.segments.reserve(cnt);
                    for (size_t i = 0; i < cnt; ++i) {
                        const SNode* ch = n->children[i].get();
                        STabSegment  seg;
                        seg.windowId    = representativeWindow(ch);
                        seg.rect        = {curX, barY, segW, barH};
                        seg.active      = (i == focIdx);
                        seg.isGroup     = ch->isGroup();
                        seg.childLayout = ch->layout;
                        collectSubtreeWindows(ch, seg.subtreeWindowIds);
                        bar.segments.push_back(std::move(seg));
                        curX += segW + padH;
                    }
                    outTabBars.push_back(std::move(bar));
                }

                // Content starts right after bar + padV (without double-applying top visual gap since padV already provides the exact gap!).
                const SRect contentBox = {box.x, box.y + offY, box.w, std::max(16.0, box.h - offY)};
                for (size_t i = 0; i < n->children.size(); ++i) {
                    const bool chActive = (i == focIdx);
                    const bool chHidden = hidden || !chActive;
                    layoutRec(n->children[i].get(), contentBox, gapL, gapR, false, gapB, innerGap, chHidden, onFocusedPath && chActive, false, expandedCoverGroup, expandLeaf, cfg,
                              outPlacements, outTabBars);
                }
                return;
            }

            // SplitH or SplitV
            const bool   isH   = (n->layout == eGroupLayout::SplitH);
            const size_t cnt   = n->children.size();
            const bool   inset = (cnt == 1) && !(rootIsFixedContainer && n == root.get()) && cfg.groupInset > 0.0;
            const double insPx = inset ? std::min(cfg.groupInset, (isH ? box.w : box.h) * 0.25) : 0.0;

            double sumRatio = 0.0;
            for (const auto& ch : n->children)
                sumRatio += std::max(cfg.minRatio, ch->sizeRatio);
            if (sumRatio <= 0.0)
                sumRatio = static_cast<double>(cnt);

            double cursor = 0.0;
            for (size_t i = 0; i < cnt; ++i) {
                const bool   first  = (i == 0);
                const bool   last   = (i + 1 == cnt);
                const double frac   = std::max(cfg.minRatio, n->children[i]->sizeRatio) / sumRatio;
                const bool   chFoc  = onFocusedPath && (i == focIdx);
                SRect        chRect = box;
                bool         cL = gapL, cR = gapR, cT = gapT, cB = gapB;

                if (isH) {
                    const double span = box.w * frac;
                    chRect            = {box.x + cursor, box.y, std::max(16.0, span - insPx), box.h};
                    cL                = first ? gapL : true;
                    cR                = last ? gapR : true;
                    cursor += span;
                } else {
                    const double span = box.h * frac;
                    chRect            = {box.x, box.y + cursor, box.w, std::max(16.0, span - insPx)};
                    cT                = first ? gapT : true;
                    cB                = last ? gapB : true;
                    cursor += span;
                }

                layoutRec(n->children[i].get(), chRect, cL, cR, cT, cB, innerGap, hidden, chFoc, false, expandedCoverGroup, expandLeaf, cfg, outPlacements, outTabBars);
            }
        }

        static void dumpRec(const SNode* n, int indent, std::ostringstream& oss) {
            if (!n)
                return;
            for (int i = 0; i < indent; ++i)
                oss << "  ";
            if (n->isWindow()) {
                oss << "Win(id=" << n->windowId << ", r=" << n->sizeRatio << (n->lastHidden ? ", hidden" : "") << ")\n";
                return;
            }
            const char* ln = (n->layout == eGroupLayout::Tabbed) ? "Tab" : (n->layout == eGroupLayout::SplitV ? "SplitV" : "SplitH");
            oss << ln << "(node=" << n->nodeId << ", r=" << n->sizeRatio << (n->locked ? ", locked" : "")
                << (n->ephemeral == eEphemeral::Active ? ", eph" : (n->ephemeral == eEphemeral::Staged ? ", staged" : "")) << ", foc=" << n->focusedChild << ")\n";
            for (const auto& c : n->children)
                dumpRec(c.get(), indent + 1, oss);
        }
    };

} // namespace Papyrus
