#include "PapyrusTree.hpp"

#include <algorithm>
#include <cmath>
#include <sstream>

namespace __attribute__((visibility("hidden"))) Papyrus {

    namespace {
        void dumpRec(const SNode* n, int indent, std::ostringstream& oss) {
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
    } // namespace

    SNode* SNode::activeChild() const {
        if (!isGroup() || children.empty())
            return nullptr;
        return children[std::min(focusedChild, children.size() - 1)].get();
    }

    std::unique_ptr<SNode> SNode::clone(SNode* newParent) const {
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

    uint64_t allocTreeNodeId() {
        static uint64_t counter = 1;
        return counter++;
    }

    CPapyrusTree::CPapyrusTree(const CPapyrusTree& other) {
        copyFrom(other);
    }

    CPapyrusTree& CPapyrusTree::operator=(const CPapyrusTree& other) {
        if (this != &other)
            copyFrom(other);
        return *this;
    }

    void CPapyrusTree::copyFrom(const CPapyrusTree& other) {
        root                 = other.root ? other.root->clone(nullptr) : nullptr;
        focusedWindowId      = other.focusedWindowId;
        raisedNodeId         = other.raisedNodeId;
        expandAnchorWindowId = other.expandAnchorWindowId;
        expandLevel          = other.expandLevel;
        rootIsFixedContainer = other.rootIsFixedContainer;
    }

    CPapyrusTree CPapyrusTree::fromSingleWindow(uint64_t winId) {
        CPapyrusTree t;
        t.root            = makeWindowNode(winId, nullptr);
        t.focusedWindowId = winId;
        return t;
    }

    std::unique_ptr<SNode> CPapyrusTree::makeWindowNode(uint64_t winId, SNode* parent) {
        auto n      = std::make_unique<SNode>();
        n->nodeId   = allocTreeNodeId();
        n->kind     = eNodeKind::Window;
        n->windowId = winId;
        n->parent   = parent;
        return n;
    }

    std::unique_ptr<SNode> CPapyrusTree::makeGroupNode(eGroupLayout layout, SNode* parent, eEphemeral eph) {
        auto n              = std::make_unique<SNode>();
        n->nodeId           = allocTreeNodeId();
        n->kind             = eNodeKind::Group;
        n->layout           = layout;
        n->prevNonTabLayout = (layout == eGroupLayout::SplitV) ? eGroupLayout::SplitV : eGroupLayout::SplitH;
        n->ephemeral        = eph;
        n->parent           = parent;
        return n;
    }

    size_t CPapyrusTree::windowCount() const {
        return countWindows(root.get());
    }

    void CPapyrusTree::collectAllWindows(std::vector<uint64_t>& out) const {
        collectSubtreeWindows(root.get(), out);
    }

    void CPapyrusTree::collectSubtreeWindows(const SNode* n, std::vector<uint64_t>& out) {
        if (!n)
            return;
        if (n->isWindow()) {
            out.push_back(n->windowId);
            return;
        }
        for (const auto& ch : n->children)
            collectSubtreeWindows(ch.get(), out);
    }

    SNode* CPapyrusTree::findWindowNode(uint64_t winId) const {
        return findWindowRec(root.get(), winId);
    }

    SNode* CPapyrusTree::findNodeById(uint64_t nodeId) const {
        if (nodeId == 0)
            return nullptr;
        return findNodeIdRec(root.get(), nodeId);
    }

    bool CPapyrusTree::containsWindow(uint64_t winId) const {
        return findWindowNode(winId) != nullptr;
    }

    uint64_t CPapyrusTree::representativeWindow(const SNode* n) const {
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

    SNode* CPapyrusTree::focusedLeaf() const {
        if (!root)
            return nullptr;
        if (focusedWindowId != 0) {
            if (SNode* f = findWindowNode(focusedWindowId))
                return f;
        }
        const uint64_t rep = representativeWindow(root.get());
        return rep != 0 ? findWindowNode(rep) : nullptr;
    }

    SNode* CPapyrusTree::activeNode() const {
        if (raisedNodeId != 0) {
            if (SNode* r = findNodeById(raisedNodeId))
                return r;
        }
        return focusedLeaf();
    }

    std::optional<SRect> CPapyrusTree::raisedNodeRect() const {
        if (raisedNodeId == 0)
            return std::nullopt;
        if (SNode* r = findNodeById(raisedNodeId)) {
            if (r->lastRect.w > 1.0 && r->lastRect.h > 1.0)
                return r->lastRect;
        }
        return std::nullopt;
    }

    bool CPapyrusTree::focusWindow(uint64_t winId) {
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

    bool CPapyrusTree::wantsNewWindowInSubtree(bool fixedRoot) const {
        if (!root)
            return fixedRoot;
        if (fixedRoot)
            return true;
        if (root->isWindow())
            return false;
        SNode* target = findInsertionParent(activeNode());
        return target != nullptr;
    }

    bool CPapyrusTree::shouldAutotileBareScrollingRoot(const STreeConfig& cfg) const {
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

    bool CPapyrusTree::insertWindow(uint64_t winId, const STreeConfig& cfg, bool allowAutotile, bool focusOnOpen, eTreeInsertPos insertPos) {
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
            const bool bareAutoV = allowAutotile && shouldAutotileBareScrollingRoot(cfg);
            const auto rootLay   = bareAutoV ? eGroupLayout::SplitV : eGroupLayout::SplitH;
            const auto rootEph   = (bareAutoV && cfg.autotileEphemeral) ? eEphemeral::Active : eEphemeral::Off;
            auto       oldLeaf   = std::move(root);
            root                 = makeGroupNode(rootLay, nullptr, rootEph);
            root->lastRect       = oldLeaf->lastRect;
            oldLeaf->parent      = root.get();
            root->children.push_back(std::move(oldLeaf));
            root->focusedChild = 0;
        }

        SNode* anchor = activeNode();
        if (!anchor)
            anchor = root.get();

        // Climb out of locked tab groups so new windows open as siblings outside the locked tab container.
        SNode* insertionParent = findInsertionParent(anchor);
        if (!insertionParent) {
            auto oldRoot    = std::move(root);
            root            = makeGroupNode(eGroupLayout::SplitH, nullptr, eEphemeral::Off);
            root->lastRect  = oldRoot->lastRect;
            oldRoot->parent = root.get();
            root->children.push_back(std::move(oldRoot));
            root->focusedChild = 0;
            insertionParent    = root.get();
            anchor             = root->children[0].get();
        }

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
            case eTreeInsertPos::Before: insertIdx = directAnchor ? childIndex(insertionParent, directAnchor) : 0; break;
            case eTreeInsertPos::After:
            default: insertIdx = directAnchor ? std::min(childIndex(insertionParent, directAnchor) + 1, insertionParent->children.size()) : insertionParent->children.size(); break;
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

    bool CPapyrusTree::insertWindowIntoTabGroup(uint64_t groupNodeId, uint64_t winId, size_t insertIdx, bool focusInserted) {
        if (groupNodeId == 0 || winId == 0 || containsWindow(winId))
            return false;
        SNode* grp = findNodeById(groupNodeId);
        if (!grp || !grp->isTabbed() || grp->locked)
            return false;

        const size_t pos     = std::min(insertIdx, grp->children.size());
        auto         newLeaf = makeWindowNode(winId, grp);
        SNode*       leafPtr = newLeaf.get();
        grp->children.insert(grp->children.begin() + static_cast<std::ptrdiff_t>(pos), std::move(newLeaf));

        if (grp->ephemeral == eEphemeral::Staged && grp->children.size() > 1)
            grp->ephemeral = eEphemeral::Active;

        if (focusInserted) {
            focusedWindowId = winId;
            raisedNodeId    = 0;
            resetExpand();
            markFocusPathToRoot(leafPtr);
        } else if (pos <= grp->focusedChild) {
            grp->focusedChild += 1;
        }
        return true;
    }

    std::optional<uint64_t> CPapyrusTree::removeWindow(uint64_t winId, const STreeConfig& cfg) {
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

    std::unique_ptr<SNode> CPapyrusTree::extractNode(uint64_t nodeId, const STreeConfig& cfg) {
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

        SNode*       parent    = n->parent;
        const size_t idx       = childIndex(parent, n);
        auto         extracted = std::move(parent->children[idx]);
        extracted->parent      = nullptr;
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

    bool CPapyrusTree::insertSubtreeIntoNode(SNode* dst, std::unique_ptr<SNode> sub, bool atFront, bool focusInserted) {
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
            resetExpand();
            if (SNode* f = findWindowNode(rep))
                markFocusPathToRoot(f);
            return true;
        }

        if (root->isWindow()) {
            auto oldRoot    = std::move(root);
            root            = makeGroupNode(eGroupLayout::SplitH, nullptr, eEphemeral::Off);
            root->lastRect  = oldRoot->lastRect;
            oldRoot->parent = root.get();
            root->children.push_back(std::move(oldRoot));
            root->focusedChild = 0;
        }

        if (!dst || !dst->isGroup())
            dst = findInsertionParent(activeNode());
        if (!dst) {
            auto oldRoot    = std::move(root);
            root            = makeGroupNode(eGroupLayout::SplitH, nullptr, eEphemeral::Off);
            root->lastRect  = oldRoot->lastRect;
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
            resetExpand();
            SNode* leaf = findWindowNode(rep);
            markFocusPathToRoot(leaf ? leaf : rawSub);
        } else if (pos <= dst->focusedChild) {
            dst->focusedChild += 1;
        }
        return true;
    }

    bool CPapyrusTree::insertSubtree(std::unique_ptr<SNode> sub, bool atFront, bool focusInserted) {
        return insertSubtreeIntoNode(nullptr, std::move(sub), atFront, focusInserted);
    }

    std::optional<uint64_t> CPapyrusTree::getNextCandidate(uint64_t oldId) const {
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

    bool CPapyrusTree::makeGroup(const std::string& layoutStr, bool toggle, eEphemeralArg ephArg) {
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
                    return false;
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

        if (ephArg == eEphemeralArg::ForceEphemeral && target->parent && target->parent->children.size() == 1 && target->parent->layout == wanted &&
            !(rootIsFixedContainer && target->parent == root.get())) {
            target->parent->ephemeral = eEphemeral::Staged;
            return true;
        }

        // In fixed root mode, if root only has 1 bare window and is not tabbed, retype root directly
        // (and avoid double-wrapping when root already matches `wanted`!).
        if (rootIsFixedContainer && !root->isTabbed() && target->parent == root.get() && root->children.size() == 1 && ephArg == eEphemeralArg::Default && target->isWindow()) {
            if (root->layout == wanted)
                return false;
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

    bool CPapyrusTree::changeGroup(const std::string& op) {
        SNode* node = activeNode();
        if (!node)
            return false;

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

    bool CPapyrusTree::setEphemeral(const std::string& arg, const STreeConfig& cfg) {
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

    bool CPapyrusTree::setTabLock(eTabLockOp op) {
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

    bool CPapyrusTree::isActiveTabLocked() const {
        SNode* g = nearestTabbedGroup(activeNode());
        return g && g->locked;
    }

    bool CPapyrusTree::changeFocus(const std::string& op) {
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

    std::optional<uint64_t> CPapyrusTree::focusTab(const std::string& dir, std::optional<int> oneBasedIndex, bool wrap, uint64_t explicitGroupNodeId) {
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

        g->focusedChild    = static_cast<size_t>(nxt);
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

    std::optional<uint64_t> CPapyrusTree::moveFocus(const std::string& dir, bool visibleOnly) {
        if (dir != "l" && dir != "r" && dir != "u" && dir != "d")
            return std::nullopt;
        SNode* start = activeNode();
        if (!start)
            return std::nullopt;

        const bool horiz = (dir == "l" || dir == "r");
        const bool pos   = (dir == "r" || dir == "d");
        const int  step  = pos ? 1 : -1;

        for (SNode* cur = start; cur && cur->parent; cur = cur->parent) {
            SNode*     p           = cur->parent;
            const bool matchesAxis = (horiz && (p->layout == eGroupLayout::SplitH || (!visibleOnly && p->layout == eGroupLayout::Tabbed))) ||
                (!horiz && p->layout == eGroupLayout::SplitV);
            if (!matchesAxis)
                continue;

            const int idx = static_cast<int>(childIndex(p, cur));
            const int nxt = idx + step;
            if (nxt < 0 || nxt >= static_cast<int>(p->children.size()))
                continue;

            p->focusedChild    = static_cast<size_t>(nxt);
            SNode*         ent = descendFromEdge(p->children[static_cast<size_t>(nxt)].get(), dir);
            const uint64_t rep = representativeWindow(ent);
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

    uint64_t CPapyrusTree::focusFromEntryEdge(const std::string& dir) {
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

    eMoveNodeResult CPapyrusTree::moveNode(const std::string& dir, bool once, bool visibleOnly, const STreeConfig& cfg) {
        if (dir != "l" && dir != "r" && dir != "u" && dir != "d")
            return eMoveNodeResult::AtBoundary;
        SNode* moving = activeNode();
        if (!moving || !moving->parent)
            return eMoveNodeResult::AtBoundary;

        const bool horiz = (dir == "l" || dir == "r");
        const bool pos   = (dir == "r" || dir == "d");
        const int  step  = pos ? 1 : -1;

        SNode*     p                 = moving->parent;
        const bool parentMatchesAxis = (horiz && (p->layout == eGroupLayout::SplitH || (!visibleOnly && p->layout == eGroupLayout::Tabbed))) ||
            (!horiz && p->layout == eGroupLayout::SplitV);

        if (parentMatchesAxis) {
            const int idx = static_cast<int>(childIndex(p, moving));
            const int nxt = idx + step;
            if (nxt >= 0 && nxt < static_cast<int>(p->children.size())) {
                SNode* neighbor = p->children[static_cast<size_t>(nxt)].get();
                if (!once && neighbor->isGroup() && !(neighbor->isTabbed() && neighbor->locked)) {
                    auto extracted = std::move(p->children[static_cast<size_t>(idx)]);
                    p->children.erase(p->children.begin() + idx);
                    const size_t dstPos = pos ? 0 : neighbor->children.size();
                    extracted->parent   = neighbor;
                    SNode* rawMoved     = extracted.get();
                    neighbor->children.insert(neighbor->children.begin() + static_cast<std::ptrdiff_t>(dstPos), std::move(extracted));
                    if (neighbor->ephemeral == eEphemeral::Staged && neighbor->children.size() > 1)
                        neighbor->ephemeral = eEphemeral::Active;
                    neighbor->focusedChild = dstPos;
                    collapseFrom(p, cfg);
                    resetExpand();
                    SNode* leaf = focusedLeaf();
                    markFocusPathToRoot(leaf ? leaf : rawMoved);
                    return eMoveNodeResult::Moved;
                }
                std::swap(p->children[static_cast<size_t>(idx)], p->children[static_cast<size_t>(nxt)]);
                p->focusedChild = static_cast<size_t>(nxt);
                resetExpand();
                return eMoveNodeResult::Moved;
            }
        }

        // Climb out of current group toward the first matching unlocked ancestor axis.
        for (SNode* anc = p; anc && anc->parent; anc = anc->parent) {
            SNode* gp = anc->parent;
            if (gp->isTabbed() && gp->locked)
                continue;
            const bool gpMatches = (horiz && (gp->layout == eGroupLayout::SplitH || (!visibleOnly && gp->layout == eGroupLayout::Tabbed))) ||
                (!horiz && gp->layout == eGroupLayout::SplitV);
            if (!gpMatches)
                continue;

            const size_t ancIdx    = childIndex(gp, anc);
            const size_t srcIdx    = childIndex(p, moving);
            auto         extracted = std::move(p->children[srcIdx]);
            p->children.erase(p->children.begin() + static_cast<std::ptrdiff_t>(srcIdx));
            if (!p->children.empty() && p->focusedChild >= p->children.size())
                p->focusedChild = p->children.size() - 1;

            const size_t   insertIdx = pos ? (ancIdx + 1) : ancIdx;
            const uint64_t gpId      = gp->nodeId;
            extracted->parent        = gp;
            SNode* rawMoved          = extracted.get();
            gp->children.insert(gp->children.begin() + static_cast<std::ptrdiff_t>(insertIdx), std::move(extracted));
            gp->focusedChild = insertIdx;
            collapseFrom(p, cfg);
            if (SNode* liveGp = findNodeById(gpId); liveGp && liveGp->ephemeral == eEphemeral::Staged && liveGp->children.size() > 1)
                liveGp->ephemeral = eEphemeral::Active;
            resetExpand();
            SNode* leaf = focusedLeaf();
            markFocusPathToRoot(leaf ? leaf : rawMoved);
            return eMoveNodeResult::Moved;
        }

        if (rootIsFixedContainer && root && root->isGroup() && root->children.size() > 1) {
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
                resetExpand();
                SNode* leaf = focusedLeaf();
                markFocusPathToRoot(leaf ? leaf : rawMoved);
                return eMoveNodeResult::Moved;
            }
        }

        return eMoveNodeResult::AtBoundary;
    }

    bool CPapyrusTree::resizeNode(bool horizontal, double deltaFrac, const STreeConfig& cfg, std::optional<uint64_t> targetWindowId, bool fromLeadingEdge) {
        if (!std::isfinite(deltaFrac))
            return false;
        SNode* start = targetWindowId ? findWindowNode(*targetWindowId) : activeNode();
        if (!start)
            return false;

        const eGroupLayout needAxis  = horizontal ? eGroupLayout::SplitH : eGroupLayout::SplitV;
        SNode*             chosenP   = nullptr;
        size_t             chosenIdx = 0;
        size_t             chosenSib = 0;

        // Pass 1: prefer an enclosing split where a sibling exists on the dragged edge.
        for (SNode* cur = start; cur && cur->parent; cur = cur->parent) {
            SNode* p = cur->parent;
            if (p->layout != needAxis || p->children.size() < 2)
                continue;
            const size_t idx = childIndex(p, cur);
            if (fromLeadingEdge && idx > 0) {
                chosenP   = p;
                chosenIdx = idx;
                chosenSib = idx - 1;
                break;
            }
            if (!fromLeadingEdge && idx + 1 < p->children.size()) {
                chosenP   = p;
                chosenIdx = idx;
                chosenSib = idx + 1;
                break;
            }
            if (!chosenP) {
                chosenP   = p;
                chosenIdx = idx;
                chosenSib = (idx + 1 < p->children.size()) ? (idx + 1) : (idx - 1);
            }
        }

        if (!chosenP)
            return false;

        double sum = 0.0;
        for (const auto& c : chosenP->children)
            sum += std::max(cfg.minRatio, c->sizeRatio);
        const double deltaRatio = deltaFrac * sum;
        const double totalPair  = chosenP->children[chosenIdx]->sizeRatio + chosenP->children[chosenSib]->sizeRatio;
        const double minR       = std::min(std::max(cfg.minRatio, 0.05 * sum), totalPair * 0.45);
        const double nextCur    = std::clamp(chosenP->children[chosenIdx]->sizeRatio + deltaRatio, minR, std::max(minR, totalPair - minR));
        chosenP->children[chosenIdx]->sizeRatio = nextCur;
        chosenP->children[chosenSib]->sizeRatio = std::max(minR, totalPair - nextCur);
        return true;
    }

    bool CPapyrusTree::equalize(bool recursive) {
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

    bool CPapyrusTree::expand(const std::string& op) {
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

    uint64_t CPapyrusTree::findVisibleWindowAt(double px, double py, uint64_t ignoreWinId) const {
        return findVisibleAtRec(root.get(), px, py, ignoreWinId);
    }

    void CPapyrusTree::computePlacements(const SRect& box, bool outerGapL, bool outerGapR, bool outerGapT, bool outerGapB, const SGaps& innerGaps, const STreeConfig& cfg,
                                         bool treeOnFocusedPath, std::unordered_map<uint64_t, SPlacement>& outPlacements, std::vector<STabBarLayout>* outTabBars) const {
        if (!root || box.w <= 1.0 || box.h <= 1.0)
            return;

        const SNode*                     expandedCoverGroup = resolveExpandedCoverGroup();
        std::unordered_set<const SNode*> expandPath;
        if (expandedCoverGroup && expandLevel > 0 && expandAnchorWindowId != 0) {
            if (const SNode* leaf = findWindowNode(expandAnchorWindowId)) {
                for (const SNode* cur = leaf; cur != nullptr; cur = cur->parent) {
                    expandPath.insert(cur);
                    if (cur == expandedCoverGroup)
                        break;
                }
            }
        }
        layoutRec(root.get(), box, outerGapL, outerGapR, outerGapT, outerGapB, innerGaps, false, treeOnFocusedPath, false, expandedCoverGroup, expandPath, cfg, outPlacements,
                  outTabBars, 0);
    }

    void CPapyrusTree::computePlacements(const SRect& box, bool outerGapL, bool outerGapR, bool outerGapT, bool outerGapB, const SGaps& innerGaps, const STreeConfig& cfg,
                                         bool treeOnFocusedPath, std::unordered_map<uint64_t, SPlacement>& outPlacements, std::vector<STabBarLayout>& outTabBars) const {
        computePlacements(box, outerGapL, outerGapR, outerGapT, outerGapB, innerGaps, cfg, treeOnFocusedPath, outPlacements, &outTabBars);
    }

    void CPapyrusTree::computePlacements(const SRect& box, bool outerGapL, bool outerGapR, bool outerGapT, bool outerGapB, double innerGap, const STreeConfig& cfg,
                                         bool treeOnFocusedPath, std::unordered_map<uint64_t, SPlacement>& outPlacements, std::vector<STabBarLayout>& outTabBars) const {
        computePlacements(box, outerGapL, outerGapR, outerGapT, outerGapB, SGaps::uniform(innerGap), cfg, treeOnFocusedPath, outPlacements, &outTabBars);
    }

    std::string CPapyrusTree::debugDump(int indent) const {
        std::ostringstream oss;
        dumpRec(root.get(), indent, oss);
        return oss.str();
    }

    size_t CPapyrusTree::countWindows(const SNode* n) {
        if (!n)
            return 0;
        if (n->isWindow())
            return 1;
        size_t total = 0;
        for (const auto& c : n->children)
            total += countWindows(c.get());
        return total;
    }

    SNode* CPapyrusTree::findWindowRec(SNode* n, uint64_t winId) {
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

    SNode* CPapyrusTree::findNodeIdRec(SNode* n, uint64_t nodeId) {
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

    size_t CPapyrusTree::childIndex(const SNode* parent, const SNode* child) {
        if (!parent)
            return 0;
        for (size_t i = 0; i < parent->children.size(); ++i) {
            if (parent->children[i].get() == child)
                return i;
        }
        return 0;
    }

    std::pair<double, double> CPapyrusTree::estimateNodeSize(const SNode* n, const STreeConfig& cfg) {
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

    uint64_t CPapyrusTree::findVisibleAtRec(const SNode* n, double px, double py, uint64_t ignoreWinId) {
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

    void CPapyrusTree::markFocusPathToRoot(SNode* leaf) {
        for (SNode* cur = leaf; cur && cur->parent; cur = cur->parent)
            cur->parent->focusedChild = childIndex(cur->parent, cur);
    }

    SNode* CPapyrusTree::nearestTabbedGroup(SNode* start) {
        for (SNode* cur = start; cur != nullptr; cur = cur->parent) {
            if (cur->isTabbed())
                return cur;
        }
        return nullptr;
    }

    SNode* CPapyrusTree::findInsertionParent(SNode* anchor) {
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

    SNode* CPapyrusTree::descendFromEdge(SNode* n, const std::string& dir) {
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

    const SNode* CPapyrusTree::resolveExpandedCoverGroup() const {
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

    SNode* CPapyrusTree::wrapNode(SNode* target, eGroupLayout layout, eEphemeral eph) {
        if (!target)
            return nullptr;
        auto group       = makeGroupNode(layout, target->parent, eph);
        group->sizeRatio = target->sizeRatio;
        group->lastRect  = target->lastRect;
        SNode* groupPtr  = group.get();

        if (target == root.get()) {
            auto moved       = std::move(root);
            moved->parent    = groupPtr;
            moved->sizeRatio = 1.0;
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
        group->focusedChild   = 0;
        parent->children[idx] = std::move(group);
        return groupPtr;
    }

    void CPapyrusTree::unwrapSingleChildGroup(SNode* g) {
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
        SNode*       parent   = g->parent;
        const size_t idx      = childIndex(parent, g);
        child->parent         = parent;
        parent->children[idx] = std::move(child);
    }

    void CPapyrusTree::collapseFrom(SNode* start, const STreeConfig& cfg) {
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

    void CPapyrusTree::equalizeRec(SNode* n) {
        if (!n || !n->isGroup())
            return;
        for (auto& ch : n->children) {
            ch->sizeRatio = 1.0;
            equalizeRec(ch.get());
        }
    }

    void CPapyrusTree::layoutRec(SNode* n, const SRect& box, bool gapL, bool gapR, bool gapT, bool gapB, const SGaps& innerGaps, bool hidden, bool onFocusedPath,
                                 bool expandingToLeaf, const SNode* expandedCoverGroup, const std::unordered_set<const SNode*>& expandPath, const STreeConfig& cfg,
                                 std::unordered_map<uint64_t, SPlacement>& outPlacements, std::vector<STabBarLayout>* outTabBars, size_t tabDepth) const {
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

        const bool nowExpanding = expandingToLeaf || (expandedCoverGroup && n == expandedCoverGroup);
        if (nowExpanding && !expandPath.empty() && expandPath.contains(n)) {
            for (size_t i = 0; i < n->children.size(); ++i) {
                SNode* ch = n->children[i].get();
                if (expandPath.contains(ch)) {
                    layoutRec(ch, box, gapL, gapR, gapT, gapB, innerGaps, hidden, onFocusedPath, true, nullptr, expandPath, cfg, outPlacements, outTabBars, tabDepth);
                } else {
                    layoutRec(ch, box, gapL, gapR, gapT, gapB, innerGaps, true, false, false, nullptr, expandPath, cfg, outPlacements, outTabBars, tabDepth);
                }
            }
            return;
        }

        if (n->isTabbed()) {
            const double barH       = std::max(4.0, cfg.tabBarHeight);
            const double padV       = std::max(0.0, cfg.tabBarPadding);
            const double padH       = (cfg.tabBarPaddingHoriz >= 0.0) ? cfg.tabBarPaddingHoriz : padV;
            const double barInL     = gapL ? std::max(0.0, innerGaps.left) : 0.0;
            const double barInR     = gapR ? std::max(0.0, innerGaps.right) : 0.0;
            const double barInT     = gapT ? std::max(0.0, innerGaps.top) : 0.0;
            const double fullBarW   = std::max(8.0, box.w - barInL - barInR);
            const double baseRatio  = std::clamp(cfg.tabBarWidthRatio, 0.1, 1.0);
            const double depthDecay = std::clamp(cfg.tabBarNestedWidthDecay, 0.5, 1.0);
            const double effRatio   = (tabDepth > 0) ? (baseRatio * std::pow(depthDecay, static_cast<double>(tabDepth))) : baseRatio;
            const double barW       = std::min(fullBarW, std::max(std::min(fullBarW, 24.0), fullBarW * effRatio));
            const double barX       = cfg.tabBarCenter ? (box.x + barInL + (fullBarW - barW) * 0.5) : (box.x + barInL);
            const double barY       = box.y + barInT;
            const double offY       = std::min(barInT + barH + padV, std::max(0.0, box.h - 24.0));

            if (!hidden && outTabBars != nullptr) {
                STabBarLayout bar;
                bar.groupNodeId      = n->nodeId;
                bar.barRect          = {barX, barY, barW, barH};
                bar.tabDepth         = tabDepth;
                bar.locked           = n->locked;
                bar.containerFocused = onFocusedPath;

                const size_t cnt         = n->children.size();
                const double outerPad    = cfg.tabBarPaddingOuter ? padH : 0.0;
                const double rawTotalPad = 2.0 * outerPad + ((cnt > 1) ? padH * static_cast<double>(cnt - 1) : 0.0);
                const double maxTotalPad = std::max(0.0, barW * 0.35);
                const double padScale    = (rawTotalPad > maxTotalPad && rawTotalPad > 0.0) ? (maxTotalPad / rawTotalPad) : 1.0;
                const double effOuterPad = outerPad * padScale;
                const double effGap      = padH * padScale;
                const double segGap      = (cnt > 1) ? effGap * static_cast<double>(cnt - 1) : 0.0;
                const double usableW     = std::max(0.0, barW - 2.0 * effOuterPad - segGap);
                const double segW        = usableW / static_cast<double>(cnt);
                double       curX        = barX + effOuterPad;

                bar.segments.reserve(cnt);
                for (size_t i = 0; i < cnt; ++i) {
                    const SNode* ch = n->children[i].get();
                    STabSegment  seg;
                    seg.windowId    = representativeWindow(ch);
                    seg.childIndex  = i;
                    seg.rect        = {curX, barY, segW, barH};
                    seg.active      = (i == focIdx);
                    seg.isGroup     = ch->isGroup();
                    seg.childLayout = ch->layout;
                    collectSubtreeWindows(ch, seg.subtreeWindowIds);
                    bar.segments.push_back(std::move(seg));
                    curX += segW + effGap;
                }
                outTabBars->push_back(std::move(bar));
            }

            const SRect contentBox = {box.x, box.y + offY, box.w, std::max(16.0, box.h - offY)};
            for (size_t i = 0; i < n->children.size(); ++i) {
                const bool chActive = (i == focIdx);
                const bool chHidden = hidden || !chActive;
                layoutRec(n->children[i].get(), contentBox, gapL, gapR, false, gapB, innerGaps, chHidden, onFocusedPath && chActive, false, expandedCoverGroup, expandPath, cfg,
                          outPlacements, outTabBars, tabDepth + 1);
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

            layoutRec(n->children[i].get(), chRect, cL, cR, cT, cB, innerGaps, hidden, chFoc, false, expandedCoverGroup, expandPath, cfg, outPlacements, outTabBars, tabDepth);
        }
    }

} // namespace Papyrus
