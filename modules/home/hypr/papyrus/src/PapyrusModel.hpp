#pragma once

#include "PapyrusTree.hpp"

#include <algorithm>
#include <cmath>
#include <cstdint>
#include <limits>
#include <optional>
#include <sstream>
#include <string>
#include <unordered_map>
#include <unordered_set>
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
        bool       centerHoriz           = true;
        bool       centerVert            = true;
        bool       centerHorizOverridden = false;
        bool       centerVertOverridden  = false;
    };

    struct SModelConfig {
        double              defaultWidth      = 0.43;
        double              defaultHeight     = 1.0;
        double              minWidth          = 0.1;
        double              maxWidth          = 1.0;
        double              minHeight         = 0.15;
        double              maxHeight         = 1.0;
        double              sizeStep          = 0.05;
        double              maxPinnedFrac     = 0.7;
        double              fallbackGaps      = 4.0;
        bool                centerHorizIfFits = true;
        bool                centerVertIfFits  = true;
        bool                maximizeIfSingle  = false;
        bool                alignResetAuto    = true;
        bool                cycleSizeWrap     = true;
        bool                wrapFocus         = false;
        size_t              focusRingLimit    = 32;
        std::vector<double> widths            = {0.333, 0.43, 0.5, 0.667, 0.8, 1.0};
        std::vector<double> heights           = {0.333, 0.5, 0.667, 0.8, 1.0};
        STreeConfig         tree;
    };

    struct SWindowSlot {
        uint64_t              id     = 0; // synced with tree.focusedWindowId
        double                height = 1.0;
        std::optional<double> savedToggleH;
        CPapyrusTree          tree;

        SWindowSlot() = default;
        SWindowSlot(uint64_t winId, double h = 1.0, std::optional<double> savedH = std::nullopt) :
            id(winId), height(h), savedToggleH(savedH), tree(CPapyrusTree::fromSingleWindow(winId)) {}

        static SWindowSlot fromNode(std::unique_ptr<SNode> node, double h = 1.0) {
            SWindowSlot s;
            s.height      = h;
            s.tree.root   = std::move(node);
            if (s.tree.root)
                s.tree.root->parent = nullptr;
            s.syncId();
            return s;
        }

        void syncId() {
            if (tree.focusedWindowId != 0 && tree.containsWindow(tree.focusedWindowId)) {
                id = tree.focusedWindowId;
            } else if (tree.root) {
                id                   = tree.representativeWindow(tree.root.get());
                tree.focusedWindowId = id;
            } else {
                id                   = 0;
                tree.focusedWindowId = 0;
            }
        }
    };

    struct SFitVState {
        std::string                          tag;
        std::unordered_map<uint64_t, double> heights;
        double                               offsetY = 0.0;
        eAlign                               alignY  = eAlign::Auto;
    };

    struct SStrip {
        std::vector<SWindowSlot>  windows;
        double                    width    = 0.43;
        size_t                    focusIdx = 0;
        double                    offsetY  = 0.0;
        eAlign                    alignY   = eAlign::Auto;
        ePin                      pin      = ePin::None;
        std::optional<double>     savedToggleW;
        std::optional<SFitVState> savedFitV;
    };

    struct SFitHState {
        std::string                          tag;
        std::unordered_map<uint64_t, double> widths;
        double                               offsetX = 0.0;
        eAlign                               alignX  = eAlign::Auto;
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
        std::optional<SFitHState>                       savedFitH;
        std::unordered_map<std::string, SSpaceSnapshot> spaces;
        std::vector<uint64_t>                           focusRing;
        size_t                                          focusRingCursor = 0;

        // Cached visual outputs updated on every computeDetailedPlacements() call.
        std::vector<STabBarLayout>                      lastTabBars;
        std::optional<SRect>                            lastRaisedNodeRect;

        explicit CPapyrusModel(const SModelConfig& c = {}, eWorkspaceMode wm = eWorkspaceMode::Scrolling) : cfg(c), workspaceMode(wm) {
            mode.centerHoriz              = cfg.centerHorizIfFits;
            mode.centerVert               = cfg.centerVertIfFits;
            rootTree.rootIsFixedContainer = true;
        }

        bool isTreeMode() const {
            return workspaceMode == eWorkspaceMode::Tree;
        }

        static double clampVal(double v, double lo, double hi) {
            return std::max(lo, std::min(hi, v));
        }

        static std::vector<double> rescaleValues(const std::vector<double>& vals, double minVal, double maxVal, bool equalMode) {
            const size_t n = vals.size();
            if (n == 0)
                return {};
            std::vector<double> out(n, 0.0);
            if (equalMode || (static_cast<double>(n) * minVal >= 1.0)) {
                const double each = clampVal(1.0 / static_cast<double>(n), minVal, maxVal);
                std::fill(out.begin(), out.end(), each);
                return out;
            }
            std::vector<bool>   frozen(n, false);
            double              frozenSum = 0.0;
            std::vector<double> raw(n, 0.0);
            for (size_t i = 0; i < n; ++i)
                raw[i] = std::max(vals[i], 0.0001);

            while (true) {
                const double budget  = std::max(0.0, 1.0 - frozenSum);
                double       freeSum = 0.0;
                for (size_t i = 0; i < n; ++i) {
                    if (!frozen[i])
                        freeSum += raw[i];
                }
                if (freeSum <= 0.0)
                    return out;
                bool changed = false;
                for (size_t i = 0; i < n; ++i) {
                    if (!frozen[i]) {
                        const double scaled = (raw[i] / freeSum) * budget;
                        if (scaled < minVal) {
                            frozen[i] = true;
                            frozenSum += minVal;
                            out[i]  = minVal;
                            changed = true;
                        } else if (scaled > maxVal) {
                            frozen[i] = true;
                            frozenSum += maxVal;
                            out[i]  = maxVal;
                            changed = true;
                        }
                    }
                }
                if (!changed) {
                    for (size_t i = 0; i < n; ++i) {
                        if (!frozen[i])
                            out[i] = clampVal((raw[i] / freeSum) * budget, minVal, maxVal);
                    }
                    return out;
                }
            }
        }

        bool empty() const {
            if (isTreeMode())
                return rootTree.empty();
            return strips.empty();
        }

        size_t windowCount() const {
            if (isTreeMode())
                return rootTree.windowCount();
            size_t c = 0;
            for (const auto& s : strips) {
                for (const auto& sl : s.windows)
                    c += sl.tree.windowCount();
            }
            return c;
        }

        std::vector<uint64_t> collectAllWindows() const {
            std::vector<uint64_t> out;
            if (isTreeMode()) {
                rootTree.collectAllWindows(out);
                return out;
            }
            for (const auto& st : strips) {
                for (const auto& sl : st.windows)
                    sl.tree.collectAllWindows(out);
            }
            return out;
        }

        CPapyrusTree* activeTree() {
            if (isTreeMode())
                return &rootTree;
            if (strips.empty())
                return nullptr;
            focusedStrip = std::min(focusedStrip, strips.size() - 1);
            auto& st     = strips[focusedStrip];
            if (st.windows.empty())
                return nullptr;
            st.focusIdx = std::min(st.focusIdx, st.windows.size() - 1);
            return &st.windows[st.focusIdx].tree;
        }

        const CPapyrusTree* activeTreeConst() const {
            if (isTreeMode())
                return &rootTree;
            if (strips.empty())
                return nullptr;
            const auto& st = strips[std::min(focusedStrip, strips.size() - 1)];
            if (st.windows.empty())
                return nullptr;
            return &st.windows[std::min(st.focusIdx, st.windows.size() - 1)].tree;
        }

        void syncActiveSlotId() {
            if (isTreeMode() || strips.empty())
                return;
            focusedStrip = std::min(focusedStrip, strips.size() - 1);
            auto& st     = strips[focusedStrip];
            if (!st.windows.empty()) {
                st.focusIdx = std::min(st.focusIdx, st.windows.size() - 1);
                st.windows[st.focusIdx].syncId();
            }
        }

        std::optional<std::pair<size_t, size_t>> findWindow(uint64_t id) const {
            if (isTreeMode()) {
                if (rootTree.containsWindow(id))
                    return std::make_pair(size_t{0}, size_t{0});
                return std::nullopt;
            }
            for (size_t si = 0; si < strips.size(); ++si) {
                for (size_t wi = 0; wi < strips[si].windows.size(); ++wi) {
                    if (strips[si].windows[wi].tree.containsWindow(id))
                        return std::make_pair(si, wi);
                }
            }
            return std::nullopt;
        }

        std::optional<uint64_t> focusedWindowId() const {
            if (isTreeMode()) {
                if (rootTree.empty())
                    return std::nullopt;
                if (rootTree.focusedWindowId != 0 && rootTree.containsWindow(rootTree.focusedWindowId))
                    return rootTree.focusedWindowId;
                const uint64_t rep = rootTree.representativeWindow(rootTree.root.get());
                return rep != 0 ? std::optional<uint64_t>(rep) : std::nullopt;
            }
            if (strips.empty() || focusedStrip >= strips.size())
                return std::nullopt;
            const auto& st = strips[focusedStrip];
            if (st.windows.empty())
                return std::nullopt;
            const size_t wi  = std::min(st.focusIdx, st.windows.size() - 1);
            const auto&  sl  = st.windows[wi];
            if (sl.tree.focusedWindowId != 0 && sl.tree.containsWindow(sl.tree.focusedWindowId))
                return sl.tree.focusedWindowId;
            return sl.id != 0 ? std::optional<uint64_t>(sl.id) : std::nullopt;
        }

        std::vector<uint64_t> collectActiveNodeWindows() const {
            std::vector<uint64_t> out;
            if (const CPapyrusTree* t = activeTreeConst()) {
                if (const SNode* n = t->activeNode())
                    CPapyrusTree::collectSubtreeWindows(n, out);
            }
            return out;
        }

        bool hasRaisedGroupFocus() const {
            const CPapyrusTree* t = activeTreeConst();
            return t != nullptr && t->raisedNodeId != 0 && t->findNodeById(t->raisedNodeId) != nullptr;
        }

        void pushFocusRing(uint64_t id) {
            if (id == 0)
                return;
            auto it = std::find(focusRing.begin(), focusRing.end(), id);
            if (it != focusRing.end())
                focusRing.erase(it);
            focusRing.push_back(id);
            while (focusRing.size() > cfg.focusRingLimit)
                focusRing.erase(focusRing.begin());
            focusRingCursor = focusRing.empty() ? 0 : focusRing.size() - 1;
        }

        void removeFromFocusRing(uint64_t id) {
            auto it = std::find(focusRing.begin(), focusRing.end(), id);
            if (it != focusRing.end())
                focusRing.erase(it);
            if (focusRing.empty())
                focusRingCursor = 0;
            else if (focusRingCursor >= focusRing.size())
                focusRingCursor = focusRing.size() - 1;
        }

        std::optional<uint64_t> focusRingStep(const std::string& op) {
            if (focusRing.empty())
                return std::nullopt;
            if (op == "first")
                focusRingCursor = 0;
            else if (op == "last")
                focusRingCursor = focusRing.size() - 1;
            else if (op == "prev")
                focusRingCursor = (focusRingCursor == 0) ? (focusRing.size() - 1) : (focusRingCursor - 1);
            else if (op == "next")
                focusRingCursor = (focusRingCursor + 1) % focusRing.size();
            else
                return std::nullopt;

            const uint64_t target = focusRing[focusRingCursor];
            if (isTreeMode()) {
                if (rootTree.focusWindow(target))
                    return target;
                return rootTree.containsWindow(target) ? std::optional<uint64_t>(target) : std::nullopt;
            }
            if (auto loc = findWindow(target)) {
                const bool changedRow = (loc->second != strips[loc->first].focusIdx);
                setFocusedStrip(loc->first);
                if (changedRow && cfg.alignResetAuto)
                    strips[loc->first].alignY = eAlign::Auto;
                strips[loc->first].focusIdx = loc->second;
                strips[loc->first].windows[loc->second].tree.focusWindow(target);
                strips[loc->first].windows[loc->second].syncId();
                return target;
            }
            return std::nullopt;
        }

        std::pair<size_t, size_t> unpinnedBounds() const {
            size_t first = 0;
            while (first < strips.size() && strips[first].pin == ePin::Beginning)
                ++first;
            size_t after = first;
            while (after < strips.size() && strips[after].pin == ePin::None)
                ++after;
            return {first, after};
        }

        void reorderPartitions() {
            if (strips.empty()) {
                focusedStrip = 0;
                return;
            }
            const auto          focusedId = focusedWindowId();
            std::vector<SStrip> pStart, unp, pEnd;
            for (auto& s : strips) {
                if (s.pin == ePin::Beginning)
                    pStart.push_back(std::move(s));
                else if (s.pin == ePin::End)
                    pEnd.push_back(std::move(s));
                else
                    unp.push_back(std::move(s));
            }
            strips.clear();
            for (auto& s : pStart)
                strips.push_back(std::move(s));
            for (auto& s : unp)
                strips.push_back(std::move(s));
            for (auto& s : pEnd)
                strips.push_back(std::move(s));

            if (focusedId) {
                if (auto loc = findWindow(*focusedId)) {
                    focusedStrip = loc->first;
                    return;
                }
            }
            focusedStrip = std::min(focusedStrip, strips.size() - 1);
        }

        void setFocusedStrip(size_t newIdx) {
            if (strips.empty()) {
                focusedStrip = 0;
                return;
            }
            newIdx = std::min(newIdx, strips.size() - 1);
            if (newIdx != focusedStrip && cfg.alignResetAuto)
                alignX = eAlign::Auto;
            focusedStrip = newIdx;
        }

        bool focusWindow(uint64_t id) {
            if (isTreeMode()) {
                const bool changed = rootTree.focusWindow(id);
                if (rootTree.containsWindow(id))
                    pushFocusRing(id);
                return changed;
            }
            auto loc = findWindow(id);
            if (!loc)
                return false;
            const bool changedStrip = (loc->first != focusedStrip);
            const bool changedRow   = (loc->second != strips[loc->first].focusIdx);
            if (changedStrip && cfg.alignResetAuto)
                alignX = eAlign::Auto;
            if (changedRow && cfg.alignResetAuto)
                strips[loc->first].alignY = eAlign::Auto;
            focusedStrip                = loc->first;
            strips[loc->first].focusIdx = loc->second;
            const bool changedTree      = strips[loc->first].windows[loc->second].tree.focusWindow(id);
            strips[loc->first].windows[loc->second].syncId();
            pushFocusRing(id);
            return changedStrip || changedRow || changedTree;
        }

        void applyAutoFitPolicy() {
            if (isTreeMode() || mode.fitPolicy == eFitPolicy::NoFit || strips.empty())
                return;
            const bool equal    = (mode.fitPolicy == eFitPolicy::FitSplit);
            auto [first, after] = unpinnedBounds();
            if (after > first) {
                std::vector<double> ws;
                for (size_t i = first; i < after; ++i)
                    ws.push_back(strips[i].width);
                const auto res = rescaleValues(ws, cfg.minWidth, cfg.maxWidth, equal);
                for (size_t i = first; i < after; ++i)
                    strips[i].width = res[i - first];
                offsetX = 0.0;
            }
            for (auto& st : strips) {
                if (st.windows.size() == 1) {
                    st.windows[0].height = 1.0;
                    st.offsetY           = 0.0;
                } else if (st.windows.size() > 1) {
                    std::vector<double> hs;
                    for (const auto& w : st.windows)
                        hs.push_back(w.height);
                    const auto res = rescaleValues(hs, cfg.minHeight, cfg.maxHeight, equal);
                    for (size_t j = 0; j < st.windows.size(); ++j)
                        st.windows[j].height = res[j];
                    st.offsetY = 0.0;
                }
            }
        }

        static eTreeInsertPos toTreeInsertPos(eInsertPos p) {
            switch (p) {
                case eInsertPos::Before: return eTreeInsertPos::Before;
                case eInsertPos::Beg: return eTreeInsertPos::Beg;
                case eInsertPos::End: return eTreeInsertPos::End;
                case eInsertPos::After:
                default: return eTreeInsertPos::After;
            }
        }

        void insertWindow(uint64_t id, std::optional<size_t> forcedStrip = std::nullopt, std::optional<size_t> forcedRow = std::nullopt) {
            if (id == 0 || findWindow(id).has_value())
                return;

            if (isTreeMode()) {
                const bool wasEmpty = rootTree.empty();
                rootTree.insertWindow(id, cfg.tree, cfg.tree.autotileEnable, mode.focusOnOpen, toTreeInsertPos(mode.insertPos));
                if (mode.focusOnOpen || wasEmpty)
                    pushFocusRing(id);
                return;
            }

            // Hybrid Tree-in-Strip: if the active scrolling slot owns an explicit unlocked group
            // (or bare scrolling root qualifies under `autotile:scrolling_root`), insert inside it!
            if (!forcedStrip.has_value() && !forcedRow.has_value() && !strips.empty()) {
                focusedStrip = std::min(focusedStrip, strips.size() - 1);
                auto& curSt  = strips[focusedStrip];
                if (!curSt.windows.empty()) {
                    curSt.focusIdx = std::min(curSt.focusIdx, curSt.windows.size() - 1);
                    auto&      curSlot     = curSt.windows[curSt.focusIdx];
                    const bool intoGroup   = curSlot.tree.wantsNewWindowInSubtree(false);
                    const bool autoBareCol = (!mode.insertVertical && curSlot.tree.shouldAutotileBareScrollingRoot(cfg.tree));
                    if (intoGroup || autoBareCol) {
                        curSlot.tree.insertWindow(id, cfg.tree, cfg.tree.autotileEnable, mode.focusOnOpen, toTreeInsertPos(mode.insertPos));
                        curSlot.syncId();
                        if (mode.focusOnOpen)
                            pushFocusRing(id);
                        return;
                    }
                }
            }

            const bool   wasEmpty         = strips.empty();
            const size_t prevFocusedStrip = focusedStrip;
            const size_t prevFocusedRow   = (!strips.empty() && focusedStrip < strips.size()) ? strips[focusedStrip].focusIdx : 0;

            if (strips.empty()) {
                SStrip st;
                st.width = clampVal(cfg.defaultWidth, cfg.minWidth, cfg.maxWidth);
                SWindowSlot slot(id, 1.0, std::nullopt);
                if (cfg.tree.tabFirstWindow)
                    slot.tree.makeGroup("tab", false, eEphemeralArg::Default);
                slot.syncId();
                st.windows.push_back(std::move(slot));
                st.focusIdx = 0;
                strips.push_back(std::move(st));
                focusedStrip = 0;
                savedFitH.reset();
            } else if (forcedStrip.has_value() && *forcedStrip < strips.size() && forcedRow.has_value()) {
                auto&  st  = strips[*forcedStrip];
                size_t pos = std::min(*forcedRow, st.windows.size());
                st.windows.insert(st.windows.begin() + static_cast<std::ptrdiff_t>(pos), SWindowSlot(id, clampVal(cfg.defaultHeight, cfg.minHeight, cfg.maxHeight), std::nullopt));
                st.savedFitV.reset();
                if (mode.focusOnOpen) {
                    focusedStrip = *forcedStrip;
                    st.focusIdx  = pos;
                } else if (pos <= st.focusIdx) {
                    st.focusIdx += 1;
                }
            } else if (mode.insertVertical && !forcedStrip.has_value()) {
                auto&  cur = strips[std::min(focusedStrip, strips.size() - 1)];
                size_t pos = cur.windows.size();
                switch (mode.insertPos) {
                    case eInsertPos::Before: pos = cur.focusIdx; break;
                    case eInsertPos::Beg: pos = 0; break;
                    case eInsertPos::End: pos = cur.windows.size(); break;
                    case eInsertPos::After:
                    default: pos = std::min(cur.focusIdx + 1, cur.windows.size()); break;
                }
                cur.windows.insert(cur.windows.begin() + static_cast<std::ptrdiff_t>(pos),
                                   SWindowSlot(id, clampVal(cfg.defaultHeight, cfg.minHeight, cfg.maxHeight), std::nullopt));
                cur.savedFitV.reset();
                if (mode.focusOnOpen) {
                    cur.focusIdx = pos;
                    if (cfg.alignResetAuto)
                        cur.alignY = eAlign::Auto;
                } else if (pos <= cur.focusIdx) {
                    cur.focusIdx += 1;
                }
            } else {
                SStrip st;
                st.width = clampVal(cfg.defaultWidth, cfg.minWidth, cfg.maxWidth);
                st.windows.push_back(SWindowSlot(id, 1.0, std::nullopt));
                st.focusIdx = 0;

                auto [firstUnp, afterUnp] = unpinnedBounds();
                size_t insertAt           = afterUnp;
                if (forcedStrip.has_value()) {
                    insertAt = std::clamp(*forcedStrip, firstUnp, afterUnp);
                } else {
                    const ePin curPin = strips[std::min(focusedStrip, strips.size() - 1)].pin;
                    switch (mode.insertPos) {
                        case eInsertPos::Beg: insertAt = firstUnp; break;
                        case eInsertPos::End: insertAt = afterUnp; break;
                        case eInsertPos::Before:
                            insertAt = (curPin == ePin::Beginning) ? firstUnp : ((curPin == ePin::End) ? afterUnp : std::clamp(focusedStrip, firstUnp, afterUnp));
                            break;
                        case eInsertPos::After:
                        default:
                            insertAt = (curPin == ePin::Beginning) ? firstUnp : ((curPin == ePin::End) ? afterUnp : std::clamp(focusedStrip + 1, firstUnp, afterUnp));
                            break;
                    }
                }
                strips.insert(strips.begin() + static_cast<std::ptrdiff_t>(insertAt), std::move(st));
                savedFitH.reset();
                if (mode.focusOnOpen) {
                    focusedStrip = insertAt;
                    if (cfg.alignResetAuto)
                        alignX = eAlign::Auto;
                } else {
                    focusedStrip = (insertAt <= prevFocusedStrip) ? (prevFocusedStrip + 1) : prevFocusedStrip;
                    if (focusedStrip < strips.size())
                        strips[focusedStrip].focusIdx = std::min(prevFocusedRow, strips[focusedStrip].windows.size() - 1);
                }
            }

            reorderPartitions();
            applyAutoFitPolicy();
            if (mode.focusOnOpen || wasEmpty)
                pushFocusRing(id);
        }

        std::optional<uint64_t> removeWindow(uint64_t id) {
            removeFromFocusRing(id);
            if (isTreeMode())
                return rootTree.removeWindow(id, cfg.tree);

            auto loc = findWindow(id);
            if (!loc)
                return focusedWindowId();

            const size_t si   = loc->first;
            const size_t wi   = loc->second;
            auto&        st   = strips[si];
            auto&        slot = st.windows[wi];
            slot.tree.removeWindow(id, cfg.tree);
            slot.syncId();

            if (!slot.tree.empty())
                return focusedWindowId();

            st.windows.erase(st.windows.begin() + static_cast<std::ptrdiff_t>(wi));
            st.savedFitV.reset();

            if (!st.windows.empty()) {
                if (wi < st.focusIdx)
                    --st.focusIdx;
                else if (st.focusIdx >= st.windows.size())
                    st.focusIdx = st.windows.size() - 1;
            } else {
                strips.erase(strips.begin() + static_cast<std::ptrdiff_t>(si));
                savedFitH.reset();
                if (strips.empty()) {
                    focusedStrip = 0;
                    offsetX      = 0.0;
                    return std::nullopt;
                }
                if (si < focusedStrip)
                    --focusedStrip;
                else if (focusedStrip >= strips.size())
                    focusedStrip = strips.size() - 1;
            }

            applyAutoFitPolicy();
            return focusedWindowId();
        }

        std::optional<uint64_t> getNextCandidate(uint64_t oldId) const {
            if (isTreeMode())
                return rootTree.getNextCandidate(oldId);

            auto loc = findWindow(oldId);
            if (!loc)
                return focusedWindowId();
            const size_t si = loc->first;
            const size_t wi = loc->second;
            const auto&  st = strips[si];
            if (auto inTree = st.windows[wi].tree.getNextCandidate(oldId); inTree.has_value())
                return inTree;
            if (st.windows.size() > 1) {
                const size_t nextWi = (wi + 1 < st.windows.size()) ? (wi + 1) : (wi - 1);
                return st.windows[nextWi].id;
            }
            if (strips.size() > 1) {
                const size_t nextSi = (si + 1 < strips.size()) ? (si + 1) : (si - 1);
                const auto&  nst    = strips[nextSi];
                if (!nst.windows.empty())
                    return nst.windows[std::min(nst.focusIdx, nst.windows.size() - 1)].id;
            }
            return std::nullopt;
        }

        // --- Unified hy3 Tree & Tab Operations (work identically in Scrolling & Tree modes) ---
        bool makeGroup(const std::string& layoutStr, bool toggle = false, eEphemeralArg ephArg = eEphemeralArg::Default) {
            CPapyrusTree* t = activeTree();
            if (!t)
                return false;
            const bool ok = t->makeGroup(layoutStr, toggle, ephArg);
            syncActiveSlotId();
            return ok;
        }

        bool changeGroup(const std::string& op) {
            CPapyrusTree* t = activeTree();
            if (!t)
                return false;
            const bool ok = t->changeGroup(op);
            syncActiveSlotId();
            return ok;
        }

        bool setEphemeral(const std::string& arg) {
            CPapyrusTree* t = activeTree();
            if (!t)
                return false;
            const bool ok = t->setEphemeral(arg, cfg.tree);
            syncActiveSlotId();
            return ok;
        }

        bool setTabLock(eTabLockOp op) {
            CPapyrusTree* t = activeTree();
            return t ? t->setTabLock(op) : false;
        }

        bool isActiveTabLocked() const {
            const CPapyrusTree* t = activeTreeConst();
            return t ? t->isActiveTabLocked() : false;
        }

        bool changeFocus(const std::string& op) {
            CPapyrusTree* t = activeTree();
            return t ? t->changeFocus(op) : false;
        }

        std::optional<uint64_t> focusTab(const std::string& dir, std::optional<int> oneBasedIndex, bool wrap, uint64_t explicitGroupNodeId = 0) {
            if (isTreeMode()) {
                auto id = rootTree.focusTab(dir, oneBasedIndex, wrap, explicitGroupNodeId);
                if (id)
                    pushFocusRing(*id);
                return id;
            }

            if (explicitGroupNodeId != 0) {
                for (size_t si = 0; si < strips.size(); ++si) {
                    for (size_t wi = 0; wi < strips[si].windows.size(); ++wi) {
                        auto& slot = strips[si].windows[wi];
                        if (slot.tree.findNodeById(explicitGroupNodeId) != nullptr) {
                            auto id = slot.tree.focusTab(dir, oneBasedIndex, wrap, explicitGroupNodeId);
                            if (id) {
                                const bool changedRow = (wi != strips[si].focusIdx);
                                setFocusedStrip(si);
                                if (changedRow && cfg.alignResetAuto)
                                    strips[si].alignY = eAlign::Auto;
                                strips[si].focusIdx = wi;
                                slot.syncId();
                                pushFocusRing(*id);
                                return id;
                            }
                            return std::nullopt;
                        }
                    }
                }
                return std::nullopt;
            }

            CPapyrusTree* t = activeTree();
            if (!t)
                return std::nullopt;
            auto id = t->focusTab(dir, oneBasedIndex, wrap, 0);
            if (id) {
                syncActiveSlotId();
                pushFocusRing(*id);
            }
            return id;
        }

        bool equalize(bool recursive) {
            if (isTreeMode())
                return rootTree.equalize(recursive);
            if (strips.empty())
                return false;
            if (!recursive) {
                if (CPapyrusTree* t = activeTree()) {
                    if (t->equalize(false))
                        return true;
                }
                // If active slot is a single bare window inside a multi-row column, equalize column row heights.
                auto& st = strips[std::min(focusedStrip, strips.size() - 1)];
                if (st.windows.size() > 1) {
                    const double h = clampVal(1.0 / static_cast<double>(st.windows.size()), cfg.minHeight, cfg.maxHeight);
                    for (auto& sl : st.windows)
                        sl.height = h;
                    st.offsetY = 0.0;
                    return true;
                }
                return false;
            }
            // Workspace-wide equalize in Scrolling mode: equalize every slot's tree + equalize all columns & rows.
            for (auto& st : strips) {
                for (auto& sl : st.windows)
                    sl.tree.equalize(true);
                if (st.windows.size() > 1) {
                    const double h = clampVal(1.0 / static_cast<double>(st.windows.size()), cfg.minHeight, cfg.maxHeight);
                    for (auto& sl : st.windows)
                        sl.height = h;
                    st.offsetY = 0.0;
                }
            }
            auto [first, after] = unpinnedBounds();
            if (after > first) {
                const double w = clampVal(1.0 / static_cast<double>(after - first), cfg.minWidth, cfg.maxWidth);
                for (size_t i = first; i < after; ++i)
                    strips[i].width = w;
                offsetX = 0.0;
            }
            savedFitH.reset();
            return true;
        }

        bool expand(const std::string& op) {
            CPapyrusTree* t = activeTree();
            return t ? t->expand(op) : false;
        }

        std::string debugNodes() const {
            if (isTreeMode())
                return "Mode: papyrus-tree\n" + rootTree.debugDump(1);
            std::ostringstream oss;
            oss << "Mode: papyrus (scrolling, strips=" << strips.size() << ", focused=" << focusedStrip << ")\n";
            for (size_t si = 0; si < strips.size(); ++si) {
                oss << "  Strip[" << si << "] w=" << strips[si].width << " foc=" << strips[si].focusIdx << "\n";
                for (size_t wi = 0; wi < strips[si].windows.size(); ++wi) {
                    oss << "    Slot[" << wi << "] h=" << strips[si].windows[wi].height << "\n";
                    oss << strips[si].windows[wi].tree.debugDump(3);
                }
            }
            return oss.str();
        }

        SPartitionResult partitionStrips(double areaPrimary) const {
            SPartitionResult r;
            double           startFrac = 0.0;
            double           endFrac   = 0.0;
            for (size_t i = 0; i < strips.size(); ++i) {
                if (strips[i].pin == ePin::Beginning) {
                    r.pinnedStart.push_back({i, strips[i].width});
                    startFrac += strips[i].width;
                } else if (strips[i].pin == ePin::End) {
                    r.pinnedEnd.push_back({i, strips[i].width});
                    endFrac += strips[i].width;
                } else {
                    r.unpinned.push_back({i, strips[i].width});
                }
            }

            const double totalPinned = startFrac + endFrac;
            if (!r.unpinned.empty() && totalPinned > cfg.maxPinnedFrac && totalPinned > 0.0) {
                const double s = cfg.maxPinnedFrac / totalPinned;
                startFrac *= s;
                endFrac *= s;
                for (auto& item : r.pinnedStart)
                    item.size *= s;
                for (auto& item : r.pinnedEnd)
                    item.size *= s;
            } else if (r.unpinned.empty() && totalPinned > 1.0) {
                const double s = 1.0 / totalPinned;
                startFrac *= s;
                endFrac *= s;
                for (auto& item : r.pinnedStart)
                    item.size *= s;
                for (auto& item : r.pinnedEnd)
                    item.size *= s;
            }

            r.startPx    = startFrac * areaPrimary;
            r.endPx      = endFrac * areaPrimary;
            r.scrollSpan = std::max(1.0, areaPrimary - r.startPx - r.endPx);
            return r;
        }

        struct SSpanPos {
            double pos  = 0.0;
            double span = 0.0;
            size_t idx  = 0;
        };

        std::pair<double, std::vector<SSpanPos>> unpinnedMetrics(const SPartitionResult& part) const {
            double                tape = 0.0;
            std::vector<SSpanPos> out;
            out.reserve(part.unpinned.size());
            const bool maxSingle = cfg.maximizeIfSingle && strips.size() == 1 && part.unpinned.size() == 1;
            for (const auto& item : part.unpinned) {
                const double span = (maxSingle ? 1.0 : strips[item.idx].width) * part.scrollSpan;
                out.push_back({tape, span, item.idx});
                tape += span;
            }
            return {tape, out};
        }

        static std::pair<double, std::vector<SSpanPos>> stripSecondaryMetrics(const SStrip& st, double areaSecondary) {
            double                tape = 0.0;
            std::vector<SSpanPos> out;
            out.reserve(st.windows.size());
            for (size_t i = 0; i < st.windows.size(); ++i) {
                const double span = st.windows[i].height * areaSecondary;
                out.push_back({tape, span, i});
                tape += span;
            }
            return {tape, out};
        }

        static double solveCamera1D(double curOff, double tapeSpan, double viewSpan, double itemPos, double itemSpan, eAlign align, bool centerIfFits, bool holdCamera,
                                    double gaps) {
            const double maxOff = std::max(0.0, tapeSpan - viewSpan);
            if (holdCamera) {
                if (tapeSpan <= viewSpan)
                    return clampVal(curOff, -(viewSpan - tapeSpan), 0.0);
                return clampVal(curOff, 0.0, maxOff);
            }
            if (tapeSpan <= viewSpan) {
                const double slack = viewSpan - tapeSpan;
                switch (align) {
                    case eAlign::Beginning: return 0.0;
                    case eAlign::End: return -slack;
                    case eAlign::Center: return -(slack * 0.5);
                    case eAlign::Auto:
                    default: return centerIfFits ? -(slack * 0.5) : 0.0;
                }
            }
            const double cur = clampVal(curOff, 0.0, maxOff);
            double       nxt = cur;
            switch (align) {
                case eAlign::Beginning: nxt = itemPos; break;
                case eAlign::Center: nxt = itemPos + itemSpan * 0.5 - viewSpan * 0.5; break;
                case eAlign::End: nxt = itemPos + itemSpan - viewSpan; break;
                case eAlign::Auto:
                default:
                    if (viewSpan <= itemSpan) {
                        nxt = itemPos;
                    } else if (cur <= itemPos + 0.5 && (itemPos + itemSpan) <= cur + viewSpan + 0.5) {
                        nxt = cur;
                    } else {
                        const double pad       = std::min((viewSpan - itemSpan) * 0.5, gaps);
                        const double leftEdge  = itemPos - pad;
                        const double rightEdge = itemPos + itemSpan + pad;
                        const double distLeft  = std::abs(cur - leftEdge);
                        const double distRight = std::abs((cur + viewSpan) - rightEdge);
                        nxt                    = (distLeft <= distRight) ? leftEdge : (rightEdge - viewSpan);
                    }
                    break;
            }
            return clampVal(nxt, 0.0, maxOff);
        }

        std::unordered_map<uint64_t, SPlacement> computeDetailedPlacements(const SRect& workArea, double gaps, bool holdCamera = false) {
            std::unordered_map<uint64_t, SPlacement> out;
            lastTabBars.clear();
            lastRaisedNodeRect.reset();

            if (workArea.w <= 1.0 || workArea.h <= 1.0)
                return out;

            if (isTreeMode()) {
                if (rootTree.empty())
                    return out;
                rootTree.computePlacements(workArea, false, false, false, false, gaps, cfg.tree, true, out, lastTabBars);
                lastRaisedNodeRect = rootTree.raisedNodeRect();
                return out;
            }

            if (strips.empty())
                return out;

            focusedStrip             = std::min(focusedStrip, strips.size() - 1);
            const double areaPrimary = transposed ? workArea.h : workArea.w;
            const double areaSec     = transposed ? workArea.w : workArea.h;
            const auto   part        = partitionStrips(areaPrimary);
            const bool   locked      = inhibitScroll || holdCamera;

            if (!part.unpinned.empty()) {
                const auto [tapeSpan, positions] = unpinnedMetrics(part);
                const SSpanPos* focusedPos       = nullptr;
                for (const auto& p : positions) {
                    if (p.idx == focusedStrip) {
                        focusedPos = &p;
                        break;
                    }
                }
                if (focusedPos) {
                    offsetX = solveCamera1D(offsetX, tapeSpan, part.scrollSpan, focusedPos->pos, focusedPos->span, alignX, mode.centerHoriz, locked, gaps);
                } else {
                    const double maxOff = std::max(0.0, tapeSpan - part.scrollSpan);
                    offsetX             = (tapeSpan <= part.scrollSpan) ? clampVal(offsetX, -(part.scrollSpan - tapeSpan), 0.0) : clampVal(offsetX, 0.0, maxOff);
                }
            } else {
                offsetX = 0.0;
            }

            for (auto& st : strips) {
                if (st.windows.empty())
                    continue;
                st.focusIdx              = std::min(st.focusIdx, st.windows.size() - 1);
                const auto [tapeY, posY] = stripSecondaryMetrics(st, areaSec);
                const auto& focY         = posY[st.focusIdx];
                st.offsetY               = solveCamera1D(st.offsetY, tapeY, areaSec, focY.pos, focY.span, st.alignY, mode.centerVert, locked, gaps);
            }

            const size_t totalVis = part.pinnedStart.size() + part.unpinned.size() + part.pinnedEnd.size();
            const size_t nStart   = part.pinnedStart.size();
            const size_t nUnp     = part.unpinned.size();

            auto placeStrip = [&](size_t stripIdx, size_t logicalIdx, double pStart, double pSpan, bool clipToUnpinnedSpan) {
                const auto& st             = strips[stripIdx];
                const bool  hasPrevPrimary = (logicalIdx > 0);
                const bool  hasNextPrimary = (logicalIdx + 1 < totalVis);
                const size_t barsBefore    = lastTabBars.size();

                const size_t nWin = st.windows.size();
                if (transposed) {
                    const double y = workArea.y + pStart;
                    const double h = pSpan;
                    double       x = workArea.x - st.offsetY;
                    for (size_t wi = 0; wi < nWin; ++wi) {
                        const auto&  slot      = st.windows[wi];
                        const double ww        = workArea.w * slot.height;
                        const bool   isFocSlot = (stripIdx == focusedStrip && wi == st.focusIdx);
                        slot.tree.computePlacements({x, y, ww, h}, (wi > 0), (wi + 1 < nWin), hasPrevPrimary, hasNextPrimary, gaps, cfg.tree, isFocSlot, out, lastTabBars);
                        if (isFocSlot)
                            lastRaisedNodeRect = slot.tree.raisedNodeRect();
                        x += ww;
                    }
                } else {
                    const double x = workArea.x + pStart;
                    const double w = pSpan;
                    double       y = workArea.y - st.offsetY;
                    for (size_t wi = 0; wi < nWin; ++wi) {
                        const auto&  slot      = st.windows[wi];
                        const double wh        = workArea.h * slot.height;
                        const bool   isFocSlot = (stripIdx == focusedStrip && wi == st.focusIdx);
                        slot.tree.computePlacements({x, y, w, wh}, hasPrevPrimary, hasNextPrimary, (wi > 0), (wi + 1 < nWin), gaps, cfg.tree, isFocSlot, out, lastTabBars);
                        if (isFocSlot)
                            lastRaisedNodeRect = slot.tree.raisedNodeRect();
                        y += wh;
                    }
                }

                // Cull unpinned tab bars scrolled completely underneath pinnedStart/pinnedEnd or outside viewport when `!holdCamera`.
                if (clipToUnpinnedSpan && !holdCamera && lastTabBars.size() > barsBefore) {
                    const double viewMin = (transposed ? workArea.y : workArea.x) + part.startPx;
                    const double viewMax = (transposed ? workArea.y : workArea.x) + areaPrimary - part.endPx;
                    auto         it      = lastTabBars.begin() + static_cast<std::ptrdiff_t>(barsBefore);
                    while (it != lastTabBars.end()) {
                        const double b0 = transposed ? it->barRect.y : it->barRect.x;
                        const double b1 = b0 + (transposed ? it->barRect.h : it->barRect.w);
                        if (b1 <= viewMin + 1.0 || b0 >= viewMax - 1.0) {
                            it = lastTabBars.erase(it);
                            continue;
                        }
                        if (!transposed) {
                            const double cl0 = std::max(b0, viewMin);
                            const double cl1 = std::min(b1, viewMax);
                            it->barRect.x    = cl0;
                            it->barRect.w    = std::max(0.0, cl1 - cl0);
                            auto sit         = it->segments.begin();
                            while (sit != it->segments.end()) {
                                const double s0 = std::max(sit->rect.x, viewMin);
                                const double s1 = std::min(sit->rect.x + sit->rect.w, viewMax);
                                if (s1 - s0 <= 1.0) {
                                    sit = it->segments.erase(sit);
                                } else {
                                    sit->rect.x = s0;
                                    sit->rect.w = s1 - s0;
                                    ++sit;
                                }
                            }
                            if (it->segments.empty()) {
                                it = lastTabBars.erase(it);
                                continue;
                            }
                        }
                        ++it;
                    }
                }
            };

            // Emit unpinned BEFORE pinnedStart/pinnedEnd so pinned tab bars always paint and hit-test above scrolled unpinned bars.
            const bool maxSingle = cfg.maximizeIfSingle && strips.size() == 1 && part.unpinned.size() == 1;
            double     tapeCur   = part.startPx - offsetX;
            for (size_t i = 0; i < nUnp; ++i) {
                const auto&  item = part.unpinned[i];
                const double span = (maxSingle ? 1.0 : strips[item.idx].width) * part.scrollSpan;
                placeStrip(item.idx, nStart + i, tapeCur, span, !part.pinnedStart.empty() || !part.pinnedEnd.empty());
                tapeCur += span;
            }

            double cursor = 0.0;
            for (size_t i = 0; i < nStart; ++i) {
                const auto&  item = part.pinnedStart[i];
                const double span = item.size * areaPrimary;
                placeStrip(item.idx, i, cursor, span, false);
                cursor += span;
            }

            double endCur = areaPrimary - part.endPx;
            for (size_t i = 0; i < part.pinnedEnd.size(); ++i) {
                const auto&  item = part.pinnedEnd[i];
                const double span = item.size * areaPrimary;
                placeStrip(item.idx, nStart + nUnp + i, endCur, span, false);
                endCur += span;
            }

            return out;
        }

        std::unordered_map<uint64_t, SRect> computePlacements(const SRect& workArea, double gaps, bool holdCamera = false) {
            const auto                          detailed = computeDetailedPlacements(workArea, gaps, holdCamera);
            std::unordered_map<uint64_t, SRect> out;
            out.reserve(detailed.size());
            for (const auto& [id, p] : detailed)
                out[id] = p.rect;
            return out;
        }

        SRect predictNextSize(const SRect& workArea) const {
            auto predictInTree = [&](const CPapyrusTree& t, const SRect& fallback) -> SRect {
                if (t.empty())
                    return fallback;
                const SNode* leaf = t.focusedLeaf();
                if (!leaf || leaf->lastRect.w <= 1.0 || leaf->lastRect.h <= 1.0)
                    return fallback;
                const SNode* p = leaf->parent;
                if (p && p->isTabbed() && !p->locked)
                    return leaf->lastRect;
                if (p && p->layout == eGroupLayout::SplitV)
                    return {leaf->lastRect.x, leaf->lastRect.y, leaf->lastRect.w, std::max(100.0, leaf->lastRect.h * 0.5)};
                return {leaf->lastRect.x, leaf->lastRect.y, std::max(100.0, leaf->lastRect.w * 0.5), leaf->lastRect.h};
            };

            if (isTreeMode())
                return predictInTree(rootTree, workArea);
            if (const CPapyrusTree* t = activeTreeConst(); t && t->wantsNewWindowInSubtree(false))
                return predictInTree(*t, workArea);
            if (!transposed) {
                if (mode.insertVertical && !strips.empty()) {
                    const double colW = strips[std::min(focusedStrip, strips.size() - 1)].width * workArea.w;
                    return {workArea.x, workArea.y, colW, cfg.defaultHeight * workArea.h};
                }
                const double w = (cfg.maximizeIfSingle && strips.empty()) ? workArea.w : (cfg.defaultWidth * workArea.w);
                return {workArea.x, workArea.y, w, workArea.h};
            }
            if (mode.insertVertical && !strips.empty()) {
                const double rowH = strips[std::min(focusedStrip, strips.size() - 1)].width * workArea.h;
                return {workArea.x, workArea.y, cfg.defaultHeight * workArea.w, rowH};
            }
            const double h = (cfg.maximizeIfSingle && strips.empty()) ? workArea.h : (cfg.defaultWidth * workArea.h);
            return {workArea.x, workArea.y, workArea.w, h};
        }

        // Navigation (seamlessly bridges nested slot trees and 2D scrolling strip!)
        std::optional<uint64_t> focusDir(const std::string& dir, bool visibleOnly = false) {
            if (isTreeMode()) {
                auto id = rootTree.moveFocus(dir, visibleOnly);
                if (id)
                    pushFocusRing(*id);
                return id;
            }
            if (strips.empty())
                return std::nullopt;
            const auto prevFocused = focusedWindowId();
            bool       moved       = false;
            if (dir == "first" || dir == "beginning" || dir == "beg") {
                if (CPapyrusTree* oldT = activeTree())
                    oldT->clearRaisedFocus();
                moved = (focusedStrip != 0);
                setFocusedStrip(0);
                if (CPapyrusTree* newT = activeTree())
                    newT->clearRaisedFocus();
            } else if (dir == "last" || dir == "end") {
                if (CPapyrusTree* oldT = activeTree())
                    oldT->clearRaisedFocus();
                moved = (focusedStrip + 1 != strips.size());
                setFocusedStrip(strips.size() - 1);
                if (CPapyrusTree* newT = activeTree())
                    newT->clearRaisedFocus();
            } else {
                // First navigate inside the active slot's recursive tree (tabs / nested H/V splits).
                if (CPapyrusTree* t = activeTree()) {
                    if (auto inner = t->moveFocus(dir, visibleOnly); inner.has_value()) {
                        syncActiveSlotId();
                        pushFocusRing(*inner);
                        return inner;
                    }
                }

                const bool primaryNeg   = (!transposed && dir == "l") || (transposed && dir == "u");
                const bool primaryPos   = (!transposed && dir == "r") || (transposed && dir == "d");
                const bool secondaryNeg = (!transposed && dir == "u") || (transposed && dir == "l");
                const bool secondaryPos = (!transposed && dir == "d") || (transposed && dir == "r");

                if (primaryNeg || primaryPos) {
                    const int step = primaryPos ? 1 : -1;
                    const int n    = static_cast<int>(strips.size());
                    int       nxt  = static_cast<int>(focusedStrip) + step;
                    if (cfg.wrapFocus)
                        nxt = ((nxt % n) + n) % n;
                    else
                        nxt = std::clamp(nxt, 0, n - 1);
                    if (static_cast<size_t>(nxt) != focusedStrip) {
                        if (CPapyrusTree* oldT = activeTree())
                            oldT->clearRaisedFocus();
                        setFocusedStrip(static_cast<size_t>(nxt));
                        auto& dstSt = strips[focusedStrip];
                        if (!dstSt.windows.empty()) {
                            dstSt.focusIdx = std::min(dstSt.focusIdx, dstSt.windows.size() - 1);
                            dstSt.windows[dstSt.focusIdx].tree.focusFromEntryEdge(dir);
                            dstSt.windows[dstSt.focusIdx].syncId();
                        }
                        moved = true;
                    }
                } else if (secondaryNeg || secondaryPos) {
                    auto&     st   = strips[focusedStrip];
                    const int step = secondaryPos ? 1 : -1;
                    const int n    = static_cast<int>(st.windows.size());
                    if (n > 0) {
                        int nxt = static_cast<int>(st.focusIdx) + step;
                        if (cfg.wrapFocus)
                            nxt = ((nxt % n) + n) % n;
                        else
                            nxt = std::clamp(nxt, 0, n - 1);
                        if (static_cast<size_t>(nxt) != st.focusIdx) {
                            if (CPapyrusTree* oldT = activeTree())
                                oldT->clearRaisedFocus();
                            if (cfg.alignResetAuto)
                                st.alignY = eAlign::Auto;
                            st.focusIdx = static_cast<size_t>(nxt);
                            st.windows[st.focusIdx].tree.focusFromEntryEdge(dir);
                            st.windows[st.focusIdx].syncId();
                            moved = true;
                        }
                    }
                }
            }
            auto id = focusedWindowId();
            if (!moved && id == prevFocused)
                return std::nullopt;
            if (id)
                pushFocusRing(*id);
            return id;
        }

        void moveDir(const std::string& dir, bool nomode = false, bool once = false, bool visibleOnly = false) {
            if (isTreeMode()) {
                rootTree.moveNode(dir, once, visibleOnly, cfg.tree);
                return;
            }
            if (strips.empty())
                return;
            if (dir == "beginning" || dir == "beg" || dir == "first") {
                auto [firstUnp, afterUnp] = unpinnedBounds();
                if (strips[focusedStrip].pin == ePin::None && focusedStrip > firstUnp) {
                    auto st = std::move(strips[focusedStrip]);
                    strips.erase(strips.begin() + static_cast<std::ptrdiff_t>(focusedStrip));
                    strips.insert(strips.begin() + static_cast<std::ptrdiff_t>(firstUnp), std::move(st));
                    focusedStrip = firstUnp;
                }
                return;
            }
            if (dir == "end" || dir == "last") {
                auto [firstUnp, afterUnp] = unpinnedBounds();
                if (strips[focusedStrip].pin == ePin::None && afterUnp > 0 && focusedStrip + 1 < afterUnp) {
                    auto st = std::move(strips[focusedStrip]);
                    strips.erase(strips.begin() + static_cast<std::ptrdiff_t>(focusedStrip));
                    strips.insert(strips.begin() + static_cast<std::ptrdiff_t>(afterUnp - 1), std::move(st));
                    focusedStrip = afterUnp - 1;
                }
                return;
            }

            const bool primaryNeg   = (!transposed && dir == "l") || (transposed && dir == "u");
            const bool primaryPos   = (!transposed && dir == "r") || (transposed && dir == "d");
            const bool secondaryNeg = (!transposed && dir == "u") || (transposed && dir == "l");
            const bool secondaryPos = (!transposed && dir == "d") || (transposed && dir == "r");

            // Hybrid Tree-in-Strip: first attempt node movement inside the active slot's subtree!
            auto& curStrip = strips[focusedStrip];
            if (!curStrip.windows.empty()) {
                curStrip.focusIdx = std::min(curStrip.focusIdx, curStrip.windows.size() - 1);
                auto& curSlot     = curStrip.windows[curStrip.focusIdx];
                if (curSlot.tree.windowCount() > 1) {
                    const eMoveNodeResult res = curSlot.tree.moveNode(dir, once, visibleOnly, cfg.tree);
                    if (res == eMoveNodeResult::Moved) {
                        curSlot.syncId();
                        return;
                    }
                    if (res == eMoveNodeResult::AtBoundary) {
                        // Extract selected node out of the slot's tab/split tree into an adjacent column or vertical row.
                        if (SNode* active = curSlot.tree.activeNode(); active && active != curSlot.tree.root.get()) {
                            auto extracted = curSlot.tree.extractNode(active->nodeId, cfg.tree);
                            if (extracted && !curSlot.tree.empty()) {
                                curSlot.syncId();
                                if (primaryNeg || primaryPos) {
                                    SStrip ns;
                                    ns.width = curStrip.width;
                                    ns.pin   = ePin::None;
                                    ns.windows.push_back(SWindowSlot::fromNode(std::move(extracted), 1.0));
                                    const size_t dst = primaryNeg ? focusedStrip : (focusedStrip + 1);
                                    focusedStrip     = insertDetachedStrip(std::move(ns), curStrip.pin, dst);
                                    savedFitH.reset();
                                    reorderPartitions();
                                    applyAutoFitPolicy();
                                    return;
                                }
                                if (secondaryNeg || secondaryPos) {
                                    const size_t dstRow = secondaryNeg ? curStrip.focusIdx : (curStrip.focusIdx + 1);
                                    curStrip.windows.insert(curStrip.windows.begin() + static_cast<std::ptrdiff_t>(dstRow),
                                                            SWindowSlot::fromNode(std::move(extracted), clampVal(cfg.defaultHeight, cfg.minHeight, cfg.maxHeight)));
                                    curStrip.focusIdx = dstRow;
                                    curStrip.savedFitV.reset();
                                    applyAutoFitPolicy();
                                    return;
                                }
                            } else if (extracted) {
                                // Extracted root (rare): put it back and fall through to strip move.
                                curSlot.tree.root = std::move(extracted);
                                curSlot.syncId();
                            }
                        }
                    }
                }
            }

            if (primaryNeg || primaryPos) {
                const int step = primaryPos ? 1 : -1;
                if (nomode) {
                    auto& cur = strips[focusedStrip];
                    if (cur.windows.size() > 1) {
                        auto slot = std::move(cur.windows[cur.focusIdx]);
                        cur.windows.erase(cur.windows.begin() + static_cast<std::ptrdiff_t>(cur.focusIdx));
                        cur.savedFitV.reset();
                        if (cur.focusIdx >= cur.windows.size())
                            cur.focusIdx = cur.windows.size() - 1;
                        slot.height = 1.0;
                        slot.savedToggleH.reset();
                        SStrip ns;
                        ns.width = cur.width;
                        ns.pin   = ePin::None;
                        ns.windows.push_back(std::move(slot));
                        const size_t dst = (step < 0) ? focusedStrip : (focusedStrip + 1);
                        strips.insert(strips.begin() + static_cast<std::ptrdiff_t>(dst), std::move(ns));
                        focusedStrip = dst;
                        savedFitH.reset();
                        reorderPartitions();
                        applyAutoFitPolicy();
                        return;
                    }
                    const int j = static_cast<int>(focusedStrip) + step;
                    if (j >= 0 && j < static_cast<int>(strips.size()) && strips[j].pin == cur.pin) {
                        auto slot = std::move(cur.windows[0]);
                        strips.erase(strips.begin() + static_cast<std::ptrdiff_t>(focusedStrip));
                        const size_t dstIdx = (step < 0) ? static_cast<size_t>(j) : focusedStrip;
                        strips[dstIdx].windows.push_back(std::move(slot));
                        strips[dstIdx].focusIdx = strips[dstIdx].windows.size() - 1;
                        strips[dstIdx].savedFitV.reset();
                        focusedStrip = dstIdx;
                        savedFitH.reset();
                        applyAutoFitPolicy();
                        return;
                    }
                }
                const int j = static_cast<int>(focusedStrip) + step;
                if (j < 0 || j >= static_cast<int>(strips.size()))
                    return;
                if (strips[focusedStrip].pin != strips[j].pin)
                    return;
                std::swap(strips[focusedStrip], strips[j]);
                focusedStrip = static_cast<size_t>(j);
            } else if (secondaryNeg || secondaryPos) {
                auto&     st = strips[focusedStrip];
                const int j  = static_cast<int>(st.focusIdx) + (secondaryPos ? 1 : -1);
                if (j < 0 || j >= static_cast<int>(st.windows.size()))
                    return;
                std::swap(st.windows[st.focusIdx], st.windows[j]);
                st.focusIdx = static_cast<size_t>(j);
            }
        }

        void swapWindows(uint64_t a, uint64_t b) {
            if (a == b)
                return;
            const auto prevFocused = focusedWindowId();
            if (isTreeMode()) {
                SNode* na = rootTree.findWindowNode(a);
                SNode* nb = rootTree.findWindowNode(b);
                if (na && nb) {
                    if (rootTree.expandAnchorWindowId == a || rootTree.expandAnchorWindowId == b)
                        rootTree.resetExpand();
                    std::swap(na->windowId, nb->windowId);
                    if (prevFocused && rootTree.containsWindow(*prevFocused))
                        rootTree.focusWindow(*prevFocused);
                }
                return;
            }
            auto la = findWindow(a);
            auto lb = findWindow(b);
            if (!la || !lb)
                return;
            auto& slotA = strips[la->first].windows[la->second];
            auto& slotB = strips[lb->first].windows[lb->second];
            SNode* na   = slotA.tree.findWindowNode(a);
            SNode* nb   = slotB.tree.findWindowNode(b);
            if (na && nb) {
                if (slotA.tree.expandAnchorWindowId == a || slotA.tree.expandAnchorWindowId == b)
                    slotA.tree.resetExpand();
                if (slotB.tree.expandAnchorWindowId == a || slotB.tree.expandAnchorWindowId == b)
                    slotB.tree.resetExpand();
                std::swap(na->windowId, nb->windowId);
                slotA.syncId();
                slotB.syncId();
                // Keep focus on the previously focused window ID (updating focus path & focusedChild consistently).
                if (prevFocused && (*prevFocused == a || *prevFocused == b)) {
                    focusWindow(*prevFocused);
                } else {
                    if (slotA.tree.focusedWindowId != 0)
                        slotA.tree.focusWindow(slotA.tree.focusedWindowId);
                    if (&slotB != &slotA && slotB.tree.focusedWindowId != 0)
                        slotB.tree.focusWindow(slotB.tree.focusedWindowId);
                    slotA.syncId();
                    slotB.syncId();
                }
            }
        }

        void admit(int offset) {
            if (isTreeMode() || strips.empty() || offset == 0)
                return;
            const int srcIdx = static_cast<int>(focusedStrip) + offset;
            if (srcIdx < 0 || srcIdx >= static_cast<int>(strips.size()))
                return;
            auto& src = strips[srcIdx];
            auto& dst = strips[focusedStrip];
            if (src.pin != dst.pin || src.windows.empty())
                return;
            const size_t pick = (offset < 0) ? (src.windows.size() - 1) : 0;
            auto         slot = std::move(src.windows[pick]);
            src.windows.erase(src.windows.begin() + static_cast<std::ptrdiff_t>(pick));
            src.savedFitV.reset();
            if (!src.windows.empty()) {
                if (pick < src.focusIdx)
                    --src.focusIdx;
                else if (src.focusIdx >= src.windows.size())
                    src.focusIdx = src.windows.size() - 1;
            } else {
                src.focusIdx = 0;
            }

            // If destination active slot is an unlocked Tabbed group, admit directly as a new top-level tab!
            bool admittedIntoTab = false;
            if (!dst.windows.empty()) {
                auto& dstSlot = dst.windows[std::min(dst.focusIdx, dst.windows.size() - 1)];
                if (dstSlot.tree.root && dstSlot.tree.root->isTabbed() && !dstSlot.tree.root->locked && slot.tree.root) {
                    dstSlot.tree.insertSubtreeIntoNode(dstSlot.tree.root.get(), std::move(slot.tree.root), false, false);
                    dstSlot.syncId();
                    admittedIntoTab = true;
                }
            }

            if (!admittedIntoTab) {
                dst.windows.push_back(std::move(slot));
                dst.savedFitV.reset();
            }
            if (src.windows.empty()) {
                strips.erase(strips.begin() + srcIdx);
                if (srcIdx < static_cast<int>(focusedStrip))
                    --focusedStrip;
                savedFitH.reset();
            }
            applyAutoFitPolicy();
        }

        void expel() {
            if (isTreeMode() || strips.empty())
                return;
            auto& st = strips[focusedStrip];
            if (st.windows.size() <= 1) {
                // If solo slot has a multi-window tab/split group, expel its active child out to a new column!
                if (!st.windows.empty() && st.windows[0].tree.windowCount() > 1) {
                    if (SNode* active = st.windows[0].tree.activeNode(); active && active != st.windows[0].tree.root.get()) {
                        auto extracted = st.windows[0].tree.extractNode(active->nodeId, cfg.tree);
                        if (extracted && !st.windows[0].tree.empty()) {
                            st.windows[0].syncId();
                            const ePin srcPin = st.pin;
                            SStrip     ns;
                            ns.width = clampVal(cfg.defaultWidth, cfg.minWidth, cfg.maxWidth);
                            ns.windows.push_back(SWindowSlot::fromNode(std::move(extracted), 1.0));
                            const size_t dst = insertDetachedStrip(std::move(ns), srcPin, focusedStrip + 1);
                            if (dst <= focusedStrip)
                                ++focusedStrip;
                            savedFitH.reset();
                            reorderPartitions();
                            applyAutoFitPolicy();
                        }
                    }
                }
                return;
            }
            auto slot = std::move(st.windows.back());
            st.windows.pop_back();
            st.savedFitV.reset();
            if (st.focusIdx >= st.windows.size())
                st.focusIdx = st.windows.size() - 1;
            slot.height = 1.0;
            slot.savedToggleH.reset();
            const ePin srcPin = st.pin;
            SStrip     ns;
            ns.width = clampVal(cfg.defaultWidth, cfg.minWidth, cfg.maxWidth);
            ns.windows.push_back(std::move(slot));
            const size_t dst = insertDetachedStrip(std::move(ns), srcPin, focusedStrip + 1);
            if (dst <= focusedStrip)
                ++focusedStrip;
            savedFitH.reset();
            reorderPartitions();
            applyAutoFitPolicy();
        }

        void promote() {
            if (isTreeMode() || strips.empty())
                return;
            auto& st = strips[focusedStrip];
            if (st.windows.size() <= 1) {
                // Promote active tab/split leaf out into its own focused scrolling column!
                if (!st.windows.empty() && st.windows[0].tree.windowCount() > 1) {
                    if (SNode* active = st.windows[0].tree.activeNode(); active && active != st.windows[0].tree.root.get()) {
                        auto extracted = st.windows[0].tree.extractNode(active->nodeId, cfg.tree);
                        if (extracted && !st.windows[0].tree.empty()) {
                            st.windows[0].syncId();
                            const ePin srcPin = st.pin;
                            SStrip     ns;
                            ns.width = st.width;
                            ns.windows.push_back(SWindowSlot::fromNode(std::move(extracted), 1.0));
                            focusedStrip = insertDetachedStrip(std::move(ns), srcPin, focusedStrip + 1);
                            savedFitH.reset();
                            reorderPartitions();
                            applyAutoFitPolicy();
                        }
                    }
                }
                return;
            }
            auto slot = std::move(st.windows[st.focusIdx]);
            st.windows.erase(st.windows.begin() + static_cast<std::ptrdiff_t>(st.focusIdx));
            st.savedFitV.reset();
            if (st.focusIdx >= st.windows.size())
                st.focusIdx = st.windows.size() - 1;
            slot.height = 1.0;
            slot.savedToggleH.reset();
            const ePin srcPin = st.pin;
            SStrip     ns;
            ns.width = st.width;
            ns.windows.push_back(std::move(slot));
            focusedStrip = insertDetachedStrip(std::move(ns), srcPin, focusedStrip + 1);
            savedFitH.reset();
            reorderPartitions();
            applyAutoFitPolicy();
        }

        void consumeOrExpel() {
            if (isTreeMode() || strips.empty())
                return;
            auto& st = strips[focusedStrip];
            if (st.windows.size() > 1 || (!st.windows.empty() && st.windows[0].tree.windowCount() > 1)) {
                promote();
                return;
            }
            if (focusedStrip == 0 || st.windows.empty())
                return;
            auto& prev = strips[focusedStrip - 1];
            if (prev.pin != st.pin)
                return;
            auto slot = std::move(st.windows[0]);
            // If previous strip's active slot is an unlocked Tabbed group, join it as a focused tab!
            bool mergedTab = false;
            if (!prev.windows.empty()) {
                auto& prevSlot = prev.windows[std::min(prev.focusIdx, prev.windows.size() - 1)];
                if (prevSlot.tree.root && prevSlot.tree.root->isTabbed() && !prevSlot.tree.root->locked && slot.tree.root) {
                    prevSlot.tree.insertSubtreeIntoNode(prevSlot.tree.root.get(), std::move(slot.tree.root), false, true);
                    prevSlot.syncId();
                    mergedTab = true;
                }
            }
            if (!mergedTab) {
                prev.windows.push_back(std::move(slot));
                prev.focusIdx = prev.windows.size() - 1;
                prev.savedFitV.reset();
            }
            strips.erase(strips.begin() + static_cast<std::ptrdiff_t>(focusedStrip));
            --focusedStrip;
            savedFitH.reset();
            applyAutoFitPolicy();
        }

        // Sizing
        static double cyclePreset(double cur, const std::vector<double>& presets, bool forward, bool wrap) {
            if (presets.empty())
                return cur;
            size_t bestIdx  = 0;
            double bestDist = std::numeric_limits<double>::max();
            for (size_t i = 0; i < presets.size(); ++i) {
                const double d = std::abs(presets[i] - cur);
                if (d < bestDist) {
                    bestDist = d;
                    bestIdx  = i;
                }
            }
            if (forward) {
                if (bestIdx + 1 < presets.size())
                    return presets[bestIdx + 1];
                return wrap ? presets.front() : presets.back();
            }
            if (bestIdx > 0)
                return presets[bestIdx - 1];
            return wrap ? presets.back() : presets.front();
        }

        void cycleSize(bool horizontal, bool forward) {
            if (isTreeMode() || strips.empty())
                return;
            const bool isPrimary = (!transposed && horizontal) || (transposed && !horizontal);
            if (isPrimary) {
                auto& st = strips[focusedStrip];
                st.width = clampVal(cyclePreset(st.width, cfg.widths, forward, cfg.cycleSizeWrap), cfg.minWidth, cfg.maxWidth);
                savedFitH.reset();
            } else {
                auto& st = strips[focusedStrip];
                if (st.windows.empty())
                    return;
                auto& w  = st.windows[st.focusIdx];
                w.height = clampVal(cyclePreset(w.height, cfg.heights, forward, cfg.cycleSizeWrap), cfg.minHeight, cfg.maxHeight);
                st.savedFitV.reset();
            }
        }

        void setSize(bool horizontal, double frac) {
            if (isTreeMode() || strips.empty())
                return;
            const bool isPrimary = (!transposed && horizontal) || (transposed && !horizontal);
            if (isPrimary) {
                strips[focusedStrip].width = clampVal(frac, cfg.minWidth, cfg.maxWidth);
                savedFitH.reset();
            } else {
                auto& st = strips[focusedStrip];
                if (st.windows.empty())
                    return;
                st.windows[st.focusIdx].height = clampVal(frac, cfg.minHeight, cfg.maxHeight);
                st.savedFitV.reset();
            }
        }

        void resizeDelta(bool horizontal, double delta, std::optional<uint64_t> targetId = std::nullopt) {
            if (isTreeMode()) {
                rootTree.resizeNode(horizontal, delta, cfg.tree, targetId);
                return;
            }
            if (strips.empty())
                return;
            size_t si = focusedStrip;
            size_t wi = strips[si].focusIdx;
            if (targetId) {
                auto loc = findWindow(*targetId);
                if (!loc)
                    return;
                si = loc->first;
                wi = loc->second;
            }
            if (wi < strips[si].windows.size() && strips[si].windows[wi].tree.resizeNode(horizontal, delta, cfg.tree, targetId))
                return;

            const bool isPrimary = (!transposed && horizontal) || (transposed && !horizontal);
            if (isPrimary) {
                strips[si].width = clampVal(strips[si].width + delta, cfg.minWidth, cfg.maxWidth);
                savedFitH.reset();
            } else if (wi < strips[si].windows.size()) {
                strips[si].windows[wi].height = clampVal(strips[si].windows[wi].height + delta, cfg.minHeight, cfg.maxHeight);
                strips[si].savedFitV.reset();
            }
        }

        void toggleSize(const std::string& scope, std::optional<double> wOpt, std::optional<double> hOpt) {
            if (isTreeMode() || strips.empty())
                return;
            savedFitH.reset();
            if (scope == "reset") {
                for (auto& st : strips) {
                    st.savedFitV.reset();
                    if (st.savedToggleW) {
                        st.width = *st.savedToggleW;
                        st.savedToggleW.reset();
                    }
                    for (auto& w : st.windows) {
                        if (w.savedToggleH) {
                            w.height = *w.savedToggleH;
                            w.savedToggleH.reset();
                        }
                    }
                }
                return;
            }
            const double targetW = clampVal(wOpt.value_or(1.0), cfg.minWidth, cfg.maxWidth);
            const double targetH = clampVal(hOpt.value_or(1.0), cfg.minHeight, cfg.maxHeight);
            auto toggleStripW    = [&](SStrip& st) {
                if (st.savedToggleW) {
                    st.width = *st.savedToggleW;
                    st.savedToggleW.reset();
                } else {
                    st.savedToggleW = st.width;
                    st.width        = targetW;
                }
            };
            auto toggleSlotH = [&](SStrip& st, SWindowSlot& slot) {
                st.savedFitV.reset();
                if (slot.savedToggleH) {
                    slot.height = *slot.savedToggleH;
                    slot.savedToggleH.reset();
                } else {
                    slot.savedToggleH = slot.height;
                    slot.height       = targetH;
                }
            };
            if (scope == "all") {
                for (auto& st : strips) {
                    toggleStripW(st);
                    for (auto& w : st.windows)
                        toggleSlotH(st, w);
                }
            } else {
                auto& st = strips[focusedStrip];
                if (!st.windows.empty()) {
                    toggleStripW(st);
                    toggleSlotH(st, st.windows[st.focusIdx]);
                }
            }
        }

        // Fit modes (1:1 horizontal + vertical)
        bool fitSize(bool horizontal, const std::string& sub, bool equal, double areaW, double areaH, double gaps) {
            if (isTreeMode()) {
                if (sub == "all" || equal)
                    return rootTree.equalize(true);
                return true;
            }
            if (strips.empty())
                return true;
            const bool   isPrimary     = (!transposed && horizontal) || (transposed && !horizontal);
            const double areaPrimary   = transposed ? areaH : areaW;
            const double areaSecondary = transposed ? areaW : areaH;

            if (isPrimary)
                return fitPrimary(sub, equal, areaPrimary, gaps);
            return fitSecondary(sub, equal, areaSecondary, gaps);
        }

        void align(const std::string& arg, bool forceVertical = false, double areaPrimary = 1920.0) {
            if (isTreeMode() || strips.empty())
                return;
            const bool verticalCmd = forceVertical || arg == "up" || arg == "down" || arg == "top" || arg == "bottom" || arg == "middle";
            if (verticalCmd) {
                auto& st = strips[focusedStrip];
                if (arg == "up" || arg == "top" || arg == "beginning")
                    st.alignY = eAlign::Beginning;
                else if (arg == "down" || arg == "bottom" || arg == "end")
                    st.alignY = eAlign::End;
                else if (arg == "center" || arg == "middle")
                    st.alignY = eAlign::Center;
                else if (arg == "reset" || arg == "auto")
                    st.alignY = eAlign::Auto;
                else if (arg == "cycle") {
                    switch (st.alignY) {
                        case eAlign::Auto: st.alignY = eAlign::Center; break;
                        case eAlign::Center: st.alignY = eAlign::Beginning; break;
                        case eAlign::Beginning: st.alignY = eAlign::End; break;
                        case eAlign::End: st.alignY = eAlign::Auto; break;
                    }
                }
                return;
            }

            if (arg == "beginning" || arg == "left")
                alignX = eAlign::Beginning;
            else if (arg == "end" || arg == "right")
                alignX = eAlign::End;
            else if (arg == "center")
                alignX = eAlign::Center;
            else if (arg == "reset" || arg == "auto")
                alignX = eAlign::Auto;
            else if (arg == "cycle") {
                const auto part      = partitionStrips(areaPrimary);
                const auto [tape, _] = unpinnedMetrics(part);
                if (alignX == eAlign::Auto && mode.centerHoriz && tape <= part.scrollSpan) {
                    alignX = eAlign::Beginning;
                } else {
                    switch (alignX) {
                        case eAlign::Auto: alignX = eAlign::Center; break;
                        case eAlign::Center: alignX = eAlign::Beginning; break;
                        case eAlign::Beginning: alignX = eAlign::End; break;
                        case eAlign::End: alignX = eAlign::Auto; break;
                    }
                }
            }
        }

        void pin(const std::string& arg) {
            if (isTreeMode() || strips.empty())
                return;
            auto&      st     = strips[focusedStrip];
            const ePin prev   = st.pin;
            ePin       target = prev;
            if (arg == "beginning" || arg == "left" || arg == "up")
                target = ePin::Beginning;
            else if (arg == "end" || arg == "right" || arg == "down")
                target = ePin::End;
            else if (arg == "off" || arg == "unpin")
                target = ePin::None;
            else
                target = (prev == ePin::None) ? ePin::Beginning : ePin::None;

            if (target == prev)
                return;
            st.pin = target;
            savedFitH.reset();
            if (target == ePin::None) {
                auto moved = std::move(strips[focusedStrip]);
                strips.erase(strips.begin() + static_cast<std::ptrdiff_t>(focusedStrip));
                auto [firstUnp, afterUnp] = unpinnedBounds();
                const size_t dst          = (prev == ePin::Beginning) ? firstUnp : afterUnp;
                strips.insert(strips.begin() + static_cast<std::ptrdiff_t>(dst), std::move(moved));
                focusedStrip = dst;
            } else {
                reorderPartitions();
            }
            applyAutoFitPolicy();
        }

        void transpose() {
            if (isTreeMode()) {
                rootTree.changeGroup("opposite");
                return;
            }
            transposed = !transposed;
            alignX     = eAlign::Auto;
            offsetX    = 0.0;
            for (auto& st : strips) {
                st.alignY  = eAlign::Auto;
                st.offsetY = 0.0;
            }
        }

        bool setMode(const std::string& args) {
            SModeFlags         next = mode;
            bool               refit = false;
            std::istringstream iss(args);
            std::string        tok;
            bool               any = false;
            while (iss >> tok) {
                any = true;
                if (tok == "h" || tok == "horizontal")
                    next.insertVertical = false;
                else if (tok == "v" || tok == "vertical")
                    next.insertVertical = true;
                else if (tok == "t" || tok == "toggle")
                    next.insertVertical = !next.insertVertical;
                else if (tok == "after")
                    next.insertPos = eInsertPos::After;
                else if (tok == "before")
                    next.insertPos = eInsertPos::Before;
                else if (tok == "end")
                    next.insertPos = eInsertPos::End;
                else if (tok == "beg" || tok == "beginning")
                    next.insertPos = eInsertPos::Beg;
                else if (tok == "nofit")
                    next.fitPolicy = eFitPolicy::NoFit;
                else if (tok == "fitsplit") {
                    next.fitPolicy = eFitPolicy::FitSplit;
                    refit          = true;
                } else if (tok == "fitfraction") {
                    next.fitPolicy = eFitPolicy::FitFraction;
                    refit          = true;
                } else if (tok == "focus")
                    next.focusOnOpen = true;
                else if (tok == "nofocus")
                    next.focusOnOpen = false;
                else if (tok == "center_horiz") {
                    next.centerHoriz           = true;
                    next.centerHorizOverridden = true;
                } else if (tok == "nocenter_horiz") {
                    next.centerHoriz           = false;
                    next.centerHorizOverridden = true;
                } else if (tok == "center_vert") {
                    next.centerVert           = true;
                    next.centerVertOverridden = true;
                } else if (tok == "nocenter_vert") {
                    next.centerVert           = false;
                    next.centerVertOverridden = true;
                } else if (tok == "reorder_auto" || tok == "noreorder_auto") {
                    // Accepted for dawsers/scroll syntax compatibility.
                } else
                    return false;
            }
            if (!any)
                next.insertVertical = !next.insertVertical;
            mode = next;
            if (refit)
                applyAutoFitPolicy();
            return true;
        }

        // Smooth 2D camera drag panning (Mod + Middle Mouse Drag / gestures)
        void panCamera(double dx, double dy, double areaW, double areaH) {
            if (isTreeMode() || strips.empty())
                return;
            const double areaPrimary   = transposed ? areaH : areaW;
            const double areaSecondary = transposed ? areaW : areaH;
            const double dPrimary      = transposed ? dy : dx;
            const double dSecondary    = transposed ? dx : dy;

            const auto part       = partitionStrips(areaPrimary);
            const auto [tapeX, _] = unpinnedMetrics(part);
            const double maxOffX  = std::max(0.0, tapeX - part.scrollSpan);
            offsetX               = (tapeX <= part.scrollSpan) ? clampVal(offsetX - dPrimary, -(part.scrollSpan - tapeX), 0.0) : clampVal(offsetX - dPrimary, 0.0, maxOffX);

            auto& st               = strips[std::min(focusedStrip, strips.size() - 1)];
            const auto [tapeY, __] = stripSecondaryMetrics(st, areaSecondary);
            const double maxOffY   = std::max(0.0, tapeY - areaSecondary);
            st.offsetY             = (tapeY <= areaSecondary) ? clampVal(st.offsetY - dSecondary, -(areaSecondary - tapeY), 0.0) : clampVal(st.offsetY - dSecondary, 0.0, maxOffY);
        }

        std::optional<uint64_t> snapAfterPan(double areaW, double areaH) {
            if (isTreeMode() || strips.empty())
                return focusedWindowId();
            const size_t prevStrip        = focusedStrip;
            const size_t prevRow          = strips[std::min(focusedStrip, strips.size() - 1)].focusIdx;
            const double areaPrimary      = transposed ? areaH : areaW;
            const double areaSecondary    = transposed ? areaW : areaH;
            const auto   part             = partitionStrips(areaPrimary);
            const auto [tapeX, positions] = unpinnedMetrics(part);
            if (!positions.empty()) {
                const double maxOffX = std::max(0.0, tapeX - part.scrollSpan);
                if (tapeX > part.scrollSpan && offsetX <= 1.0) {
                    focusedStrip = positions.front().idx;
                } else if (tapeX > part.scrollSpan && offsetX >= maxOffX - 1.0) {
                    focusedStrip = positions.back().idx;
                } else {
                    const double viewCenter = offsetX + part.scrollSpan * 0.5;
                    double       bestDist   = std::numeric_limits<double>::max();
                    size_t       bestStrip  = focusedStrip;
                    for (const auto& p : positions) {
                        const double dist = std::abs((p.pos + p.span * 0.5) - viewCenter);
                        if (dist < bestDist) {
                            bestDist  = dist;
                            bestStrip = p.idx;
                        }
                    }
                    focusedStrip = bestStrip;
                }
            }

            auto& st                 = strips[focusedStrip];
            const auto [tapeY, posY] = stripSecondaryMetrics(st, areaSecondary);
            if (!posY.empty()) {
                const double maxOffY = std::max(0.0, tapeY - areaSecondary);
                if (tapeY > areaSecondary && st.offsetY <= 1.0) {
                    st.focusIdx = posY.front().idx;
                } else if (tapeY > areaSecondary && st.offsetY >= maxOffY - 1.0) {
                    st.focusIdx = posY.back().idx;
                } else {
                    const double viewCtrY  = st.offsetY + areaSecondary * 0.5;
                    double       bestDistY = std::numeric_limits<double>::max();
                    size_t       bestRow   = st.focusIdx;
                    for (const auto& p : posY) {
                        const double dist = std::abs((p.pos + p.span * 0.5) - viewCtrY);
                        if (dist < bestDistY) {
                            bestDistY = dist;
                            bestRow   = p.idx;
                        }
                    }
                    st.focusIdx = bestRow;
                }
            }
            if (focusedStrip != prevStrip || st.focusIdx != prevRow) {
                if (prevStrip < strips.size() && prevRow < strips[prevStrip].windows.size())
                    strips[prevStrip].windows[prevRow].tree.clearRaisedFocus();
                if (cfg.alignResetAuto) {
                    if (focusedStrip != prevStrip)
                        alignX = eAlign::Auto;
                    if (st.focusIdx != prevRow)
                        st.alignY = eAlign::Auto;
                }
                if (CPapyrusTree* newT = activeTree())
                    newT->clearRaisedFocus();
            }
            auto id = focusedWindowId();
            if (id)
                pushFocusRing(*id);
            return id;
        }

        // Interactive mouse drop (Super+LMB drag-to-reorder / drop-into-column or tree node)
        void dropAtPoint(uint64_t id, double px, double py, const SRect& workArea, double gaps) {
            const auto detailed = computeDetailedPlacements(workArea, gaps, true);
            if (isTreeMode()) {
                const uint64_t hitWin = rootTree.findVisibleWindowAt(px, py, id);
                SRect          hitBox;
                bool           isVert = false;
                if (hitWin != 0) {
                    if (auto it = detailed.find(hitWin); it != detailed.end() && !it->second.hidden) {
                        hitBox = it->second.rect;
                        if (SNode* hn = rootTree.findWindowNode(hitWin); hn && hn->parent && hn->parent->layout == eGroupLayout::SplitV)
                            isVert = true;
                    }
                }
                if (rootTree.containsWindow(id))
                    rootTree.removeWindow(id, cfg.tree);
                if (hitWin != 0 && rootTree.containsWindow(hitWin)) {
                    rootTree.focusWindow(hitWin);
                    const double rel = isVert ? ((py - hitBox.y) / std::max(1.0, hitBox.h)) : ((px - hitBox.x) / std::max(1.0, hitBox.w));
                    rootTree.insertWindow(id, cfg.tree, false, true, (rel < 0.5) ? eTreeInsertPos::Before : eTreeInsertPos::After);
                    pushFocusRing(id);
                    return;
                }
                rootTree.insertWindow(id, cfg.tree, false, true, eTreeInsertPos::After);
                pushFocusRing(id);
                return;
            }

            std::optional<double> prevWidth;
            if (auto loc = findWindow(id)) {
                if (strips[loc->first].windows.size() == 1 && strips[loc->first].windows[0].tree.isSingleBareWindow())
                    prevWidth = strips[loc->first].width;
                removeWindow(id);
            }

            if (strips.empty()) {
                insertWindow(id);
                if (prevWidth && !strips.empty())
                    strips[0].width = clampVal(*prevWidth, cfg.minWidth, cfg.maxWidth);
                focusWindow(id);
                return;
            }

            auto applyPrevWidthIfSolo = [&]() {
                if (!prevWidth)
                    return;
                if (auto loc = findWindow(id); loc && strips[loc->first].windows.size() == 1)
                    strips[loc->first].width = clampVal(*prevWidth, cfg.minWidth, cfg.maxWidth);
            };

            // Hit-test pinned strips (Start & End) before unpinned strips so occluded unpinned strips never intercept drops.
            std::vector<size_t> stripOrder;
            stripOrder.reserve(strips.size());
            for (size_t si = 0; si < strips.size(); ++si) {
                if (strips[si].pin != ePin::None)
                    stripOrder.push_back(si);
            }
            for (size_t si = 0; si < strips.size(); ++si) {
                if (strips[si].pin == ePin::None)
                    stripOrder.push_back(si);
            }

            for (size_t si : stripOrder) {
                for (size_t wi = 0; wi < strips[si].windows.size(); ++wi) {
                    const auto& slot = strips[si].windows[wi];
                    SRect       b;
                    bool        matched = false;
                    // Check every visible window inside this slot's recursive tree (including non-focused split siblings).
                    std::vector<uint64_t> slotWins;
                    slot.tree.collectAllWindows(slotWins);
                    for (uint64_t wid : slotWins) {
                        auto it = detailed.find(wid);
                        if (it != detailed.end() && !it->second.hidden && it->second.rect.contains(px, py)) {
                            b       = (slot.tree.root && slot.tree.root->lastRect.w > 1.0 && slot.tree.root->lastRect.h > 1.0) ? slot.tree.root->lastRect : it->second.rect;
                            matched = true;
                            break;
                        }
                    }
                    if (!matched && slot.tree.root && slot.tree.root->lastRect.contains(px, py)) {
                        b       = slot.tree.root->lastRect;
                        matched = true;
                    }
                    if (!matched)
                        continue;

                    const double relX = (px - b.x) / std::max(1.0, b.w);
                    const double relY = (py - b.y) / std::max(1.0, b.h);
                    if (!transposed) {
                        if (relX < 0.25)
                            insertWindow(id, si, std::nullopt);
                        else if (relX > 0.75)
                            insertWindow(id, si + 1, std::nullopt);
                        else
                            insertWindow(id, si, (relY < 0.5) ? wi : (wi + 1));
                    } else {
                        if (relY < 0.25)
                            insertWindow(id, si, std::nullopt);
                        else if (relY > 0.75)
                            insertWindow(id, si + 1, std::nullopt);
                        else
                            insertWindow(id, si, (relX < 0.5) ? wi : (wi + 1));
                    }
                    applyPrevWidthIfSolo();
                    focusWindow(id);
                    return;
                }
            }

            // Dropped on empty canvas space: place as a new strip at the start or end of unpinned strips.
            auto [firstUnp, afterUnp] = unpinnedBounds();
            const bool dropStart      = !transposed ? (px < workArea.x + workArea.w * 0.5) : (py < workArea.y + workArea.h * 0.5);
            insertWindow(id, dropStart ? firstUnp : afterUnp, std::nullopt);
            applyPrevWidthIfSolo();
            focusWindow(id);
        }

        // Spaces (named 2D + tree layout snapshots)
        void saveSpace(const std::string& slot) {
            const std::string key = slot.empty() ? "1" : slot;
            spaces[key]           = SSpaceSnapshot{workspaceMode, transposed, mode, alignX, offsetX, strips, rootTree};
        }

        bool restoreSpace(const std::string& slot) {
            const std::string key = slot.empty() ? "1" : slot;
            auto              it  = spaces.find(key);
            if (it == spaces.end())
                return false;
            const auto& snap = it->second;
            if (snap.workspaceMode != workspaceMode)
                return false;

            const auto prevFocused = focusedWindowId();

            if (isTreeMode()) {
                std::vector<uint64_t>        liveVec = collectAllWindows();
                std::unordered_set<uint64_t> live(liveVec.begin(), liveVec.end());
                CPapyrusTree                 restored = snap.rootTree;
                std::vector<uint64_t>        snapWins;
                restored.collectAllWindows(snapWins);
                for (uint64_t wid : snapWins) {
                    if (!live.contains(wid))
                        restored.removeWindow(wid, cfg.tree);
                }
                for (uint64_t wid : liveVec) {
                    if (!restored.containsWindow(wid))
                        restored.insertWindow(wid, cfg.tree, false, false, eTreeInsertPos::After);
                }
                rootTree = std::move(restored);
                if (prevFocused && rootTree.containsWindow(*prevFocused))
                    rootTree.focusWindow(*prevFocused);
                return true;
            }

            std::unordered_set<uint64_t>             live;
            std::unordered_map<uint64_t, double>     liveStripWidths;
            for (const auto& st : strips) {
                for (const auto& sl : st.windows) {
                    std::vector<uint64_t> ids;
                    sl.tree.collectAllWindows(ids);
                    for (uint64_t wid : ids) {
                        live.insert(wid);
                        liveStripWidths[wid] = st.width;
                    }
                }
            }

            std::vector<SStrip>          rebuilt;
            std::unordered_set<uint64_t> placed;
            for (const auto& s : snap.strips) {
                SStrip copy;
                copy.width   = s.width;
                copy.offsetY = s.offsetY;
                copy.alignY  = s.alignY;
                copy.pin     = s.pin;
                for (const auto& sl : s.windows) {
                    SWindowSlot           cloned = sl;
                    std::vector<uint64_t> ids;
                    cloned.tree.collectAllWindows(ids);
                    for (uint64_t wid : ids) {
                        if (!live.contains(wid))
                            cloned.tree.removeWindow(wid, cfg.tree);
                    }
                    cloned.syncId();
                    if (!cloned.tree.empty()) {
                        std::vector<uint64_t> kept;
                        cloned.tree.collectAllWindows(kept);
                        for (uint64_t wid : kept)
                            placed.insert(wid);
                        copy.windows.push_back(std::move(cloned));
                    }
                }
                if (!copy.windows.empty()) {
                    copy.focusIdx = std::min(s.focusIdx, copy.windows.size() - 1);
                    rebuilt.push_back(std::move(copy));
                }
            }
            for (const auto& st : strips) {
                for (const auto& sl : st.windows) {
                    std::vector<uint64_t> ids;
                    sl.tree.collectAllWindows(ids);
                    for (uint64_t wid : ids) {
                        if (!placed.contains(wid)) {
                            SStrip ns;
                            ns.width = liveStripWidths[wid];
                            ns.windows.push_back(SWindowSlot(wid, 1.0, std::nullopt));
                            rebuilt.push_back(std::move(ns));
                            placed.insert(wid);
                        }
                    }
                }
            }

            strips       = std::move(rebuilt);
            focusedStrip = strips.empty() ? 0 : std::min(focusedStrip, strips.size() - 1);
            transposed   = snap.transposed;
            mode         = snap.mode;
            alignX       = snap.alignX;
            offsetX      = snap.offsetX;
            savedFitH.reset();
            reorderPartitions();
            if (prevFocused)
                focusWindow(*prevFocused);
            return true;
        }

        bool deleteSpace(const std::string& slot) {
            const std::string key = slot.empty() ? "1" : slot;
            return spaces.erase(key) > 0;
        }

      private:
        size_t insertDetachedStrip(SStrip&& ns, ePin srcPin, size_t afterIdx) {
            auto [firstUnp, afterUnp] = unpinnedBounds();
            size_t dst                = afterIdx;
            if (srcPin == ePin::Beginning)
                dst = firstUnp;
            else if (srcPin == ePin::End)
                dst = afterUnp;
            dst = std::min(dst, strips.size());
            strips.insert(strips.begin() + static_cast<std::ptrdiff_t>(dst), std::move(ns));
            return dst;
        }

        static uint64_t slotFitKey(const SWindowSlot& slot) {
            return slot.tree.root ? slot.tree.root->nodeId : slot.id;
        }

        void saveFitHState(const std::string& tag) {
            if (savedFitH.has_value()) {
                savedFitH->tag = tag;
                return;
            }
            SFitHState s;
            s.tag     = tag;
            s.offsetX = offsetX;
            s.alignX  = alignX;
            for (const auto& st : strips) {
                if (!st.windows.empty())
                    s.widths[slotFitKey(st.windows[0])] = st.width;
            }
            savedFitH = std::move(s);
        }

        bool restoreFitHState() {
            if (!savedFitH.has_value())
                return false;
            for (auto& st : strips) {
                if (!st.windows.empty()) {
                    if (auto it = savedFitH->widths.find(slotFitKey(st.windows[0])); it != savedFitH->widths.end())
                        st.width = clampVal(it->second, cfg.minWidth, cfg.maxWidth);
                }
            }
            offsetX = savedFitH->offsetX;
            alignX  = savedFitH->alignX;
            savedFitH.reset();
            return true;
        }

        void saveFitVState(SStrip& st, const std::string& tag) {
            if (st.savedFitV.has_value()) {
                st.savedFitV->tag = tag;
                return;
            }
            SFitVState s;
            s.tag     = tag;
            s.offsetY = st.offsetY;
            s.alignY  = st.alignY;
            for (const auto& w : st.windows)
                s.heights[slotFitKey(w)] = w.height;
            st.savedFitV = std::move(s);
        }

        bool restoreFitVState(SStrip& st) {
            if (!st.savedFitV.has_value())
                return false;
            for (auto& w : st.windows) {
                if (auto it = st.savedFitV->heights.find(slotFitKey(w)); it != st.savedFitV->heights.end())
                    w.height = clampVal(it->second, cfg.minHeight, cfg.maxHeight);
            }
            st.offsetY = st.savedFitV->offsetY;
            st.alignY  = st.savedFitV->alignY;
            st.savedFitV.reset();
            return true;
        }

        bool fitPrimary(const std::string& sub, bool equal, double areaPrimary, double gaps) {
            if (sub == "restore") {
                restoreFitHState();
                return true;
            }
            const auto part = partitionStrips(areaPrimary);
            if (part.unpinned.empty())
                return true;

            if (sub == "active") {
                if (savedFitH && savedFitH->tag == "active") {
                    restoreFitHState();
                    return true;
                }
                auto& foc = strips[focusedStrip];
                if (foc.pin != ePin::None)
                    return true;
                saveFitHState("active");
                foc.width = clampVal(1.0, cfg.minWidth, cfg.maxWidth);
                alignX    = eAlign::Beginning;
                return true;
            }
            if (sub == "all") {
                if (savedFitH && savedFitH->tag == "all") {
                    restoreFitHState();
                    return true;
                }
                saveFitHState("all");
                std::vector<double> ws;
                for (const auto& it : part.unpinned)
                    ws.push_back(strips[it.idx].width);
                const auto res = rescaleValues(ws, cfg.minWidth, cfg.maxWidth, equal);
                for (size_t i = 0; i < part.unpinned.size(); ++i)
                    strips[part.unpinned[i].idx].width = res[i];
                offsetX = 0.0;
                alignX  = eAlign::Auto;
                return true;
            }
            if (sub == "visible") {
                const auto [_, positions] = unpinnedMetrics(part);
                const double viewStart    = offsetX;
                const double viewEnd      = viewStart + part.scrollSpan;
                const double margin       = std::max(gaps + 2.0, 16.0);
                std::vector<size_t> visIdx;
                std::vector<double> visVals;
                for (const auto& p : positions) {
                    const double overlap = std::min(p.pos + p.span, viewEnd) - std::max(p.pos, viewStart);
                    if (overlap > margin) {
                        visIdx.push_back(p.idx);
                        visVals.push_back(strips[p.idx].width);
                    }
                }
                if (visIdx.empty())
                    return true;
                saveFitHState("visible");
                const auto res = rescaleValues(visVals, cfg.minWidth, cfg.maxWidth, equal);
                for (size_t k = 0; k < visIdx.size(); ++k)
                    strips[visIdx[k]].width = res[k];
                double newOff = 0.0;
                for (const auto& it : part.unpinned) {
                    if (it.idx == visIdx.front())
                        break;
                    newOff += strips[it.idx].width * part.scrollSpan;
                }
                offsetX = newOff;
                alignX  = eAlign::Auto;
                return true;
            }
            if (sub == "toend" || sub == "tobeg" || sub == "tobeginning") {
                std::optional<size_t> focUi;
                for (size_t ui = 0; ui < part.unpinned.size(); ++ui) {
                    if (part.unpinned[ui].idx == focusedStrip) {
                        focUi = ui;
                        break;
                    }
                }
                if (!focUi)
                    return true;
                const size_t startUi = (sub == "toend") ? *focUi : 0;
                const size_t endUi   = (sub == "toend") ? (part.unpinned.size() - 1) : *focUi;
                std::vector<double> vals;
                for (size_t ui = startUi; ui <= endUi; ++ui)
                    vals.push_back(strips[part.unpinned[ui].idx].width);
                saveFitHState(sub);
                const auto res = rescaleValues(vals, cfg.minWidth, cfg.maxWidth, equal);
                for (size_t ui = startUi; ui <= endUi; ++ui)
                    strips[part.unpinned[ui].idx].width = res[ui - startUi];
                double newOff = 0.0;
                for (size_t ui = 0; ui < startUi; ++ui)
                    newOff += strips[part.unpinned[ui].idx].width * part.scrollSpan;
                offsetX = newOff;
                alignX  = eAlign::Auto;
                return true;
            }
            if (sub == "expand") {
                auto& foc = strips[focusedStrip];
                if (foc.pin != ePin::None)
                    return true;
                double sumOthers = 0.0;
                for (const auto& it : part.unpinned) {
                    if (it.idx != focusedStrip)
                        sumOthers += strips[it.idx].width;
                }
                saveFitHState("expand");
                foc.width = (sumOthers < 1.0) ? clampVal(1.0 - sumOthers, cfg.minWidth, cfg.maxWidth) : cfg.maxWidth;
                return true;
            }
            return false;
        }

        bool fitSecondary(const std::string& sub, bool equal, double areaSecondary, double gaps) {
            auto& st = strips[focusedStrip];
            if (st.windows.empty())
                return true;
            if (sub == "restore") {
                restoreFitVState(st);
                return true;
            }
            if (sub == "active") {
                if (st.savedFitV && st.savedFitV->tag == "active") {
                    restoreFitVState(st);
                    return true;
                }
                saveFitVState(st, "active");
                st.windows[st.focusIdx].height = clampVal(1.0, cfg.minHeight, cfg.maxHeight);
                st.alignY                      = eAlign::Beginning;
                return true;
            }
            if (sub == "all") {
                if (st.savedFitV && st.savedFitV->tag == "all") {
                    restoreFitVState(st);
                    return true;
                }
                saveFitVState(st, "all");
                std::vector<double> hs;
                for (const auto& w : st.windows)
                    hs.push_back(w.height);
                const auto res = rescaleValues(hs, cfg.minHeight, cfg.maxHeight, equal);
                for (size_t i = 0; i < st.windows.size(); ++i)
                    st.windows[i].height = res[i];
                st.offsetY = 0.0;
                st.alignY  = eAlign::Auto;
                return true;
            }
            if (sub == "visible") {
                const auto [_, posY]   = stripSecondaryMetrics(st, areaSecondary);
                const double viewStart = st.offsetY;
                const double viewEnd   = viewStart + areaSecondary;
                const double margin    = std::max(gaps + 2.0, 16.0);
                std::vector<size_t> visIdx;
                std::vector<double> visVals;
                for (const auto& p : posY) {
                    const double overlap = std::min(p.pos + p.span, viewEnd) - std::max(p.pos, viewStart);
                    if (overlap > margin) {
                        visIdx.push_back(p.idx);
                        visVals.push_back(st.windows[p.idx].height);
                    }
                }
                if (visIdx.empty())
                    return true;
                saveFitVState(st, "visible");
                const auto res = rescaleValues(visVals, cfg.minHeight, cfg.maxHeight, equal);
                for (size_t k = 0; k < visIdx.size(); ++k)
                    st.windows[visIdx[k]].height = res[k];
                double newOff = 0.0;
                for (size_t wi = 0; wi < visIdx.front(); ++wi)
                    newOff += st.windows[wi].height * areaSecondary;
                st.offsetY = newOff;
                st.alignY  = eAlign::Auto;
                return true;
            }
            if (sub == "toend" || sub == "tobeg" || sub == "tobeginning") {
                const size_t startWi = (sub == "toend") ? st.focusIdx : 0;
                const size_t endWi   = (sub == "toend") ? (st.windows.size() - 1) : st.focusIdx;
                std::vector<double> vals;
                for (size_t wi = startWi; wi <= endWi; ++wi)
                    vals.push_back(st.windows[wi].height);
                saveFitVState(st, sub);
                const auto res = rescaleValues(vals, cfg.minHeight, cfg.maxHeight, equal);
                for (size_t wi = startWi; wi <= endWi; ++wi)
                    st.windows[wi].height = res[wi - startWi];
                double newOff = 0.0;
                for (size_t wi = 0; wi < startWi; ++wi)
                    newOff += st.windows[wi].height * areaSecondary;
                st.offsetY = newOff;
                st.alignY  = eAlign::Auto;
                return true;
            }
            if (sub == "expand") {
                double sumOthers = 0.0;
                for (size_t wi = 0; wi < st.windows.size(); ++wi) {
                    if (wi != st.focusIdx)
                        sumOthers += st.windows[wi].height;
                }
                saveFitVState(st, "expand");
                st.windows[st.focusIdx].height = (sumOthers < 1.0) ? clampVal(1.0 - sumOthers, cfg.minHeight, cfg.maxHeight) : cfg.maxHeight;
                return true;
            }
            return false;
        }
    };

} // namespace Papyrus
