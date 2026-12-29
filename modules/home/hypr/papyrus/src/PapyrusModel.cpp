#include "PapyrusModel.hpp"

#include <algorithm>
#include <cmath>
#include <limits>
#include <sstream>
#include <unordered_set>

namespace __attribute__((visibility("hidden"))) Papyrus {

    namespace {
        struct SFitAxisItem {
            uint64_t key     = 0;
            double*  sizePtr = nullptr;
            double   pos     = 0.0;
            double   span    = 0.0;
        };

        void saveFitAxisState(std::optional<SFitState>& savedFit, const std::string& tag, double curOffset, eAlign curAlign, const std::vector<SFitAxisItem>& items) {
            if (savedFit.has_value()) {
                savedFit->tag = tag;
                return;
            }
            SFitState st;
            st.tag    = tag;
            st.offset = curOffset;
            st.align  = curAlign;
            for (const auto& item : items)
                st.sizes[item.key] = *item.sizePtr;
            savedFit = std::move(st);
        }

        bool restoreFitAxisState(std::optional<SFitState>& savedFit, double& offsetRef, eAlign& alignRef, const std::vector<SFitAxisItem>& items, double minVal, double maxVal) {
            if (!savedFit.has_value())
                return false;
            for (const auto& item : items) {
                if (auto it = savedFit->sizes.find(item.key); it != savedFit->sizes.end())
                    *item.sizePtr = CPapyrusModel::clampVal(it->second, minVal, maxVal);
            }
            offsetRef = savedFit->offset;
            alignRef  = savedFit->align;
            savedFit.reset();
            return true;
        }

        bool fitAxis(const std::string& normSub, bool equal, double viewSpan, double gaps, double minVal, double maxVal, std::vector<SFitAxisItem>& items,
                     std::optional<size_t> focusedItemIdx, std::optional<SFitState>& savedFit, double& offsetRef, eAlign& alignRef) {
            if (normSub == "restore") {
                restoreFitAxisState(savedFit, offsetRef, alignRef, items, minVal, maxVal);
                return true;
            }
            if (items.empty())
                return true;

            if (savedFit && savedFit->tag == normSub) {
                restoreFitAxisState(savedFit, offsetRef, alignRef, items, minVal, maxVal);
                return true;
            }

            if (normSub == "active") {
                if (!focusedItemIdx)
                    return true;
                saveFitAxisState(savedFit, "active", offsetRef, alignRef, items);
                *items[*focusedItemIdx].sizePtr = CPapyrusModel::clampVal(1.0, minVal, maxVal);
                alignRef                        = eAlign::Beginning;
                return true;
            }

            if (normSub == "all") {
                saveFitAxisState(savedFit, "all", offsetRef, alignRef, items);
                std::vector<double> vals;
                vals.reserve(items.size());
                for (const auto& it : items)
                    vals.push_back(*it.sizePtr);
                const auto res = CPapyrusModel::rescaleValues(vals, minVal, maxVal, equal);
                for (size_t i = 0; i < items.size(); ++i)
                    *items[i].sizePtr = res[i];
                offsetRef = 0.0;
                alignRef  = eAlign::Auto;
                return true;
            }

            if (normSub == "visible") {
                const double        viewStart = offsetRef;
                const double        viewEnd   = viewStart + viewSpan;
                const double        margin    = std::max(gaps + 2.0, 16.0);
                std::vector<size_t> visIdx;
                std::vector<double> visVals;
                for (size_t i = 0; i < items.size(); ++i) {
                    const double overlap = std::min(items[i].pos + items[i].span, viewEnd) - std::max(items[i].pos, viewStart);
                    if (overlap > margin) {
                        visIdx.push_back(i);
                        visVals.push_back(*items[i].sizePtr);
                    }
                }
                if (visIdx.empty())
                    return true;
                saveFitAxisState(savedFit, "visible", offsetRef, alignRef, items);
                const auto res = CPapyrusModel::rescaleValues(visVals, minVal, maxVal, equal);
                for (size_t k = 0; k < visIdx.size(); ++k)
                    *items[visIdx[k]].sizePtr = res[k];
                double newOff = 0.0;
                for (size_t i = 0; i < visIdx.front(); ++i)
                    newOff += (*items[i].sizePtr) * viewSpan;
                offsetRef = newOff;
                alignRef  = eAlign::Auto;
                return true;
            }

            if (normSub == "toend" || normSub == "tobeg") {
                if (!focusedItemIdx)
                    return true;
                const size_t        startI = (normSub == "toend") ? *focusedItemIdx : 0;
                const size_t        endI   = (normSub == "toend") ? (items.size() - 1) : *focusedItemIdx;
                std::vector<double> vals;
                vals.reserve(endI - startI + 1);
                for (size_t i = startI; i <= endI; ++i)
                    vals.push_back(*items[i].sizePtr);
                saveFitAxisState(savedFit, normSub, offsetRef, alignRef, items);
                const auto res = CPapyrusModel::rescaleValues(vals, minVal, maxVal, equal);
                for (size_t i = startI; i <= endI; ++i)
                    *items[i].sizePtr = res[i - startI];
                double newOff = 0.0;
                for (size_t i = 0; i < startI; ++i)
                    newOff += (*items[i].sizePtr) * viewSpan;
                offsetRef = newOff;
                alignRef  = eAlign::Auto;
                return true;
            }

            if (normSub == "expand") {
                if (!focusedItemIdx)
                    return true;
                double sumOthers = 0.0;
                for (size_t i = 0; i < items.size(); ++i) {
                    if (i != *focusedItemIdx)
                        sumOthers += *items[i].sizePtr;
                }
                saveFitAxisState(savedFit, "expand", offsetRef, alignRef, items);
                *items[*focusedItemIdx].sizePtr = (sumOthers < 1.0) ? CPapyrusModel::clampVal(1.0 - sumOthers, minVal, maxVal) : maxVal;
                return true;
            }

            return false;
        }
    } // namespace

    uint64_t allocFitSlotId() {
        static uint64_t counter = 1;
        return counter++;
    }

    SWindowSlot::SWindowSlot() : fitSlotId(allocFitSlotId()) {}

    SWindowSlot::SWindowSlot(uint64_t winId, double h, std::optional<double> savedH) :
        id(winId), fitSlotId(allocFitSlotId()), height(h), savedToggleH(savedH), tree(CPapyrusTree::fromSingleWindow(winId)) {}

    SWindowSlot SWindowSlot::fromNode(std::unique_ptr<SNode> node, double h) {
        SWindowSlot s;
        s.height    = h;
        s.tree.root = std::move(node);
        if (s.tree.root)
            s.tree.root->parent = nullptr;
        s.syncId();
        return s;
    }

    void SWindowSlot::syncId() {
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

    CPapyrusModel::CPapyrusModel(const SModelConfig& c, eWorkspaceMode wm) : cfg(c), workspaceMode(wm), m_locIndexMode(wm) {
        mode.centerHoriz              = cfg.centerHorizIfFits;
        mode.centerVert               = cfg.centerVertIfFits;
        rootTree.rootIsFixedContainer = true;
    }

    double CPapyrusModel::clampVal(double v, double lo, double hi) {
        return std::max(lo, std::min(hi, v));
    }

    std::vector<double> CPapyrusModel::rescaleValues(const std::vector<double>& vals, double minVal, double maxVal, bool equalMode) {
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

    double CPapyrusModel::cyclePreset(double cur, const std::vector<double>& presets, double minVal, double maxVal, bool forward, bool wrap) {
        if (presets.empty())
            return clampVal(cur, minVal, maxVal);

        std::vector<double> eff;
        eff.reserve(presets.size());
        constexpr double kEps = 1e-3;
        for (double v : presets) {
            if (!std::isfinite(v))
                continue;
            const double clamped = clampVal(v, minVal, maxVal);
            bool         dup     = false;
            for (double existing : eff) {
                if (std::abs(existing - clamped) < kEps) {
                    dup = true;
                    break;
                }
            }
            if (!dup)
                eff.push_back(clamped);
        }
        if (eff.empty())
            return clampVal(cur, minVal, maxVal);
        if (eff.size() == 1)
            return eff[0];

        std::optional<size_t> matched;
        for (size_t i = 0; i < eff.size(); ++i) {
            if (std::abs(eff[i] - cur) < kEps) {
                matched = i;
                break;
            }
        }
        if (matched) {
            if (forward) {
                if (*matched + 1 < eff.size())
                    return eff[*matched + 1];
                return wrap ? eff.front() : eff.back();
            }
            if (*matched > 0)
                return eff[*matched - 1];
            return wrap ? eff.back() : eff.front();
        }

        // Off-preset: step directionally to nearest strictly larger/smaller clamped preset.
        if (forward) {
            double best   = std::numeric_limits<double>::infinity();
            double minP   = eff[0];
            double maxP   = eff[0];
            for (double v : eff) {
                minP = std::min(minP, v);
                maxP = std::max(maxP, v);
                if (v > cur + kEps && v < best)
                    best = v;
            }
            return std::isfinite(best) ? best : (wrap ? minP : maxP);
        }

        double best = -std::numeric_limits<double>::infinity();
        double minP = eff[0];
        double maxP = eff[0];
        for (double v : eff) {
            minP = std::min(minP, v);
            maxP = std::max(maxP, v);
            if (v < cur - kEps && v > best)
                best = v;
        }
        return std::isfinite(best) ? best : (wrap ? maxP : minP);
    }

    eTreeInsertPos CPapyrusModel::toTreeInsertPos(eInsertPos p) {
        switch (p) {
            case eInsertPos::Before: return eTreeInsertPos::Before;
            case eInsertPos::Beg: return eTreeInsertPos::Beg;
            case eInsertPos::End: return eTreeInsertPos::End;
            case eInsertPos::After:
            default: return eTreeInsertPos::After;
        }
    }

    void CPapyrusModel::indexSubtree(const SNode* n, size_t si, size_t wi, std::unordered_map<uint64_t, SWindowLoc>& out) {
        if (!n)
            return;
        if (n->isWindow()) {
            if (n->windowId != 0)
                out[n->windowId] = {si, wi};
            return;
        }
        for (const auto& ch : n->children)
            indexSubtree(ch.get(), si, wi, out);
    }

    void CPapyrusModel::ensureIndex() const {
        if (!m_locIndexDirty && m_locIndexMode == workspaceMode)
            return;
        m_locIndex.clear();
        m_locIndexMode = workspaceMode;
        if (isTreeMode()) {
            indexSubtree(rootTree.root.get(), 0, 0, m_locIndex);
        } else {
            for (size_t si = 0; si < strips.size(); ++si) {
                for (size_t wi = 0; wi < strips[si].windows.size(); ++wi)
                    indexSubtree(strips[si].windows[wi].tree.root.get(), si, wi, m_locIndex);
            }
        }
        m_locIndexDirty = false;
    }

    bool CPapyrusModel::empty() const {
        if (isTreeMode())
            return rootTree.empty();
        return strips.empty();
    }

    size_t CPapyrusModel::windowCount() const {
        if (isTreeMode())
            return rootTree.windowCount();
        size_t c = 0;
        for (const auto& s : strips) {
            for (const auto& sl : s.windows)
                c += sl.tree.windowCount();
        }
        return c;
    }

    std::vector<uint64_t> CPapyrusModel::collectAllWindows() const {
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

    CPapyrusTree* CPapyrusModel::activeTree() {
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

    const CPapyrusTree* CPapyrusModel::activeTreeConst() const {
        if (isTreeMode())
            return &rootTree;
        if (strips.empty())
            return nullptr;
        const auto& st = strips[std::min(focusedStrip, strips.size() - 1)];
        if (st.windows.empty())
            return nullptr;
        return &st.windows[std::min(st.focusIdx, st.windows.size() - 1)].tree;
    }

    void CPapyrusModel::syncActiveSlotId() {
        if (isTreeMode() || strips.empty())
            return;
        focusedStrip = std::min(focusedStrip, strips.size() - 1);
        auto& st     = strips[focusedStrip];
        if (!st.windows.empty()) {
            st.focusIdx = std::min(st.focusIdx, st.windows.size() - 1);
            st.windows[st.focusIdx].syncId();
        }
    }

    std::optional<std::pair<size_t, size_t>> CPapyrusModel::findWindow(uint64_t id) const {
        if (id == 0)
            return std::nullopt;
        ensureIndex();
        if (auto it = m_locIndex.find(id); it != m_locIndex.end())
            return std::make_pair(it->second.stripIdx, it->second.slotIdx);
        return std::nullopt;
    }

    std::optional<uint64_t> CPapyrusModel::focusedWindowId() const {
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
        const size_t wi = std::min(st.focusIdx, st.windows.size() - 1);
        const auto&  sl = st.windows[wi];
        if (sl.tree.focusedWindowId != 0 && sl.tree.containsWindow(sl.tree.focusedWindowId))
            return sl.tree.focusedWindowId;
        return sl.id != 0 ? std::optional<uint64_t>(sl.id) : std::nullopt;
    }

    std::vector<uint64_t> CPapyrusModel::collectActiveNodeWindows() const {
        std::vector<uint64_t> out;
        if (const CPapyrusTree* t = activeTreeConst()) {
            if (const SNode* n = t->activeNode())
                CPapyrusTree::collectSubtreeWindows(n, out);
        }
        return out;
    }

    bool CPapyrusModel::hasRaisedGroupFocus() const {
        const CPapyrusTree* t = activeTreeConst();
        return t != nullptr && t->raisedNodeId != 0 && t->findNodeById(t->raisedNodeId) != nullptr;
    }

    void CPapyrusModel::pushFocusRing(uint64_t id) {
        if (id == 0)
            return;
        auto it = std::find(focusRing.begin(), focusRing.end(), id);
        if (it != focusRing.end())
            focusRing.erase(it);
        focusRing.push_back(id);
        const size_t limit = std::max<size_t>(1, cfg.focusRingLimit);
        while (focusRing.size() > limit)
            focusRing.erase(focusRing.begin());
        focusRingCursor = focusRing.empty() ? 0 : focusRing.size() - 1;
    }

    void CPapyrusModel::removeFromFocusRing(uint64_t id) {
        auto it = std::find(focusRing.begin(), focusRing.end(), id);
        if (it != focusRing.end())
            focusRing.erase(it);
        if (focusRing.empty())
            focusRingCursor = 0;
        else if (focusRingCursor >= focusRing.size())
            focusRingCursor = focusRing.size() - 1;
    }

    std::optional<uint64_t> CPapyrusModel::focusRingStep(const std::string& op) {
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

    std::pair<size_t, size_t> CPapyrusModel::unpinnedBounds() const {
        size_t first = 0;
        while (first < strips.size() && strips[first].pin == ePin::Beginning)
            ++first;
        size_t after = first;
        while (after < strips.size() && strips[after].pin == ePin::None)
            ++after;
        return {first, after};
    }

    void CPapyrusModel::reorderPartitions() {
        if (strips.empty()) {
            focusedStrip = 0;
            invalidateIndex();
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

        invalidateIndex();
        if (focusedId) {
            if (auto loc = findWindow(*focusedId)) {
                focusedStrip = loc->first;
                return;
            }
        }
        focusedStrip = std::min(focusedStrip, strips.size() - 1);
    }

    void CPapyrusModel::setFocusedStrip(size_t newIdx) {
        if (strips.empty()) {
            focusedStrip = 0;
            return;
        }
        newIdx = std::min(newIdx, strips.size() - 1);
        if (newIdx != focusedStrip && cfg.alignResetAuto)
            alignX = eAlign::Auto;
        focusedStrip = newIdx;
    }

    bool CPapyrusModel::focusWindowImpl(uint64_t id, bool recordFocusRing, bool resetAlign, bool preserveVerticalScroll) {
        if (isTreeMode()) {
            const bool changed = rootTree.focusWindow(id);
            if (recordFocusRing && rootTree.containsWindow(id))
                pushFocusRing(id);
            return changed;
        }
        auto loc = findWindow(id);
        if (!loc)
            return false;
        const bool changedStrip = (loc->first != focusedStrip);
        const bool changedRow   = (loc->second != strips[loc->first].focusIdx);
        if (resetAlign && changedStrip && cfg.alignResetAuto)
            alignX = eAlign::Auto;
        if (resetAlign && changedRow && cfg.alignResetAuto && !preserveVerticalScroll)
            strips[loc->first].alignY = eAlign::Auto;
        if (preserveVerticalScroll && !transposed && strips[loc->first].windows.size() > 1)
            strips[loc->first].manualOffsetY = true;
        focusedStrip                = loc->first;
        strips[loc->first].focusIdx = loc->second;
        const bool changedTree      = strips[loc->first].windows[loc->second].tree.focusWindow(id);
        strips[loc->first].windows[loc->second].syncId();
        if (recordFocusRing)
            pushFocusRing(id);
        return changedStrip || changedRow || changedTree;
    }

    bool CPapyrusModel::focusWindow(uint64_t id, bool recordFocusRing, bool preserveVerticalScroll) {
        return focusWindowImpl(id, recordFocusRing, true, preserveVerticalScroll);
    }

    void CPapyrusModel::applyAutoFitPolicy() {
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
                st.manualOffsetY     = false;
            } else if (st.windows.size() > 1) {
                std::vector<double> hs;
                for (const auto& w : st.windows)
                    hs.push_back(w.height);
                const auto res = rescaleValues(hs, cfg.minHeight, cfg.maxHeight, equal);
                for (size_t j = 0; j < st.windows.size(); ++j)
                    st.windows[j].height = res[j];
                st.offsetY       = 0.0;
                st.manualOffsetY = false;
            }
        }
    }

    void CPapyrusModel::insertWindow(uint64_t id, std::optional<size_t> forcedStrip, std::optional<size_t> forcedRow) {
        if (id == 0 || findWindow(id).has_value())
            return;

        if (isTreeMode()) {
            const bool wasEmpty = rootTree.empty();
            rootTree.insertWindow(id, cfg.tree, cfg.tree.autotileEnable, mode.focusOnOpen, toTreeInsertPos(mode.insertPos));
            invalidateIndex();
            if (mode.focusOnOpen || wasEmpty)
                pushFocusRing(id);
            return;
        }

        if (!forcedStrip.has_value() && !forcedRow.has_value() && !strips.empty()) {
            focusedStrip = std::min(focusedStrip, strips.size() - 1);
            auto& curSt  = strips[focusedStrip];
            if (!curSt.windows.empty()) {
                curSt.focusIdx         = std::min(curSt.focusIdx, curSt.windows.size() - 1);
                auto&      curSlot     = curSt.windows[curSt.focusIdx];
                const bool intoGroup   = curSlot.tree.wantsNewWindowInSubtree(false);
                const bool autoBareCol = (!mode.insertVertical && curSlot.tree.shouldAutotileBareScrollingRoot(cfg.tree));
                if (intoGroup || autoBareCol) {
                    curSlot.tree.insertWindow(id, cfg.tree, cfg.tree.autotileEnable, mode.focusOnOpen, toTreeInsertPos(mode.insertPos));
                    curSlot.syncId();
                    invalidateIndex();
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
            st.manualOffsetY = false;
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
            cur.windows.insert(cur.windows.begin() + static_cast<std::ptrdiff_t>(pos), SWindowSlot(id, clampVal(cfg.defaultHeight, cfg.minHeight, cfg.maxHeight), std::nullopt));
            cur.savedFitV.reset();
            if (mode.focusOnOpen) {
                cur.manualOffsetY = false;
                cur.focusIdx      = pos;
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

        invalidateIndex();
        reorderPartitions();
        applyAutoFitPolicy();
        if (mode.focusOnOpen || wasEmpty)
            pushFocusRing(id);
    }

    std::optional<uint64_t> CPapyrusModel::removeWindow(uint64_t id) {
        removeFromFocusRing(id);
        if (isTreeMode()) {
            auto res = rootTree.removeWindow(id, cfg.tree);
            invalidateIndex();
            return res;
        }

        auto loc = findWindow(id);
        if (!loc)
            return focusedWindowId();

        const size_t si   = loc->first;
        const size_t wi   = loc->second;
        auto&        st   = strips[si];
        st.manualOffsetY  = false;
        auto&        slot = st.windows[wi];
        slot.tree.removeWindow(id, cfg.tree);
        slot.syncId();

        if (!slot.tree.empty()) {
            invalidateIndex();
            return focusedWindowId();
        }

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
                invalidateIndex();
                return std::nullopt;
            }
            if (si < focusedStrip)
                --focusedStrip;
            else if (focusedStrip >= strips.size())
                focusedStrip = strips.size() - 1;
        }

        invalidateIndex();
        applyAutoFitPolicy();
        return focusedWindowId();
    }

    std::optional<uint64_t> CPapyrusModel::getNextCandidate(uint64_t oldId) const {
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

    bool CPapyrusModel::makeGroup(const std::string& layoutStr, bool toggle, eEphemeralArg ephArg) {
        CPapyrusTree* t = activeTree();
        if (!t)
            return false;
        const bool ok = t->makeGroup(layoutStr, toggle, ephArg);
        syncActiveSlotId();
        return ok;
    }

    bool CPapyrusModel::changeGroup(const std::string& op) {
        CPapyrusTree* t = activeTree();
        if (!t)
            return false;
        const bool ok = t->changeGroup(op);
        syncActiveSlotId();
        return ok;
    }

    bool CPapyrusModel::setEphemeral(const std::string& arg) {
        CPapyrusTree* t = activeTree();
        if (!t)
            return false;
        const bool ok = t->setEphemeral(arg, cfg.tree);
        syncActiveSlotId();
        return ok;
    }

    bool CPapyrusModel::setTabLock(eTabLockOp op) {
        CPapyrusTree* t = activeTree();
        return t ? t->setTabLock(op) : false;
    }

    bool CPapyrusModel::isActiveTabLocked() const {
        const CPapyrusTree* t = activeTreeConst();
        return t ? t->isActiveTabLocked() : false;
    }

    bool CPapyrusModel::changeFocus(const std::string& op) {
        CPapyrusTree* t = activeTree();
        return t ? t->changeFocus(op) : false;
    }

    std::optional<uint64_t> CPapyrusModel::focusTab(const std::string& dir, std::optional<int> oneBasedIndex, bool wrap, uint64_t explicitGroupNodeId,
                                                    bool preserveVerticalScroll) {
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
                            if (changedRow && cfg.alignResetAuto && !preserveVerticalScroll)
                                strips[si].alignY = eAlign::Auto;
                            if (preserveVerticalScroll && !transposed && strips[si].windows.size() > 1)
                                strips[si].manualOffsetY = true;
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

    bool CPapyrusModel::equalize(bool recursive) {
        if (isTreeMode())
            return rootTree.equalize(recursive);
        if (strips.empty())
            return false;
        if (!recursive) {
            if (CPapyrusTree* t = activeTree()) {
                if (t->equalize(false))
                    return true;
            }
            auto& st = strips[std::min(focusedStrip, strips.size() - 1)];
            if (st.windows.size() > 1) {
                const double h = clampVal(1.0 / static_cast<double>(st.windows.size()), cfg.minHeight, cfg.maxHeight);
                for (auto& sl : st.windows)
                    sl.height = h;
                st.offsetY       = 0.0;
                st.manualOffsetY = false;
                return true;
            }
            return false;
        }
        for (auto& st : strips) {
            for (auto& sl : st.windows)
                sl.tree.equalize(true);
            if (st.windows.size() > 1) {
                const double h = clampVal(1.0 / static_cast<double>(st.windows.size()), cfg.minHeight, cfg.maxHeight);
                for (auto& sl : st.windows)
                    sl.height = h;
                st.offsetY       = 0.0;
                st.manualOffsetY = false;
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

    bool CPapyrusModel::expand(const std::string& op) {
        CPapyrusTree* t = activeTree();
        return t ? t->expand(op) : false;
    }

    std::string CPapyrusModel::debugNodes() const {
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

    SPartitionResult CPapyrusModel::partitionStrips(double areaPrimary) const {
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

    std::pair<double, std::vector<CPapyrusModel::SSpanPos>> CPapyrusModel::unpinnedMetrics(const SPartitionResult& part) const {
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

    std::pair<double, std::vector<CPapyrusModel::SSpanPos>> CPapyrusModel::stripSecondaryMetrics(const SStrip& st, double areaSecondary) {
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

    double CPapyrusModel::solveCamera1D(double curOff, double tapeSpan, double viewSpan, double itemPos, double itemSpan, eAlign alignArg, bool centerIfFits, bool holdCamera,
                                        double gaps) {
        const double maxOff = std::max(0.0, tapeSpan - viewSpan);
        if (holdCamera) {
            if (tapeSpan <= viewSpan)
                return clampVal(curOff, -(viewSpan - tapeSpan), 0.0);
            return clampVal(curOff, 0.0, maxOff);
        }
        if (tapeSpan <= viewSpan) {
            const double slack = viewSpan - tapeSpan;
            switch (alignArg) {
                case eAlign::Beginning: return 0.0;
                case eAlign::End: return -slack;
                case eAlign::Center: return -(slack * 0.5);
                case eAlign::Auto:
                default: return centerIfFits ? -(slack * 0.5) : 0.0;
            }
        }
        const double cur = clampVal(curOff, 0.0, maxOff);
        double       nxt = cur;
        switch (alignArg) {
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

    std::unordered_map<uint64_t, SPlacement> CPapyrusModel::computeDetailedPlacements(const SRect& workArea, const SGaps& innerGaps, bool holdCamera, bool buildTabBars) {
        std::unordered_map<uint64_t, SPlacement> out;
        lastTabBars.clear();
        lastRaisedNodeRect.reset();

        if (workArea.w <= 1.0 || workArea.h <= 1.0)
            return out;

        std::vector<STabBarLayout>* tabBarsPtr = buildTabBars ? &lastTabBars : nullptr;

        if (isTreeMode()) {
            if (rootTree.empty())
                return out;
            rootTree.computePlacements(workArea, false, false, false, false, innerGaps, cfg.tree, true, out, tabBarsPtr);
            lastRaisedNodeRect = rootTree.raisedNodeRect();
            return out;
        }

        if (strips.empty())
            return out;

        focusedStrip             = std::min(focusedStrip, strips.size() - 1);
        const double areaPrimary = transposed ? workArea.h : workArea.w;
        const double areaSec     = transposed ? workArea.w : workArea.h;
        const double primaryGap  = std::max(0.0, transposed ? (innerGaps.top + innerGaps.bottom) * 0.5 : (innerGaps.left + innerGaps.right) * 0.5);
        const double secGap      = std::max(0.0, transposed ? (innerGaps.left + innerGaps.right) * 0.5 : (innerGaps.top + innerGaps.bottom) * 0.5);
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
                offsetX = solveCamera1D(offsetX, tapeSpan, part.scrollSpan, focusedPos->pos, focusedPos->span, alignX, mode.centerHoriz, locked, primaryGap);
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
            if (tapeY <= areaSec + 1.0) {
                st.manualOffsetY = false;
                st.offsetY       = solveCamera1D(st.offsetY, tapeY, areaSec, focY.pos, focY.span, st.alignY, mode.centerVert, locked, secGap);
            } else if (st.manualOffsetY && !locked) {
                const double maxOffY = std::max(0.0, tapeY - areaSec);
                st.offsetY           = clampVal(st.offsetY, 0.0, maxOffY);
                const double visTop  = std::max(st.offsetY, focY.pos);
                const double visBot  = std::min(st.offsetY + areaSec, focY.pos + focY.span);
                if (visBot - visTop <= 0.5) {
                    st.manualOffsetY = false;
                    st.offsetY       = solveCamera1D(st.offsetY, tapeY, areaSec, focY.pos, focY.span, st.alignY, mode.centerVert, false, secGap);
                }
            } else {
                st.offsetY = solveCamera1D(st.offsetY, tapeY, areaSec, focY.pos, focY.span, st.alignY, mode.centerVert, locked, secGap);
            }
        }

        const size_t totalVis = part.pinnedStart.size() + part.unpinned.size() + part.pinnedEnd.size();
        const size_t nStart   = part.pinnedStart.size();
        const size_t nUnp     = part.unpinned.size();

        auto placeStrip = [&](size_t stripIdx, size_t logicalIdx, double pStart, double pSpan, bool clipToUnpinnedSpan) {
            const auto&  st             = strips[stripIdx];
            const bool   hasPrevPrimary = (logicalIdx > 0);
            const bool   hasNextPrimary = (logicalIdx + 1 < totalVis);
            const size_t barsBefore     = lastTabBars.size();

            const size_t nWin = st.windows.size();
            if (transposed) {
                const double y = workArea.y + pStart;
                const double h = pSpan;
                double       x = workArea.x - st.offsetY;
                for (size_t wi = 0; wi < nWin; ++wi) {
                    const auto&  slot      = st.windows[wi];
                    const double ww        = workArea.w * slot.height;
                    const bool   isFocSlot = (stripIdx == focusedStrip && wi == st.focusIdx);
                    slot.tree.computePlacements({x, y, ww, h}, (wi > 0), (wi + 1 < nWin), hasPrevPrimary, hasNextPrimary, innerGaps, cfg.tree, isFocSlot, out, tabBarsPtr);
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
                    slot.tree.computePlacements({x, y, w, wh}, hasPrevPrimary, hasNextPrimary, (wi > 0), (wi + 1 < nWin), innerGaps, cfg.tree, isFocSlot, out, tabBarsPtr);
                    if (isFocSlot)
                        lastRaisedNodeRect = slot.tree.raisedNodeRect();
                    y += wh;
                }
            }

            // Clip/cull unpinned tab bars scrolled under pinnedStart/pinnedEnd in BOTH normal and transposed modes,
            // preserving STabSegment::childIndex on every surviving segment.
            if (buildTabBars && clipToUnpinnedSpan && !holdCamera && lastTabBars.size() > barsBefore) {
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
                    } else {
                        const double cl0 = std::max(b0, viewMin);
                        const double cl1 = std::min(b1, viewMax);
                        if (cl1 - cl0 <= 1.0) {
                            it = lastTabBars.erase(it);
                            continue;
                        }
                        it->barRect.y = cl0;
                        it->barRect.h = cl1 - cl0;
                        for (auto& seg : it->segments) {
                            seg.rect.y = cl0;
                            seg.rect.h = cl1 - cl0;
                        }
                    }
                    ++it;
                }
            }
        };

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

    std::unordered_map<uint64_t, SPlacement> CPapyrusModel::computeDetailedPlacements(const SRect& workArea, double gaps, bool holdCamera, bool buildTabBars) {
        return computeDetailedPlacements(workArea, SGaps::uniform(gaps), holdCamera, buildTabBars);
    }

    std::unordered_map<uint64_t, SRect> CPapyrusModel::computePlacements(const SRect& workArea, double gaps, bool holdCamera) {
        const auto                          detailed = computeDetailedPlacements(workArea, gaps, holdCamera, true);
        std::unordered_map<uint64_t, SRect> out;
        out.reserve(detailed.size());
        for (const auto& [id, p] : detailed)
            out[id] = p.rect;
        return out;
    }

    SRect CPapyrusModel::predictNextSize(const SRect& workArea) const {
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

    std::optional<uint64_t> CPapyrusModel::focusDir(const std::string& dir, bool visibleOnly) {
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
                        st.manualOffsetY = false;
                        st.focusIdx      = static_cast<size_t>(nxt);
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

    std::optional<uint64_t> CPapyrusModel::focusVerticalWrapped(bool down, bool visibleOnly) {
        if (isTreeMode() || strips.empty())
            return std::nullopt;
        const std::string dir         = down ? "d" : "u";
        const auto        prevFocused = focusedWindowId();

        if (CPapyrusTree* t = activeTree()) {
            if (auto inner = t->moveFocus(dir, visibleOnly); inner.has_value()) {
                syncActiveSlotId();
                pushFocusRing(*inner);
                return inner;
            }
        }

        auto&     st = strips[std::min(focusedStrip, strips.size() - 1)];
        const int n  = static_cast<int>(st.windows.size());
        if (n <= 1)
            return std::nullopt;

        const int step = down ? 1 : -1;
        const int nxt  = ((static_cast<int>(st.focusIdx) + step) % n + n) % n;
        if (static_cast<size_t>(nxt) == st.focusIdx)
            return std::nullopt;

        if (CPapyrusTree* oldT = activeTree())
            oldT->clearRaisedFocus();
        if (cfg.alignResetAuto)
            st.alignY = eAlign::Auto;
        st.manualOffsetY = false;
        st.focusIdx      = static_cast<size_t>(nxt);
        st.windows[st.focusIdx].tree.focusFromEntryEdge(dir);
        st.windows[st.focusIdx].syncId();
        auto id = focusedWindowId();
        if (id == prevFocused)
            return std::nullopt;
        if (id)
            pushFocusRing(*id);
        return id;
    }

    bool CPapyrusModel::hasScrollableVerticalStack(double areaH) const {
        if (isTreeMode() || transposed || strips.empty() || areaH <= 1.0)
            return false;
        const auto& st = strips[std::min(focusedStrip, strips.size() - 1)];
        if (st.windows.size() <= 1)
            return false;
        const auto [tapeY, _] = stripSecondaryMetrics(st, areaH);
        return (tapeY - areaH) > 1.0;
    }

    bool CPapyrusModel::hasInnerVerticalSplitStep(bool down, bool visibleOnly) const {
        const CPapyrusTree* t = activeTreeConst();
        if (!t || t->isSingleBareWindow())
            return false;
        const SNode* cur = t->activeNode();
        if (!cur)
            return false;
        (void)visibleOnly;
        for (const SNode* p = cur->parent; p != nullptr; cur = p, p = p->parent) {
            if (p->layout != eGroupLayout::SplitV || p->children.size() <= 1)
                continue;
            for (size_t i = 0; i < p->children.size(); ++i) {
                if (p->children[i].get() == cur) {
                    if (down ? (i + 1 < p->children.size()) : (i > 0))
                        return true;
                    break;
                }
            }
        }
        return false;
    }

    std::pair<double, double> CPapyrusModel::activeVerticalScrollBounds(double areaH) const {
        if (!hasScrollableVerticalStack(areaH))
            return {0.0, 0.0};
        const auto& st        = strips[std::min(focusedStrip, strips.size() - 1)];
        const auto [tapeY, _] = stripSecondaryMetrics(st, areaH);
        const double maxOffY  = std::max(0.0, tapeY - areaH);
        return {clampVal(st.offsetY, 0.0, maxOffY), maxOffY};
    }

    double CPapyrusModel::verticalVisibleOverlap(uint64_t id, double areaH) const {
        if (isTreeMode() || transposed || areaH <= 1.0)
            return areaH;
        const auto loc = findWindow(id);
        if (!loc || loc->first >= strips.size())
            return 0.0;
        const auto& st = strips[loc->first];
        if (loc->second >= st.windows.size())
            return 0.0;
        if (st.windows.size() <= 1)
            return areaH;
        const auto [tapeY, posY] = stripSecondaryMetrics(st, areaH);
        const auto& slotPos      = posY[loc->second];
        if (tapeY <= areaH + 1.0)
            return slotPos.span;
        const double maxOffY = std::max(0.0, tapeY - areaH);
        const double offY    = clampVal(st.offsetY, 0.0, maxOffY);
        const double visTop  = std::max(offY, slotPos.pos);
        const double visBot  = std::min(offY + areaH, slotPos.pos + slotPos.span);
        return std::max(0.0, visBot - visTop);
    }

    bool CPapyrusModel::isPointInOffscreenVerticalGap(double px, double py, const SRect& workArea) const {
        if (isTreeMode() || transposed || strips.empty() || workArea.w <= 1.0 || workArea.h <= 1.0)
            return false;
        const bool aboveWorkArea = (py < workArea.y);
        const bool belowWorkArea = (py >= workArea.y + workArea.h);
        if (!aboveWorkArea && !belowWorkArea)
            return false;

        // Clamp X into workArea so outer-corner BORDER_GRAB_AREA bleeds map cleanly to the adjacent edge strip.
        const double queryX = clampVal(px, workArea.x, workArea.x + workArea.w - 1e-3);
        const auto   part   = partitionStrips(workArea.w);

        auto stripOverflowsAtEdge = [&](size_t stripIdx) -> bool {
            const auto& st = strips[stripIdx];
            if (st.windows.size() <= 1)
                return false;
            const auto [tapeY, _] = stripSecondaryMetrics(st, workArea.h);
            if (tapeY <= workArea.h + 1.0)
                return false;
            const double maxOffY = std::max(0.0, tapeY - workArea.h);
            const double offY    = clampVal(st.offsetY, 0.0, maxOffY);
            return aboveWorkArea ? (offY > 0.5) : (offY < maxOffY - 0.5);
        };

        double cur = workArea.x;
        for (const auto& item : part.pinnedStart) {
            const double span = item.size * workArea.w;
            if (queryX >= cur && queryX < cur + span)
                return stripOverflowsAtEdge(item.idx);
            cur += span;
        }

        double endCur = workArea.x + workArea.w - part.endPx;
        for (const auto& item : part.pinnedEnd) {
            const double span = item.size * workArea.w;
            if (queryX >= endCur && queryX < endCur + span)
                return stripOverflowsAtEdge(item.idx);
            endCur += span;
        }

        const double unpMin = workArea.x + part.startPx;
        const double unpMax = workArea.x + workArea.w - part.endPx;
        if (queryX < unpMin || queryX >= unpMax)
            return false;

        const bool maxSingle = cfg.maximizeIfSingle && strips.size() == 1 && part.unpinned.size() == 1;
        double     tapeCur   = unpMin - offsetX;
        for (const auto& item : part.unpinned) {
            const double span = (maxSingle ? 1.0 : strips[item.idx].width) * part.scrollSpan;
            if (queryX >= tapeCur && queryX < tapeCur + span)
                return stripOverflowsAtEdge(item.idx);
            tapeCur += span;
        }
        return false;
    }

    void CPapyrusModel::clearActiveManualOffsetY() {
        if (isTreeMode() || strips.empty())
            return;
        strips[std::min(focusedStrip, strips.size() - 1)].manualOffsetY = false;
    }

    SVerticalScrollResult CPapyrusModel::scrollVerticalDelta(double deltaPx, double areaH, bool allowWrap, bool visibleOnly) {
        SVerticalScrollResult res;
        if (isTreeMode() || transposed || strips.empty() || areaH <= 1.0 || std::abs(deltaPx) < 1e-6)
            return res;

        const bool        down        = (deltaPx > 0.0);
        const std::string dir         = down ? "d" : "u";
        const auto        prevFocused = focusedWindowId();

        // Preserve inner Tree-in-Strip vertical navigation on discrete taps when an internal SplitV step exists.
        if (allowWrap) {
            if (CPapyrusTree* t = activeTree()) {
                if (auto inner = t->moveFocus(dir, visibleOnly); inner.has_value()) {
                    syncActiveSlotId();
                    pushFocusRing(*inner);
                    res.focusedId = inner;
                    return res;
                }
            }
        }

        focusedStrip = std::min(focusedStrip, strips.size() - 1);
        auto&        st = strips[focusedStrip];
        const size_t n  = st.windows.size();
        if (n <= 1)
            return res;

        st.focusIdx              = std::min(st.focusIdx, n - 1);
        const size_t prevRow     = st.focusIdx;
        const auto [tapeY, posY] = stripSecondaryMetrics(st, areaH);
        const double maxOffY     = std::max(0.0, tapeY - areaH);

        // If all vertical windows already fit inside the viewport, cycle focus directly with wrap on discrete presses.
        if (maxOffY <= 1.0) {
            if (!allowWrap)
                return res;
            st.manualOffsetY = false;
            const int step   = down ? 1 : -1;
            const int nxt    = ((static_cast<int>(st.focusIdx) + step) % static_cast<int>(n) + static_cast<int>(n)) % static_cast<int>(n);
            if (static_cast<size_t>(nxt) != st.focusIdx) {
                if (CPapyrusTree* oldT = activeTree())
                    oldT->clearRaisedFocus();
                if (cfg.alignResetAuto)
                    st.alignY = eAlign::Auto;
                st.focusIdx = static_cast<size_t>(nxt);
                st.windows[st.focusIdx].tree.focusFromEntryEdge(dir);
                st.windows[st.focusIdx].syncId();
                res.movedCamera = true;
                res.wrapped     = true;
                auto id         = focusedWindowId();
                if (id && id != prevFocused) {
                    pushFocusRing(*id);
                    res.focusedId = id;
                }
            }
            return res;
        }

        // Scrollable vertical stack: continuous PDF-like scrolling with optional end-of-tape cycling.
        const double curOff = clampVal(st.offsetY, 0.0, maxOffY);
        size_t       newRow = st.focusIdx;

        if (down && curOff >= maxOffY - 1.0) {
            if (!allowWrap) {
                st.offsetY = maxOffY;
                res.hitEdge = true;
                return res;
            }
            st.offsetY       = 0.0;
            st.manualOffsetY = true;
            newRow           = 0;
            res.wrapped      = true;
            res.movedCamera  = true;
        } else if (!down && curOff <= 1.0) {
            if (!allowWrap) {
                st.offsetY  = 0.0;
                res.hitEdge = true;
                return res;
            }
            st.offsetY       = maxOffY;
            st.manualOffsetY = true;
            newRow           = n - 1;
            res.wrapped      = true;
            res.movedCamera  = true;
        } else {
            const double nextOff = clampVal(curOff + deltaPx, 0.0, maxOffY);
            if (std::abs(nextOff - curOff) < 1e-6) {
                res.hitEdge = true;
                return res;
            }
            st.offsetY       = nextOff;
            st.manualOffsetY = true;
            res.movedCamera  = true;
            if ((down && st.offsetY >= maxOffY - 1e-3) || (!down && st.offsetY <= 1e-3))
                res.hitEdge = true;

            if (st.offsetY <= 1.0) {
                newRow = 0;
            } else if (st.offsetY >= maxOffY - 1.0) {
                newRow = n - 1;
            } else {
                // Proportional focal line sweeps monotonically across [0, tapeY] inside [offsetY, offsetY + areaH],
                // matching the exact viewport midpoint for 2 equal windows while never skipping intermediate windows on shorter stacks.
                const double focusY   = (st.offsetY / maxOffY) * tapeY;
                double       bestDist = std::numeric_limits<double>::max();
                for (const auto& p : posY) {
                    const bool inside = down ? (focusY >= p.pos && focusY < p.pos + p.span) : (focusY > p.pos && focusY <= p.pos + p.span);
                    if (inside) {
                        newRow = p.idx;
                        break;
                    }
                    const double dist = std::abs((p.pos + p.span * 0.5) - focusY);
                    if (dist < bestDist) {
                        bestDist = dist;
                        newRow   = p.idx;
                    }
                }
            }
        }

        if (newRow != prevRow) {
            if (CPapyrusTree* oldT = activeTree())
                oldT->clearRaisedFocus();
            if (cfg.alignResetAuto)
                st.alignY = eAlign::Auto;
            st.focusIdx = newRow;
            st.windows[st.focusIdx].tree.focusFromEntryEdge(dir);
            st.windows[st.focusIdx].syncId();
            auto id = focusedWindowId();
            if (id && id != prevFocused) {
                pushFocusRing(*id);
                res.focusedId = id;
            }
        }
        return res;
    }

    SVerticalScrollResult CPapyrusModel::scrollVerticalStep(bool down, double areaW, double areaH, bool visibleOnly) {
        (void)areaW;
        if (areaH <= 1.0)
            return {};
        const double stepPx = std::max(24.0, areaH * std::clamp(cfg.verticalScrollStep, 0.05, 1.0));
        return scrollVerticalDelta(down ? stepPx : -stepPx, areaH, /*allowWrap=*/true, visibleOnly);
    }

    void CPapyrusModel::moveDir(const std::string& dir, bool nomode, bool once, bool visibleOnly) {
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
                invalidateIndex();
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
                invalidateIndex();
            }
            return;
        }

        const bool primaryNeg   = (!transposed && dir == "l") || (transposed && dir == "u");
        const bool primaryPos   = (!transposed && dir == "r") || (transposed && dir == "d");
        const bool secondaryNeg = (!transposed && dir == "u") || (transposed && dir == "l");
        const bool secondaryPos = (!transposed && dir == "d") || (transposed && dir == "r");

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
                                invalidateIndex();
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
                                curStrip.manualOffsetY = false;
                                invalidateIndex();
                                applyAutoFitPolicy();
                                return;
                            }
                        } else if (extracted) {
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
                    invalidateIndex();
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
                    strips[dstIdx].manualOffsetY = false;
                    focusedStrip                 = dstIdx;
                    savedFitH.reset();
                    invalidateIndex();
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
            invalidateIndex();
        } else if (secondaryNeg || secondaryPos) {
            auto&     st = strips[focusedStrip];
            const int j  = static_cast<int>(st.focusIdx) + (secondaryPos ? 1 : -1);
            if (j < 0 || j >= static_cast<int>(st.windows.size()))
                return;
            std::swap(st.windows[st.focusIdx], st.windows[j]);
            st.focusIdx      = static_cast<size_t>(j);
            st.manualOffsetY = false;
            invalidateIndex();
        }
    }

    void CPapyrusModel::swapWindows(uint64_t a, uint64_t b) {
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
                invalidateIndex();
                if (prevFocused && rootTree.containsWindow(*prevFocused))
                    rootTree.focusWindow(*prevFocused);
            }
            return;
        }
        auto la = findWindow(a);
        auto lb = findWindow(b);
        if (!la || !lb)
            return;
        auto&  slotA = strips[la->first].windows[la->second];
        auto&  slotB = strips[lb->first].windows[lb->second];
        SNode* na    = slotA.tree.findWindowNode(a);
        SNode* nb    = slotB.tree.findWindowNode(b);
        if (na && nb) {
            if (slotA.tree.expandAnchorWindowId == a || slotA.tree.expandAnchorWindowId == b)
                slotA.tree.resetExpand();
            if (slotB.tree.expandAnchorWindowId == a || slotB.tree.expandAnchorWindowId == b)
                slotB.tree.resetExpand();
            std::swap(na->windowId, nb->windowId);
            slotA.syncId();
            slotB.syncId();
            invalidateIndex();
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

    void CPapyrusModel::admit(int offset) {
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
        invalidateIndex();
        applyAutoFitPolicy();
    }

    void CPapyrusModel::expel() {
        if (isTreeMode() || strips.empty())
            return;
        auto& st = strips[focusedStrip];
        if (st.windows.size() <= 1) {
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
                        invalidateIndex();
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
        invalidateIndex();
        reorderPartitions();
        applyAutoFitPolicy();
    }

    void CPapyrusModel::promote() {
        if (isTreeMode() || strips.empty())
            return;
        auto& st = strips[focusedStrip];
        if (st.windows.size() <= 1) {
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
                        invalidateIndex();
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
        invalidateIndex();
        reorderPartitions();
        applyAutoFitPolicy();
    }

    void CPapyrusModel::consumeOrExpel() {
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
        auto slot      = std::move(st.windows[0]);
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
        invalidateIndex();
        applyAutoFitPolicy();
    }

    void CPapyrusModel::cycleSize(bool horizontal, bool forward) {
        if (isTreeMode() || strips.empty())
            return;
        const bool isPrimary = (!transposed && horizontal) || (transposed && !horizontal);
        if (isPrimary) {
            auto& st = strips[focusedStrip];
            st.width = cyclePreset(st.width, cfg.widths, cfg.minWidth, cfg.maxWidth, forward, cfg.cycleSizeWrap);
            savedFitH.reset();
        } else {
            auto& st = strips[focusedStrip];
            if (st.windows.empty())
                return;
            auto& w  = st.windows[st.focusIdx];
            w.height = cyclePreset(w.height, cfg.heights, cfg.minHeight, cfg.maxHeight, forward, cfg.cycleSizeWrap);
            st.savedFitV.reset();
        }
    }

    void CPapyrusModel::setSize(bool horizontal, double frac) {
        if (isTreeMode() || strips.empty() || !std::isfinite(frac))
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

    void CPapyrusModel::resizeDelta(bool horizontal, double delta, std::optional<uint64_t> targetId, bool fromLeadingEdge) {
        if (!std::isfinite(delta))
            return;
        if (isTreeMode()) {
            rootTree.resizeNode(horizontal, delta, cfg.tree, targetId, fromLeadingEdge);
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
        if (wi < strips[si].windows.size() && strips[si].windows[wi].tree.resizeNode(horizontal, delta, cfg.tree, targetId, fromLeadingEdge))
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

    void CPapyrusModel::toggleSize(const std::string& scope, std::optional<double> wOpt, std::optional<double> hOpt) {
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
        auto         toggleW = [&](SStrip& st) {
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
                toggleW(st);
                for (auto& w : st.windows)
                    toggleSlotH(st, w);
            }
        } else {
            auto& st = strips[focusedStrip];
            if (!st.windows.empty()) {
                toggleW(st);
                toggleSlotH(st, st.windows[st.focusIdx]);
            }
        }
    }

    bool CPapyrusModel::fitSize(bool horizontal, const std::string& sub, bool equal, double areaW, double areaH, double gaps) {
        const std::string normSub = (sub == "tobeginning") ? "tobeg" : sub;
        if (normSub != "active" && normSub != "all" && normSub != "visible" && normSub != "toend" && normSub != "tobeg" && normSub != "expand" && normSub != "restore")
            return false;

        if (isTreeMode()) {
            if (normSub == "all" || equal) {
                if (!rootTree.empty())
                    rootTree.equalize(true);
            }
            return true;
        }
        if (strips.empty())
            return true;

        focusedStrip             = std::min(focusedStrip, strips.size() - 1);
        const bool   isPrimary   = (!transposed && horizontal) || (transposed && !horizontal);
        const double areaPrimary = transposed ? areaH : areaW;
        const double areaSec     = transposed ? areaW : areaH;

        if (isPrimary) {
            const auto part = partitionStrips(areaPrimary);
            if (part.unpinned.empty()) {
                if (normSub == "restore")
                    savedFitH.reset();
                return true;
            }
            const auto [_, positions] = unpinnedMetrics(part);
            std::vector<SFitAxisItem> items;
            items.reserve(part.unpinned.size());
            std::optional<size_t> focUi;
            for (size_t ui = 0; ui < part.unpinned.size(); ++ui) {
                const size_t si = part.unpinned[ui].idx;
                if (si == focusedStrip)
                    focUi = ui;
                const uint64_t key = strips[si].windows.empty() ? static_cast<uint64_t>(si) : slotFitKey(strips[si].windows[0]);
                items.push_back({key, &strips[si].width, positions[ui].pos, positions[ui].span});
            }
            return fitAxis(normSub, equal, part.scrollSpan, gaps, cfg.minWidth, cfg.maxWidth, items, focUi, savedFitH, offsetX, alignX);
        }

        auto& st = strips[focusedStrip];
        if (st.windows.empty())
            return true;
        st.focusIdx              = std::min(st.focusIdx, st.windows.size() - 1);
        const auto [_, posY]     = stripSecondaryMetrics(st, areaSec);
        std::vector<SFitAxisItem> items;
        items.reserve(st.windows.size());
        for (size_t wi = 0; wi < st.windows.size(); ++wi)
            items.push_back({slotFitKey(st.windows[wi]), &st.windows[wi].height, posY[wi].pos, posY[wi].span});
        st.manualOffsetY = false;
        return fitAxis(normSub, equal, areaSec, gaps, cfg.minHeight, cfg.maxHeight, items, st.focusIdx, st.savedFitV, st.offsetY, st.alignY);
    }

    void CPapyrusModel::align(const std::string& arg, bool forceVertical, double areaPrimary) {
        if (isTreeMode() || strips.empty())
            return;
        const bool verticalCmd = forceVertical || arg == "up" || arg == "down" || arg == "top" || arg == "bottom" || arg == "middle";
        if (verticalCmd) {
            auto& st         = strips[focusedStrip];
            st.manualOffsetY = false;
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

    void CPapyrusModel::pin(const std::string& arg) {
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
            invalidateIndex();
        } else {
            reorderPartitions();
        }
        applyAutoFitPolicy();
    }

    void CPapyrusModel::transpose() {
        if (isTreeMode()) {
            rootTree.changeGroup("opposite");
            return;
        }
        transposed = !transposed;
        alignX     = eAlign::Auto;
        offsetX    = 0.0;
        for (auto& st : strips) {
            st.alignY        = eAlign::Auto;
            st.offsetY       = 0.0;
            st.manualOffsetY = false;
        }
    }

    bool CPapyrusModel::setMode(const std::string& args) {
        SModeFlags         next  = mode;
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
            } else {
                return false;
            }
        }
        if (!any)
            next.insertVertical = !next.insertVertical;
        mode = next;
        if (refit)
            applyAutoFitPolicy();
        return true;
    }

    void CPapyrusModel::panCamera(double dx, double dy, double areaW, double areaH) {
        if (isTreeMode() || strips.empty() || !std::isfinite(dx) || !std::isfinite(dy))
            return;
        const double areaPrimary   = transposed ? areaH : areaW;
        const double areaSecondary = transposed ? areaW : areaH;
        const double dPrimary      = transposed ? dy : dx;
        const double dSecondary    = transposed ? dx : dy;

        const auto part       = partitionStrips(areaPrimary);
        const auto [tapeX, _] = unpinnedMetrics(part);
        const double maxOffX  = std::max(0.0, tapeX - part.scrollSpan);
        offsetX               = (tapeX <= part.scrollSpan) ? clampVal(offsetX - dPrimary, -(part.scrollSpan - tapeX), 0.0) : clampVal(offsetX - dPrimary, 0.0, maxOffX);

        // Keep vertical scrolling strictly keyboard-only in normal `papyrus` mode (`!transposed`).
        if (transposed) {
            auto& st               = strips[std::min(focusedStrip, strips.size() - 1)];
            const auto [tapeY, __] = stripSecondaryMetrics(st, areaSecondary);
            const double maxOffY   = std::max(0.0, tapeY - areaSecondary);
            st.offsetY             = (tapeY <= areaSecondary) ? clampVal(st.offsetY - dSecondary, -(areaSecondary - tapeY), 0.0) : clampVal(st.offsetY - dSecondary, 0.0, maxOffY);
        }
    }

    std::optional<uint64_t> CPapyrusModel::snapAfterPan(double areaW, double areaH) {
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

        auto& st = strips[focusedStrip];
        if (transposed) {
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
        }
        if (focusedStrip != prevStrip || st.focusIdx != prevRow) {
            if (prevStrip < strips.size() && prevRow < strips[prevStrip].windows.size())
                strips[prevStrip].windows[prevRow].tree.clearRaisedFocus();
            if (cfg.alignResetAuto) {
                if (focusedStrip != prevStrip)
                    alignX = eAlign::Auto;
                if (transposed && st.focusIdx != prevRow)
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

    bool CPapyrusModel::tryDropOntoTabBar(uint64_t id, double px, double py, const std::vector<STabBarLayout>& tabBarsSnap) {
        // Iterate in reverse so pinned tab bars (emitted last) take priority over occluded unpinned bars.
        for (auto it = tabBarsSnap.rbegin(); it != tabBarsSnap.rend(); ++it) {
            const auto& bar = *it;
            if (bar.locked || !bar.barRect.contains(px, py))
                continue;

            size_t insertIdx = bar.segments.empty() ? 0 : (bar.segments.back().childIndex + 1);
            for (const auto& seg : bar.segments) {
                if (px < seg.rect.x + seg.rect.w * 0.5) {
                    insertIdx = seg.childIndex;
                    break;
                }
            }

            // Locate the owning tree & tab group node before mutation.
            auto locateGroup = [&](uint64_t groupNodeId) -> std::tuple<CPapyrusTree*, SNode*, size_t, size_t> {
                if (isTreeMode()) {
                    SNode* g = rootTree.findNodeById(groupNodeId);
                    return {g ? &rootTree : nullptr, g, 0, 0};
                }
                for (size_t si = 0; si < strips.size(); ++si) {
                    for (size_t wi = 0; wi < strips[si].windows.size(); ++wi) {
                        auto& slot = strips[si].windows[wi];
                        if (SNode* g = slot.tree.findNodeById(groupNodeId))
                            return {&slot.tree, g, si, wi};
                    }
                }
                return {nullptr, nullptr, 0, 0};
            };

            auto [preTree, preGrp, preSi, preWi] = locateGroup(bar.groupNodeId);
            if (!preTree || !preGrp || !preGrp->isTabbed() || preGrp->locked)
                continue;

            // Case 1: `id` is already a direct child window of this tab group -> reorder in-place!
            for (size_t ci = 0; ci < preGrp->children.size(); ++ci) {
                if (preGrp->children[ci]->isWindow() && preGrp->children[ci]->windowId == id) {
                    size_t dstIdx = std::min(insertIdx, preGrp->children.size());
                    if (ci < dstIdx && dstIdx > 0)
                        --dstIdx;
                    dstIdx = std::min(dstIdx, preGrp->children.size() - 1);
                    if (dstIdx != ci) {
                        auto moved = std::move(preGrp->children[ci]);
                        preGrp->children.erase(preGrp->children.begin() + static_cast<std::ptrdiff_t>(ci));
                        preGrp->children.insert(preGrp->children.begin() + static_cast<std::ptrdiff_t>(dstIdx), std::move(moved));
                    }
                    preGrp->focusedChild = dstIdx;
                    preTree->focusWindow(id);
                    if (!isTreeMode()) {
                        strips[preSi].windows[preWi].syncId();
                        setFocusedStrip(preSi);
                        strips[preSi].focusIdx = preWi;
                    }
                    pushFocusRing(id);
                    return true;
                }
            }

            // Case 2: If `id` is the ONLY window in this tab group, dropping on its own bar is a no-op.
            std::vector<uint64_t> grpWins;
            CPapyrusTree::collectSubtreeWindows(preGrp, grpWins);
            if (grpWins.size() == 1 && grpWins[0] == id) {
                focusWindow(id);
                return true;
            }

            // Remove `id` from its previous location (if already in model) and insert into `bar.groupNodeId`.
            if (findWindow(id).has_value())
                removeWindow(id);

            auto [postTree, postGrp, postSi, postWi] = locateGroup(bar.groupNodeId);
            if (postTree && postGrp && postGrp->isTabbed() && !postGrp->locked) {
                if (postTree->insertWindowIntoTabGroup(bar.groupNodeId, id, insertIdx, true)) {
                    if (!isTreeMode()) {
                        const bool changedRow = (postWi != strips[postSi].focusIdx);
                        strips[postSi].windows[postWi].syncId();
                        setFocusedStrip(postSi);
                        if (changedRow && cfg.alignResetAuto)
                            strips[postSi].alignY = eAlign::Auto;
                        strips[postSi].focusIdx = postWi;
                    }
                    invalidateIndex();
                    pushFocusRing(id);
                    return true;
                }
            }
            return false;
        }
        return false;
    }

    void CPapyrusModel::dropAtPoint(uint64_t id, double px, double py, const SRect& workArea, const SGaps& innerGaps) {
        if (id == 0)
            return;

        const auto detailed    = computeDetailedPlacements(workArea, innerGaps, true, true);
        const auto tabBarsSnap = lastTabBars;

        // First check if dropped directly onto an unlocked tabbed group's tab bar.
        if (tryDropOntoTabBar(id, px, py, tabBarsSnap))
            return;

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
                invalidateIndex();
                pushFocusRing(id);
                return;
            }
            rootTree.insertWindow(id, cfg.tree, false, true, eTreeInsertPos::After);
            invalidateIndex();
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
                const auto& slot    = strips[si].windows[wi];
                SRect       b;
                bool        matched = false;
                if (const uint64_t hitWid = slot.tree.findVisibleWindowAt(px, py, id); hitWid != 0) {
                    if (slot.tree.root && slot.tree.root->lastRect.w > 1.0 && slot.tree.root->lastRect.h > 1.0) {
                        b = slot.tree.root->lastRect;
                    } else if (auto it = detailed.find(hitWid); it != detailed.end()) {
                        b = it->second.rect;
                    }
                    matched = true;
                } else if (slot.tree.root && !slot.tree.root->lastHidden && slot.tree.root->lastRect.contains(px, py)) {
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

        auto [firstUnp, afterUnp] = unpinnedBounds();
        const bool dropStart      = !transposed ? (px < workArea.x + workArea.w * 0.5) : (py < workArea.y + workArea.h * 0.5);
        insertWindow(id, dropStart ? firstUnp : afterUnp, std::nullopt);
        applyPrevWidthIfSolo();
        focusWindow(id);
    }

    void CPapyrusModel::dropAtPoint(uint64_t id, double px, double py, const SRect& workArea, double gaps) {
        dropAtPoint(id, px, py, workArea, SGaps::uniform(gaps));
    }

    void CPapyrusModel::saveSpace(const std::string& slot) {
        const std::string key = slot.empty() ? "1" : slot;
        spaces[key]           = SSpaceSnapshot{workspaceMode, transposed, mode, alignX, offsetX, strips, rootTree};
    }

    bool CPapyrusModel::restoreSpace(const std::string& slot) {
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
            invalidateIndex();
            if (prevFocused && rootTree.containsWindow(*prevFocused))
                rootTree.focusWindow(*prevFocused);
            return true;
        }

        std::unordered_set<uint64_t>         live;
        std::unordered_map<uint64_t, double> liveStripWidths;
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
        invalidateIndex();
        reorderPartitions();
        // Restore focus WITHOUT resetting restored alignX or per-strip alignY!
        if (prevFocused)
            focusWindowImpl(*prevFocused, false, false);
        return true;
    }

    bool CPapyrusModel::deleteSpace(const std::string& slot) {
        const std::string key = slot.empty() ? "1" : slot;
        return spaces.erase(key) > 0;
    }

    size_t CPapyrusModel::insertDetachedStrip(SStrip&& ns, ePin srcPin, size_t afterIdx) {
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

    uint64_t CPapyrusModel::slotFitKey(const SWindowSlot& slot) {
        return slot.fitSlotId;
    }

} // namespace Papyrus
