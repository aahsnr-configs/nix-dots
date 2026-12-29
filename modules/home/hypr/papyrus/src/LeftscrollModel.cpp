#include "LeftscrollModel.hpp"
#include "CommonArgs.hpp"

#include <algorithm>
#include <cmath>
#include <limits>

namespace __attribute__((visibility("hidden"))) Papyrus {
    namespace Leftscroll {

    namespace {
        std::vector<double> rescaleWidths(const std::vector<double>& vals, double minVal, double maxVal, bool equalMode) {
            const size_t n = vals.size();
            if (n == 0)
                return {};
            std::vector<double> out(n, 0.0);
            if (equalMode || (static_cast<double>(n) * minVal >= 1.0)) {
                const double each = std::clamp(1.0 / static_cast<double>(n), minVal, maxVal);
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
                            out[i] = std::clamp((raw[i] / freeSum) * budget, minVal, maxVal);
                    }
                    return out;
                }
            }
        }
    } // namespace

    uint64_t allocColumnFitId() {
        static uint64_t counter = 1;
        return counter++;
    }

    CLeftscrollModel::CLeftscrollModel(SModelConfig config) : cfg(std::move(config)) {}

    double CLeftscrollModel::sanitizedMinWidth() const {
        const double lo = std::isfinite(cfg.minWidth) ? std::clamp(cfg.minWidth, 0.05, 1.0) : 0.1;
        const double hi = std::isfinite(cfg.maxWidth) ? std::clamp(cfg.maxWidth, 0.05, 1.0) : 1.0;
        return std::min(lo, hi);
    }

    double CLeftscrollModel::sanitizedMaxWidth() const {
        const double lo = std::isfinite(cfg.minWidth) ? std::clamp(cfg.minWidth, 0.05, 1.0) : 0.1;
        const double hi = std::isfinite(cfg.maxWidth) ? std::clamp(cfg.maxWidth, 0.05, 1.0) : 1.0;
        return std::max(lo, hi);
    }

    double CLeftscrollModel::clampWidth(double w) const {
        const double lo = sanitizedMinWidth();
        const double hi = sanitizedMaxWidth();
        if (!std::isfinite(w))
            return std::clamp(std::isfinite(cfg.defaultWidth) ? cfg.defaultWidth : 0.4, lo, hi);
        return std::clamp(w, lo, hi);
    }

    std::optional<SWindowLocation> CLeftscrollModel::findWindow(uint64_t id) const {
        if (id == 0)
            return std::nullopt;
        for (size_t ci = 0; ci < columns.size(); ++ci) {
            const auto& ids = columns[ci].ids;
            for (size_t ri = 0; ri < ids.size(); ++ri) {
                if (ids[ri] == id)
                    return SWindowLocation{ci, ri};
            }
        }
        return std::nullopt;
    }

    std::optional<uint64_t> CLeftscrollModel::focusedWindowId() const {
        if (columns.empty())
            return std::nullopt;
        const size_t ci  = std::min(focusedCol, columns.size() - 1);
        const auto&  col = columns[ci];
        if (col.ids.empty())
            return std::nullopt;
        const size_t ri = std::min(col.focus, col.ids.size() - 1);
        return col.ids[ri];
    }

    void CLeftscrollModel::pushFocusRing(uint64_t id) {
        if (id == 0)
            return;
        auto it = std::find(focusRing.begin(), focusRing.end(), id);
        if (it != focusRing.end())
            focusRing.erase(it);
        focusRing.push_back(id);
        const size_t limit = std::max<size_t>(1, cfg.focusRingLimit);
        while (focusRing.size() > limit)
            focusRing.erase(focusRing.begin());
        focusRingCursor = focusRing.empty() ? 0 : (focusRing.size() - 1);
    }

    void CLeftscrollModel::removeFromFocusRing(uint64_t id) {
        auto it = std::find(focusRing.begin(), focusRing.end(), id);
        if (it != focusRing.end())
            focusRing.erase(it);
        if (focusRing.empty())
            focusRingCursor = 0;
        else if (focusRingCursor >= focusRing.size())
            focusRingCursor = focusRing.size() - 1;
    }

    std::optional<uint64_t> CLeftscrollModel::focusRingStep(const std::string& op) {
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
        if (const auto res = focusWindow(target, false); res.found)
            return target;
        return std::nullopt;
    }

    bool CLeftscrollModel::insertWindow(uint64_t id) {
        if (id == 0 || findWindow(id).has_value())
            return false;
        const size_t insertAt = columns.empty() ? 0 : std::min(focusedCol + 1, columns.size());
        columns.insert(columns.begin() + static_cast<std::ptrdiff_t>(insertAt), SColumn{{id}, clampWidth(cfg.defaultWidth), 0});
        focusedCol = insertAt;
        alignX     = eAlign::Auto;
        savedFit.reset();
        pushFocusRing(id);
        return true;
    }

    bool CLeftscrollModel::dropAtPoint(uint64_t id, double px, double py, const SRect& area) {
        if (id == 0)
            return false;

        // Snapshot pre-removal column geometry & solo column width before removing `id`.
        struct SColSpan {
            size_t colIdx  = 0;
            double startX  = 0.0;
            double widthPx = 0.0;
            size_t count   = 0;
        };
        std::vector<SColSpan> spans;
        spans.reserve(columns.size());
        if (area.w > 1.0) {
            double x = 0.0;
            for (size_t ci = 0; ci < columns.size(); ++ci) {
                const double colW = columns[ci].width * area.w;
                spans.push_back({ci, x, colW, columns[ci].ids.size()});
                x += colW;
            }
        }

        const auto            origLoc     = findWindow(id);
        const bool            origWasSolo = origLoc.has_value() && columns[origLoc->col].ids.size() == 1;
        std::optional<double> prevWidth;
        if (origWasSolo)
            prevWidth = columns[origLoc->col].width;

        if (spans.empty() || area.w <= 1.0) {
            if (origLoc)
                removeWindow(id);
            const bool ok = insertWindow(id);
            if (ok && prevWidth && focusedCol < columns.size())
                columns[focusedCol].width = clampWidth(*prevWidth);
            return ok;
        }

        const double tapePx   = (px - area.x) + offset;
        const double soloW    = clampWidth(prevWidth.value_or(cfg.defaultWidth));

        enum class eDropKind : uint8_t {
            InsertSolo,
            StackIntoCol,
        };
        eDropKind dropKind  = eDropKind::InsertSolo;
        size_t    targetCol = spans.size();
        size_t    targetRow = 0;

        if (tapePx <= 0.0) {
            dropKind  = eDropKind::InsertSolo;
            targetCol = 0;
        } else {
            bool matched = false;
            for (const auto& sp : spans) {
                if (tapePx <= sp.startX + sp.widthPx) {
                    const double relX = (sp.widthPx > 1e-6) ? ((tapePx - sp.startX) / sp.widthPx) : 0.5;
                    if (relX >= 0.25 && relX <= 0.75 && area.h > 1.0) {
                        dropKind          = eDropKind::StackIntoCol;
                        targetCol         = sp.colIdx;
                        const double relY = std::clamp((py - area.y) / area.h, 0.0, 1.0);
                        targetRow         = std::min(sp.count, static_cast<size_t>(std::floor(relY * static_cast<double>(sp.count + 1))));
                    } else {
                        dropKind  = eDropKind::InsertSolo;
                        targetCol = (relX < 0.5) ? sp.colIdx : (sp.colIdx + 1);
                    }
                    matched = true;
                    break;
                }
            }
            if (!matched) {
                dropKind  = eDropKind::InsertSolo;
                targetCol = spans.size();
            }
        }

        // Dropping a solo window onto its own column is a clean no-op preserving its width.
        if (origWasSolo && ((dropKind == eDropKind::StackIntoCol && targetCol == origLoc->col) ||
                            (dropKind == eDropKind::InsertSolo && (targetCol == origLoc->col || targetCol == origLoc->col + 1)))) {
            focusedCol                   = origLoc->col;
            columns[origLoc->col].focus  = 0;
            alignX                       = eAlign::Auto;
            pushFocusRing(id);
            return true;
        }

        if (origLoc)
            removeWindow(id);

        savedFit.reset();
        alignX = eAlign::Auto;

        if (columns.empty()) {
            columns.push_back(SColumn{{id}, soloW, 0});
            focusedCol = 0;
            pushFocusRing(id);
            return true;
        }

        if (dropKind == eDropKind::StackIntoCol) {
            size_t mappedCol = targetCol;
            if (origWasSolo && origLoc->col < mappedCol)
                --mappedCol;
            mappedCol  = std::min(mappedCol, columns.size() - 1);
            auto&  col = columns[mappedCol];
            size_t row = targetRow;
            if (origLoc && !origWasSolo && origLoc->col == targetCol && origLoc->row < row)
                --row;
            row = std::min(row, col.ids.size());
            col.ids.insert(col.ids.begin() + static_cast<std::ptrdiff_t>(row), id);
            col.focus  = row;
            focusedCol = mappedCol;
            pushFocusRing(id);
            return true;
        }

        size_t insertAt = targetCol;
        if (origWasSolo && origLoc->col < insertAt)
            --insertAt;
        insertAt = std::min(insertAt, columns.size());
        columns.insert(columns.begin() + static_cast<std::ptrdiff_t>(insertAt), SColumn{{id}, soloW, 0});
        focusedCol = insertAt;
        pushFocusRing(id);
        return true;
    }

    std::optional<uint64_t> CLeftscrollModel::getNextCandidate(uint64_t removedId) const {
        const auto loc = findWindow(removedId);
        if (!loc)
            return focusedWindowId();

        const auto& col = columns[loc->col];
        if (col.ids.size() > 1) {
            if (loc->row + 1 < col.ids.size())
                return col.ids[loc->row + 1];
            return col.ids[loc->row - 1];
        }

        if (loc->col + 1 < columns.size()) {
            const auto& right = columns[loc->col + 1];
            if (!right.ids.empty())
                return right.ids[std::min(right.focus, right.ids.size() - 1)];
        }
        if (loc->col > 0) {
            const auto& left = columns[loc->col - 1];
            if (!left.ids.empty())
                return left.ids[std::min(left.focus, left.ids.size() - 1)];
        }
        return std::nullopt;
    }

    bool CLeftscrollModel::removeWindow(uint64_t id) {
        removeFromFocusRing(id);
        const auto loc = findWindow(id);
        if (!loc)
            return false;

        auto& col = columns[loc->col];
        col.ids.erase(col.ids.begin() + static_cast<std::ptrdiff_t>(loc->row));

        if (!col.ids.empty()) {
            if (loc->row < col.focus)
                --col.focus;
            if (col.focus >= col.ids.size())
                col.focus = col.ids.size() - 1;
            return true;
        }

        columns.erase(columns.begin() + static_cast<std::ptrdiff_t>(loc->col));
        savedFit.reset();
        if (columns.empty()) {
            focusedCol = 0;
            offset     = 0.0;
            alignX     = eAlign::Auto;
        } else if (loc->col < focusedCol) {
            --focusedCol;
        } else if (loc->col == focusedCol) {
            focusedCol = std::min(loc->col, columns.size() - 1);
            alignX     = eAlign::Auto;
        } else {
            focusedCol = std::min(focusedCol, columns.size() - 1);
        }
        return true;
    }

    void CLeftscrollModel::reconcileTargets(const std::vector<uint64_t>& liveIds) {
        std::unordered_set<uint64_t> liveSet;
        liveSet.reserve(liveIds.size());
        for (uint64_t id : liveIds) {
            if (id != 0)
                liveSet.insert(id);
        }
        reconcileTargets(liveIds, liveSet);
    }

    void CLeftscrollModel::reconcileTargets(const std::vector<uint64_t>& liveIds, const std::unordered_set<uint64_t>& liveSet) {
        std::vector<size_t>          origIdx;
        origIdx.reserve(columns.size());
        std::vector<SColumn>         kept;
        kept.reserve(columns.size());
        std::unordered_set<uint64_t> existing;
        existing.reserve(liveSet.size());
        const size_t oldFocusedCol = focusedCol;

        for (size_t ci = 0; ci < columns.size(); ++ci) {
            SColumn               col           = std::move(columns[ci]);
            const size_t          origFocus     = col.focus;
            size_t                removedBefore = 0;
            std::vector<uint64_t> survived;
            survived.reserve(col.ids.size());
            for (size_t ri = 0; ri < col.ids.size(); ++ri) {
                const uint64_t wid = col.ids[ri];
                if (liveSet.contains(wid)) {
                    survived.push_back(wid);
                    existing.insert(wid);
                } else if (ri < origFocus) {
                    ++removedBefore;
                }
            }
            if (!survived.empty()) {
                col.ids   = std::move(survived);
                col.focus = std::min(origFocus - removedBefore, col.ids.size() - 1);
                origIdx.push_back(ci);
                kept.push_back(std::move(col));
            }
        }
        const bool columnsRemoved = (kept.size() != columns.size());
        columns                   = std::move(kept);
        if (columnsRemoved)
            savedFit.reset();

        if (columns.empty()) {
            focusedCol = 0;
            offset     = 0.0;
            alignX     = eAlign::Auto;
        } else {
            std::optional<size_t> newFocus;
            for (size_t i = 0; i < origIdx.size(); ++i) {
                if (origIdx[i] == oldFocusedCol) {
                    newFocus = i;
                    break;
                }
            }
            if (!newFocus) {
                for (size_t i = 0; i < origIdx.size(); ++i) {
                    if (origIdx[i] > oldFocusedCol) {
                        newFocus = i;
                        break;
                    }
                }
            }
            focusedCol = newFocus.value_or(columns.size() - 1);
        }

        std::erase_if(focusRing, [&](uint64_t id) { return !liveSet.contains(id); });
        if (focusRing.empty())
            focusRingCursor = 0;
        else if (focusRingCursor >= focusRing.size())
            focusRingCursor = focusRing.size() - 1;

        for (uint64_t id : liveIds) {
            if (id != 0 && existing.insert(id).second)
                insertWindow(id);
        }
    }

    SFocusResult CLeftscrollModel::focusWindow(uint64_t id, bool recordFocusRing) {
        const auto loc = findWindow(id);
        if (!loc)
            return {};
        const bool colChanged   = (focusedCol != loc->col);
        const bool rowChanged   = (columns[loc->col].focus != loc->row);
        if (colChanged)
            alignX = eAlign::Auto;
        focusedCol              = loc->col;
        columns[loc->col].focus = loc->row;
        if (recordFocusRing)
            pushFocusRing(id);
        return {true, colChanged, rowChanged};
    }

    double CLeftscrollModel::tapeX(double areaW, size_t colIdx) const {
        double       x = 0.0;
        const size_t n = std::min(colIdx, columns.size());
        for (size_t i = 0; i < n; ++i)
            x += columns[i].width * areaW;
        return x;
    }

    double CLeftscrollModel::tapeWidth(double areaW) const {
        double w = 0.0;
        for (const auto& col : columns)
            w += col.width * areaW;
        return w;
    }

    void CLeftscrollModel::fitCamera(double areaW, double gapsIn) {
        if (areaW <= 0.0)
            return;
        if (columns.empty()) {
            offset = 0.0;
            return;
        }
        if (focusedCol >= columns.size())
            focusedCol = columns.size() - 1;

        const auto&  col       = columns[focusedCol];
        const double colX      = tapeX(areaW, focusedCol);
        const double colW      = col.width * areaW;
        const double maxOffset = std::max(0.0, tapeWidth(areaW) - areaW);

        if (alignX != eAlign::Auto) {
            double alignedOff = offset;
            switch (alignX) {
                case eAlign::Beginning: alignedOff = colX; break;
                case eAlign::Center: alignedOff = colX + colW * 0.5 - areaW * 0.5; break;
                case eAlign::End: alignedOff = colX + colW - areaW; break;
                case eAlign::Auto: break;
            }
            offset = std::clamp(alignedOff, 0.0, maxOffset);
            return;
        }

        const double cur       = offset;
        double       newOffset = cur;

        if (areaW <= colW) {
            newOffset = colX;
        } else {
            constexpr double kEps   = 1e-6;
            const double     pad    = std::min((areaW - colW) * 0.5, std::max(0.0, gapsIn));
            const double     leftX  = colX - pad;
            const double     rightX = colX + colW + pad;
            if (cur <= leftX + kEps && rightX <= cur + areaW + kEps) {
                newOffset = cur;
            } else {
                const double distLeft  = std::abs(cur - leftX);
                const double distRight = std::abs((cur + areaW) - rightX);
                newOffset              = (distLeft <= distRight) ? leftX : (rightX - areaW);
            }
        }

        offset = std::clamp(newOffset, 0.0, maxOffset);
    }

    void CLeftscrollModel::centerCamera(double areaW) {
        if (columns.empty() || areaW <= 0.0)
            return;
        if (focusedCol >= columns.size())
            focusedCol = columns.size() - 1;
        const auto&  col       = columns[focusedCol];
        const double colX      = tapeX(areaW, focusedCol);
        const double colW      = col.width * areaW;
        const double maxOffset = std::max(0.0, tapeWidth(areaW) - areaW);
        alignX                 = eAlign::Auto;
        offset                 = std::clamp(colX + colW * 0.5 - areaW * 0.5, 0.0, maxOffset);
    }

    void CLeftscrollModel::panCamera(double dx, double areaW) {
        if (columns.empty() || areaW <= 0.0 || !std::isfinite(dx))
            return;
        const double maxOffset = std::max(0.0, tapeWidth(areaW) - areaW);
        offset                 = std::clamp(offset - dx, 0.0, maxOffset);
    }

    std::optional<uint64_t> CLeftscrollModel::snapAfterPan(double areaW) {
        if (columns.empty() || areaW <= 0.0)
            return std::nullopt;
        const double viewCenter = offset + areaW * 0.5;
        double       bestDist   = std::numeric_limits<double>::infinity();
        size_t       bestCol    = std::min(focusedCol, columns.size() - 1);
        double       x          = 0.0;
        for (size_t ci = 0; ci < columns.size(); ++ci) {
            const double colW   = columns[ci].width * areaW;
            const double center = x + colW * 0.5;
            const double dist   = std::abs(center - viewCenter);
            if (dist < bestDist) {
                bestDist = dist;
                bestCol  = ci;
            }
            x += colW;
        }
        if (bestCol != focusedCol)
            alignX = eAlign::Auto;
        focusedCol = bestCol;
        auto id    = focusedWindowId();
        if (id)
            pushFocusRing(*id);
        return id;
    }

    std::unordered_map<uint64_t, SPlacement> CLeftscrollModel::computePlacements(const SRect& area, double gapsIn, bool fitCameraFlag) {
        std::unordered_map<uint64_t, SPlacement> out;
        if (columns.empty() || area.w <= 0.0 || area.h <= 0.0)
            return out;

        if (fitCameraFlag && !inhibitScroll) {
            fitCamera(area.w, gapsIn);
        } else {
            const double maxOffset = std::max(0.0, tapeWidth(area.w) - area.w);
            offset                 = std::clamp(offset, 0.0, maxOffset);
        }

        double x = area.x - offset;
        for (size_t ci = 0; ci < columns.size(); ++ci) {
            const auto&  col = columns[ci];
            const double w   = col.width * area.w;
            const size_t n   = col.ids.size();
            if (n == 0) {
                x += w;
                continue;
            }
            const double slotH = area.h / static_cast<double>(n);
            for (size_t ri = 0; ri < n; ++ri) {
                SPlacement p;
                p.rect           = SRect{x, area.y + static_cast<double>(ri) * slotH, w, slotH};
                p.gapLeft        = (ci > 0);
                p.gapRight       = (ci + 1 < columns.size());
                p.gapTop         = (ri > 0);
                p.gapBottom      = (ri + 1 < n);
                out[col.ids[ri]] = p;
            }
            x += w;
        }
        return out;
    }

    std::optional<uint64_t> CLeftscrollModel::focusCol(int dir) {
        const size_t n = columns.size();
        if (n == 0)
            return std::nullopt;
        if (focusedCol >= n)
            focusedCol = n - 1;

        const size_t    prevCol = focusedCol;
        const long long next    = static_cast<long long>(focusedCol) + static_cast<long long>(dir);
        if (cfg.wrapFocus) {
            const long long mod = static_cast<long long>(n);
            focusedCol          = static_cast<size_t>(((next % mod) + mod) % mod);
        } else {
            focusedCol = static_cast<size_t>(std::clamp<long long>(next, 0, static_cast<long long>(n) - 1));
        }
        if (focusedCol != prevCol)
            alignX = eAlign::Auto;
        auto id = focusedWindowId();
        if (id)
            pushFocusRing(*id);
        return id;
    }

    std::optional<uint64_t> CLeftscrollModel::focusInCol(int dir) {
        if (columns.empty())
            return std::nullopt;
        if (focusedCol >= columns.size())
            focusedCol = columns.size() - 1;
        auto&        col = columns[focusedCol];
        const size_t n   = col.ids.size();
        if (n == 0)
            return std::nullopt;
        if (col.focus >= n)
            col.focus = n - 1;

        const long long next = static_cast<long long>(col.focus) + static_cast<long long>(dir);
        if (cfg.wrapFocus) {
            const long long mod = static_cast<long long>(n);
            col.focus           = static_cast<size_t>(((next % mod) + mod) % mod);
        } else {
            col.focus = static_cast<size_t>(std::clamp<long long>(next, 0, static_cast<long long>(n) - 1));
        }
        auto id = focusedWindowId();
        if (id)
            pushFocusRing(*id);
        return id;
    }

    std::optional<uint64_t> CLeftscrollModel::focusFirst() {
        if (columns.empty())
            return std::nullopt;
        if (focusedCol != 0)
            alignX = eAlign::Auto;
        focusedCol = 0;
        auto id    = focusedWindowId();
        if (id)
            pushFocusRing(*id);
        return id;
    }

    std::optional<uint64_t> CLeftscrollModel::focusLast() {
        if (columns.empty())
            return std::nullopt;
        const size_t last = columns.size() - 1;
        if (focusedCol != last)
            alignX = eAlign::Auto;
        focusedCol = last;
        auto id    = focusedWindowId();
        if (id)
            pushFocusRing(*id);
        return id;
    }

    bool CLeftscrollModel::moveCol(int dir) {
        if (columns.size() < 2)
            return false;
        if (focusedCol >= columns.size())
            focusedCol = columns.size() - 1;
        const long long j = static_cast<long long>(focusedCol) + static_cast<long long>(dir);
        if (j < 0 || j >= static_cast<long long>(columns.size()))
            return false;
        std::swap(columns[focusedCol], columns[static_cast<size_t>(j)]);
        focusedCol = static_cast<size_t>(j);
        return true;
    }

    bool CLeftscrollModel::moveColEdge(bool toEnd) {
        if (columns.size() < 2)
            return false;
        if (focusedCol >= columns.size())
            focusedCol = columns.size() - 1;
        const size_t dst = toEnd ? (columns.size() - 1) : 0;
        if (focusedCol == dst)
            return false;
        SColumn col = std::move(columns[focusedCol]);
        columns.erase(columns.begin() + static_cast<std::ptrdiff_t>(focusedCol));
        columns.insert(columns.begin() + static_cast<std::ptrdiff_t>(dst), std::move(col));
        focusedCol = dst;
        return true;
    }

    bool CLeftscrollModel::moveWinInCol(int dir) {
        if (columns.empty())
            return false;
        if (focusedCol >= columns.size())
            focusedCol = columns.size() - 1;
        auto& col = columns[focusedCol];
        if (col.ids.size() < 2)
            return false;
        if (col.focus >= col.ids.size())
            col.focus = col.ids.size() - 1;
        const long long j = static_cast<long long>(col.focus) + static_cast<long long>(dir);
        if (j < 0 || j >= static_cast<long long>(col.ids.size()))
            return false;
        std::swap(col.ids[col.focus], col.ids[static_cast<size_t>(j)]);
        col.focus = static_cast<size_t>(j);
        return true;
    }

    bool CLeftscrollModel::swapWindows(uint64_t a, uint64_t b) {
        if (a == 0 || b == 0 || a == b)
            return false;
        const auto la = findWindow(a);
        const auto lb = findWindow(b);
        if (!la || !lb)
            return false;
        std::swap(columns[la->col].ids[la->row], columns[lb->col].ids[lb->row]);
        if (focusedCol == la->col && columns[la->col].focus == la->row) {
            focusedCol             = lb->col;
            columns[lb->col].focus = lb->row;
        } else if (focusedCol == lb->col && columns[lb->col].focus == lb->row) {
            focusedCol             = la->col;
            columns[la->col].focus = la->row;
        }
        return true;
    }

    std::vector<double> CLeftscrollModel::effectivePresets() const {
        const std::vector<double> fallback = {0.333, 0.5, 0.667, 1.0};
        const auto&               raw      = cfg.widthPresets.empty() ? fallback : cfg.widthPresets;
        std::vector<double>       eff;
        eff.reserve(raw.size());
        constexpr double kEps = 1e-3;
        for (double v : raw) {
            const double clamped = clampWidth(v);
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
            eff.push_back(clampWidth(cfg.defaultWidth));
        return eff;
    }

    std::pair<bool, std::string> CLeftscrollModel::resizeFocused(const std::string& rawArg) {
        if (columns.empty())
            return {true, ""};
        if (focusedCol >= columns.size())
            focusedCol = columns.size() - 1;
        auto& col = columns[focusedCol];

        const std::string arg = trim(rawArg);
        if (arg.empty())
            return {false, "leftscroll: resize expects +conf, -conf, +, -, +N, -N, or N"};

        if (arg == "+conf" || arg == "-conf" || arg == "next" || arg == "prev") {
            const bool   forward = (arg == "+conf" || arg == "next");
            const auto   presets = effectivePresets();
            const size_t n       = presets.size();
            constexpr double kEps = 1e-3;

            savedFit.reset();
            if (n == 1) {
                col.width = presets[0];
                return {true, ""};
            }

            std::optional<size_t> matched;
            for (size_t i = 0; i < n; ++i) {
                if (std::abs(presets[i] - col.width) < kEps) {
                    matched = i;
                    break;
                }
            }

            if (matched.has_value()) {
                const size_t nextIdx = forward ? ((*matched + 1) % n) : ((*matched + n - 1) % n);
                col.width            = presets[nextIdx];
                return {true, ""};
            }

            if (forward) {
                double best   = std::numeric_limits<double>::infinity();
                double minVal = presets[0];
                for (double v : presets) {
                    if (v < minVal)
                        minVal = v;
                    if (v > col.width + kEps && v < best)
                        best = v;
                }
                col.width = std::isfinite(best) ? best : minVal;
            } else {
                double best   = -std::numeric_limits<double>::infinity();
                double maxVal = presets[0];
                for (double v : presets) {
                    if (v > maxVal)
                        maxVal = v;
                    if (v < col.width - kEps && v > best)
                        best = v;
                }
                col.width = std::isfinite(best) ? best : maxVal;
            }
            return {true, ""};
        }

        if (arg == "+" || arg == "-") {
            const double step = std::isfinite(cfg.widthStep) ? cfg.widthStep : 0.05;
            col.width         = clampWidth(col.width + (arg == "+" ? step : -step));
            savedFit.reset();
            return {true, ""};
        }

        const auto parsed = parseStrictDouble(arg);
        if (!parsed)
            return {false, "leftscroll: resize got a non-numeric argument '" + arg + "'"};
        if (arg[0] == '+' || arg[0] == '-')
            col.width = clampWidth(col.width + *parsed);
        else
            col.width = clampWidth(*parsed);
        savedFit.reset();
        return {true, ""};
    }

    bool CLeftscrollModel::resizeTargetByPixels(uint64_t id, double deltaX, double areaW) {
        if (areaW <= 1.0 || !std::isfinite(deltaX))
            return false;
        const auto loc = findWindow(id);
        if (!loc)
            return false;
        columns[loc->col].width = clampWidth(columns[loc->col].width + deltaX / areaW);
        savedFit.reset();
        return true;
    }

    bool CLeftscrollModel::cycleSize(bool forward) {
        return resizeFocused(forward ? "+conf" : "-conf").first;
    }

    bool CLeftscrollModel::setSize(double frac) {
        if (columns.empty() || !std::isfinite(frac))
            return false;
        if (focusedCol >= columns.size())
            focusedCol = columns.size() - 1;
        columns[focusedCol].width = clampWidth(frac);
        savedFit.reset();
        return true;
    }

    void CLeftscrollModel::toggleSize(const std::string& scope, std::optional<double> wOpt) {
        if (columns.empty())
            return;
        savedFit.reset();
        if (scope == "reset") {
            for (auto& col : columns) {
                if (col.savedToggleW) {
                    col.width = clampWidth(*col.savedToggleW);
                    col.savedToggleW.reset();
                }
            }
            return;
        }
        const double targetW = clampWidth(wOpt.value_or(1.0));
        auto         toggleW = [&](SColumn& col) {
            if (col.savedToggleW) {
                col.width = clampWidth(*col.savedToggleW);
                col.savedToggleW.reset();
            } else {
                col.savedToggleW = col.width;
                col.width        = targetW;
            }
        };
        if (scope == "all") {
            for (auto& col : columns)
                toggleW(col);
        } else {
            if (focusedCol >= columns.size())
                focusedCol = columns.size() - 1;
            toggleW(columns[focusedCol]);
        }
    }

    void CLeftscrollModel::saveFitState(const std::string& tag) {
        if (savedFit.has_value()) {
            savedFit->tag = tag;
            return;
        }
        SFitState st;
        st.tag    = tag;
        st.offset = offset;
        st.alignX = alignX;
        for (const auto& col : columns)
            st.widths[col.fitId] = col.width;
        savedFit = std::move(st);
    }

    bool CLeftscrollModel::restoreFitState() {
        if (!savedFit.has_value())
            return false;
        for (auto& col : columns) {
            if (auto it = savedFit->widths.find(col.fitId); it != savedFit->widths.end())
                col.width = clampWidth(it->second);
        }
        offset = savedFit->offset;
        alignX = savedFit->alignX;
        savedFit.reset();
        return true;
    }

    bool CLeftscrollModel::fit(const std::string& sub, bool equal, double areaW, double gapsIn) {
        const std::string normSub = (sub == "tobeginning") ? "tobeg" : sub;
        if (normSub != "active" && normSub != "all" && normSub != "visible" && normSub != "toend" && normSub != "tobeg" && normSub != "expand" && normSub != "restore")
            return false;
        if (columns.empty())
            return true;
        if (focusedCol >= columns.size())
            focusedCol = columns.size() - 1;

        if (normSub == "restore") {
            restoreFitState();
            return true;
        }
        if (savedFit && savedFit->tag == normSub) {
            restoreFitState();
            return true;
        }

        const double lo = sanitizedMinWidth();
        const double hi = sanitizedMaxWidth();

        if (normSub == "active") {
            saveFitState("active");
            columns[focusedCol].width = clampWidth(1.0);
            alignX                    = eAlign::Beginning;
            return true;
        }
        if (normSub == "all") {
            saveFitState("all");
            std::vector<double> ws;
            ws.reserve(columns.size());
            for (const auto& col : columns)
                ws.push_back(col.width);
            const auto res = rescaleWidths(ws, lo, hi, equal);
            for (size_t i = 0; i < columns.size(); ++i)
                columns[i].width = res[i];
            offset = 0.0;
            alignX = eAlign::Auto;
            return true;
        }
        if (normSub == "visible") {
            if (areaW <= 1.0)
                return true;
            const double        viewStart = offset;
            const double        viewEnd   = viewStart + areaW;
            const double        margin    = std::max(gapsIn + 2.0, 16.0);
            std::vector<size_t> visIdx;
            std::vector<double> visVals;
            double              pos = 0.0;
            for (size_t ci = 0; ci < columns.size(); ++ci) {
                const double span    = columns[ci].width * areaW;
                const double overlap = std::min(pos + span, viewEnd) - std::max(pos, viewStart);
                if (overlap > margin) {
                    visIdx.push_back(ci);
                    visVals.push_back(columns[ci].width);
                }
                pos += span;
            }
            if (visIdx.empty())
                return true;
            saveFitState("visible");
            const auto res = rescaleWidths(visVals, lo, hi, equal);
            for (size_t k = 0; k < visIdx.size(); ++k)
                columns[visIdx[k]].width = res[k];
            offset = tapeX(areaW, visIdx.front());
            alignX = eAlign::Auto;
            return true;
        }
        if (normSub == "toend" || normSub == "tobeg") {
            const size_t        startCi = (normSub == "toend") ? focusedCol : 0;
            const size_t        endCi   = (normSub == "toend") ? (columns.size() - 1) : focusedCol;
            std::vector<double> vals;
            vals.reserve(endCi - startCi + 1);
            for (size_t ci = startCi; ci <= endCi; ++ci)
                vals.push_back(columns[ci].width);
            saveFitState(normSub);
            const auto res = rescaleWidths(vals, lo, hi, equal);
            for (size_t ci = startCi; ci <= endCi; ++ci)
                columns[ci].width = res[ci - startCi];
            offset = (areaW > 1.0) ? tapeX(areaW, startCi) : 0.0;
            alignX = eAlign::Auto;
            return true;
        }
        if (normSub == "expand") {
            double sumOthers = 0.0;
            for (size_t ci = 0; ci < columns.size(); ++ci) {
                if (ci != focusedCol)
                    sumOthers += columns[ci].width;
            }
            saveFitState("expand");
            columns[focusedCol].width = (sumOthers < 1.0) ? clampWidth(1.0 - sumOthers) : hi;
            return true;
        }
        return false;
    }

    void CLeftscrollModel::align(const std::string& arg, double areaW) {
        if (columns.empty())
            return;
        if (arg == "beginning" || arg == "left")
            alignX = eAlign::Beginning;
        else if (arg == "end" || arg == "right")
            alignX = eAlign::End;
        else if (arg == "center" || arg == "middle") {
            alignX = eAlign::Center;
            if (areaW > 1.0) {
                if (focusedCol >= columns.size())
                    focusedCol = columns.size() - 1;
                const double colX      = tapeX(areaW, focusedCol);
                const double colW      = columns[focusedCol].width * areaW;
                const double maxOffset = std::max(0.0, tapeWidth(areaW) - areaW);
                offset                 = std::clamp(colX + colW * 0.5 - areaW * 0.5, 0.0, maxOffset);
            }
        } else if (arg == "reset" || arg == "auto")
            alignX = eAlign::Auto;
        else if (arg == "cycle") {
            switch (alignX) {
                case eAlign::Auto: alignX = eAlign::Center; break;
                case eAlign::Center: alignX = eAlign::Beginning; break;
                case eAlign::Beginning: alignX = eAlign::End; break;
                case eAlign::End: alignX = eAlign::Auto; break;
            }
        }
    }

    bool CLeftscrollModel::setInhibitScroll(const std::string& arg) {
        if (arg == "on" || arg == "1" || arg == "true")
            inhibitScroll = true;
        else if (arg == "off" || arg == "0" || arg == "false")
            inhibitScroll = false;
        else
            inhibitScroll = !inhibitScroll;
        return inhibitScroll;
    }

    bool CLeftscrollModel::consume() {
        if (columns.empty() || focusedCol + 1 >= columns.size())
            return false;
        auto& dst = columns[focusedCol];
        auto& src = columns[focusedCol + 1];
        if (src.ids.empty())
            return false;

        const uint64_t id = src.ids.front();
        src.ids.erase(src.ids.begin());
        if (!src.ids.empty()) {
            if (src.focus > 0)
                --src.focus;
            if (src.focus >= src.ids.size())
                src.focus = src.ids.size() - 1;
        }
        dst.ids.push_back(id);
        if (src.ids.empty()) {
            columns.erase(columns.begin() + static_cast<std::ptrdiff_t>(focusedCol + 1));
            savedFit.reset();
        }
        return true;
    }

    bool CLeftscrollModel::expel() {
        if (columns.empty())
            return false;
        if (focusedCol >= columns.size())
            focusedCol = columns.size() - 1;
        auto& col = columns[focusedCol];
        if (col.ids.size() <= 1)
            return false;

        const uint64_t id = col.ids.back();
        col.ids.pop_back();
        if (col.focus >= col.ids.size())
            col.focus = col.ids.size() - 1;

        columns.insert(columns.begin() + static_cast<std::ptrdiff_t>(focusedCol + 1), SColumn{{id}, clampWidth(cfg.defaultWidth), 0});
        savedFit.reset();
        return true;
    }

    bool CLeftscrollModel::consumeOrExpel() {
        if (columns.empty())
            return false;
        if (focusedCol >= columns.size())
            focusedCol = columns.size() - 1;
        auto& col = columns[focusedCol];
        if (col.ids.empty())
            return false;

        if (col.ids.size() > 1) {
            const size_t   ri = std::min(col.focus, col.ids.size() - 1);
            const uint64_t id = col.ids[ri];
            col.ids.erase(col.ids.begin() + static_cast<std::ptrdiff_t>(ri));
            if (col.focus >= col.ids.size())
                col.focus = col.ids.size() - 1;

            columns.insert(columns.begin() + static_cast<std::ptrdiff_t>(focusedCol + 1), SColumn{{id}, clampWidth(cfg.defaultWidth), 0});
            ++focusedCol;
            savedFit.reset();
            return true;
        }

        if (focusedCol == 0)
            return false;
        auto&          prev = columns[focusedCol - 1];
        const uint64_t id   = col.ids[0];
        prev.ids.push_back(id);
        prev.focus = prev.ids.size() - 1;
        columns.erase(columns.begin() + static_cast<std::ptrdiff_t>(focusedCol));
        --focusedCol;
        savedFit.reset();
        return true;
    }

    void CLeftscrollModel::saveSpace(const std::string& slot) {
        const std::string key = slot.empty() ? "1" : slot;
        spaces[key]           = SSpaceSnapshot{columns, offset, alignX, inhibitScroll};
    }

    bool CLeftscrollModel::restoreSpace(const std::string& slot) {
        const std::string key = slot.empty() ? "1" : slot;
        auto              it  = spaces.find(key);
        if (it == spaces.end())
            return false;
        const auto& snap        = it->second;
        const auto  prevFocused = focusedWindowId();

        std::unordered_set<uint64_t>         live;
        std::unordered_map<uint64_t, double> liveWidths;
        for (const auto& col : columns) {
            for (uint64_t id : col.ids) {
                live.insert(id);
                liveWidths[id] = col.width;
            }
        }

        std::vector<SColumn>         rebuilt;
        std::unordered_set<uint64_t> placed;
        for (const auto& sc : snap.columns) {
            SColumn               copy;
            copy.width                 = clampWidth(sc.width);
            copy.fitId                 = sc.fitId;
            const size_t origFocus     = sc.focus;
            size_t       removedBefore = 0;
            for (size_t ri = 0; ri < sc.ids.size(); ++ri) {
                const uint64_t id = sc.ids[ri];
                if (live.contains(id) && placed.insert(id).second)
                    copy.ids.push_back(id);
                else if (ri < origFocus)
                    ++removedBefore;
            }
            if (!copy.ids.empty()) {
                copy.focus = std::min(origFocus - removedBefore, copy.ids.size() - 1);
                rebuilt.push_back(std::move(copy));
            }
        }

        for (const auto& col : columns) {
            for (uint64_t id : col.ids) {
                if (placed.insert(id).second)
                    rebuilt.push_back(SColumn{{id}, clampWidth(liveWidths[id]), 0});
            }
        }

        columns       = std::move(rebuilt);
        offset        = snap.offset;
        alignX        = snap.alignX;
        inhibitScroll = snap.inhibitScroll;
        savedFit.reset();
        focusedCol = columns.empty() ? 0 : std::min(focusedCol, columns.size() - 1);

        // Restore previous focus WITHOUT resetting restored alignX.
        if (prevFocused) {
            if (const auto loc = findWindow(*prevFocused)) {
                focusedCol              = loc->col;
                columns[loc->col].focus = loc->row;
            }
        }
        return true;
    }

    bool CLeftscrollModel::deleteSpace(const std::string& slot) {
        const std::string key = slot.empty() ? "1" : slot;
        return spaces.erase(key) > 0;
    }

    SRect CLeftscrollModel::predictNextSize(const SRect& area) const {
        return SRect{0.0, 0.0, clampWidth(cfg.defaultWidth) * area.w, area.h};
    }

    } // namespace Leftscroll
} // namespace Papyrus
