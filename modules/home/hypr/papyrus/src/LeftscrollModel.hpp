#pragma once

#include <algorithm>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <limits>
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

    struct SModelConfig {
        double              defaultWidth = 0.4;
        double              minWidth     = 0.1;
        double              maxWidth     = 1.0;
        double              widthStep    = 0.05;
        std::vector<double> widthPresets = {0.333, 0.5, 0.667, 1.0};
        bool                wrapFocus    = false;
        double              fallbackGaps = 4.0;
    };

    struct SColumn {
        std::vector<uint64_t> ids;
        double                width = 0.4;
        size_t                focus = 0;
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

    class CLeftscrollModel {
      public:
        std::vector<SColumn> columns;
        size_t               focusedCol = 0;
        double               offset     = 0.0;
        SModelConfig         cfg;

        explicit CLeftscrollModel(SModelConfig config = {}) : cfg(std::move(config)) {}

        double sanitizedMinWidth() const {
            const double lo = std::isfinite(cfg.minWidth) ? std::clamp(cfg.minWidth, 0.05, 1.0) : 0.1;
            const double hi = std::isfinite(cfg.maxWidth) ? std::clamp(cfg.maxWidth, 0.05, 1.0) : 1.0;
            return std::min(lo, hi);
        }

        double sanitizedMaxWidth() const {
            const double lo = std::isfinite(cfg.minWidth) ? std::clamp(cfg.minWidth, 0.05, 1.0) : 0.1;
            const double hi = std::isfinite(cfg.maxWidth) ? std::clamp(cfg.maxWidth, 0.05, 1.0) : 1.0;
            return std::max(lo, hi);
        }

        double clampWidth(double w) const {
            const double lo = sanitizedMinWidth();
            const double hi = sanitizedMaxWidth();
            if (!std::isfinite(w))
                return std::clamp(std::isfinite(cfg.defaultWidth) ? cfg.defaultWidth : 0.4, lo, hi);
            return std::clamp(w, lo, hi);
        }

        std::optional<SWindowLocation> findWindow(uint64_t id) const {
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

        std::optional<uint64_t> focusedWindowId() const {
            if (columns.empty())
                return std::nullopt;
            const size_t ci  = std::min(focusedCol, columns.size() - 1);
            const auto&  col = columns[ci];
            if (col.ids.empty())
                return std::nullopt;
            const size_t ri = std::min(col.focus, col.ids.size() - 1);
            return col.ids[ri];
        }

        // Insert a brand-new window as its own solo column immediately right of focusedCol
        // (index 0 on an empty workspace), taking focus.
        bool insertWindow(uint64_t id) {
            if (id == 0 || findWindow(id).has_value())
                return false;
            const size_t insertAt = columns.empty() ? 0 : std::min(focusedCol + 1, columns.size());
            SColumn      newCol;
            newCol.ids.push_back(id);
            newCol.width = clampWidth(cfg.defaultWidth);
            newCol.focus = 0;
            columns.insert(columns.begin() + static_cast<std::ptrdiff_t>(insertAt), std::move(newCol));
            focusedCol = insertAt;
            return true;
        }

        // Drop a window at a cursor focalPoint (drag-reorder or cross-workspace move).
        bool dropAtPoint(uint64_t id, double px, double py, const SRect& area) {
            if (id == 0)
                return false;
            if (findWindow(id).has_value())
                removeWindow(id);
            if (columns.empty() || area.w <= 1.0)
                return insertWindow(id);

            const double tapePx = (px - area.x) + offset;
            if (tapePx <= 0.0) {
                columns.insert(columns.begin(), SColumn{{id}, clampWidth(cfg.defaultWidth), 0});
                focusedCol = 0;
                return true;
            }

            double x = 0.0;
            for (size_t ci = 0; ci < columns.size(); ++ci) {
                const double colW = columns[ci].width * area.w;
                if (tapePx <= x + colW) {
                    const double relX = (colW > 1e-6) ? ((tapePx - x) / colW) : 0.5;
                    if (relX >= 0.25 && relX <= 0.75 && area.h > 1.0) {
                        auto&        col  = columns[ci];
                        const double relY = std::clamp((py - area.y) / area.h, 0.0, 1.0);
                        const size_t row  = std::min(col.ids.size(), static_cast<size_t>(std::floor(relY * static_cast<double>(col.ids.size() + 1))));
                        col.ids.insert(col.ids.begin() + static_cast<std::ptrdiff_t>(row), id);
                        col.focus  = row;
                        focusedCol = ci;
                        return true;
                    }
                    const size_t insertAt = (relX < 0.5) ? ci : (ci + 1);
                    columns.insert(columns.begin() + static_cast<std::ptrdiff_t>(insertAt), SColumn{{id}, clampWidth(cfg.defaultWidth), 0});
                    focusedCol = insertAt;
                    return true;
                }
                x += colW;
            }

            columns.push_back(SColumn{{id}, clampWidth(cfg.defaultWidth), 0});
            focusedCol = columns.size() - 1;
            return true;
        }

        // Exact Niri focus-shift prediction before removal.
        std::optional<uint64_t> getNextCandidate(uint64_t removedId) const {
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

        // Remove window following Niri's focus-shift rule.
        bool removeWindow(uint64_t id) {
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
            if (columns.empty()) {
                focusedCol = 0;
                offset     = 0.0;
            } else if (loc->col < focusedCol) {
                --focusedCol;
            } else if (loc->col == focusedCol) {
                focusedCol = std::min(loc->col, columns.size() - 1);
            } else {
                focusedCol = std::min(focusedCol, columns.size() - 1);
            }
            return true;
        }

        // Reconcile against a live list of window IDs (bulk cold-start / layout-switch sync).
        void reconcileTargets(const std::vector<uint64_t>& liveIds) {
            std::unordered_set<uint64_t> liveSet;
            liveSet.reserve(liveIds.size());
            for (uint64_t id : liveIds) {
                if (id != 0)
                    liveSet.insert(id);
            }

            std::vector<size_t>  origIdx;
            std::vector<SColumn> kept;
            kept.reserve(columns.size());
            const size_t oldFocusedCol = focusedCol;

            for (size_t ci = 0; ci < columns.size(); ++ci) {
                SColumn               col      = std::move(columns[ci]);
                size_t                oldFocus = col.focus;
                std::vector<uint64_t> survived;
                survived.reserve(col.ids.size());
                for (size_t ri = 0; ri < col.ids.size(); ++ri) {
                    if (liveSet.contains(col.ids[ri])) {
                        survived.push_back(col.ids[ri]);
                    } else if (ri < oldFocus && oldFocus > 0) {
                        --oldFocus;
                    }
                }
                if (!survived.empty()) {
                    col.ids   = std::move(survived);
                    col.focus = std::min(oldFocus, col.ids.size() - 1);
                    origIdx.push_back(ci);
                    kept.push_back(std::move(col));
                }
            }
            columns = std::move(kept);

            if (columns.empty()) {
                focusedCol = 0;
                offset     = 0.0;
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

            for (uint64_t id : liveIds) {
                if (id != 0 && !findWindow(id).has_value())
                    insertWindow(id);
            }
        }

        SFocusResult focusWindow(uint64_t id) {
            const auto loc = findWindow(id);
            if (!loc)
                return {};
            const bool colChanged   = (focusedCol != loc->col);
            const bool rowChanged   = (columns[loc->col].focus != loc->row);
            focusedCol              = loc->col;
            columns[loc->col].focus = loc->row;
            return {true, colChanged, rowChanged};
        }

        double tapeX(double areaW, size_t colIdx) const {
            double       x = 0.0;
            const size_t n = std::min(colIdx, columns.size());
            for (size_t i = 0; i < n; ++i)
                x += columns[i].width * areaW;
            return x;
        }

        double tapeWidth(double areaW) const {
            double w = 0.0;
            for (const auto& col : columns)
                w += col.width * areaW;
            return w;
        }

        // Port of Niri's compute_new_view_offset:
        // - column wider than the view -> left-align it,
        // - already fully visible (with breathing room capped at gapsIn) -> do not move,
        // - else left- or right-align by whichever moves the camera less,
        // - clamp to [0, max(0, tapeWidth - areaW)] (left-aligned when tape fits).
        void fitCamera(double areaW, double gapsIn) {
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

            const double maxOffset = std::max(0.0, tapeWidth(areaW) - areaW);
            offset                 = std::clamp(newOffset, 0.0, maxOffset);
        }

        // One-off centering (escape hatch; never applied automatically).
        void centerCamera(double areaW) {
            if (columns.empty() || areaW <= 0.0)
                return;
            if (focusedCol >= columns.size())
                focusedCol = columns.size() - 1;
            const auto&  col       = columns[focusedCol];
            const double colX      = tapeX(areaW, focusedCol);
            const double colW      = col.width * areaW;
            const double maxOffset = std::max(0.0, tapeWidth(areaW) - areaW);
            offset                 = std::clamp(colX + colW * 0.5 - areaW * 0.5, 0.0, maxOffset);
        }

        // Smooth Super + Middle-Mouse horizontal tape panning.
        void panCamera(double dx, double areaW) {
            if (columns.empty() || areaW <= 0.0 || !std::isfinite(dx))
                return;
            const double maxOffset = std::max(0.0, tapeWidth(areaW) - areaW);
            offset                 = std::clamp(offset - dx, 0.0, maxOffset);
        }

        // Snap focus to the column closest to the current viewport center after mouse panning.
        std::optional<uint64_t> snapAfterPan(double areaW) {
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
            focusedCol = bestCol;
            return focusedWindowId();
        }

        std::unordered_map<uint64_t, SPlacement> computePlacements(const SRect& area, double gapsIn, bool fit = true) {
            std::unordered_map<uint64_t, SPlacement> out;
            if (columns.empty() || area.w <= 0.0 || area.h <= 0.0)
                return out;

            if (fit)
                fitCamera(area.w, gapsIn);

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

        std::optional<uint64_t> focusCol(int dir) {
            const size_t n = columns.size();
            if (n == 0)
                return std::nullopt;
            if (focusedCol >= n)
                focusedCol = n - 1;

            const long long next = static_cast<long long>(focusedCol) + static_cast<long long>(dir);
            if (cfg.wrapFocus) {
                const long long mod = static_cast<long long>(n);
                focusedCol          = static_cast<size_t>(((next % mod) + mod) % mod);
            } else {
                focusedCol = static_cast<size_t>(std::clamp<long long>(next, 0, static_cast<long long>(n) - 1));
            }
            return focusedWindowId();
        }

        std::optional<uint64_t> focusInCol(int dir) {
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
            return focusedWindowId();
        }

        bool moveCol(int dir) {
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

        bool moveWinInCol(int dir) {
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

        bool swapWindows(uint64_t a, uint64_t b) {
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

        // Resize focused column: +conf, -conf, +, -, +N, -N, or N.
        std::pair<bool, std::string> resizeFocused(const std::string& rawArg) {
            if (columns.empty())
                return {true, ""};
            if (focusedCol >= columns.size())
                focusedCol = columns.size() - 1;
            auto& col = columns[focusedCol];

            const auto first = rawArg.find_first_not_of(" \t\r\n");
            if (first == std::string::npos)
                return {false, "leftscroll: resize expects +conf, -conf, +, -, +N, -N, or N"};
            const auto        last = rawArg.find_last_not_of(" \t\r\n");
            const std::string arg  = rawArg.substr(first, last - first + 1);

            if (arg == "+conf" || arg == "-conf") {
                const std::vector<double> fallback = {0.333, 0.5, 0.667, 1.0};
                const auto&               presets  = cfg.widthPresets.empty() ? fallback : cfg.widthPresets;
                const size_t              n        = presets.size();
                constexpr double          kEps     = 0.001;

                std::optional<size_t> matched;
                for (size_t i = 0; i < n; ++i) {
                    if (std::abs(presets[i] - col.width) < kEps) {
                        matched = i;
                        break;
                    }
                }

                if (matched.has_value()) {
                    const size_t nextIdx = (arg == "+conf") ? ((*matched + 1) % n) : ((*matched + n - 1) % n);
                    col.width            = clampWidth(presets[nextIdx]);
                    return {true, ""};
                }

                // Off-preset: step directionally to the nearest larger (+conf) or smaller (-conf) preset.
                if (arg == "+conf") {
                    double best   = std::numeric_limits<double>::infinity();
                    double minVal = presets[0];
                    for (double v : presets) {
                        if (v < minVal)
                            minVal = v;
                        if (v > col.width + kEps && v < best)
                            best = v;
                    }
                    col.width = clampWidth(std::isfinite(best) ? best : minVal);
                } else {
                    double best   = -std::numeric_limits<double>::infinity();
                    double maxVal = presets[0];
                    for (double v : presets) {
                        if (v > maxVal)
                            maxVal = v;
                        if (v < col.width - kEps && v > best)
                            best = v;
                    }
                    col.width = clampWidth(std::isfinite(best) ? best : maxVal);
                }
                return {true, ""};
            }

            if (arg == "+" || arg == "-") {
                const double step = std::isfinite(cfg.widthStep) ? cfg.widthStep : 0.05;
                col.width         = clampWidth(col.width + (arg == "+" ? step : -step));
                return {true, ""};
            }

            try {
                size_t       pos = 0;
                const double num = std::stod(arg, &pos);
                if (pos != arg.size() || !std::isfinite(num))
                    return {false, "leftscroll: resize got a non-numeric argument '" + arg + "'"};
                if (arg[0] == '+' || arg[0] == '-')
                    col.width = clampWidth(col.width + num);
                else
                    col.width = clampWidth(num);
                return {true, ""};
            } catch (...) {
                return {false, "leftscroll: resize got a non-numeric argument '" + arg + "'"};
            }
        }

        bool resizeTargetByPixels(uint64_t id, double deltaX, double areaW) {
            if (areaW <= 1.0 || !std::isfinite(deltaX))
                return false;
            const auto loc = findWindow(id);
            if (!loc)
                return false;
            columns[loc->col].width = clampWidth(columns[loc->col].width + deltaX / areaW);
            return true;
        }

        // Niri consume-window-into-column: top window of right neighbor joins bottom of
        // focused column. Focus stays put.
        bool consume() {
            if (columns.empty() || focusedCol + 1 >= columns.size())
                return false;
            auto& dst = columns[focusedCol];
            auto& src = columns[focusedCol + 1];
            if (src.ids.empty())
                return false;

            const uint64_t id = src.ids.front();
            src.ids.erase(src.ids.begin());
            if (!src.ids.empty()) {
                if (src.focus >= src.ids.size())
                    src.focus = src.ids.size() - 1;
            }
            dst.ids.push_back(id);
            if (src.ids.empty())
                columns.erase(columns.begin() + static_cast<std::ptrdiff_t>(focusedCol + 1));
            return true;
        }

        // Niri expel-window-from-column: bottom window of focused column becomes a new solo
        // column immediately to the right. Focus stays on the source column.
        bool expel() {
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

            SColumn newCol;
            newCol.ids.push_back(id);
            newCol.width = clampWidth(cfg.defaultWidth);
            newCol.focus = 0;
            columns.insert(columns.begin() + static_cast<std::ptrdiff_t>(focusedCol + 1), std::move(newCol));
            return true;
        }

        // Niri consume-or-expel (focused window):
        // - stacked: expel focused window into a new column immediately right & follow focus
        // - solo: merge into bottom of left neighbor & follow focus (no-op on column 0).
        bool consumeOrExpel() {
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

                SColumn newCol;
                newCol.ids.push_back(id);
                newCol.width = clampWidth(cfg.defaultWidth);
                newCol.focus = 0;
                columns.insert(columns.begin() + static_cast<std::ptrdiff_t>(focusedCol + 1), std::move(newCol));
                ++focusedCol;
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
            return true;
        }

        SRect predictNextSize(const SRect& area) const {
            return SRect{0.0, 0.0, clampWidth(cfg.defaultWidth) * area.w, area.h};
        }
    };

    } // namespace Leftscroll
} // namespace Papyrus
