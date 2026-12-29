#pragma once

#include <algorithm>
#include <cmath>

namespace __attribute__((visibility("hidden"))) Papyrus {
    namespace OverviewAnim {

    struct SCubicBezier {
        double x1 = 0.12;
        double y1 = 0.96;
        double x2 = 0.22;
        double y2 = 1.0;

        constexpr double sampleX(double u) const {
            const double cx = 3.0 * x1;
            const double bx = 3.0 * (x2 - x1) - cx;
            const double ax = 1.0 - cx - bx;
            return ((ax * u + bx) * u + cx) * u;
        }

        constexpr double sampleY(double u) const {
            const double cy = 3.0 * y1;
            const double by = 3.0 * (y2 - y1) - cy;
            const double ay = 1.0 - cy - by;
            return ((ay * u + by) * u + cy) * u;
        }

        constexpr double sampleDX(double u) const {
            const double cx = 3.0 * x1;
            const double bx = 3.0 * (x2 - x1) - cx;
            const double ax = 1.0 - cx - bx;
            return (3.0 * ax * u + 2.0 * bx) * u + cx;
        }

        double eval(double t) const {
            if (!std::isfinite(t) || t <= 0.0)
                return 0.0;
            if (t >= 1.0)
                return 1.0;

            double u  = t;
            double lo = 0.0;
            double hi = 1.0;
            for (int i = 0; i < 6; ++i) {
                const double err = sampleX(u) - t;
                if (std::abs(err) < 1e-6)
                    break;
                if (err < 0.0)
                    lo = u;
                else
                    hi = u;
                const double dx = sampleDX(u);
                if (std::abs(dx) > 1e-6) {
                    const double next = u - err / dx;
                    if (next > lo && next < hi) {
                        u = next;
                        continue;
                    }
                }
                u = 0.5 * (lo + hi);
            }
            return std::clamp(sampleY(u), 0.0, 1.0);
        }
    };

    // Match Hyprland's native `snappy` and `snappyOut` curves in modules/home/hypr/settings.nix.
    inline constexpr SCubicBezier kCurveSnappy{0.12, 0.96, 0.22, 1.0};
    inline constexpr SCubicBezier kCurveSnappyOut{0.20, 0.85, 0.35, 1.0};

    inline double durationFromAnimSpeed(double animSpeed, bool exiting) {
        if (!std::isfinite(animSpeed) || animSpeed <= 0.0)
            return 0.0;
        const double enterSec = std::clamp(3.0 / std::clamp(animSpeed, 2.0, 100.0), 0.04, 0.45);
        return exiting ? (enterSec * 0.80) : enterSec;
    }

    inline double retargetDuration(double baseSec, double curDist, double fullDist) {
        if (!std::isfinite(baseSec) || baseSec <= 0.0)
            return 0.0;
        if (!std::isfinite(curDist) || !std::isfinite(fullDist) || fullDist <= 1e-6)
            return baseSec;
        const double frac = std::clamp(curDist / fullDist, 0.45, 1.0);
        return baseSec * frac;
    }

    } // namespace OverviewAnim
} // namespace Papyrus
