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

    // Legacy curves kept for backwards compatibility alongside dedicated Overview & Grid curves.
    inline constexpr SCubicBezier kCurveSnappy{0.12, 0.96, 0.22, 1.0};
    inline constexpr SCubicBezier kCurveSnappyOut{0.20, 0.85, 0.35, 1.0};

    // Distinct, smooth, zero-overshoot ease-out curves for Papyrus Overview & Workspace Grid,
    // staying inside the same cohesive envelope as modules/home/hypr/settings.nix.
    inline constexpr SCubicBezier kCurveOverviewEnter{0.13, 0.93, 0.23, 1.0};
    inline constexpr SCubicBezier kCurveOverviewExit{0.20, 0.88, 0.32, 1.0};
    inline constexpr SCubicBezier kCurveGridEnter{0.17, 0.91, 0.27, 1.0};

    // Strictly monotonic power curve anchored at (24.0 -> 125ms enter / 100ms exit)
    // spanning ~629ms at animSpeed=2.0 down to ~49ms at animSpeed=100.0 with zero flat dead zones.
    inline double durationFromAnimSpeed(double animSpeed, bool exiting) {
        if (!std::isfinite(animSpeed) || animSpeed <= 0.0)
            return 0.0;
        const double clamped  = std::clamp(animSpeed, 2.0, 100.0);
        const double enterSec = 0.125 * std::pow(24.0 / clamped, 0.65);
        return exiting ? (enterSec * 0.80) : enterSec;
    }

    // When `durationMs > 0` (plugin:papyrus:anim_duration_ms), enforce an exact uniform duration
    // across Overview enter, Overview exit, and Multi-Workspace Grid pop-in so Papyrus matches
    // the Hyprland compositor cadence identically. When `<= 0`, fall back to `durationFromAnimSpeed`.
    inline double resolveDurationSec(int durationMs, double animSpeed, bool exiting, bool isGrid) {
        if (durationMs > 0)
            return std::clamp(static_cast<double>(durationMs), 1.0, 2000.0) / 1000.0;
        const double base = durationFromAnimSpeed(animSpeed, exiting || isGrid);
        return isGrid ? std::min(0.105, base) : base;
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
