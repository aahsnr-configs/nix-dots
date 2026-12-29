#include "LeftscrollModel.hpp"

#include <cmath>
#include <iostream>
#include <limits>
#include <string>
#include <vector>

using namespace Papyrus::Leftscroll;

namespace {
    int g_failures = 0;

    void check(bool cond, const std::string& label) {
        if (!cond) {
            std::cerr << "FAIL: " << label << "\n";
            ++g_failures;
        }
    }

    void checkNear(double actual, double expected, double eps, const std::string& label) {
        if (std::abs(actual - expected) > eps) {
            std::cerr << "FAIL: " << label << " (expected " << expected << ", got " << actual << ")\n";
            ++g_failures;
        }
    }

    void testInsertionAndLeftAlignment() {
        CLeftscrollModel m;
        const SRect      area{0.0, 0.0, 1920.0, 1080.0};

        check(m.insertWindow(101), "insert 101");
        check(m.insertWindow(102), "insert 102");
        check(!m.insertWindow(102), "duplicate insert ignored");
        check(m.columns.size() == 2, "two columns created");
        check(m.focusedCol == 1, "new window takes focus right of previous");

        auto p = m.computePlacements(area, 4.0);
        checkNear(m.offset, 0.0, 1e-6, "left-aligned offset stays 0 when tape fits");
        checkNear(p[101].rect.x, 0.0, 1e-6, "col 0 x == 0");
        checkNear(p[101].rect.w, 768.0, 1e-6, "col 0 w == 0.4 * 1920");
        checkNear(p[102].rect.x, 768.0, 1e-6, "col 1 x == 768");
        check(!p[101].gapLeft && p[101].gapRight && !p[101].gapTop && !p[101].gapBottom, "col 0 interior gap right only");
        check(p[102].gapLeft && !p[102].gapRight && !p[102].gapTop && !p[102].gapBottom, "col 1 interior gap left only");

        m.focusWindow(101);
        check(m.insertWindow(103), "insert 103 after col 0");
        check(m.columns.size() == 3, "three columns");
        check(m.columns[0].ids[0] == 101 && m.columns[1].ids[0] == 103 && m.columns[2].ids[0] == 102, "insertion order [101, 103, 102]");
        check(m.focusedCol == 1, "focusedCol is newly inserted index 1");
    }

    void testNiriFitCameraCenterAndPan() {
        CLeftscrollModel m;
        const SRect      area{0.0, 0.0, 1000.0, 800.0};
        // Four 0.4-width columns: [0,400], [400,800], [800,1200], [1200,1600]; maxOffset = 600.
        m.insertWindow(1);
        m.insertWindow(2);
        m.insertWindow(3);
        m.insertWindow(4);

        m.computePlacements(area, 4.0);
        checkNear(m.offset, 600.0, 1e-6, "focus col 3 clamps to maxOffset 600");

        m.focusCol(-1);
        m.computePlacements(area, 4.0);
        checkNear(m.offset, 600.0, 1e-6, "already-visible col 2 does not move camera");

        m.focusCol(-1);
        m.computePlacements(area, 4.0);
        checkNear(m.offset, 396.0, 1e-6, "minimal camera move to col 1 leftX = 396");

        m.centerCamera(area.w);
        checkNear(m.offset, 100.0, 1e-6, "centerCamera sets offset = 100");
        m.computePlacements(area, 4.0);
        checkNear(m.offset, 100.0, 1e-6, "fitCamera preserves one-off centered offset");

        // Mouse panCamera (dx > 0 drags canvas right -> decreases offset) & snapAfterPan
        m.panCamera(250.0, area.w);
        checkNear(m.offset, 0.0, 1e-6, "panCamera clamps at 0");
        m.panCamera(-350.0, area.w);
        checkNear(m.offset, 350.0, 1e-6, "panCamera drags left to offset 350");
        m.panCamera(std::numeric_limits<double>::quiet_NaN(), area.w);
        checkNear(m.offset, 350.0, 1e-6, "panCamera ignores NaN");
        // Viewport center = 350 + 500 = 850 -> col 2 center is 1000 (dist 150) vs col 1 center 600 (dist 250) -> snaps to col 2 (id 3)!
        auto snapped = m.snapAfterPan(area.w);
        check(snapped == std::optional<uint64_t>(3) && m.focusedCol == 2, "snapAfterPan selects closest column center");

        // Oversized / full-width column left-aligns cleanly.
        m.focusWindow(2);
        m.resizeFocused("1.0");
        m.computePlacements(area, 4.0);
        checkNear(m.offset, 400.0, 1e-6, "full-width col 1 left-aligns at colX=400");
    }

    void testRemovalFocusShiftAndCandidates() {
        CLeftscrollModel m;
        m.insertWindow(1);
        m.insertWindow(2);
        m.insertWindow(3);
        m.focusWindow(2);

        check(m.getNextCandidate(2) == std::optional<uint64_t>(3), "candidate for middle col is right neighbor 3");
        m.removeWindow(2);
        check(m.focusedCol == 1 && m.focusedWindowId() == std::optional<uint64_t>(3), "focus shifted to right survivor 3");

        check(m.getNextCandidate(3) == std::optional<uint64_t>(1), "candidate for last col is left neighbor 1");
        m.removeWindow(3);
        check(m.focusedCol == 0 && m.focusedWindowId() == std::optional<uint64_t>(1), "focus shifted to remaining col 1");

        check(!m.getNextCandidate(1).has_value(), "no candidate when last window removed");
        m.removeWindow(1);
        check(m.columns.empty() && m.focusedCol == 0 && m.offset == 0.0, "empty workspace resets offset and focus");
    }

    void testConsumeExpelAndStacking() {
        CLeftscrollModel m;
        const SRect      area{0.0, 0.0, 1000.0, 900.0};
        m.insertWindow(1);
        m.insertWindow(2);
        m.insertWindow(3);
        m.focusWindow(1);

        check(m.consume(), "consume succeeds");
        check(m.columns.size() == 2, "two columns after consume");
        check(m.columns[0].ids == std::vector<uint64_t>({1, 2}), "col 0 stacks [1, 2]");
        check(m.focusedCol == 0 && m.focusedWindowId() == std::optional<uint64_t>(1), "focus stays on 1");

        auto p = m.computePlacements(area, 4.0);
        checkNear(p[1].rect.y, 0.0, 1e-6, "stacked row 0 y == 0");
        checkNear(p[1].rect.h, 450.0, 1e-6, "stacked row 0 h == 450");
        checkNear(p[2].rect.y, 450.0, 1e-6, "stacked row 1 y == 450");
        check(!p[1].gapTop && p[1].gapBottom, "row 0 has bottom interior gap only");
        check(p[2].gapTop && !p[2].gapBottom, "row 1 has top interior gap only");

        check(m.moveWinInCol(1), "movewin d succeeds");
        check(m.columns[0].ids == std::vector<uint64_t>({2, 1}), "col 0 reordered [2, 1]");
        check(m.columns[0].focus == 1 && m.focusedWindowId() == std::optional<uint64_t>(1), "focus follows 1 to bottom");

        check(m.expel(), "expel succeeds");
        check(m.columns.size() == 3, "three columns after expel");
        check(m.columns[0].ids == std::vector<uint64_t>({2}), "col 0 has [2]");
        check(m.columns[1].ids == std::vector<uint64_t>({1}), "col 1 has expelled [1]");
        check(m.focusedCol == 0 && m.focusedWindowId() == std::optional<uint64_t>(2), "focus stays on source col 0");

        m.focusWindow(1);
        check(m.consumeOrExpel(), "consume_or_expel solo merges left");
        check(m.columns.size() == 2, "two columns after merge left");
        check(m.columns[0].ids == std::vector<uint64_t>({2, 1}), "col 0 has [2, 1]");
        check(m.focusedCol == 0 && m.focusedWindowId() == std::optional<uint64_t>(1), "focus follows 1 into col 0");

        check(m.consumeOrExpel(), "consume_or_expel stacked expels right");
        check(m.columns.size() == 3, "three columns after expel right");
        check(m.columns[1].ids == std::vector<uint64_t>({1}), "col 1 has [1]");
        check(m.focusedCol == 1 && m.focusedWindowId() == std::optional<uint64_t>(1), "focus follows 1 to new col 1");
    }

    void testResizeAndWrapFocus() {
        CLeftscrollModel m;
        m.insertWindow(1);
        m.insertWindow(2);

        check(m.resizeFocused("-conf").first, "resize -conf from 0.4");
        checkNear(m.columns[1].width, 0.333, 1e-6, "-conf from 0.4 -> 0.333");

        check(m.resizeFocused("-conf").first, "resize -conf wrap");
        checkNear(m.columns[1].width, 1.0, 1e-6, "-conf from 0.333 -> 1.0");
        check(m.resizeFocused("+conf").first, "resize +conf wrap");
        checkNear(m.columns[1].width, 0.333, 1e-6, "+conf from 1.0 -> 0.333");
        check(m.resizeFocused("+conf").first, "resize +conf step");
        checkNear(m.columns[1].width, 0.5, 1e-6, "+conf from 0.333 -> 0.5");

        check(m.resizeFocused("+").first, "resize +");
        checkNear(m.columns[1].width, 0.55, 1e-6, "+ step -> 0.55");
        check(m.resizeFocused("-0.10").first, "resize -0.10");
        checkNear(m.columns[1].width, 0.45, 1e-6, "-0.10 -> 0.45");
        check(m.resizeFocused("0.01").first, "resize clamp min");
        checkNear(m.columns[1].width, 0.1, 1e-6, "clamped to min_width 0.1");
        check(m.resizeFocused("5.0").first, "resize clamp max");
        checkNear(m.columns[1].width, 1.0, 1e-6, "clamped to max_width 1.0");
        check(!m.resizeFocused("nan").first, "reject nan");
        check(!m.resizeFocused("inf").first, "reject inf");
        check(!m.resizeFocused("abc").first, "reject non-numeric");
        check(!m.resizeFocused("").first, "reject empty");

        check(m.resizeTargetByPixels(2, -200.0, 1000.0), "pixel drag resize");
        checkNear(m.columns[1].width, 0.8, 1e-6, "1.0 - 200/1000 == 0.8");

        m.focusWindow(1);
        check(m.focusCol(-1) == std::optional<uint64_t>(1), "no wrap clamps at col 0");
        m.cfg.wrapFocus = true;
        check(m.focusCol(-1) == std::optional<uint64_t>(2), "wrapFocus wraps col 0 -> col 1");
    }

    void testMoveColSwapAndDropAtPoint() {
        CLeftscrollModel m;
        const SRect      area{0.0, 0.0, 1000.0, 800.0};
        m.insertWindow(1);
        m.insertWindow(2);
        m.insertWindow(3);

        check(m.moveCol(-1), "movecol l from col 2");
        check(m.columns[1].ids[0] == 3 && m.columns[2].ids[0] == 2 && m.focusedCol == 1, "swapped cols 1 and 2");

        check(m.swapWindows(1, 2), "swapWindows 1 and 2");
        check(m.columns[0].ids[0] == 2 && m.columns[2].ids[0] == 1, "swapped IDs 1 and 2");

        check(m.dropAtPoint(1, 200.0, 600.0, area), "dropAtPoint stacks onto col 0");
        check(m.columns.size() == 2, "2 columns after stacking drop");
        check(m.columns[0].ids.size() == 2 && m.focusedCol == 0, "col 0 has 2 stacked windows and focus");

        check(m.dropAtPoint(1, -10.0, 400.0, area), "dropAtPoint left edge");
        check(m.columns.size() == 3 && m.columns[0].ids == std::vector<uint64_t>({1}) && m.focusedCol == 0, "inserted solo col at index 0");
    }

    void testReconcileTargets() {
        CLeftscrollModel m;
        m.insertWindow(10);
        m.insertWindow(20);
        m.insertWindow(30);
        m.focusWindow(20);

        m.reconcileTargets({10, 30, 40});
        check(m.columns.size() == 3, "reconciled 3 columns");
        check(m.columns[0].ids[0] == 10 && m.columns[1].ids[0] == 30 && m.columns[2].ids[0] == 40, "reconciled order [10, 30, 40]");
        check(m.focusedCol == 2 && m.focusedWindowId() == std::optional<uint64_t>(40), "new window 40 focused after reconcile");
    }
} // namespace

int main() {
    testInsertionAndLeftAlignment();
    testNiriFitCameraCenterAndPan();
    testRemovalFocusShiftAndCandidates();
    testConsumeExpelAndStacking();
    testResizeAndWrapFocus();
    testMoveColSwapAndDropAtPoint();
    testReconcileTargets();

    if (g_failures == 0) {
        std::cout << "LEFTSCROLL_MODEL_TESTS_PASS\n";
        return 0;
    }
    std::cerr << g_failures << " test assertion(s) failed.\n";
    return 1;
}
