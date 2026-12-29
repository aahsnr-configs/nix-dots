#include "LeftscrollModel.hpp"

#include <cmath>
#include <functional>
#include <iostream>
#include <limits>
#include <string>
#include <vector>

using namespace Papyrus::Leftscroll;

namespace {
    int g_failures = 0;

    void reportFail(const char* file, int line, const std::string& msg) {
        std::cerr << file << ":" << line << ": FAIL: " << msg << "\n";
        ++g_failures;
    }

#define CHECK(cond, label)                                                                          \
    do {                                                                                            \
        if (!(cond))                                                                                \
            reportFail(__FILE__, __LINE__, std::string(label) + " (" #cond ")");                    \
    } while (false)

#define CHECK_NEAR(actual, expected, eps, label)                                                    \
    do {                                                                                            \
        const double _a = (actual);                                                                 \
        const double _e = (expected);                                                               \
        if (!std::isfinite(_a) || std::abs(_a - _e) > (eps))                                        \
            reportFail(__FILE__, __LINE__,                                                          \
                       std::string(label) + " (expected " + std::to_string(_e) + ", got " +         \
                           std::to_string(_a) + ")");                                               \
    } while (false)

    void testInsertionAndLeftAlignment() {
        CLeftscrollModel m;
        const SRect      area{0.0, 0.0, 1920.0, 1080.0};

        CHECK(m.insertWindow(101), "insert 101");
        CHECK(m.insertWindow(102), "insert 102");
        CHECK(!m.insertWindow(102), "duplicate insert ignored");
        CHECK(m.columns.size() == 2, "two columns created");
        CHECK(m.focusedCol == 1, "new window takes focus right of previous");

        auto p = m.computePlacements(area, 4.0);
        CHECK_NEAR(m.offset, 0.0, 1e-6, "left-aligned offset stays 0 when tape fits");
        CHECK_NEAR(p[101].rect.x, 0.0, 1e-6, "col 0 x == 0");
        CHECK_NEAR(p[101].rect.w, 768.0, 1e-6, "col 0 w == 0.4 * 1920");
        CHECK_NEAR(p[102].rect.x, 768.0, 1e-6, "col 1 x == 768");
        CHECK(!p[101].gapLeft && p[101].gapRight && !p[101].gapTop && !p[101].gapBottom, "col 0 interior gap right only");
        CHECK(p[102].gapLeft && !p[102].gapRight && !p[102].gapTop && !p[102].gapBottom, "col 1 interior gap left only");

        m.focusWindow(101);
        CHECK(m.insertWindow(103), "insert 103 after col 0");
        CHECK(m.columns.size() == 3, "three columns");
        CHECK(m.columns[0].ids[0] == 101 && m.columns[1].ids[0] == 103 && m.columns[2].ids[0] == 102, "insertion order [101, 103, 102]");
        CHECK(m.focusedCol == 1, "focusedCol is newly inserted index 1");
    }

    void testNiriFitCameraCenterAndPan() {
        CLeftscrollModel m;
        const SRect      area{0.0, 0.0, 1000.0, 800.0};
        m.insertWindow(1);
        m.insertWindow(2);
        m.insertWindow(3);
        m.insertWindow(4);

        m.computePlacements(area, 4.0);
        CHECK_NEAR(m.offset, 600.0, 1e-6, "focus col 3 clamps to maxOffset 600");

        m.focusCol(-1);
        m.computePlacements(area, 4.0);
        CHECK_NEAR(m.offset, 600.0, 1e-6, "already-visible col 2 does not move camera");

        m.focusCol(-1);
        m.computePlacements(area, 4.0);
        CHECK_NEAR(m.offset, 396.0, 1e-6, "minimal camera move to col 1 leftX = 396");

        m.centerCamera(area.w);
        CHECK_NEAR(m.offset, 100.0, 1e-6, "centerCamera sets offset = 100");
        m.computePlacements(area, 4.0);
        CHECK_NEAR(m.offset, 100.0, 1e-6, "fitCamera preserves one-off centered offset");

        m.panCamera(250.0, area.w);
        CHECK_NEAR(m.offset, 0.0, 1e-6, "panCamera clamps at 0");
        m.panCamera(-350.0, area.w);
        CHECK_NEAR(m.offset, 350.0, 1e-6, "panCamera drags left to offset 350");
        m.panCamera(std::numeric_limits<double>::quiet_NaN(), area.w);
        CHECK_NEAR(m.offset, 350.0, 1e-6, "panCamera ignores NaN");
        auto snapped = m.snapAfterPan(area.w);
        CHECK(snapped == std::optional<uint64_t>(3) && m.focusedCol == 2, "snapAfterPan selects closest column center");

        m.focusWindow(2);
        m.resizeFocused("1.0");
        m.computePlacements(area, 4.0);
        CHECK_NEAR(m.offset, 400.0, 1e-6, "full-width col 1 left-aligns at colX=400");
    }

    void testRemovalFocusShiftAndCandidates() {
        CLeftscrollModel m;
        m.insertWindow(1);
        m.insertWindow(2);
        m.insertWindow(3);
        m.focusWindow(2);

        CHECK(m.getNextCandidate(2) == std::optional<uint64_t>(3), "candidate for middle col is right neighbor 3");
        m.removeWindow(2);
        CHECK(m.focusedCol == 1 && m.focusedWindowId() == std::optional<uint64_t>(3), "focus shifted to right survivor 3");

        CHECK(m.getNextCandidate(3) == std::optional<uint64_t>(1), "candidate for last col is left neighbor 1");
        m.removeWindow(3);
        CHECK(m.focusedCol == 0 && m.focusedWindowId() == std::optional<uint64_t>(1), "focus shifted to remaining col 1");

        CHECK(!m.getNextCandidate(1).has_value(), "no candidate when last window removed");
        m.removeWindow(1);
        CHECK(m.columns.empty() && m.focusedCol == 0 && m.offset == 0.0, "empty workspace resets offset and focus");
    }

    void testConsumeExpelAndStacking() {
        CLeftscrollModel m;
        const SRect      area{0.0, 0.0, 1000.0, 900.0};
        m.insertWindow(1);
        m.insertWindow(2);
        m.insertWindow(3);
        m.focusWindow(1);

        CHECK(m.consume(), "consume succeeds");
        CHECK(m.columns.size() == 2, "two columns after consume");
        CHECK(m.columns[0].ids == std::vector<uint64_t>({1, 2}), "col 0 stacks [1, 2]");
        CHECK(m.focusedCol == 0 && m.focusedWindowId() == std::optional<uint64_t>(1), "focus stays on 1");

        auto p = m.computePlacements(area, 4.0);
        CHECK_NEAR(p[1].rect.y, 0.0, 1e-6, "stacked row 0 y == 0");
        CHECK_NEAR(p[1].rect.h, 450.0, 1e-6, "stacked row 0 h == 450");
        CHECK_NEAR(p[2].rect.y, 450.0, 1e-6, "stacked row 1 y == 450");
        CHECK(!p[1].gapTop && p[1].gapBottom, "row 0 has bottom interior gap only");
        CHECK(p[2].gapTop && !p[2].gapBottom, "row 1 has top interior gap only");

        CHECK(m.moveWinInCol(1), "movewin d succeeds");
        CHECK(m.columns[0].ids == std::vector<uint64_t>({2, 1}), "col 0 reordered [2, 1]");
        CHECK(m.columns[0].focus == 1 && m.focusedWindowId() == std::optional<uint64_t>(1), "focus follows 1 to bottom");

        CHECK(m.expel(), "expel succeeds");
        CHECK(m.columns.size() == 3, "three columns after expel");
        CHECK(m.columns[0].ids == std::vector<uint64_t>({2}), "col 0 has [2]");
        CHECK(m.columns[1].ids == std::vector<uint64_t>({1}), "col 1 has expelled [1]");
        CHECK(m.focusedCol == 0 && m.focusedWindowId() == std::optional<uint64_t>(2), "focus stays on source col 0");

        m.focusWindow(1);
        CHECK(m.consumeOrExpel(), "consume_or_expel solo merges left");
        CHECK(m.columns.size() == 2, "two columns after merge left");
        CHECK(m.columns[0].ids == std::vector<uint64_t>({2, 1}), "col 0 has [2, 1]");
        CHECK(m.focusedCol == 0 && m.focusedWindowId() == std::optional<uint64_t>(1), "focus follows 1 into col 0");

        CHECK(m.consumeOrExpel(), "consume_or_expel stacked expels right");
        CHECK(m.columns.size() == 3, "three columns after expel right");
        CHECK(m.columns[1].ids == std::vector<uint64_t>({1}), "col 1 has [1]");
        CHECK(m.focusedCol == 1 && m.focusedWindowId() == std::optional<uint64_t>(1), "focus follows 1 to new col 1");
    }

    void testConsumeDecrementsSrcFocus() {
        CLeftscrollModel m;
        m.insertWindow(1);
        m.insertWindow(2);
        m.insertWindow(3);
        m.insertWindow(4);
        // Stack 2, 3, 4 into col 1 and focus window 4 (src.focus == 2).
        m.focusWindow(2);
        CHECK(m.consume(), "stack 3 into col 1");
        CHECK(m.consume(), "stack 4 into col 1");
        m.focusWindow(4);
        CHECK(m.columns[1].ids == std::vector<uint64_t>({2, 3, 4}) && m.columns[1].focus == 2, "col 1 is [2,3,4] focused on 4");

        m.focusWindow(1);
        CHECK(m.consume(), "col 0 consumes front (2) of col 1");
        CHECK(m.columns[1].ids == std::vector<uint64_t>({3, 4}), "col 1 left with [3, 4]");
        CHECK(m.columns[1].focus == 1 && m.columns[1].ids[m.columns[1].focus] == 4, "src.focus decremented from 2 -> 1 to stay on window 4");
    }

    void testResizeAndWrapFocus() {
        CLeftscrollModel m;
        m.insertWindow(1);
        m.insertWindow(2);

        CHECK(m.resizeFocused("-conf").first, "resize -conf from 0.4");
        CHECK_NEAR(m.columns[1].width, 0.333, 1e-6, "-conf from 0.4 -> 0.333");

        CHECK(m.resizeFocused("-conf").first, "resize -conf wrap");
        CHECK_NEAR(m.columns[1].width, 1.0, 1e-6, "-conf from 0.333 -> 1.0");
        CHECK(m.resizeFocused("+conf").first, "resize +conf wrap");
        CHECK_NEAR(m.columns[1].width, 0.333, 1e-6, "+conf from 1.0 -> 0.333");
        CHECK(m.resizeFocused("+conf").first, "resize +conf step");
        CHECK_NEAR(m.columns[1].width, 0.5, 1e-6, "+conf from 0.333 -> 0.5");

        CHECK(m.resizeFocused("+").first, "resize +");
        CHECK_NEAR(m.columns[1].width, 0.55, 1e-6, "+ step -> 0.55");
        CHECK(m.resizeFocused("-0.10").first, "resize -0.10");
        CHECK_NEAR(m.columns[1].width, 0.45, 1e-6, "-0.10 -> 0.45");
        CHECK(m.resizeFocused("+0.10").first, "resize +0.10");
        CHECK_NEAR(m.columns[1].width, 0.55, 1e-6, "+0.10 -> 0.55");
        CHECK(m.resizeFocused("0.01").first, "resize clamp min");
        CHECK_NEAR(m.columns[1].width, 0.1, 1e-6, "clamped to min_width 0.1");
        CHECK(m.resizeFocused("5.0").first, "resize clamp max");
        CHECK_NEAR(m.columns[1].width, 1.0, 1e-6, "clamped to max_width 1.0");
        CHECK(!m.resizeFocused("nan").first, "reject nan");
        CHECK(!m.resizeFocused("inf").first, "reject inf");
        CHECK(!m.resizeFocused("0.5abc").first, "reject trailing garbage");
        CHECK(!m.resizeFocused("abc").first, "reject non-numeric");
        CHECK(!m.resizeFocused("").first, "reject empty");

        CHECK(m.resizeTargetByPixels(2, -200.0, 1000.0), "pixel drag resize");
        CHECK_NEAR(m.columns[1].width, 0.8, 1e-6, "1.0 - 200/1000 == 0.8");

        m.focusWindow(1);
        CHECK(m.focusCol(-1) == std::optional<uint64_t>(1), "no wrap clamps at col 0");
        m.cfg.wrapFocus = true;
        CHECK(m.focusCol(-1) == std::optional<uint64_t>(2), "wrapFocus wraps col 0 -> col 1");
    }

    void testResizeConfClampBoundaryNoTrap() {
        SModelConfig cfg;
        cfg.minWidth     = 0.40;
        cfg.maxWidth     = 0.75;
        cfg.defaultWidth = 0.40;
        cfg.widthPresets = {0.20, 0.333, 0.50, 0.80, 1.00};
        CLeftscrollModel m(cfg);
        m.insertWindow(1);

        CHECK_NEAR(m.columns[0].width, 0.40, 1e-4, "initial width 0.40");
        CHECK(m.resizeFocused("+conf").first, "+conf #1");
        CHECK_NEAR(m.columns[0].width, 0.50, 1e-4, "0.40 -> 0.50");
        CHECK(m.resizeFocused("+conf").first, "+conf #2");
        CHECK_NEAR(m.columns[0].width, 0.75, 1e-4, "0.50 -> clamped 0.75");
        CHECK(m.resizeFocused("+conf").first, "+conf #3 wraps past clamp boundary");
        CHECK_NEAR(m.columns[0].width, 0.40, 1e-4, "0.75 -> wraps to 0.40 (never trapped!)");
        CHECK(m.resizeFocused("-conf").first, "-conf wraps back");
        CHECK_NEAR(m.columns[0].width, 0.75, 1e-4, "0.40 -> 0.75");
    }

    void testMoveColSwapAndDropAtPointPreRemoval() {
        CLeftscrollModel m;
        const SRect      area{0.0, 0.0, 1000.0, 800.0};
        m.insertWindow(1);
        m.insertWindow(2);
        m.insertWindow(3);

        CHECK(m.moveCol(-1), "movecol l from col 2");
        CHECK(m.columns[1].ids[0] == 3 && m.columns[2].ids[0] == 2 && m.focusedCol == 1, "swapped cols 1 and 2");

        CHECK(m.swapWindows(1, 2), "swapWindows 1 and 2");
        CHECK(m.columns[0].ids[0] == 2 && m.columns[2].ids[0] == 1, "swapped IDs 1 and 2");

        // Pre-removal coordinates & solo width preservation:
        // Col 0 (id 2): width 0.25 -> [0, 250], Col 1 (id 3): width 0.40 -> [250, 650], Col 2 (id 1): width 0.40 -> [650, 1050].
        m.focusWindow(2);
        m.setSize(0.25);
        m.offset = 0.0;

        // Drop col 0 (id 2, width 0.25) onto right edge of col 2 (x = 1040) -> becomes rightmost solo col with preserved width 0.25!
        CHECK(m.dropAtPoint(2, 1040.0, 400.0, area), "drop col 0 to right end");
        CHECK(m.columns.size() == 3 && m.columns[2].ids == std::vector<uint64_t>({2}) && m.focusedCol == 2, "id 2 moved to index 2");
        CHECK_NEAR(m.columns[2].width, 0.25, 1e-6, "dragged solo col preserved custom width 0.25");

        // Now move id 2 back to index 0, then drop id 2 onto pre-removal center of col 1 (id 3: [250, 650], center = 450)!
        // Before fix, removing col 0 shifted col 1 to [0, 400] so x=450 missed col 1 and landed on col 2!
        CHECK(m.dropAtPoint(2, -10.0, 400.0, area), "drop id 2 back to left edge");
        CHECK(m.columns[0].ids == std::vector<uint64_t>({2}), "id 2 at col 0");
        CHECK_NEAR(m.columns[0].width, 0.25, 1e-6, "id 2 kept width 0.25 at col 0");
        m.offset = 0.0;
        CHECK(m.dropAtPoint(2, 450.0, 600.0, area), "drop id 2 onto pre-removal center of col 1 (id 3)");
        CHECK(m.columns.size() == 2 && m.columns[0].ids.size() == 2 && m.columns[0].ids[0] == 3 && m.columns[0].ids[1] == 2,
              "id 2 stacked into col 1 (id 3), NOT shifted into col 2!");
    }

    void testReconcileTargetsMultiRemoveFocus() {
        CLeftscrollModel m;
        m.insertWindow(10);
        m.insertWindow(20);
        m.insertWindow(30);
        m.focusWindow(20);

        m.reconcileTargets({10, 30, 40});
        CHECK(m.columns.size() == 3, "reconciled 3 columns");
        CHECK(m.columns[0].ids[0] == 10 && m.columns[1].ids[0] == 30 && m.columns[2].ids[0] == 40, "reconciled order [10, 30, 40]");
        CHECK(m.focusedCol == 2 && m.focusedWindowId() == std::optional<uint64_t>(40), "new window 40 focused after reconcile");

        // Regression: removing TWO windows strictly before col.focus (origFocus=2) inside a stacked column!
        CLeftscrollModel ms;
        ms.insertWindow(1);
        ms.insertWindow(2);
        ms.insertWindow(3);
        ms.insertWindow(4);
        ms.focusWindow(1);
        ms.consume();
        ms.consume();
        ms.consume(); // single col [1, 2, 3, 4]
        ms.focusWindow(3); // col.focus == 2 (window 3)
        CHECK(ms.columns.size() == 1 && ms.columns[0].focus == 2, "stacked col [1,2,3,4] focused on 3 (idx 2)");

        ms.reconcileTargets({3, 4}); // removes BOTH 1 (ri=0) and 2 (ri=1) before origFocus=2!
        CHECK(ms.columns.size() == 1 && ms.columns[0].ids == std::vector<uint64_t>({3, 4}), "survived [3, 4]");
        CHECK(ms.columns[0].focus == 0 && ms.focusedWindowId() == std::optional<uint64_t>(3),
              "col.focus accurately shifted from 2 -> 0 (still pointing at window 3!)");
    }

    void testParitySpacesFocusRingFitAlignAndEdgeOps() {
        CLeftscrollModel m;
        const SRect      area{0.0, 0.0, 1000.0, 800.0};
        m.insertWindow(1);
        m.insertWindow(2);
        m.insertWindow(3);
        m.insertWindow(4);

        // focusFirst / focusLast / moveColEdge
        CHECK(m.focusFirst() == std::optional<uint64_t>(1) && m.focusedCol == 0, "focusFirst -> 1");
        CHECK(m.focusLast() == std::optional<uint64_t>(4) && m.focusedCol == 3, "focusLast -> 4");
        CHECK(m.moveColEdge(false) && m.focusedCol == 0 && m.columns[0].ids[0] == 4, "moveColEdge(beg) moves 4 to col 0");
        CHECK(m.moveColEdge(true) && m.focusedCol == 3 && m.columns[3].ids[0] == 4, "moveColEdge(end) moves 4 to col 3");

        // focusRing with suppression walks all 4 windows without oscillating
        m.focusWindow(1);
        m.focusWindow(2);
        m.focusWindow(3);
        m.focusWindow(4); // ring: [1, 2, 3, 4], cursor=3
        auto r1 = m.focusRingStep("prev");
        CHECK(r1 == std::optional<uint64_t>(3), "ring prev -> 3");
        m.focusWindow(*r1, false);
        auto r2 = m.focusRingStep("prev");
        CHECK(r2 == std::optional<uint64_t>(2), "ring prev -> 2");
        m.focusWindow(*r2, false);
        auto r3 = m.focusRingStep("prev");
        CHECK(r3 == std::optional<uint64_t>(1), "ring prev -> 1");

        // align + inhibitScroll + saveSpace/restoreSpace preserving alignX & inhibitScroll
        m.focusWindow(2);
        m.align("center", area.w);
        m.setInhibitScroll("on");
        CHECK(m.alignX == eAlign::Center && m.inhibitScroll, "align center & inhibitScroll on");
        m.saveSpace("work");

        m.setInhibitScroll("off");
        m.focusWindow(4);
        m.setSize(0.8);
        CHECK(m.restoreSpace("work"), "restoreSpace work succeeded");
        CHECK(m.alignX == eAlign::Center && m.inhibitScroll, "restoreSpace preserved alignX and inhibitScroll");
        CHECK_NEAR(m.columns[3].width, 0.4, 1e-6, "restoreSpace restored col 3 width");
        CHECK(m.deleteSpace("work") && !m.deleteSpace("work"), "deleteSpace removes once");

        // fit modes + toggle-restore + invalid sub rejected
        m.setInhibitScroll("off");
        CHECK(!m.fit("bogus", false, area.w, 4.0), "fit rejects invalid arg");
        CHECK(m.fit("all", true, area.w, 4.0), "fit all equal");
        CHECK_NEAR(m.columns[0].width, 0.25, 1e-6, "fit all 4 cols -> 0.25");
        CHECK(m.fit("all", true, area.w, 4.0), "fit all toggle restore");
        CHECK_NEAR(m.columns[0].width, 0.4, 1e-6, "fit all restored to 0.4");

        // toggleSize this & restore
        m.toggleSize("this", 0.9);
        CHECK_NEAR(m.columns[m.focusedCol].width, 0.9, 1e-6, "toggleSize -> 0.9");
        m.toggleSize("this", 0.9);
        CHECK_NEAR(m.columns[m.focusedCol].width, 0.4, 1e-6, "toggleSize restored -> 0.4");
    }
} // namespace

int main(int argc, char** argv) {
    std::string filter;
    for (int i = 1; i + 1 < argc; ++i) {
        if (std::string(argv[i]) == "--filter")
            filter = argv[i + 1];
    }

    const std::vector<std::pair<std::string, std::function<void()>>> suites = {
        {"insertion_and_left_alignment", testInsertionAndLeftAlignment},
        {"niri_fit_camera_center_pan", testNiriFitCameraCenterAndPan},
        {"removal_focus_shift", testRemovalFocusShiftAndCandidates},
        {"consume_expel_stacking", testConsumeExpelAndStacking},
        {"consume_decrements_src_focus", testConsumeDecrementsSrcFocus},
        {"resize_and_wrap_focus", testResizeAndWrapFocus},
        {"resize_conf_clamp_boundary", testResizeConfClampBoundaryNoTrap},
        {"movecol_swap_drop_preremoval", testMoveColSwapAndDropAtPointPreRemoval},
        {"reconcile_multi_remove_focus", testReconcileTargetsMultiRemoveFocus},
        {"parity_spaces_ring_fit_align", testParitySpacesFocusRingFitAlignAndEdgeOps},
    };

    size_t executed = 0;
    for (const auto& [name, fn] : suites) {
        if (!filter.empty() && name.find(filter) == std::string::npos)
            continue;
        ++executed;
        fn();
    }

    if (g_failures == 0) {
        std::cout << "LEFTSCROLL_MODEL_TESTS_PASS (" << executed << " suites)\n";
        return 0;
    }
    std::cerr << g_failures << " test assertion(s) failed.\n";
    return 1;
}
