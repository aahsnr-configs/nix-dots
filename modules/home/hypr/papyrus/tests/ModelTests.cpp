#include "PapyrusModel.hpp"
#include "OverviewAnim.hpp"

#include <cmath>
#include <cstdlib>
#include <functional>
#include <iostream>
#include <limits>
#include <string>
#include <vector>

using namespace Papyrus;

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

    constexpr SRect kArea{0.0, 0.0, 1920.0, 1080.0};

    struct SSuite {
        std::string           name;
        std::function<void()> fn;
    };

    void runOriginalSuites(std::vector<SSuite>& suites) {
        // 1. Solo 0.43 strip left-aligned by default; subsequent windows open to the right; explicit center_horiz still centers
        suites.push_back({"01_solo_left_default_and_explicit_center", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            auto p = m.computePlacements(kArea, 4.0);
            CHECK_NEAR(p[1].x, 0.0, 1.0, "solo default left-aligned x");
            CHECK_NEAR(p[1].w, 825.6, 1.0, "solo width 0.43");
            CHECK_NEAR(p[1].h, 1080.0, 1.0, "solo height 1.0");

            m.insertWindow(2);
            auto p2 = m.computePlacements(kArea, 4.0);
            CHECK_NEAR(p2[1].x, 0.0, 1.0, "win1 stays flush left when win2 opens");
            CHECK_NEAR(p2[2].x, 825.6, 1.0, "win2 opens directly to the right of win1");

            CPapyrusModel mc;
            CHECK(mc.setMode("center_horiz"), "explicit set_mode center_horiz");
            mc.insertWindow(1);
            auto pc = mc.computePlacements(kArea, 4.0);
            CHECK_NEAR(pc[1].x, 547.2, 1.0, "explicit center_horiz centers solo window");
        }});

        // 2. Simultaneous 2D strips via set_mode v / h
        suites.push_back({"02_2d_strips_mode", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            m.insertWindow(2);
            CHECK(m.setMode("v after"), "set_mode v after");
            m.insertWindow(3);
            m.insertWindow(4);
            auto p = m.computePlacements(kArea, 4.0);
            CHECK_NEAR(p[2].x, p[3].x, 1.0, "2D col2 win2==win3 x");
            CHECK_NEAR(p[3].x, p[4].x, 1.0, "2D col2 win3==win4 x");
            CHECK_NEAR(p[2].y, -2160.0, 1.5, "2D col2 win2 offscreen above");
            CHECK_NEAR(p[3].y, -1080.0, 1.5, "2D col2 win3 offscreen above");
            CHECK_NEAR(p[4].y, 0.0, 1.5, "2D col2 win4 in view");

            CHECK(m.setMode("h"), "set_mode h");
            m.insertWindow(5);
            auto p2 = m.computePlacements(kArea, 4.0);
            CHECK(p2[5].x > p2[4].x + 10.0, "set_mode h creates new column");
        }});

        // 3. Per-column vertical scroll memory across horizontal column switches
        suites.push_back({"03_per_col_scroll_memory", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            m.insertWindow(2);
            m.setMode("v");
            m.insertWindow(3);
            m.insertWindow(4);
            m.focusDir("u");
            auto p1 = m.computePlacements(kArea, 4.0);
            CHECK_NEAR(p1[3].y, 0.0, 1.0, "col2 focused win3 at y=0");
            CHECK_NEAR(p1[2].y, -1080.0, 1.0, "col2 win2 above");
            CHECK_NEAR(p1[4].y, 1080.0, 1.0, "col2 win4 below");

            m.focusDir("l");
            auto p2 = m.computePlacements(kArea, 4.0);
            CHECK_NEAR(p2[3].y, 0.0, 1.0, "col2 retains vertical offsetY when unfocused");
            CHECK_NEAR(p2[4].y, 1080.0, 1.0, "col2 win4 stays offscreen below");
        }});

        // 4. Independent vertical sizing + fit_size v equal + restore
        suites.push_back({"04_vertical_sizing_fit", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            m.setMode("v");
            m.insertWindow(2);
            m.resizeDelta(false, -0.25);
            auto p = m.computePlacements(kArea, 4.0);
            CHECK_NEAR(p[2].h, 1080.0 * 0.75, 2.0, "independent vertical resize");
            CHECK_NEAR(p[1].h, 1080.0, 1.0, "sibling height untouched");

            m.fitSize(false, "all", true, kArea.w, kArea.h, 4.0);
            auto pf = m.computePlacements(kArea, 4.0);
            CHECK_NEAR(pf[1].h, 540.0, 1.5, "fit_size v all equal h1");
            CHECK_NEAR(pf[2].h, 540.0, 1.5, "fit_size v all equal h2");

            m.fitSize(false, "all", true, kArea.w, kArea.h, 4.0);
            auto pr = m.computePlacements(kArea, 4.0);
            CHECK_NEAR(pr[1].h, 1080.0, 1.5, "fit_size v toggle restore h1");
            CHECK_NEAR(pr[2].h, 1080.0 * 0.75, 2.0, "fit_size v toggle restore h2");
        }});

        // 5. toggle_size this 1.0 1.0 + restore
        suites.push_back({"05_toggle_size", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            m.toggleSize("this", 1.0, 1.0);
            auto p1 = m.computePlacements(kArea, 4.0);
            CHECK_NEAR(p1[1].w, 1920.0, 1.5, "toggle_size maximized w");
            m.toggleSize("this", 1.0, 1.0);
            auto p2 = m.computePlacements(kArea, 4.0);
            CHECK_NEAR(p2[1].w, 1920.0 * 0.43, 1.5, "toggle_size restored w");
        }});

        // 6. Edge pinning partition invariant & focus navigation
        suites.push_back({"06_edge_pinning", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            m.insertWindow(2);
            m.insertWindow(3);
            m.focusWindow(2);
            m.setSize(true, 0.25);
            m.pin("beginning");
            auto p = m.computePlacements(kArea, 4.0);
            CHECK_NEAR(p[2].x, 0.0, 1.0, "pinned start x=0");
            CHECK_NEAR(p[2].w, 480.0, 1.0, "pinned start w=480");
            CHECK(p[3].x > p[1].x, "unpinned order preserved");
            auto nxt = m.focusDir("r");
            CHECK(nxt.has_value() && *nxt == 1, "focus r from pin moves to first unpinned");
        }});

        // 7. fit visible without 4px edge clip
        suites.push_back({"07_fit_visible", [] {
            CPapyrusModel m;
            for (uint64_t id = 1; id <= 4; ++id)
                m.insertWindow(id);
            m.focusWindow(2);
            m.setSize(true, 0.6);
            m.focusWindow(3);
            m.setSize(true, 0.6);
            m.computePlacements(kArea, 4.0);
            m.fitSize(true, "visible", false, kArea.w, kArea.h, 4.0);
            auto p = m.computePlacements(kArea, 4.0);
            CHECK_NEAR(p[2].x, 0.0, 1.0, "fit visible left strip flush at 0");
            CHECK_NEAR(p[3].x + p[3].w, 1920.0, 1.5, "fit visible right strip flush at 1920");
        }});

        // 8. Overview holdCamera keeps vertical/horizontal cameras steady while zoomed out
        suites.push_back({"08_hold_camera", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            m.setMode("v");
            m.insertWindow(2);
            m.insertWindow(3);
            auto p1 = m.computePlacements(kArea, 4.0, false);
            CHECK_NEAR(p1[3].y, 0.0, 1.0, "initial win3 at y=0");
            m.focusWindow(1);
            auto pHeld = m.computePlacements(kArea, 4.0, true);
            CHECK_NEAR(pHeld[3].y, 0.0, 1.0, "holdCamera keeps win3 steady");
            auto pReleased = m.computePlacements(kArea, 4.0, false);
            CHECK_NEAR(pReleased[1].y, 0.0, 1.0, "releasing holdCamera scrolls straight to win1");
        }});

        // 9. move nomode extracts and stacks across columns
        suites.push_back({"09_move_nomode", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            m.insertWindow(2);
            m.moveDir("l", true);
            CHECK(m.strips.size() == 1 && m.strips[0].windows.size() == 2, "move nomode stacked win2 into col1");
            m.moveDir("r", true);
            CHECK(m.strips.size() == 2 && m.strips[1].windows[0].id == 2, "move nomode extracted win2 into col2");
        }});

        // 10. fitsplit + transpose + spaces + focusRing
        suites.push_back({"10_fitsplit_spaces_transpose", [] {
            CPapyrusModel m;
            m.setMode("fitsplit");
            m.insertWindow(1);
            m.insertWindow(2);
            auto p = m.computePlacements(kArea, 4.0);
            CHECK_NEAR(p[1].w, 960.0, 1.5, "fitsplit auto-splits 2 columns");
            CHECK_NEAR(p[2].w, 960.0, 1.5, "fitsplit col2");

            m.saveSpace("work");
            m.setMode("nofit");
            m.setSize(true, 0.8);
            CHECK(m.restoreSpace("work"), "restoreSpace returns true");
            auto pr = m.computePlacements(kArea, 4.0);
            CHECK_NEAR(pr[1].w, 960.0, 1.5, "restoreSpace restores width");

            auto prev = m.focusRingStep("prev");
            CHECK(prev.has_value() && *prev == 1, "focusRing prev switches to win1");

            m.transpose();
            auto pt = m.computePlacements(kArea, 4.0);
            CHECK_NEAR(pt[1].w, 1920.0, 1.5, "transpose full width row");
        }});

        // 11. Middle-mouse panCamera & snapAfterPan
        suites.push_back({"11_pan_and_snap", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            m.insertWindow(2);
            m.insertWindow(3);
            m.focusWindow(1);
            m.computePlacements(kArea, 4.0);
            m.panCamera(-1400.0, 0.0, kArea.w, kArea.h);
            auto snapped = m.snapAfterPan(kArea.w, kArea.h);
            CHECK(snapped.has_value() && *snapped == 3, "snapAfterPan selects rightmost window");
        }});

        // 12. 2D neighbor visual-gap topology
        suites.push_back({"12_gap_topology", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            auto p1 = m.computeDetailedPlacements(kArea, 4.0);
            CHECK(!p1[1].gapLeft && !p1[1].gapRight && !p1[1].gapTop && !p1[1].gapBottom, "solo window has no inner gaps");

            m.insertWindow(2);
            m.setMode("v");
            m.insertWindow(3);
            auto p2 = m.computeDetailedPlacements(kArea, 4.0);
            CHECK(!p2[1].gapLeft && p2[1].gapRight && !p2[1].gapTop && !p2[1].gapBottom, "col1 gaps right only");
            CHECK(p2[2].gapLeft && !p2[2].gapRight && !p2[2].gapTop && p2[2].gapBottom, "col2 top window gaps left+bottom");
            CHECK(p2[3].gapLeft && !p2[3].gapRight && p2[3].gapTop && !p2[3].gapBottom, "col2 bottom window gaps left+top");

            m.transpose();
            auto p3 = m.computeDetailedPlacements(kArea, 4.0);
            CHECK(!p3[1].gapTop && p3[1].gapBottom && !p3[1].gapLeft && !p3[1].gapRight, "transposed row1 gaps bottom only");
            CHECK(p3[2].gapTop && !p3[2].gapBottom && !p3[2].gapLeft && p3[2].gapRight, "transposed row2 left window gaps top+right");
        }});

        // 13. toggle_size all on multi-window column preserves original strip width
        suites.push_back({"13_toggle_size_all", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            m.setMode("v");
            m.insertWindow(2);
            m.focusWindow(1);
            m.setSize(false, 0.4);
            m.focusWindow(2);
            m.setSize(false, 0.6);

            m.toggleSize("all", 1.0, 1.0);
            CHECK_NEAR(m.strips[0].width, 1.0, 1e-6, "toggleSize all maximizes strip width");
            CHECK_NEAR(m.strips[0].windows[0].height, 1.0, 1e-6, "toggleSize all maximizes win1 height");
            CHECK_NEAR(m.strips[0].windows[1].height, 1.0, 1e-6, "toggleSize all maximizes win2 height");

            m.toggleSize("all", 1.0, 1.0);
            CHECK_NEAR(m.strips[0].width, 0.43, 1e-6, "toggleSize all restores original 0.43 strip width");
            CHECK_NEAR(m.strips[0].windows[0].height, 0.4, 1e-6, "toggleSize all restores win1 height");
            CHECK_NEAR(m.strips[0].windows[1].height, 0.6, 1e-6, "toggleSize all restores win2 height");
        }});

        // 14. removeWindow fitsplit + promote solo height
        suites.push_back({"14_remove_fitsplit_promote", [] {
            CPapyrusModel m;
            m.setMode("fitsplit");
            m.insertWindow(1);
            m.setMode("v");
            m.insertWindow(2);
            m.insertWindow(3);
            m.removeWindow(3);
            CHECK_NEAR(m.strips[0].windows[0].height, 0.5, 1e-4, "fitsplit rescales remaining 2 windows to 0.5");
            CHECK_NEAR(m.strips[0].windows[1].height, 0.5, 1e-4, "fitsplit rescales win2 to 0.5");
            m.removeWindow(2);
            CHECK_NEAR(m.strips[0].windows[0].height, 1.0, 1e-4, "fitsplit rescales sole remaining window back to 1.0");

            CPapyrusModel m2;
            m2.insertWindow(10);
            m2.setMode("v");
            m2.insertWindow(11);
            m2.setSize(false, 0.5);
            m2.promote();
            CHECK(m2.strips.size() == 2, "promote creates second strip");
            CHECK_NEAR(m2.strips[1].windows[0].height, 1.0, 1e-4, "promoted solo window resets height to 1.0");
        }});

        // 15. dropAtPoint onto empty canvas preserves width and ignores vertical insert mode
        suites.push_back({"15_drop_empty_canvas", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            m.setSize(true, 0.35);
            m.insertWindow(2);
            m.setMode("v");
            m.dropAtPoint(1, 1890.0, 500.0, kArea, 4.0);
            CHECK(m.strips.size() == 2 && m.strips[1].windows[0].id == 1, "dropAtPoint on empty right canvas appends strip");
            CHECK_NEAR(m.strips[1].width, 0.35, 1e-4, "dropAtPoint preserves dragged solo strip width");
        }});

        // 16. setMode override flags & nofocus forced-row focusIdx adjustment
        suites.push_back({"16_setmode_overrides_nofocus", [] {
            CPapyrusModel m;
            CHECK(!m.mode.centerHorizOverridden && !m.mode.centerVertOverridden, "initial center override flags false");
            m.setMode("nocenter_horiz nocenter_vert nofocus");
            CHECK(m.mode.centerHorizOverridden && m.mode.centerVertOverridden, "setMode marks center overrides");
            m.insertWindow(1);
            m.insertWindow(2, 0, 0);
            CHECK(m.strips[0].focusIdx == 1 && m.focusedWindowId() == 1, "nofocus forced-row insert before focus preserves focused window");
        }});

        // 17. Hybrid Tree-in-Strip: tabbed container + tab bar geometry + hidden tabs
        suites.push_back({"17_hybrid_tabbed_column", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            m.insertWindow(2);
            CHECK(m.makeGroup("tab"), "makeGroup tab wraps focused column");
            m.insertWindow(3);
            CHECK(m.strips.size() == 2, "tabbed column still occupies 1 scrolling column");
            auto p = m.computeDetailedPlacements(kArea, 4.0);
            CHECK(p[2].hidden && !p[3].hidden, "inactive tab hidden, active tab visible");
            CHECK(m.lastTabBars.size() == 1 && m.lastTabBars[0].segments.size() == 2, "1 tab bar with 2 segments");
            CHECK(m.lastTabBars[0].segments[0].childIndex == 0 && m.lastTabBars[0].segments[1].childIndex == 1, "tab segments store original childIndex");
            CHECK_NEAR(p[3].rect.y, 28.0, 1.0, "active tab offset below 22+6 tab bar");
            CHECK_NEAR(m.lastTabBars[0].barRect.h, 22.0, 1.0, "tab bar height 22");

            // Verify 37% centered width ratio scales barRect and keeps every segment within the 37% span.
            const double fullBarX = m.lastTabBars[0].barRect.x;
            const double fullBarW = m.lastTabBars[0].barRect.w;
            m.cfg.tree.tabBarWidthRatio = 0.37;
            m.cfg.tree.tabBarCenter     = true;
            auto pRatio = m.computeDetailedPlacements(kArea, 4.0);
            (void)pRatio;
            CHECK(m.lastTabBars.size() == 1 && m.lastTabBars[0].segments.size() == 2, "37% tab bar keeps 2 segments");
            CHECK_NEAR(m.lastTabBars[0].barRect.w, fullBarW * 0.37, 0.5, "tabBarWidthRatio=0.37 covers 37% of window width");
            CHECK_NEAR(m.lastTabBars[0].barRect.x + m.lastTabBars[0].barRect.w * 0.5, fullBarX + fullBarW * 0.5, 0.5, "centered 37% tab bar aligns to window center");
            CHECK(m.lastTabBars[0].segments[1].rect.x + m.lastTabBars[0].segments[1].rect.w <= m.lastTabBars[0].barRect.x + m.lastTabBars[0].barRect.w + 0.5,
                  "all tab segments fit within 37% tab bar rect");
            m.cfg.tree.tabBarWidthRatio = 1.0;
            m.cfg.tree.tabBarCenter     = false;

            auto sw = m.focusTab("l", std::nullopt, true);
            CHECK(sw.has_value() && *sw == 2, "focusTab l switches to win 2");
            auto p2 = m.computeDetailedPlacements(kArea, 4.0);
            CHECK(!p2[2].hidden && p2[3].hidden, "after focusTab win 2 visible and win 3 hidden");

            auto left = m.focusDir("l");
            CHECK(left.has_value() && *left == 1, "focus l crosses from tabbed col2 to col1");
        }});

        // 17b. Centered 37% tab bar monotonic shrinking (wide & narrow) + nested tab bar width/depth decay
        suites.push_back({"17b_tab_bar_shrinking_and_nested_decay", [] {
            auto verifyShrinking = [](const SRect& box, const char* label) {
                SModelConfig cfg;
                cfg.tree.tabBarWidthRatio       = 0.37;
                cfg.tree.tabBarCenter           = true;
                cfg.tree.tabBarNestedWidthDecay = 0.82;
                CPapyrusModel m(cfg, eWorkspaceMode::Tree);
                m.insertWindow(1);
                CHECK(m.changeGroup("tab"), "root switches to tabbed");

                double prevSegW = 1e9;
                for (uint64_t n = 1; n <= 20; ++n) {
                    if (n > 1)
                        m.insertWindow(n);
                    auto p = m.computeDetailedPlacements(box, 0.0);
                    (void)p;
                    CHECK(m.lastTabBars.size() == 1, "single top-level tab bar");
                    const auto& bar = m.lastTabBars[0];
                    CHECK(bar.tabDepth == 0, "top-level tab bar has depth 0");
                    CHECK_NEAR(bar.barRect.w, box.w * 0.37, 0.5, label);
                    CHECK_NEAR(bar.barRect.x + bar.barRect.w * 0.5, box.x + box.w * 0.5, 0.5, "tab bar stays horizontally centered");
                    CHECK(bar.segments.size() == n, "segment count matches tab count");
                    const double segW = bar.segments[0].rect.w;
                    CHECK(segW > 1.0, "segment width stays visible (>1px) even at 20 tabs");
                    CHECK(segW < prevSegW, "segment width strictly shrinks as more tabs are added");
                    prevSegW = segW;
                    for (size_t i = 0; i < bar.segments.size(); ++i) {
                        const auto& s = bar.segments[i];
                        CHECK(s.childIndex == i, "segment childIndex sequential");
                        CHECK(s.rect.x >= bar.barRect.x - 0.01 && s.rect.x + s.rect.w <= bar.barRect.x + bar.barRect.w + 0.01,
                              "every segment stays strictly inside 37% barRect without overflow");
                    }
                }
            };
            verifyShrinking({0.0, 0.0, 1920.0, 1080.0}, "wide 1920px 37% tab bar");
            verifyShrinking({0.0, 0.0, 320.0, 900.0}, "narrow 320px 37% tab bar");

            // Nested tabbed containers step down in width and increment tabDepth while staying centered.
            SModelConfig nestedCfg;
            nestedCfg.tree.tabBarWidthRatio       = 0.37;
            nestedCfg.tree.tabBarCenter           = true;
            nestedCfg.tree.tabBarNestedWidthDecay = 0.82;
            CPapyrusModel nm(nestedCfg, eWorkspaceMode::Tree);
            nm.insertWindow(10);
            nm.changeGroup("tab");
            nm.insertWindow(11);
            CHECK(nm.makeGroup("tab"), "depth-1 nested tab group created");
            nm.insertWindow(12);
            CHECK(nm.makeGroup("tab"), "depth-2 nested tab group created");
            nm.insertWindow(13);
            auto np = nm.computeDetailedPlacements({0.0, 0.0, 1920.0, 1080.0}, 0.0);
            (void)np;
            CHECK(nm.lastTabBars.size() == 3, "3 stacked nested tab bars emitted");
            CHECK(nm.lastTabBars[0].tabDepth == 0 && nm.lastTabBars[1].tabDepth == 1 && nm.lastTabBars[2].tabDepth == 2,
                  "nested tab bars track depth 0, 1, 2");
            CHECK_NEAR(nm.lastTabBars[0].barRect.w, 1920.0 * 0.37, 0.5, "depth 0 width = 37%");
            CHECK_NEAR(nm.lastTabBars[1].barRect.w, 1920.0 * 0.37 * 0.82, 0.5, "depth 1 width steps down by 0.82");
            CHECK_NEAR(nm.lastTabBars[2].barRect.w, 1920.0 * 0.37 * 0.82 * 0.82, 0.5, "depth 2 width steps down by 0.82^2");
            for (const auto& bar : nm.lastTabBars)
                CHECK_NEAR(bar.barRect.x + bar.barRect.w * 0.5, 960.0, 0.5, "every nested tab bar remains horizontally centered");
        }});

        // 18. locktab prevents new windows from joining the locked tab container
        suites.push_back({"18_locktab", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            m.makeGroup("tab");
            m.insertWindow(2);
            CHECK(m.setTabLock(eTabLockOp::Lock) && m.isActiveTabLocked(), "locktab locks active tab group");
            m.insertWindow(3);
            CHECK(m.strips.size() == 2, "new window opens outside locked tab group");
            m.focusWindow(1);
            CHECK(m.setTabLock(eTabLockOp::Unlock) && !m.isActiveTabLocked(), "locktab unlocks active tab group");
            m.insertWindow(4);
            CHECK(m.strips.size() == 2 && m.strips[0].windows[0].tree.windowCount() == 3, "unlocked tab group accepts new tab");
        }});

        // 19. changeGroup transitions
        suites.push_back({"19_changegroup", [] {
            CPapyrusModel m(SModelConfig{}, eWorkspaceMode::Tree);
            m.insertWindow(1);
            m.insertWindow(2);
            CHECK(m.changeGroup("v") && m.rootTree.root->layout == eGroupLayout::SplitV, "changeGroup v -> SplitV");
            CHECK(m.changeGroup("tab") && m.rootTree.root->layout == eGroupLayout::Tabbed, "changeGroup tab -> Tabbed");
            CHECK(m.changeGroup("untab") && m.rootTree.root->layout == eGroupLayout::SplitV, "untab restored SplitV");
            CHECK(m.changeGroup("opposite") && m.rootTree.root->layout == eGroupLayout::SplitH, "opposite -> SplitH");
            CHECK(m.changeGroup("toggletab") && m.rootTree.root->isTabbed(), "toggletab -> Tabbed");
            CHECK(m.changeGroup("toggletab") && m.rootTree.root->layout == eGroupLayout::SplitH, "toggletab -> SplitH");
        }});

        // 20. makeGroup toggle + ephemeral auto-unwrap
        suites.push_back({"20_makegroup_ephemeral_toggle", [] {
            CPapyrusModel m(SModelConfig{}, eWorkspaceMode::Tree);
            m.insertWindow(1);
            m.insertWindow(2);
            CHECK(m.makeGroup("v", false, eEphemeralArg::Ephemeral), "create staged ephemeral vertical subgroup");
            CHECK(m.rootTree.root->children[1]->isGroup() && m.rootTree.root->children[1]->ephemeral == eEphemeral::Staged, "subgroup is staged");
            m.insertWindow(3);
            CHECK(m.rootTree.root->children[1]->ephemeral == eEphemeral::Active, "2nd child activates ephemeral group");
            m.removeWindow(3);
            CHECK(m.rootTree.root->children[1]->isWindow() && m.rootTree.root->children[1]->windowId == 2, "ephemeral group auto-unwrapped");

            CHECK(m.makeGroup("v", true, eEphemeralArg::Default) && m.rootTree.root->children[1]->isGroup(), "makeGroup v creates subgroup");
            CHECK(m.makeGroup("v", true, eEphemeralArg::Default) && m.rootTree.root->children[1]->isWindow(), "makeGroup v toggle unwraps");
        }});

        // 21. node_collapse_policy 0/1/2
        suites.push_back({"21_collapse_policies", [] {
            SModelConfig c2;
            c2.tree.collapsePolicy = eCollapsePolicy::KeepIfParentTabbed;
            CPapyrusModel m2(c2, eWorkspaceMode::Tree);
            m2.insertWindow(1);
            m2.changeGroup("tab");
            m2.makeGroup("v");
            m2.makeGroup("h");
            m2.insertWindow(2);
            m2.insertWindow(3);
            m2.removeWindow(3);
            CHECK(m2.rootTree.root->children[0]->layout == eGroupLayout::SplitV && m2.rootTree.root->children[0]->children[0]->layout == eGroupLayout::SplitH,
                  "policy 2 keeps single-group child inside Tabbed parent");

            CPapyrusModel m2s(c2, eWorkspaceMode::Tree);
            m2s.insertWindow(1);
            m2s.insertWindow(2);
            m2s.makeGroup("v");
            m2s.makeGroup("h");
            m2s.insertWindow(3);
            m2s.insertWindow(4);
            m2s.removeWindow(4);
            CHECK(m2s.rootTree.root->children[1]->layout == eGroupLayout::SplitH, "policy 2 collapses SplitV under SplitH");

            SModelConfig c1;
            c1.tree.collapsePolicy = eCollapsePolicy::KeepAll;
            CPapyrusModel m1(c1, eWorkspaceMode::Tree);
            m1.insertWindow(1);
            m1.insertWindow(2);
            m1.makeGroup("v");
            m1.makeGroup("h");
            m1.insertWindow(3);
            m1.insertWindow(4);
            m1.removeWindow(4);
            CHECK(m1.rootTree.root->children[1]->layout == eGroupLayout::SplitV && m1.rootTree.root->children[1]->children[0]->layout == eGroupLayout::SplitH,
                  "policy 1 keeps single-group wrapper under Split parent");

            SModelConfig c0;
            c0.tree.collapsePolicy = eCollapsePolicy::RemoveAll;
            CPapyrusModel m0(c0, eWorkspaceMode::Tree);
            m0.insertWindow(1);
            m0.changeGroup("tab");
            m0.makeGroup("v");
            m0.makeGroup("h");
            m0.insertWindow(2);
            m0.insertWindow(3);
            m0.removeWindow(3);
            CHECK(m0.rootTree.root->children[0]->layout == eGroupLayout::SplitH && m0.windowCount() == 2, "policy 0 collapses inside Tabbed parent");
        }});

        // 22. group_inset
        suites.push_back({"22_group_inset", [] {
            SModelConfig c;
            c.tree.groupInset = 10.0;
            CPapyrusModel m(c, eWorkspaceMode::Tree);
            m.insertWindow(1);
            auto pRoot = m.computePlacements(kArea, 4.0);
            CHECK_NEAR(pRoot[1].w, 1920.0, 1.0, "root solo window in Tree mode has zero group_inset");
            m.insertWindow(2);
            m.makeGroup("v");
            auto pIns = m.computePlacements(kArea, 4.0);
            CHECK_NEAR(pIns[2].h, 1070.0, 1.0, "nested single-child SplitV applies 10px group_inset");
        }});

        // 23. tab_first_window
        suites.push_back({"23_tab_first_window", [] {
            SModelConfig c;
            c.tree.tabFirstWindow = true;
            CPapyrusModel m(c, eWorkspaceMode::Tree);
            m.insertWindow(1);
            CHECK(m.rootTree.root->isTabbed(), "tab_first_window initializes root as Tabbed");
            m.insertWindow(2);
            auto p = m.computeDetailedPlacements(kArea, 4.0);
            CHECK(m.lastTabBars.size() == 1 && m.lastTabBars[0].segments.size() == 2, "2-tab bar created");
            CHECK(p[1].hidden && !p[2].hidden, "win 1 hidden behind active tab win 2");
        }});

        // 24. changeFocus + raisedNodeRect
        suites.push_back({"24_changefocus_raised", [] {
            CPapyrusModel m(SModelConfig{}, eWorkspaceMode::Tree);
            m.insertWindow(1);
            m.insertWindow(2);
            m.makeGroup("v");
            m.insertWindow(3);
            m.computeDetailedPlacements(kArea, 4.0);
            CHECK(!m.hasRaisedGroupFocus() && m.collectActiveNodeWindows().size() == 1, "initial leaf focus");

            CHECK(m.changeFocus("raise") && m.hasRaisedGroupFocus(), "raise selects SplitV");
            CHECK(m.collectActiveNodeWindows().size() == 2, "raised SplitV covers 2 windows");
            m.computeDetailedPlacements(kArea, 4.0);
            CHECK(m.lastRaisedNodeRect.has_value(), "raisedNodeRect computed");
            CHECK_NEAR(m.lastRaisedNodeRect->w, 960.0, 1.5, "raised SplitV width 960px");

            CHECK(m.changeFocus("top") && m.collectActiveNodeWindows().size() == 3, "top covers all 3 windows");
            CHECK(m.changeFocus("lower") && m.collectActiveNodeWindows().size() == 2, "lower back to 2 windows");
            CHECK(m.changeFocus("bottom") && !m.hasRaisedGroupFocus(), "bottom returns to leaf");
        }});

        // 25. moveDir once vs descend
        suites.push_back({"25_movedir_once_vs_descend", [] {
            CPapyrusModel m(SModelConfig{}, eWorkspaceMode::Tree);
            m.insertWindow(1);
            m.insertWindow(2);
            m.makeGroup("v");
            m.insertWindow(3);
            m.focusWindow(1);
            m.moveDir("r", false, true, false);
            CHECK(m.rootTree.root->children.size() == 2 && m.rootTree.root->children[1]->isWindow() && m.rootTree.root->children[1]->windowId == 1,
                  "movewindow once=true skips descending into SplitV");
            m.moveDir("l", false, false, false);
            CHECK(m.rootTree.root->children[0]->isGroup() && m.rootTree.root->children[0]->children.size() == 3, "movewindow once=false descends into SplitV");
        }});

        // 26. focusDir visibleOnly
        suites.push_back({"26_focusdir_visible_only", [] {
            CPapyrusModel m(SModelConfig{}, eWorkspaceMode::Tree);
            m.insertWindow(1);
            m.insertWindow(2);
            m.makeGroup("tab");
            m.insertWindow(3);
            auto fVis = m.focusDir("l", true);
            CHECK(fVis.has_value() && *fVis == 1, "focusDir visibleOnly skips hidden tab 2");
            m.focusWindow(3);
            auto fAll = m.focusDir("l", false);
            CHECK(fAll.has_value() && *fAll == 2, "focusDir visibleOnly=false steps to tab 2");
        }});

        // 27. Multi-level expand / shrink / base
        suites.push_back({"27_expand_shrink_base", [] {
            CPapyrusModel m(SModelConfig{}, eWorkspaceMode::Tree);
            m.insertWindow(1);
            m.insertWindow(2);
            m.makeGroup("v");
            m.insertWindow(3);

            CHECK(m.expand("expand"), "expand level 1");
            auto p1 = m.computeDetailedPlacements(kArea, 4.0);
            CHECK(!p1[1].hidden && p1[2].hidden && !p1[3].hidden, "level 1 hides sibling 2");
            CHECK_NEAR(p1[3].rect.h, 1080.0, 1.5, "level 1 full height");
            CHECK_NEAR(p1[3].rect.w, 960.0, 1.5, "level 1 right half");

            CHECK(m.expand("expand"), "expand level 2");
            auto p2 = m.computeDetailedPlacements(kArea, 4.0);
            CHECK(p2[1].hidden && p2[2].hidden && !p2[3].hidden, "level 2 hides 1 and 2");
            CHECK_NEAR(p2[3].rect.w, 1920.0, 1.5, "level 2 full width");

            CHECK(m.expand("shrink"), "shrink returns to level 1");
            auto p3 = m.computeDetailedPlacements(kArea, 4.0);
            CHECK(!p3[1].hidden && p3[2].hidden && !p3[3].hidden, "shrink restores win 1");

            CHECK(m.expand("base"), "base clears expansion");
            auto p4 = m.computeDetailedPlacements(kArea, 4.0);
            CHECK(!p4[1].hidden && !p4[2].hidden && !p4[3].hidden, "base restores all windows");
        }});

        // 28. Tree resizeNode + equalize
        suites.push_back({"28_tree_resize_equalize", [] {
            CPapyrusModel m(SModelConfig{}, eWorkspaceMode::Tree);
            m.insertWindow(1);
            m.insertWindow(2);
            m.focusWindow(1);
            m.resizeDelta(true, 0.2);
            auto pRes = m.computePlacements(kArea, 4.0);
            CHECK(pRes[1].w > pRes[2].w + 200.0, "resizeDelta widens left tree node");
            CHECK(m.equalize(false), "equalize resets ratios");
            auto pEq = m.computePlacements(kArea, 4.0);
            CHECK_NEAR(pEq[1].w, 960.0, 1.5, "equalize left");
            CHECK_NEAR(pEq[2].w, 960.0, 1.5, "equalize right");
        }});

        // 29. Autotile trigger_width + rapid spawn
        suites.push_back({"29_autotile", [] {
            SModelConfig c;
            c.tree.autotileEnable    = true;
            c.tree.autotileEphemeral = true;
            c.tree.autotileTriggerW  = 600.0;
            c.tree.autotileTriggerH  = 200.0;
            CPapyrusModel m(c, eWorkspaceMode::Tree);
            m.insertWindow(1);
            m.computePlacements(kArea, 4.0);
            m.insertWindow(2);
            m.computePlacements(kArea, 4.0);
            m.insertWindow(3);
            CHECK(m.rootTree.root->children.size() == 3, "autotile keeps 3 equal 640px windows");
            m.insertWindow(4);
            auto p = m.computePlacements(kArea, 4.0);
            CHECK_NEAR(p[3].x, p[4].x, 1.5, "autotile split win3 & win4 vertically");
            CHECK_NEAR(p[3].h, 540.0, 1.5, "autotile top half");
            CHECK_NEAR(p[4].h, 540.0, 1.5, "autotile bottom half");

            SModelConfig cZero;
            cZero.tree.autotileEnable   = true;
            cZero.tree.autotileTriggerW = 0.0;
            cZero.tree.autotileTriggerH = 0.0;
            CPapyrusModel mz(cZero, eWorkspaceMode::Tree);
            mz.insertWindow(1);
            mz.insertWindow(2);
            CHECK(mz.rootTree.root->layout == eGroupLayout::SplitH && mz.rootTree.root->children.size() == 2, "triggerW=0 populates root with 2 children");
            mz.insertWindow(3);
            CHECK(mz.rootTree.root->children[1]->layout == eGroupLayout::SplitV, "triggerW=0 alternates to SplitV on 3rd window");
        }});

        // 30. Hybrid boundary move extracts tab
        suites.push_back({"30_hybrid_boundary_extract", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            m.makeGroup("tab");
            m.insertWindow(2);
            m.moveDir("r");
            CHECK(m.strips.size() == 2 && m.strips[1].windows[0].id == 2 && m.strips[0].windows[0].tree.root->isTabbed(), "boundary move extracted active tab");
        }});

        // 31. Hybrid admit into tabbed column
        suites.push_back({"31_hybrid_admit_tab", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            m.insertWindow(2);
            m.focusWindow(1);
            m.makeGroup("tab");
            m.admit(1);
            CHECK(m.strips.size() == 1 && m.strips[0].windows[0].tree.windowCount() == 2, "admit merged win 2 into tabbed Col 1");
        }});

        // 32. Space save/restore preserves tabbed subtree
        suites.push_back({"32_space_tabbed_restore", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            m.makeGroup("tab");
            m.insertWindow(2);
            m.saveSpace("tabs");
            m.changeGroup("untab");
            CHECK(!m.strips[0].windows[0].tree.root->isTabbed(), "untabbed before restore");
            CHECK(m.restoreSpace("tabs"), "restoreSpace returns true");
            CHECK(m.strips[0].windows[0].tree.root->isTabbed() && m.strips[0].windows[0].tree.windowCount() == 2, "restoreSpace restored tabbed subtree");
        }});

        // 33. collapseFrom decrements focusedChild
        suites.push_back({"33_collapse_focused_child", [] {
            CPapyrusModel m(SModelConfig{}, eWorkspaceMode::Tree);
            m.insertWindow(1);
            m.changeGroup("tab");
            m.makeGroup("v");
            m.changeFocus("tab");
            m.insertWindow(2);
            m.insertWindow(3);
            m.insertWindow(4);
            m.focusWindow(3);
            CHECK(m.rootTree.root->focusedChild == 2, "focusedChild initially points to win 3");
            m.removeWindow(1);
            CHECK(m.focusedWindowId() == 3 && m.rootTree.root->focusedChild == 1, "focusedChild decremented to win 3");
            auto p = m.computeDetailedPlacements(kArea, 4.0);
            CHECK(!p[3].hidden && p[4].hidden && p[2].hidden, "focused win 3 remains visible");
        }});

        // 34. swapWindows keeps focus path valid & resets expand
        suites.push_back({"34_swap_windows_tabs", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            m.makeGroup("tab");
            m.insertWindow(2);
            m.focusWindow(1);
            m.expand("expand");
            m.swapWindows(1, 2);
            CHECK(m.focusedWindowId() == 1, "swapWindows preserves focused window id 1");
            CHECK(m.strips[0].windows[0].tree.expandLevel == 0, "swapWindows resets expand");
            auto p = m.computeDetailedPlacements(kArea, 4.0);
            CHECK(!p[1].hidden && p[2].hidden, "focused win 1 stays visible");
        }});

        // 35. dropAtPoint hits split siblings & skips hidden Tree tabs
        suites.push_back({"35_drop_split_and_hidden", [] {
            CPapyrusModel mt(SModelConfig{}, eWorkspaceMode::Tree);
            mt.insertWindow(1);
            mt.makeGroup("tab");
            mt.insertWindow(2);
            mt.changeFocus("top");
            mt.makeGroup("h");
            mt.insertWindow(3);
            mt.computeDetailedPlacements(kArea, 4.0);
            mt.dropAtPoint(3, 200.0, 500.0, kArea, 4.0);
            CHECK(mt.focusedWindowId() == 3 && mt.windowCount() == 3, "Tree dropAtPoint drops onto visible tab");

            CPapyrusModel ms;
            ms.insertWindow(1);
            ms.makeGroup("h");
            ms.insertWindow(2);
            ms.focusWindow(1);
            ms.insertWindow(3, 1, std::nullopt);
            auto p2 = ms.computeDetailedPlacements(kArea, 4.0);
            ms.dropAtPoint(3, p2[2].rect.x + p2[2].rect.w * 0.5, p2[2].rect.y + p2[2].rect.h * 0.5, kArea, 4.0);
            CHECK(ms.strips.size() == 1 && ms.strips[0].windows.size() == 2 && ms.focusedWindowId() == 3, "Scrolling dropAtPoint matches non-focused split sibling");
        }});

        // 36. Perpendicular root split unwraps single-child oldRoot
        suites.push_back({"36_perp_root_split_unwrap", [] {
            CPapyrusModel m(SModelConfig{}, eWorkspaceMode::Tree);
            m.insertWindow(1);
            m.insertWindow(2);
            m.moveDir("d");
            CHECK(m.rootTree.root->layout == eGroupLayout::SplitV && m.rootTree.root->children[0]->isWindow(), "perpendicular root split unwraps oldRoot");
            auto p = m.computePlacements(kArea, 4.0);
            CHECK_NEAR(p[1].w, 1920.0, 1.5, "unwrapped win 1 has full 1920 width");
        }});

        // 37. autotileScrollingRoot
        suites.push_back({"37_autotile_scrolling_root", [] {
            SModelConfig cOff;
            cOff.tree.autotileEnable        = true;
            cOff.tree.autotileScrollingRoot = false;
            cOff.tree.autotileTriggerW      = 600.0;
            CPapyrusModel mOff(cOff);
            mOff.insertWindow(1);
            mOff.computePlacements(kArea, 4.0);
            mOff.insertWindow(2);
            CHECK(mOff.strips.size() == 2, "scrolling_root=false opens 2nd column");

            SModelConfig cOn               = cOff;
            cOn.tree.autotileScrollingRoot = true;
            CPapyrusModel mOn(cOn);
            mOn.insertWindow(1);
            mOn.computePlacements(kArea, 4.0);
            mOn.insertWindow(2);
            CHECK(mOn.strips.size() == 1 && mOn.strips[0].windows[0].tree.root->layout == eGroupLayout::SplitV, "scrolling_root=true auto-splits narrow column");
        }});

        // 38. untab clears raisedNodeId + focusFromEntryEdge resets expand
        suites.push_back({"38_untab_and_entry_edge", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            m.makeGroup("tab");
            m.changeFocus("tab");
            CHECK(m.hasRaisedGroupFocus(), "raised on single-window tab root");
            m.changeGroup("untab");
            CHECK(!m.hasRaisedGroupFocus(), "untab clears raisedNodeId on unwrap");

            CPapyrusModel me;
            me.insertWindow(1);
            me.makeGroup("h");
            me.insertWindow(2);
            me.focusWindow(1);
            me.expand("expand");
            me.insertWindow(3, 1, std::nullopt);
            me.focusWindow(3);
            me.focusDir("l");
            auto p = me.computeDetailedPlacements(kArea, 4.0);
            CHECK(me.focusedWindowId() == 2 && !p[2].hidden && me.strips[0].windows[0].tree.expandLevel == 0, "focusFromEntryEdge resets expand");
        }});

        // 39. expel from ePin::End + makeGroup opposite/fixed-root toggle
        suites.push_back({"39_expel_pin_end_makegroup_toggle", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            m.insertWindow(2);
            m.pin("end");
            m.setMode("v");
            m.insertWindow(3);
            m.focusWindow(2);
            m.expel();
            CHECK(m.focusedWindowId() == 2 && m.strips[m.focusedStrip].pin == ePin::End, "expel from ePin::End preserves focus");

            CPapyrusModel mt(SModelConfig{}, eWorkspaceMode::Tree);
            mt.insertWindow(1);
            CHECK(mt.makeGroup("tab", true) && mt.rootTree.root->isTabbed(), "fixed root tab toggle -> Tabbed");
            CHECK(mt.makeGroup("tab", true) && mt.rootTree.root->layout == eGroupLayout::SplitH && mt.rootTree.root->children[0]->isWindow(),
                  "2nd tab toggle restores SplitH(1)");

            mt.insertWindow(2);
            CHECK(mt.makeGroup("opposite", true) && mt.rootTree.root->children[1]->layout == eGroupLayout::SplitV, "opposite creates SplitV");
            CHECK(mt.makeGroup("opposite", true) && mt.rootTree.root->children[1]->isWindow(), "2nd opposite toggle unwraps");
        }});

        // 40. restoreSpace mode check + admit into nested-split tab
        suites.push_back({"40_restore_space_and_admit", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            m.setMode("v");
            m.insertWindow(2);
            m.setSize(false, 0.4);
            m.saveSpace("s1");
            m.insertWindow(3);
            m.focusWindow(2);
            CHECK(m.restoreSpace("s1"), "restoreSpace succeeds in matching mode");
            CHECK(m.focusedWindowId() == 2, "restoreSpace preserves focused window");
            auto loc3 = m.findWindow(3);
            CHECK(loc3.has_value() && std::abs(m.strips[loc3->first].windows[loc3->second].height - 1.0) < 1e-4, "new solo strip gets height 1.0");

            m.workspaceMode = eWorkspaceMode::Tree;
            CHECK(!m.restoreSpace("s1"), "restoreSpace rejects cross-mode snapshot");

            CPapyrusModel ma;
            ma.insertWindow(1);
            ma.makeGroup("tab");
            ma.makeGroup("v");
            ma.insertWindow(2);
            ma.insertWindow(3, 1, std::nullopt);
            ma.focusWindow(3);
            ma.setMode("v");
            ma.insertWindow(4);
            ma.insertWindow(5);
            ma.focusWindow(4);
            ma.focusWindow(1);
            ma.admit(1);
            CHECK(ma.strips[0].windows[0].tree.root->children.size() == 2, "admit added top-level tab");
            CHECK(ma.strips[1].focusIdx == 0 && ma.strips[1].windows[0].id == 4, "admit decremented src.focusIdx");
        }});

        // 41. fitSize restore after tab switch + moveNode Staged ephemeral
        suites.push_back({"41_fit_tab_switch_and_staged_move", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            m.makeGroup("tab");
            m.insertWindow(2);
            m.insertWindow(3, 1, std::nullopt);
            m.focusWindow(1);
            m.fitSize(true, "all", true, kArea.w, kArea.h, 4.0);
            m.focusTab("r", std::nullopt, true);
            m.fitSize(true, "all", true, kArea.w, kArea.h, 4.0);
            CHECK_NEAR(m.strips[0].width, 0.43, 1e-4, "fitSize restore survives tab switch");

            CPapyrusModel me(SModelConfig{}, eWorkspaceMode::Tree);
            me.insertWindow(1);
            me.changeGroup("v");
            me.makeGroup("h", false, eEphemeralArg::Ephemeral);
            me.makeGroup("v", false, eEphemeralArg::Default);
            me.moveDir("r");
            CHECK(me.rootTree.root->children[0]->layout == eGroupLayout::SplitH && me.rootTree.root->children[0]->ephemeral == eEphemeral::Staged,
                  "moveNode keeps Staged ephemeral ancestor alive");
        }});

        // 42. atomic setMode, >20 sibling resizeNode, locked tab survival, boundary focusDir
        suites.push_back({"42_atomic_setmode_and_invariants", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            CHECK(!m.setMode("v bogus_token") && !m.mode.insertVertical, "setMode is atomic on invalid token");
            CHECK(!m.focusDir("l").has_value(), "focusDir at boundary returns nullopt");

            CPapyrusModel mt(SModelConfig{}, eWorkspaceMode::Tree);
            for (uint64_t i = 1; i <= 25; ++i)
                mt.insertWindow(i);
            const double beforeSum = mt.rootTree.root->children[0]->sizeRatio + mt.rootTree.root->children[1]->sizeRatio;
            mt.focusWindow(1);
            mt.resizeDelta(true, 0.05);
            const double afterSum = mt.rootTree.root->children[0]->sizeRatio + mt.rootTree.root->children[1]->sizeRatio;
            CHECK_NEAR(afterSum, beforeSum, 1e-6, "resizeNode with 25 siblings preserves pair ratio sum");

            SModelConfig c0;
            c0.tree.collapsePolicy = eCollapsePolicy::RemoveAll;
            CPapyrusModel ml(c0, eWorkspaceMode::Tree);
            ml.insertWindow(1);
            ml.insertWindow(2);
            ml.makeGroup("tab");
            ml.setTabLock(eTabLockOp::Lock);
            ml.makeGroup("v");
            ml.insertWindow(3);
            ml.insertWindow(4);
            ml.removeWindow(3);
            CHECK(ml.rootTree.root->children[1]->isTabbed() && ml.rootTree.root->children[1]->locked, "locked Tabbed container survives collapseFrom");
        }});

        // 43. OverviewAnim cubic-bezier monotonicity + smooth dead-zone-free duration curve
        suites.push_back({"43_overview_anim_curve_and_duration", [] {
            using namespace Papyrus::OverviewAnim;
            CHECK_NEAR(kCurveSnappy.eval(0.0), 0.0, 1e-6, "snappy eval(0) == 0");
            CHECK_NEAR(kCurveSnappy.eval(1.0), 1.0, 1e-6, "snappy eval(1) == 1");
            CHECK_NEAR(kCurveSnappyOut.eval(0.0), 0.0, 1e-6, "snappyOut eval(0) == 0");
            CHECK_NEAR(kCurveSnappyOut.eval(1.0), 1.0, 1e-6, "snappyOut eval(1) == 1");
            CHECK_NEAR(kCurveSnappy.eval(-0.5), 0.0, 1e-6, "snappy clamps negative t");
            CHECK_NEAR(kCurveSnappy.eval(1.5), 1.0, 1e-6, "snappy clamps t > 1");

            double prevSnappy = 0.0;
            double prevOut    = 0.0;
            for (int i = 1; i <= 20; ++i) {
                const double t  = static_cast<double>(i) / 20.0;
                const double ys = kCurveSnappy.eval(t);
                const double yo = kCurveSnappyOut.eval(t);
                CHECK(ys >= prevSnappy - 1e-6 && ys <= 1.0 + 1e-6, "snappy curve monotonic");
                CHECK(yo >= prevOut - 1e-6 && yo <= 1.0 + 1e-6, "snappyOut curve monotonic");
                prevSnappy = ys;
                prevOut    = yo;
            }
            CHECK(kCurveSnappy.eval(0.25) > 0.80, "snappy >80% at t=0.25");
            CHECK(kCurveSnappy.eval(0.50) > 0.94, "snappy >94% at t=0.50");

            CHECK_NEAR(durationFromAnimSpeed(24.0, false), 0.125, 1e-6, "anim_speed=24 enter == 125ms");
            CHECK_NEAR(durationFromAnimSpeed(24.0, true), 0.100, 1e-6, "anim_speed=24 exit == 100ms");
            CHECK_NEAR(durationFromAnimSpeed(0.0, false), 0.0, 1e-6, "anim_speed=0 -> instant");
            CHECK_NEAR(durationFromAnimSpeed(std::numeric_limits<double>::quiet_NaN(), false), 0.0, 1e-6, "NaN -> instant");

            // Strictly monotonically decreasing across the entire [2.0, 100.0] range (no flat dead zones!).
            const double samples[] = {2.0, 3.0, 5.0, 6.5, 12.0, 24.0, 48.0, 75.0, 90.0, 100.0};
            double       prevDur   = std::numeric_limits<double>::infinity();
            for (double s : samples) {
                const double d = durationFromAnimSpeed(s, false);
                CHECK(d > 0.0 && d < prevDur - 1e-4, "durationFromAnimSpeed strictly decreases across [2, 100]");
                prevDur = d;
            }
            CHECK_NEAR(retargetDuration(0.125, 0.2, 1.0), 0.125 * 0.45, 1e-6, "retargetDuration floor 0.45x");
            CHECK_NEAR(retargetDuration(0.125, 0.8, 1.0), 0.125 * 0.8, 1e-6, "retargetDuration scales proportionally");

            // Dedicated Overview Enter / Exit / Grid Enter curves: monotonic, smooth, zero overshoot, distinct.
            const SCubicBezier extraCurves[] = {kCurveOverviewEnter, kCurveOverviewExit, kCurveGridEnter};
            for (const auto& c : extraCurves) {
                CHECK_NEAR(c.eval(0.0), 0.0, 1e-6, "extra curve eval(0) == 0");
                CHECK_NEAR(c.eval(1.0), 1.0, 1e-6, "extra curve eval(1) == 1");
                double prev = 0.0;
                for (int i = 1; i <= 20; ++i) {
                    const double y = c.eval(static_cast<double>(i) / 20.0);
                    CHECK(y >= prev - 1e-6 && y <= 1.0 + 1e-6, "extra curve monotonic with zero overshoot");
                    prev = y;
                }
            }
            CHECK_NEAR(resolveDurationSec(185, 13.2, false, false), 0.185, 1e-6, "uniform 185ms overview enter");
            CHECK_NEAR(resolveDurationSec(185, 13.2, true, false), 0.185, 1e-6, "uniform 185ms overview exit");
            CHECK_NEAR(resolveDurationSec(185, 13.2, false, true), 0.185, 1e-6, "uniform 185ms grid enter");
            CHECK_NEAR(resolveDurationSec(0, 24.0, true, false), 0.100, 1e-6, "durationMs=0 falls back to animSpeed");
        }});
    }

    void runPhase1RegressionSuites(std::vector<SSuite>& suites) {
        // 44. Clipped tab-bar STabSegment::childIndex under pinned strips (normal AND transposed)
        suites.push_back({"44_clipped_tabbar_child_index_and_transposed", [] {
            // Normal horizontal mode: Strip 0 pinned beginning (0.25 = 480px); Strip 1 unpinned (0.75) with 3 tabs; Strip 2 unpinned (0.8) focused so Strip 1 scrolls partially under Strip 0.
            CPapyrusModel m;
            m.insertWindow(1);
            m.setSize(true, 0.25);
            m.pin("beginning");
            m.insertWindow(2);
            m.setSize(true, 0.75);
            m.makeGroup("tab");
            m.insertWindow(3);
            m.insertWindow(4); // Strip 1 = Tab(2, 3, 4)
            m.insertWindow(5, 2, std::nullopt);
            m.focusWindow(5);
            m.setSize(true, 0.75);
            m.computeDetailedPlacements(kArea, 4.0);
            // scrollSpan = 1440px, Strip 1 span = 1080px, Strip 2 span = 1080px, offsetX = 720px -> Strip 1 occupies [480-720, 480+360] = [-240, 840], clipped to [480, 840] (rightmost 360px -> only segment childIndex == 2!).
            CHECK(!m.lastTabBars.empty(), "partially visible unpinned tab bar remains");
            const auto& bar = m.lastTabBars[0];
            CHECK_NEAR(bar.barRect.x, 480.0, 1.5, "unpinned tab bar clipped at pinnedStart right edge");
            CHECK(!bar.segments.empty(), "at least one clipped segment survives");
            CHECK(bar.segments.back().childIndex == 2, "surviving rightmost clipped segment preserves childIndex == 2");
            CHECK(bar.segments.front().childIndex >= 1, "clipped-off left segment 0 was removed while childIndex stayed original");

            // Transposed mode: Strip 0 pinned at top (0.25 * 1080 = 270px); Strip 1 unpinned with Tab(2, 3) scrolled so its top bar straddles y=270px!
            CPapyrusModel mt;
            mt.transpose();
            mt.insertWindow(1);
            mt.setSize(false, 0.25); // transposed: vertical = primary
            mt.pin("beginning");
            mt.insertWindow(2);
            mt.setSize(false, 0.75);
            mt.makeGroup("tab");
            mt.insertWindow(3);
            mt.insertWindow(4, 2, std::nullopt);
            mt.focusWindow(4);
            mt.setSize(false, 0.75);
            // Set manual offsetX = 10px so Strip 1 starts at y = 270 - 10 = 260, meaning its 22px tab bar runs y=[264, 286] straddling viewMin=270!
            mt.inhibitScroll = true;
            mt.offsetX       = 10.0;
            mt.computeDetailedPlacements(kArea, 4.0, false);
            CHECK(mt.lastTabBars.size() == 1, "partially visible transposed tab bar survives");
            CHECK_NEAR(mt.lastTabBars[0].barRect.y, 270.0, 1.0, "transposed tab bar y clipped to viewMin=270");
            CHECK(mt.lastTabBars[0].barRect.h < 22.0 && mt.lastTabBars[0].barRect.h > 10.0, "transposed tab bar height clipped cleanly");
            for (const auto& seg : mt.lastTabBars[0].segments) {
                CHECK_NEAR(seg.rect.y, 270.0, 1.0, "transposed tab segment y clipped");
                CHECK_NEAR(seg.rect.h, mt.lastTabBars[0].barRect.h, 1e-6, "transposed tab segment h matches bar");
            }
        }});

        // 45. insertSubtreeIntoNode(..., true) and moveNode() call resetExpand()
        suites.push_back({"45_reset_expand_on_insert_and_move", [] {
            CPapyrusTree t;
            t.rootIsFixedContainer = true;
            STreeConfig cfg;
            t.insertWindow(1, cfg, false);
            t.insertWindow(2, cfg, false);
            t.focusWindow(1);
            CHECK(t.expand("expand") && t.expandLevel == 1, "expand level 1 set on win 1");

            // insertSubtreeIntoNode with focusInserted=true must reset expand!
            auto sub = CPapyrusTree::makeWindowNode(3);
            CHECK(t.insertSubtreeIntoNode(t.root.get(), std::move(sub), false, true), "insertSubtreeIntoNode succeeds");
            CHECK(t.expandLevel == 0 && t.expandAnchorWindowId == 0, "insertSubtreeIntoNode reset expandLevel");
            std::unordered_map<uint64_t, SPlacement> pl;
            std::vector<STabBarLayout>               bars;
            t.computePlacements(kArea, false, false, false, false, 4.0, cfg, true, pl, bars);
            CHECK(!pl[3].hidden && !pl[1].hidden && !pl[2].hidden, "newly inserted window is visible after expand reset");

            // moveNode must also reset expand!
            t.focusWindow(1);
            CHECK(t.expand("expand") && t.expandLevel == 1, "re-expand win 1");
            CHECK(t.moveNode("r", true, false, cfg) == eMoveNodeResult::Moved, "moveNode right succeeded");
            CHECK(t.expandLevel == 0 && t.expandAnchorWindowId == 0, "moveNode reset expandLevel");
        }});

        // 46. moveNode climb-out respects locked tab groups
        suites.push_back({"46_movenode_respects_locked_tab", [] {
            CPapyrusModel m(SModelConfig{}, eWorkspaceMode::Tree);
            m.insertWindow(1);
            m.insertWindow(2);
            m.makeGroup("tab");
            m.setTabLock(eTabLockOp::Lock);
            m.makeGroup("v");
            m.insertWindow(3); // Root(H) -> [1, LockedTab(SplitV(2, 3))]
            m.focusWindow(2);
            const size_t lockedChildrenBefore = m.rootTree.root->children[1]->children.size();
            CHECK(lockedChildrenBefore == 1, "LockedTab initially has 1 child (SplitV)");

            // Moving 2 right must NOT insert 2 as a 2nd tab inside LockedTab; it must climb out to Root(H)!
            m.moveDir("r");
            CHECK(m.rootTree.root->children.size() == 3, "win 2 climbed past LockedTab into Root(H)");
            CHECK(m.rootTree.root->children[1]->isTabbed() && m.rootTree.root->children[1]->locked && m.rootTree.root->children[1]->children.size() == 1,
                  "LockedTab child count unchanged (no new tab inserted)");
            CHECK(m.rootTree.root->children[2]->isWindow() && m.rootTree.root->children[2]->windowId == 2, "win 2 placed as right sibling of LockedTab");
        }});

        // 47. makeGroup("h", false) on 1-window fixed SplitH root does NOT double-wrap
        suites.push_back({"47_makegroup_h_no_double_wrap", [] {
            SModelConfig c;
            c.tree.groupInset = 10.0;
            CPapyrusModel m(c, eWorkspaceMode::Tree);
            m.insertWindow(1);
            CHECK(!m.makeGroup("h", false, eEphemeralArg::Default), "makeGroup h on 1-win SplitH fixed root is no-op");
            CHECK(m.rootTree.root->layout == eGroupLayout::SplitH && m.rootTree.root->children.size() == 1 && m.rootTree.root->children[0]->isWindow(),
                  "no phantom nested SplitH created");
            auto p = m.computePlacements(kArea, 4.0);
            CHECK_NEAR(p[1].w, 1920.0, 1.0, "no phantom group_inset applied");
        }});

        // 48. wrapNode initializes group->lastRect from wrapped child's lastRect
        suites.push_back({"48_wrapnode_preserves_lastrect", [] {
            CPapyrusModel m(SModelConfig{}, eWorkspaceMode::Tree);
            m.insertWindow(1);
            m.insertWindow(2);
            m.computePlacements(kArea, 4.0);
            CHECK_NEAR(m.rootTree.root->children[1]->lastRect.w, 960.0, 1.0, "win 2 lastRect w == 960");
            CHECK(m.makeGroup("v"), "wrap win 2 in SplitV");
            CHECK_NEAR(m.rootTree.root->children[1]->lastRect.w, 960.0, 1.0, "wrapped SplitV inherits lastRect.w immediately");
            CHECK_NEAR(m.rootTree.root->children[1]->lastRect.h, 1080.0, 1.0, "wrapped SplitV inherits lastRect.h immediately");
        }});

        // 49. Per-side SGaps asymmetric tab-bar insets
        suites.push_back({"49_per_side_sgaps_tabbar", [] {
            CPapyrusTree t;
            STreeConfig  cfg;
            t.insertWindow(1, cfg, false);
            t.makeGroup("tab", false, eEphemeralArg::Default);
            t.insertWindow(2, cfg, false);
            std::unordered_map<uint64_t, SPlacement> pl;
            std::vector<STabBarLayout>               bars;
            const SGaps                              asym{2.0, 10.0, 14.0, 6.0};
            t.computePlacements(SRect{100.0, 50.0, 800.0, 600.0}, true, true, true, true, asym, cfg, true, pl, bars);
            CHECK(bars.size() == 1, "one tab bar emitted");
            CHECK_NEAR(bars[0].barRect.x, 102.0, 1e-6, "tab bar left inset uses innerGaps.left=2");
            CHECK_NEAR(bars[0].barRect.y, 60.0, 1e-6, "tab bar top inset uses innerGaps.top=10");
            CHECK_NEAR(bars[0].barRect.w, 800.0 - 2.0 - 14.0, 1e-6, "tab bar width uses left=2 + right=14");
        }});

        // 50. resizeNode fromLeadingEdge + NaN/Inf rejection
        suites.push_back({"50_resizenode_leading_edge_and_nan", [] {
            CPapyrusModel m(SModelConfig{}, eWorkspaceMode::Tree);
            m.insertWindow(1);
            m.insertWindow(2);
            m.insertWindow(3); // equal 1:1:1

            // Dragging leading (left) edge of middle child 2 trades ratio with left sibling 1, leaving 3 untouched!
            m.resizeDelta(true, 0.15, 2, true);
            CHECK(m.rootTree.root->children[1]->sizeRatio > 1.3, "middle child 2 grew");
            CHECK(m.rootTree.root->children[0]->sizeRatio < 0.7, "left sibling 1 shrank");
            CHECK_NEAR(m.rootTree.root->children[2]->sizeRatio, 1.0, 1e-6, "right sibling 3 untouched on leading-edge resize");

            // Dragging trailing (right) edge of middle child 2 trades ratio with right sibling 3, leaving 1 untouched!
            const double r0Before = m.rootTree.root->children[0]->sizeRatio;
            m.resizeDelta(true, 0.10, 2, false);
            CHECK_NEAR(m.rootTree.root->children[0]->sizeRatio, r0Before, 1e-6, "left sibling 1 untouched on trailing-edge resize");
            CHECK(m.rootTree.root->children[2]->sizeRatio < 0.9, "right sibling 3 shrank");

            // NaN and Inf rejected cleanly.
            const double r1Before = m.rootTree.root->children[1]->sizeRatio;
            CHECK(!m.rootTree.resizeNode(true, std::numeric_limits<double>::quiet_NaN(), m.cfg.tree, 2, true), "NaN rejected");
            CHECK(!m.rootTree.resizeNode(true, std::numeric_limits<double>::infinity(), m.cfg.tree, 2, false), "Inf rejected");
            CHECK_NEAR(m.rootTree.root->children[1]->sizeRatio, r1Before, 1e-6, "ratios unchanged after NaN/Inf");
        }});

        // 51. slotFitId stability across tab wrap/unwrap + fit toggle-restore + invalid fit in Tree mode
        suites.push_back({"51_fit_slot_id_toggle_and_tree_validation", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            m.insertWindow(2);
            m.focusWindow(1);
            CHECK(m.fitSize(true, "all", true, kArea.w, kArea.h, 4.0), "fit all");
            CHECK_NEAR(m.strips[0].width, 0.5, 1e-4, "fit all resized to 0.5");
            // Wrap bare window 1 in a tab group (changes root->nodeId!) and add a second tab!
            CHECK(m.makeGroup("tab"), "wrap in tab group");
            m.insertWindow(3);
            // fit restore must STILL restore strip 0 width to 0.43 via stable fitSlotId!
            CHECK(m.fitSize(true, "restore", false, kArea.w, kArea.h, 4.0), "fit restore after tab wrap");
            CHECK_NEAR(m.strips[0].width, 0.43, 1e-4, "fit restore survived tab wrap/nodeId change");

            // Toggle-restore works cleanly for visible, toend, tobeg, and expand!
            for (const char* subRaw : {"visible", "toend", "tobeg", "expand"}) {
                const std::string sub(subRaw);
                CPapyrusModel mf;
                mf.insertWindow(1);
                mf.insertWindow(2);
                mf.insertWindow(3);
                mf.focusWindow(2);
                mf.computePlacements(kArea, 4.0);
                CHECK(mf.fitSize(true, sub, false, kArea.w, kArea.h, 4.0), "fit " + sub + " apply");
                CHECK(mf.savedFitH.has_value(), "savedFitH set for " + sub);
                CHECK(mf.fitSize(true, sub, false, kArea.w, kArea.h, 4.0), "fit " + sub + " toggle restore");
                CHECK(!mf.savedFitH.has_value(), "savedFitH cleared after toggle restore for " + sub);
                CHECK_NEAR(mf.strips[1].width, 0.43, 1e-4, "width restored after " + sub + " toggle");
            }

            // Invalid fit arg rejected in papyrus-tree mode!
            CPapyrusModel mt(SModelConfig{}, eWorkspaceMode::Tree);
            mt.insertWindow(1);
            mt.insertWindow(2);
            CHECK(!mt.fitSize(true, "bogus", false, kArea.w, kArea.h, 4.0), "Tree mode rejects invalid fit token");
            CHECK(mt.fitSize(true, "all", true, kArea.w, kArea.h, 4.0), "Tree mode accepts fit all");
        }});

        // 52. cyclePreset with clamped minWidth/maxWidth never stalls
        suites.push_back({"52_cycle_preset_clamped", [] {
            SModelConfig c;
            c.minWidth     = 0.40;
            c.maxWidth     = 0.75;
            c.defaultWidth = 0.40;
            c.widths       = {0.20, 0.333, 0.50, 0.80, 1.00};
            CPapyrusModel m(c);
            m.insertWindow(1);
            CHECK_NEAR(m.strips[0].width, 0.40, 1e-4, "initial width 0.40");
            m.cycleSize(true, true);
            CHECK_NEAR(m.strips[0].width, 0.50, 1e-4, "step 1: 0.40 -> 0.50");
            m.cycleSize(true, true);
            CHECK_NEAR(m.strips[0].width, 0.75, 1e-4, "step 2: 0.50 -> clamped 0.75");
            m.cycleSize(true, true);
            CHECK_NEAR(m.strips[0].width, 0.40, 1e-4, "step 3: 0.75 wraps cleanly to 0.40 (no stall at 0.75!)");
            m.cycleSize(true, false);
            CHECK_NEAR(m.strips[0].width, 0.75, 1e-4, "reverse wrap: 0.40 -> 0.75");
        }});

        // 53. restoreSpace preserves restored alignX and per-strip alignY
        suites.push_back({"53_restore_space_preserves_align", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            m.setMode("v");
            m.insertWindow(2);
            m.setMode("h");
            m.insertWindow(3);
            m.focusWindow(1);
            m.align("end", false, kArea.w);
            m.align("beginning", true, kArea.w);
            CHECK(m.alignX == eAlign::End && m.strips[0].alignY == eAlign::Beginning, "pre-save align set");
            m.saveSpace("aligned");

            m.focusWindow(3);
            m.align("center", false, kArea.w);
            CHECK(m.alignX == eAlign::Center, "mutated alignX");
            CHECK(m.restoreSpace("aligned"), "restoreSpace succeeded");
            CHECK(m.alignX == eAlign::End, "restoreSpace preserved alignX == End despite alignResetAuto");
            CHECK(m.strips[0].alignY == eAlign::Beginning, "restoreSpace preserved strip 0 alignY == Beginning");
        }});

        // 54. dropAtPoint onto tab bar (Scrolling & Tree, unlocked vs locked) + buildTabBars=false
        suites.push_back({"54_drop_onto_tabbar_and_skip_tabbars", [] {
            // Scrolling mode: Strip 0 = Tab(1, 2), Strip 1 = [3]
            CPapyrusModel m;
            m.insertWindow(1);
            m.makeGroup("tab");
            m.insertWindow(2);
            m.insertWindow(3, 1, std::nullopt);
            m.computeDetailedPlacements(kArea, 4.0);
            CHECK(m.lastTabBars.size() == 1, "one tab bar before drop");
            const SRect barR = m.lastTabBars[0].barRect;
            // Drop win 3 directly onto right edge of Tab(1, 2)'s tab bar!
            m.dropAtPoint(3, barR.x + barR.w - 4.0, barR.y + barR.h * 0.5, kArea, 4.0);
            CHECK(m.strips.size() == 1 && m.strips[0].windows[0].tree.windowCount() == 3 && m.focusedWindowId() == 3,
                  "Scrolling drop onto tab bar inserts win 3 into tab group");

            // buildTabBars=false skips tab bar construction while still returning placements
            auto pNoBars = m.computeDetailedPlacements(kArea, 4.0, true, false);
            CHECK(pNoBars.size() == 3 && m.lastTabBars.empty(), "buildTabBars=false skips tab bar rebuild");

            // Locked tab bar does NOT accept dropped window into tab group
            m.focusWindow(3);
            m.moveDir("r"); // extract 3 to Strip 1
            m.focusWindow(1);
            m.setTabLock(eTabLockOp::Lock);
            m.computeDetailedPlacements(kArea, 4.0);
            const SRect lockedBar = m.lastTabBars[0].barRect;
            m.dropAtPoint(3, lockedBar.x + lockedBar.w * 0.5, lockedBar.y + lockedBar.h * 0.5, kArea, 4.0);
            CHECK(m.strips[0].windows.size() == 2 && m.strips[0].windows[0].id == 3 && m.strips[0].windows[1].tree.windowCount() == 2,
                  "locked tab bar rejects drop-into-tab and falls back to row stack");

            // Tree mode drop onto tab bar
            CPapyrusModel mt(SModelConfig{}, eWorkspaceMode::Tree);
            mt.insertWindow(1);
            mt.makeGroup("tab");
            mt.insertWindow(2);
            mt.changeFocus("top");
            mt.makeGroup("h");
            mt.insertWindow(3); // Root(H) -> [Tab(1, 2), 3]
            mt.computeDetailedPlacements(kArea, 4.0);
            CHECK(mt.lastTabBars.size() == 1, "Tree mode has 1 tab bar");
            const SRect tBar = mt.lastTabBars[0].barRect;
            mt.dropAtPoint(3, tBar.x + 4.0, tBar.y + tBar.h * 0.5, kArea, 4.0);
            CHECK(mt.rootTree.root->children[0]->isTabbed() && mt.rootTree.root->children[0]->children.size() == 3,
                  "Tree mode drop onto tab bar inserts win 3 into Tab group");
        }});

        // 55. focusWindow(..., false) suppresses focusRing push so focus_ring prev walks all windows
        suites.push_back({"55_focus_ring_suppression_no_oscillation", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            m.insertWindow(2);
            m.insertWindow(3); // focusRing = [1, 2, 3], cursor = 2

            auto s1 = m.focusRingStep("prev");
            CHECK(s1 == std::optional<uint64_t>(2), "1st prev -> 2");
            m.focusWindow(*s1, false); // simulates suppressed onWindowFocused

            auto s2 = m.focusRingStep("prev");
            CHECK(s2 == std::optional<uint64_t>(1), "2nd prev -> 1 (no 2-window oscillation)");
            m.focusWindow(*s2, false);

            auto s3 = m.focusRingStep("prev");
            CHECK(s3 == std::optional<uint64_t>(3), "3rd prev wraps -> 3");
        }});

        // 56. Vertical-only PDF-like incremental scroll + center-driven focus + end-of-tape cycling (horizontal unaffected)
        suites.push_back({"56_vertical_pdf_scroll_and_wrap", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            m.setMode("v after");
            m.insertWindow(2); // Col 0 now has 2 full-height (1.0) windows: tapeY = 2160, maxOffY = 1080, focused = 2
            auto p0 = m.computePlacements(kArea, 4.0);
            CHECK_NEAR(p0[2].y, 0.0, 1.0, "initial focused win2 at y=0 (offsetY=1080)");
            CHECK_NEAR(m.strips[0].offsetY, 1080.0, 1.0, "initial offsetY at bottom (1080)");

            // Pressing Down at the very bottom wraps cleanly to top of win1 (offsetY=0, focus=1)
            auto rWrapDown = m.scrollVerticalStep(true, kArea.w, kArea.h);
            CHECK(rWrapDown.movedCamera && rWrapDown.focusedId == std::optional<uint64_t>(1), "Down at bottom wraps to win1");
            auto pTop = m.computePlacements(kArea, 4.0);
            CHECK_NEAR(pTop[1].y, 0.0, 1.0, "after wrap to top, win1 at y=0");
            CHECK_NEAR(pTop[2].y, 1080.0, 1.0, "after wrap to top, win2 below at y=1080");

            // Step 1 Down (25% = 270px): partial scroll, focus stays on win1 (center 810 < 1080), camera does NOT snap back
            auto r1 = m.scrollVerticalStep(true, kArea.w, kArea.h);
            CHECK(r1.movedCamera && !r1.focusedId.has_value(), "1st partial Down keeps focus on win1");
            auto p1 = m.computePlacements(kArea, 4.0);
            CHECK_NEAR(m.strips[0].offsetY, 270.0, 1.0, "offsetY held at 270px (no full-window snap)");
            CHECK_NEAR(p1[1].y, -270.0, 1.0, "win1 scrolled partially up (-270)");
            CHECK_NEAR(p1[2].y, 810.0, 1.0, "win2 partially revealed at bottom (810)");

            // Step 2 Down (50% = 540px): viewCenter = 1080 -> crosses into win2; focus shifts to win2 WITHOUT snapping to 1080!
            auto r2 = m.scrollVerticalStep(true, kArea.w, kArea.h);
            CHECK(r2.movedCamera && r2.focusedId == std::optional<uint64_t>(2), "2nd partial Down transfers focus to win2");
            auto p2 = m.computePlacements(kArea, 4.0);
            CHECK_NEAR(m.strips[0].offsetY, 540.0, 1.0, "offsetY stays at 540px even after focus transfers to win2");
            CHECK_NEAR(p2[1].y, -540.0, 1.0, "win1 upper half still visible");
            CHECK_NEAR(p2[2].y, 540.0, 1.0, "win2 lower half visible (not snapped to y=0)");

            // Step 3 (810px) and Step 4 (1080px = maxOffY)
            auto r3 = m.scrollVerticalStep(true, kArea.w, kArea.h);
            CHECK(r3.movedCamera && !r3.focusedId.has_value(), "3rd partial Down keeps focus on win2");
            CHECK_NEAR(m.strips[0].offsetY, 810.0, 1.0, "offsetY at 810px");
            auto r4 = m.scrollVerticalStep(true, kArea.w, kArea.h);
            CHECK(r4.movedCamera, "4th partial Down reaches maxOffY=1080");
            CHECK_NEAR(m.strips[0].offsetY, 1080.0, 1.0, "offsetY at bottom 1080px");

            // Up from top wraps to bottom of last window (win2)
            m.scrollVerticalStep(true, kArea.w, kArea.h); // wraps to top (0)
            CHECK_NEAR(m.strips[0].offsetY, 0.0, 1.0, "wrapped to top");
            auto rWrapUp = m.scrollVerticalStep(false, kArea.w, kArea.h);
            CHECK(rWrapUp.movedCamera && rWrapUp.focusedId == std::optional<uint64_t>(2), "Up at top wraps to bottom (win2)");
            CHECK_NEAR(m.strips[0].offsetY, 1080.0, 1.0, "wrapped Up lands at maxOffY=1080");

            // Continuous micro-delta glide (simulating 60Hz vsync hold): clamps at edge when allowWrap=false,
            // and crosses the 1080.0 midpoint symmetrically in both Down and Up directions.
            CHECK(m.hasScrollableVerticalStack(kArea.h), "2-window full-height vertical stack is scrollable");
            m.strips[0].offsetY       = 0.0;
            m.strips[0].focusIdx      = 0;
            m.strips[0].manualOffsetY = true;
            auto bTop                 = m.activeVerticalScrollBounds(kArea.h);
            CHECK_NEAR(bTop.first, 0.0, 0.5, "bounds curOff at top");
            CHECK_NEAR(bTop.second, 1080.0, 0.5, "bounds maxOffY");

            auto clampTop = m.scrollVerticalDelta(-18.0, kArea.h, /*allowWrap=*/false);
            CHECK(clampTop.hitEdge && !clampTop.wrapped && !clampTop.movedCamera, "held Up clamps at top edge without runaway wrap");
            CHECK_NEAR(m.strips[0].offsetY, 0.0, 0.5, "offsetY stays clamped at 0");

            // Glide smoothly down across the exact midpoint (offsetY = 540 => viewCtrY = 1080 -> win2)
            auto downMid = m.scrollVerticalDelta(540.0, kArea.h, /*allowWrap=*/false);
            CHECK(downMid.movedCamera && !downMid.wrapped && downMid.focusedId == std::optional<uint64_t>(2),
                  "Down glide transfers focus to win2 at exact midpoint (viewCtrY=1080)");
            // Tiny 1px glide back up: viewCtrY = 1079 -> transfers focus symmetrically back to win1!
            auto upMid = m.scrollVerticalDelta(-1.0, kArea.h, /*allowWrap=*/false);
            CHECK(upMid.movedCamera && !upMid.wrapped && upMid.focusedId == std::optional<uint64_t>(1),
                  "Up glide transfers focus symmetrically back to win1 across midpoint");
            // Glide back to exact midpoint going Up from below (offsetY = 541 -> 540, viewCtrY = 1080 -> win1 on Up!)
            m.scrollVerticalDelta(2.0, kArea.h, /*allowWrap=*/false); // offsetY = 541, focus = 2
            CHECK(m.focusedWindowId() == std::optional<uint64_t>(2), "below midpoint focuses win2");
            auto upExactSeam = m.scrollVerticalDelta(-1.0, kArea.h, /*allowWrap=*/false); // offsetY = 540, viewCtrY = 1080
            CHECK(upExactSeam.focusedId == std::optional<uint64_t>(1), "Up crossing exact seam (viewCtrY=1080) focuses win1 symmetrically");

            // Clamp at bottom during continuous hold
            auto toBot    = m.scrollVerticalDelta(2000.0, kArea.h, /*allowWrap=*/false);
            CHECK(toBot.hitEdge && !toBot.wrapped, "continuous Down clamps at bottom");
            auto clampBot = m.scrollVerticalDelta(18.0, kArea.h, /*allowWrap=*/false);
            CHECK(clampBot.hitEdge && !clampBot.wrapped && !clampBot.movedCamera, "held Down at bottom clamps without runaway wrap");

            // Explicit clearActiveManualOffsetY resets sticky partial offset (used by Overview Enter)
            m.clearActiveManualOffsetY();
            CHECK(!m.strips[0].manualOffsetY, "clearActiveManualOffsetY clears manualOffsetY flag");

            // Multi-window shorter vertical stack (3 x 0.4 height = 1296px, maxOffY = 216px): proportional focal line visits win1 -> win2 -> win3 without skipping win2.
            CPapyrusModel ms;
            ms.insertWindow(10);
            ms.setMode("v after");
            ms.insertWindow(11);
            ms.insertWindow(12);
            for (auto& sl : ms.strips[0].windows)
                sl.height = 0.4;
            ms.strips[0].offsetY       = 0.0;
            ms.strips[0].focusIdx      = 0;
            ms.strips[0].manualOffsetY = true;
            auto midStep               = ms.scrollVerticalDelta(108.0, kArea.h, /*allowWrap=*/false);
            CHECK(midStep.focusedId == std::optional<uint64_t>(11), "short 3-window stack focuses intermediate win11 at mid-scroll");
            auto endStep               = ms.scrollVerticalDelta(108.0, kArea.h, /*allowWrap=*/false);
            CHECK(endStep.focusedId == std::optional<uint64_t>(12) && endStep.hitEdge, "short 3-window stack reaches win12 at bottom");

            // Horizontal focus STILL does NOT wrap (wrapFocus = false)
            m.setMode("h after");
            m.insertWindow(3); // Strip 1 (focused)
            CHECK(!m.focusDir("r").has_value(), "Horizontal focus right does not wrap at end");
            CHECK(m.focusDir("l") == std::optional<uint64_t>(2), "Horizontal focus left moves to Strip 0");
            CHECK(!m.focusDir("l").has_value(), "Horizontal focus left does not wrap at start");
        }});

        // 57. Vertical cycling when all vertical windows fit on screen + off-screen focusWindow clears manualOffsetY + focusVerticalWrapped
        suites.push_back({"57_vertical_fit_cycle_and_overview_wrap", [] {
            CPapyrusModel m;
            m.insertWindow(1);
            m.setMode("v after");
            m.insertWindow(2);
            m.fitSize(false, "all", true, kArea.w, kArea.h, 4.0); // 2 x 0.5 height -> fits completely (maxOffY == 0)
            m.computePlacements(kArea, 4.0);
            CHECK(m.focusedWindowId() == std::optional<uint64_t>(2), "win2 initially focused");

            auto r1 = m.scrollVerticalStep(true, kArea.w, kArea.h);
            CHECK(r1.focusedId == std::optional<uint64_t>(1), "fitting vertical stack wraps Down 2 -> 1");
            auto r2 = m.scrollVerticalStep(false, kArea.w, kArea.h);
            CHECK(r2.focusedId == std::optional<uint64_t>(2), "fitting vertical stack wraps Up 1 -> 2");

            // Overview discrete wrap helper
            auto ov1 = m.focusVerticalWrapped(true);
            CHECK(ov1 == std::optional<uint64_t>(1), "focusVerticalWrapped Down wraps 2 -> 1");
            auto ov2 = m.focusVerticalWrapped(false);
            CHECK(ov2 == std::optional<uint64_t>(2), "focusVerticalWrapped Up wraps 1 -> 2");

            // Jumping to a completely off-screen window clears manualOffsetY and snaps it into view
            CPapyrusModel m3;
            m3.insertWindow(1);
            m3.setMode("v after");
            m3.insertWindow(2);
            m3.insertWindow(3);
            m3.computePlacements(kArea, 4.0);
            m3.scrollVerticalStep(true, kArea.w, kArea.h); // wrap to top (offsetY=0, win1 visible, win3 at y=2160 off-screen)
            CHECK(m3.strips[0].manualOffsetY, "manualOffsetY active after scroll");
            m3.focusWindow(3); // simulate jump label to completely off-screen win3
            auto p3 = m3.computePlacements(kArea, 4.0);
            CHECK(!m3.strips[0].manualOffsetY, "off-screen focusWindow clears manualOffsetY");
            CHECK_NEAR(p3[3].y, 0.0, 1.0, "jumped win3 brought into view");
        }});

        // 58. Pointer focus & middle-drag pan never scroll vertical stacks; off-screen vertical gaps detected cleanly
        suites.push_back({"58_pointer_focus_and_pan_preserve_vertical_scroll", [] {
            // (a) Two 0.8-height stacked windows with manualOffsetY initially false:
            //     pointer focus onto peeking bottom window switches focus with 0px vertical scroll!
            CPapyrusModel m;
            m.insertWindow(1);
            m.setMode("v after");
            m.insertWindow(2);
            m.strips[0].windows[0].height = 0.8;
            m.strips[0].windows[1].height = 0.8; // tapeY = 1728, maxOffY = 648
            m.focusWindow(1);
            m.computePlacements(kArea, 4.0);
            CHECK(!m.strips[0].manualOffsetY, "manualOffsetY starts false");
            CHECK_NEAR(m.strips[0].offsetY, 0.0, 1.0, "initial offsetY at 0");
            CHECK_NEAR(m.verticalVisibleOverlap(1, kArea.h), 864.0, 1.0, "win1 overlap 864px");
            CHECK_NEAR(m.verticalVisibleOverlap(2, kArea.h), 216.0, 1.0, "win2 peeking overlap 216px");

            m.focusWindow(2, true, /*preserveVerticalScroll=*/true);
            auto pHover = m.computePlacements(kArea, 4.0);
            CHECK(m.focusedWindowId() == std::optional<uint64_t>(2), "pointer focus switches focus to peeking win2");
            CHECK(m.strips[0].manualOffsetY, "pointer focus locks manualOffsetY");
            CHECK_NEAR(m.strips[0].offsetY, 0.0, 1.0, "pointer focus on peeking win2 does NOT scroll offsetY");
            CHECK_NEAR(pHover[1].y, 0.0, 1.0, "win1 stays at y=0");
            CHECK_NEAR(pHover[2].y, 864.0, 1.0, "win2 stays at y=864 (no full-window jump)");

            // (b) Thin visible sliver (4px inside workArea) must STILL not snap when pointer-focused!
            CPapyrusModel mSliver;
            mSliver.insertWindow(10);
            mSliver.setMode("v after");
            mSliver.insertWindow(11); // 2 x 1.0 height -> tapeY = 2160, maxOffY = 1080
            mSliver.focusWindow(10);
            mSliver.computePlacements(kArea, 4.0);
            mSliver.scrollVerticalDelta(4.0, kArea.h, /*allowWrap=*/false); // 4px of win11 visible at bottom
            CHECK_NEAR(mSliver.verticalVisibleOverlap(11, kArea.h), 4.0, 0.5, "win11 has 4px visible sliver");
            mSliver.focusWindow(11, true, /*preserveVerticalScroll=*/true);
            mSliver.computePlacements(kArea, 4.0);
            CHECK(mSliver.strips[0].manualOffsetY, "4px sliver pointer focus preserves manualOffsetY");
            CHECK_NEAR(mSliver.strips[0].offsetY, 4.0, 0.5, "4px sliver pointer focus does NOT snap offsetY");

            // (c) Off-screen vertical neighbor has 0px overlap and outer gaps_out strips are detected accurately
            const SRect workArea{7.0, 39.0, 1906.0, 1034.0};
            CPapyrusModel mGap;
            mGap.insertWindow(20);
            mGap.setMode("v after");
            mGap.insertWindow(21); // Col 0: [20, 21] full height, focused = 21 (offsetY = 1034)
            mGap.setMode("h after");
            mGap.insertWindow(22); // Col 1: single window [22]
            mGap.focusWindow(21);
            mGap.computePlacements(workArea, 4.0);
            CHECK_NEAR(mGap.verticalVisibleOverlap(20, workArea.h), 0.0, 0.5, "off-screen top win20 has 0px overlap");
            CHECK_NEAR(mGap.verticalVisibleOverlap(21, workArea.h), workArea.h, 0.5, "on-screen bottom win21 has full overlap");

            const double col0MidX = workArea.x + 200.0;
            const double col1MidX = workArea.x + workArea.w * 0.43 + 200.0;
            // Top 7px gap above win21 (win20 overflows above) -> true; corner left+top -> true; inside workArea -> false; bottom gap (at maxOffY) -> false; single-win Col 1 -> false.
            CHECK(mGap.isPointInOffscreenVerticalGap(col0MidX, 35.0, workArea), "top gaps_out over overflowing col0 detected");
            CHECK(mGap.isPointInOffscreenVerticalGap(2.0, 35.0, workArea), "top-left corner gaps_out clamped to overflowing col0");
            CHECK(!mGap.isPointInOffscreenVerticalGap(col0MidX, 45.0, workArea), "interior of workArea is not off-screen gap");
            CHECK(!mGap.isPointInOffscreenVerticalGap(col0MidX, 1076.0, workArea), "bottom gaps_out at maxOffY has no off-screen neighbor below");
            CHECK(!mGap.isPointInOffscreenVerticalGap(col1MidX, 35.0, workArea), "single-window col1 is never an off-screen vertical gap");

            // At offsetY = 0 (win20 on-screen, win21 below): bottom gap -> true, top gap -> false
            mGap.focusWindow(20);
            mGap.computePlacements(workArea, 4.0);
            CHECK(mGap.isPointInOffscreenVerticalGap(col0MidX, 1076.0, workArea), "bottom gaps_out over overflowing col0 detected");
            CHECK(!mGap.isPointInOffscreenVerticalGap(col0MidX, 35.0, workArea), "top gaps_out at offsetY=0 has no off-screen neighbor above");

            // (d) focusTab with preserveVerticalScroll=true on peeking slot tab bar preserves offsetY
            CPapyrusModel mTab;
            mTab.insertWindow(30);
            mTab.setMode("v after");
            mTab.insertWindow(31);
            mTab.makeGroup("tab");
            mTab.insertWindow(32); // Col 0: [30, Tab(31, 32)]
            mTab.strips[0].windows[0].height = 0.8;
            mTab.strips[0].windows[1].height = 0.8;
            mTab.focusWindow(30);
            mTab.computeDetailedPlacements(kArea, 4.0);
            CHECK_NEAR(mTab.strips[0].offsetY, 0.0, 1.0, "tab test starts at offsetY=0");
            const uint64_t tabGroupId = mTab.strips[0].windows[1].tree.root->nodeId;
            auto tabRes = mTab.focusTab("", 1, false, tabGroupId, /*preserveVerticalScroll=*/true);
            CHECK(tabRes == std::optional<uint64_t>(31), "tab bar click focused tab 1 (win31)");
            mTab.computeDetailedPlacements(kArea, 4.0);
            CHECK_NEAR(mTab.strips[0].offsetY, 0.0, 1.0, "tab bar click on peeking vertical slot does NOT scroll offsetY");

            // (e) Middle-mouse panCamera & snapAfterPan are horizontal-only in normal mode (never mutate vertical offsetY/focusIdx)
            CPapyrusModel mPan;
            mPan.insertWindow(40);
            mPan.setMode("v after");
            mPan.insertWindow(41); // Col 0: [40, 41]
            mPan.setMode("h after");
            mPan.insertWindow(42);
            mPan.insertWindow(43); // Col 1, Col 2
            mPan.focusWindow(40);
            mPan.computePlacements(kArea, 4.0);
            mPan.scrollVerticalDelta(300.0, kArea.h, /*allowWrap=*/false); // Col 0 at offsetY=300, focusIdx=0
            mPan.panCamera(0.0, -600.0, kArea.w, kArea.h);
            CHECK_NEAR(mPan.strips[0].offsetY, 300.0, 0.5, "panCamera ignores vertical dy in normal mode");
            auto snapSame = mPan.snapAfterPan(kArea.w, kArea.h);
            CHECK(snapSame == std::optional<uint64_t>(40), "snapAfterPan preserves vertical focusIdx=0");
            CHECK(mPan.strips[0].manualOffsetY, "snapAfterPan preserves manualOffsetY");
            mPan.computePlacements(kArea, 4.0);
            CHECK_NEAR(mPan.strips[0].offsetY, 300.0, 0.5, "recalculate after pan keeps vertical offsetY=300");

            // Horizontal pan still works across columns
            mPan.panCamera(-1400.0, -500.0, kArea.w, kArea.h);
            auto snapRight = mPan.snapAfterPan(kArea.w, kArea.h);
            CHECK(snapRight == std::optional<uint64_t>(43), "horizontal panCamera + snapAfterPan still selects rightmost column");
            CHECK_NEAR(mPan.strips[0].offsetY, 300.0, 0.5, "horizontal pan leaves col0 vertical offsetY untouched");
        }});
    }
} // namespace

int main(int argc, char** argv) {
    std::string filter;
    for (int i = 1; i + 1 < argc; ++i) {
        if (std::string(argv[i]) == "--filter")
            filter = argv[i + 1];
    }

    std::vector<SSuite> suites;
    runOriginalSuites(suites);
    runPhase1RegressionSuites(suites);

    size_t executed = 0;
    for (const auto& s : suites) {
        if (!filter.empty() && s.name.find(filter) == std::string::npos)
            continue;
        ++executed;
        s.fn();
    }

    if (g_failures > 0) {
        std::cerr << g_failures << " test assertion(s) failed across " << executed << " suite(s)\n";
        return 1;
    }
    std::cout << "ALL " << executed << " PAPYRUS MODEL & TREE TEST SUITES PASSED\n";
    return 0;
}
