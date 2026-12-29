#include "PapyrusModel.hpp"
#include "OverviewAnim.hpp"

#include <cmath>
#include <cstdlib>
#include <iostream>
#include <string>

using namespace Papyrus;

namespace {
    int g_failures = 0;

    void assertNear(double actual, double expected, double eps, const std::string& label) {
        if (std::abs(actual - expected) > eps) {
            std::cerr << "FAIL [" << label << "]: expected " << expected << ", got " << actual << "\n";
            ++g_failures;
        }
    }

    void assertTrue(bool cond, const std::string& label) {
        if (!cond) {
            std::cerr << "FAIL [" << label << "]\n";
            ++g_failures;
        }
    }

    constexpr SRect kArea{0.0, 0.0, 1920.0, 1080.0};
} // namespace

int main() {
    // 1. Solo 0.43 strip centered horizontally
    {
        CPapyrusModel m;
        m.insertWindow(1);
        auto p = m.computePlacements(kArea, 4.0);
        assertNear(p[1].x, 547.2, 1.0, "solo center x");
        assertNear(p[1].w, 825.6, 1.0, "solo width 0.43");
        assertNear(p[1].h, 1080.0, 1.0, "solo height 1.0");
    }

    // 2. Simultaneous 2D strips via set_mode v / h
    {
        CPapyrusModel m;
        m.insertWindow(1);
        m.insertWindow(2);
        assertTrue(m.setMode("v after"), "set_mode v after");
        m.insertWindow(3);
        m.insertWindow(4);
        auto p = m.computePlacements(kArea, 4.0);
        assertNear(p[2].x, p[3].x, 1.0, "2D col2 win2==win3 x");
        assertNear(p[3].x, p[4].x, 1.0, "2D col2 win3==win4 x");
        assertNear(p[2].y, -2160.0, 1.5, "2D col2 win2 offscreen above");
        assertNear(p[3].y, -1080.0, 1.5, "2D col2 win3 offscreen above");
        assertNear(p[4].y, 0.0, 1.5, "2D col2 win4 in view");

        assertTrue(m.setMode("h"), "set_mode h");
        m.insertWindow(5);
        auto p2 = m.computePlacements(kArea, 4.0);
        assertTrue(p2[5].x > p2[4].x + 10.0, "set_mode h creates new column");
    }

    // 3. Per-column vertical scroll memory across horizontal column switches
    {
        CPapyrusModel m;
        m.insertWindow(1);
        m.insertWindow(2);
        m.setMode("v");
        m.insertWindow(3);
        m.insertWindow(4);
        m.focusDir("u"); // focus win 3 in col 2
        auto p1 = m.computePlacements(kArea, 4.0);
        assertNear(p1[3].y, 0.0, 1.0, "col2 focused win3 at y=0");
        assertNear(p1[2].y, -1080.0, 1.0, "col2 win2 above");
        assertNear(p1[4].y, 1080.0, 1.0, "col2 win4 below");

        m.focusDir("l"); // focus col 1
        auto p2 = m.computePlacements(kArea, 4.0);
        assertNear(p2[3].y, 0.0, 1.0, "col2 retains vertical offsetY when unfocused");
        assertNear(p2[4].y, 1080.0, 1.0, "col2 win4 stays offscreen below");
    }

    // 4. Independent vertical sizing + fit_size v equal + restore
    {
        CPapyrusModel m;
        m.insertWindow(1);
        m.setMode("v");
        m.insertWindow(2);
        m.resizeDelta(false, -0.25);
        auto p = m.computePlacements(kArea, 4.0);
        assertNear(p[2].h, 1080.0 * 0.75, 2.0, "independent vertical resize");
        assertNear(p[1].h, 1080.0, 1.0, "sibling height untouched");

        m.fitSize(false, "all", true, kArea.w, kArea.h, 4.0);
        auto pf = m.computePlacements(kArea, 4.0);
        assertNear(pf[1].h, 540.0, 1.5, "fit_size v all equal h1");
        assertNear(pf[2].h, 540.0, 1.5, "fit_size v all equal h2");

        m.fitSize(false, "all", true, kArea.w, kArea.h, 4.0);
        auto pr = m.computePlacements(kArea, 4.0);
        assertNear(pr[1].h, 1080.0, 1.5, "fit_size v toggle restore h1");
        assertNear(pr[2].h, 1080.0 * 0.75, 2.0, "fit_size v toggle restore h2");
    }

    // 5. toggle_size this 1.0 1.0 + restore
    {
        CPapyrusModel m;
        m.insertWindow(1);
        m.toggleSize("this", 1.0, 1.0);
        auto p1 = m.computePlacements(kArea, 4.0);
        assertNear(p1[1].w, 1920.0, 1.5, "toggle_size maximized w");
        m.toggleSize("this", 1.0, 1.0);
        auto p2 = m.computePlacements(kArea, 4.0);
        assertNear(p2[1].w, 1920.0 * 0.43, 1.5, "toggle_size restored w");
    }

    // 6. Edge pinning partition invariant & focus navigation
    {
        CPapyrusModel m;
        m.insertWindow(1);
        m.insertWindow(2);
        m.insertWindow(3);
        m.focusWindow(2);
        m.setSize(true, 0.25);
        m.pin("beginning");
        auto p = m.computePlacements(kArea, 4.0);
        assertNear(p[2].x, 0.0, 1.0, "pinned start x=0");
        assertNear(p[2].w, 480.0, 1.0, "pinned start w=480");
        assertTrue(p[3].x > p[1].x, "unpinned order preserved");
        auto nxt = m.focusDir("r");
        assertTrue(nxt.has_value() && *nxt == 1, "focus r from pin moves to first unpinned");
    }

    // 7. fit visible without 4px edge clip
    {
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
        assertNear(p[2].x, 0.0, 1.0, "fit visible left strip flush at 0");
        assertNear(p[3].x + p[3].w, 1920.0, 1.5, "fit visible right strip flush at 1920");
    }

    // 8. Overview holdCamera keeps vertical/horizontal cameras steady while zoomed out
    {
        CPapyrusModel m;
        m.insertWindow(1);
        m.setMode("v");
        m.insertWindow(2);
        m.insertWindow(3);
        auto p1 = m.computePlacements(kArea, 4.0, false);
        assertNear(p1[3].y, 0.0, 1.0, "initial win3 at y=0");
        m.focusWindow(1);
        auto pHeld = m.computePlacements(kArea, 4.0, true);
        assertNear(pHeld[3].y, 0.0, 1.0, "holdCamera keeps win3 steady");
        auto pReleased = m.computePlacements(kArea, 4.0, false);
        assertNear(pReleased[1].y, 0.0, 1.0, "releasing holdCamera scrolls straight to win1");
    }

    // 9. move nomode extracts and stacks across columns
    {
        CPapyrusModel m;
        m.insertWindow(1);
        m.insertWindow(2);
        m.moveDir("l", true);
        assertTrue(m.strips.size() == 1 && m.strips[0].windows.size() == 2, "move nomode stacked win2 into col1");
        m.moveDir("r", true);
        assertTrue(m.strips.size() == 2 && m.strips[1].windows[0].id == 2, "move nomode extracted win2 into col2");
    }

    // 10. fitsplit auto-fit policy + transpose + spaces + focusRing + panCamera
    {
        CPapyrusModel m;
        m.setMode("fitsplit");
        m.insertWindow(1);
        m.insertWindow(2);
        auto p = m.computePlacements(kArea, 4.0);
        assertNear(p[1].w, 960.0, 1.5, "fitsplit auto-splits 2 columns");
        assertNear(p[2].w, 960.0, 1.5, "fitsplit col2");

        m.saveSpace("work");
        m.setMode("nofit");
        m.setSize(true, 0.8);
        assertTrue(m.restoreSpace("work"), "restoreSpace returns true");
        auto pr = m.computePlacements(kArea, 4.0);
        assertNear(pr[1].w, 960.0, 1.5, "restoreSpace restores width");

        auto prev = m.focusRingStep("prev");
        assertTrue(prev.has_value() && *prev == 1, "focusRing prev switches to win1");

        m.transpose();
        auto pt = m.computePlacements(kArea, 4.0);
        assertNear(pt[1].w, 1920.0, 1.5, "transpose full width row");
    }

    // 11. Middle-mouse panCamera & snapAfterPan
    {
        CPapyrusModel m;
        m.insertWindow(1);
        m.insertWindow(2);
        m.insertWindow(3);
        m.focusWindow(1);
        m.computePlacements(kArea, 4.0);
        m.panCamera(-1400.0, 0.0, kArea.w, kArea.h);
        auto snapped = m.snapAfterPan(kArea.w, kArea.h);
        assertTrue(snapped.has_value() && *snapped == 3, "snapAfterPan selects rightmost window");
    }

    // 12. 2D neighbor visual-gap topology (horizontal + vertical + transposed)
    {
        CPapyrusModel m;
        m.insertWindow(1);
        auto p1 = m.computeDetailedPlacements(kArea, 4.0);
        assertTrue(!p1[1].gapLeft && !p1[1].gapRight && !p1[1].gapTop && !p1[1].gapBottom, "solo window has no inner gaps");

        m.insertWindow(2);
        m.setMode("v");
        m.insertWindow(3);
        auto p2 = m.computeDetailedPlacements(kArea, 4.0);
        assertTrue(!p2[1].gapLeft && p2[1].gapRight && !p2[1].gapTop && !p2[1].gapBottom, "col1 gaps right only");
        assertTrue(p2[2].gapLeft && !p2[2].gapRight && !p2[2].gapTop && p2[2].gapBottom, "col2 top window gaps left+bottom");
        assertTrue(p2[3].gapLeft && !p2[3].gapRight && p2[3].gapTop && !p2[3].gapBottom, "col2 bottom window gaps left+top");

        m.transpose();
        auto p3 = m.computeDetailedPlacements(kArea, 4.0);
        assertTrue(!p3[1].gapTop && p3[1].gapBottom && !p3[1].gapLeft && !p3[1].gapRight, "transposed row1 gaps bottom only");
        assertTrue(p3[2].gapTop && !p3[2].gapBottom && !p3[2].gapLeft && p3[2].gapRight, "transposed row2 left window gaps top+right");
    }

    // 13. toggle_size all on multi-window column preserves original strip width
    {
        CPapyrusModel m;
        m.insertWindow(1);
        m.setMode("v");
        m.insertWindow(2);
        m.focusWindow(1);
        m.setSize(false, 0.4);
        m.focusWindow(2);
        m.setSize(false, 0.6);

        m.toggleSize("all", 1.0, 1.0);
        assertNear(m.strips[0].width, 1.0, 1e-6, "toggleSize all maximizes strip width");
        assertNear(m.strips[0].windows[0].height, 1.0, 1e-6, "toggleSize all maximizes win1 height");
        assertNear(m.strips[0].windows[1].height, 1.0, 1e-6, "toggleSize all maximizes win2 height");

        m.toggleSize("all", 1.0, 1.0);
        assertNear(m.strips[0].width, 0.43, 1e-6, "toggleSize all restores original 0.43 strip width");
        assertNear(m.strips[0].windows[0].height, 0.4, 1e-6, "toggleSize all restores win1 height");
        assertNear(m.strips[0].windows[1].height, 0.6, 1e-6, "toggleSize all restores win2 height");
    }

    // 14. removeWindow triggers applyAutoFitPolicy on focused column & promote resets solo height to 1.0
    {
        CPapyrusModel m;
        m.setMode("fitsplit");
        m.insertWindow(1);
        m.setMode("v");
        m.insertWindow(2);
        m.insertWindow(3);
        m.removeWindow(3);
        assertNear(m.strips[0].windows[0].height, 0.5, 1e-4, "fitsplit rescales remaining 2 windows to 0.5 after removing focused win");
        assertNear(m.strips[0].windows[1].height, 0.5, 1e-4, "fitsplit rescales win2 to 0.5");
        m.removeWindow(2);
        assertNear(m.strips[0].windows[0].height, 1.0, 1e-4, "fitsplit rescales sole remaining window back to 1.0");

        CPapyrusModel m2;
        m2.insertWindow(10);
        m2.setMode("v");
        m2.insertWindow(11);
        m2.setSize(false, 0.5);
        m2.promote();
        assertTrue(m2.strips.size() == 2, "promote creates second strip");
        assertNear(m2.strips[1].windows[0].height, 1.0, 1e-4, "promoted solo window resets height to 1.0");
    }

    // 15. dropAtPoint onto empty canvas preserves width and ignores vertical insert mode
    {
        CPapyrusModel m;
        m.insertWindow(1);
        m.setSize(true, 0.35);
        m.insertWindow(2);
        m.setMode("v");
        m.dropAtPoint(1, 1890.0, 500.0, kArea, 4.0);
        assertTrue(m.strips.size() == 2 && m.strips[1].windows[0].id == 1, "dropAtPoint on empty right canvas appends strip");
        assertNear(m.strips[1].width, 0.35, 1e-4, "dropAtPoint preserves dragged solo strip width");
    }

    // 16. setMode override flags & nofocus forced-row focusIdx adjustment
    {
        CPapyrusModel m;
        assertTrue(!m.mode.centerHorizOverridden && !m.mode.centerVertOverridden, "initial center override flags false");
        m.setMode("nocenter_horiz nocenter_vert nofocus");
        assertTrue(m.mode.centerHorizOverridden && m.mode.centerVertOverridden, "setMode marks center overrides");
        m.insertWindow(1);
        m.insertWindow(2, 0, 0);
        assertTrue(m.strips[0].focusIdx == 1 && m.focusedWindowId() == 1, "nofocus forced-row insert before focus preserves focused window");
    }

    // 17. Hybrid Tree-in-Strip: tabbed container inside a scrolling column + tab bar geometry + hidden tabs
    {
        CPapyrusModel m;
        m.insertWindow(1);
        m.insertWindow(2);
        assertTrue(m.makeGroup("tab"), "makeGroup tab wraps focused column");
        m.insertWindow(3); // inserts as 2nd tab inside Col 2!
        assertTrue(m.strips.size() == 2, "tabbed column still occupies 1 scrolling column");
        auto p = m.computeDetailedPlacements(kArea, 4.0);
        assertTrue(p[2].hidden && !p[3].hidden, "inactive tab hidden, active tab visible");
        assertTrue(m.lastTabBars.size() == 1 && m.lastTabBars[0].segments.size() == 2, "1 tab bar with 2 segments");
        assertNear(p[3].rect.y, 28.0, 1.0, "active tab offset below 22+6 tab bar");
        assertNear(m.lastTabBars[0].barRect.h, 22.0, 1.0, "tab bar height 22");

        // Switch tab left & wrap
        auto sw = m.focusTab("l", std::nullopt, true);
        assertTrue(sw.has_value() && *sw == 2, "focusTab l switches to win 2");
        auto p2 = m.computeDetailedPlacements(kArea, 4.0);
        assertTrue(!p2[2].hidden && p2[3].hidden, "after focusTab win 2 visible and win 3 hidden");

        // Crossing out of tabbed column to Column 1
        auto left = m.focusDir("l");
        assertTrue(left.has_value() && *left == 1, "focus l crosses from tabbed col2 to col1");
    }

    // 18. locktab prevents new windows from joining the locked tab container
    {
        CPapyrusModel m;
        m.insertWindow(1);
        m.makeGroup("tab");
        m.insertWindow(2);
        assertTrue(m.setTabLock(eTabLockOp::Lock) && m.isActiveTabLocked(), "locktab locks active tab group");
        m.insertWindow(3);
        assertTrue(m.strips.size() == 2, "new window opens outside locked tab group in a new scrolling column");
        m.focusWindow(1);
        assertTrue(m.setTabLock(eTabLockOp::Unlock) && !m.isActiveTabLocked(), "locktab unlocks active tab group");
        m.insertWindow(4);
        assertTrue(m.strips.size() == 2 && m.strips[0].windows[0].tree.windowCount() == 3, "unlocked tab group accepts new tab");
    }

    // 19. changeGroup: tab, untab, toggletab, opposite preserving prevNonTabLayout
    {
        CPapyrusModel m(SModelConfig{}, eWorkspaceMode::Tree);
        m.insertWindow(1);
        m.insertWindow(2);
        assertTrue(m.changeGroup("v"), "changeGroup v flips root SplitH -> SplitV");
        assertTrue(m.rootTree.root->layout == eGroupLayout::SplitV, "root is SplitV");
        assertTrue(m.changeGroup("tab"), "changeGroup tab -> Tabbed");
        assertTrue(m.rootTree.root->layout == eGroupLayout::Tabbed, "root is Tabbed");
        assertTrue(m.changeGroup("untab"), "changeGroup untab restores previous SplitV");
        assertTrue(m.rootTree.root->layout == eGroupLayout::SplitV, "untab restored SplitV");
        assertTrue(m.changeGroup("opposite"), "opposite flips SplitV -> SplitH");
        assertTrue(m.rootTree.root->layout == eGroupLayout::SplitH, "opposite yielded SplitH");
        assertTrue(m.changeGroup("toggletab") && m.rootTree.root->isTabbed(), "toggletab turns SplitH -> Tabbed");
        assertTrue(m.changeGroup("toggletab") && m.rootTree.root->layout == eGroupLayout::SplitH, "toggletab again restores SplitH");
    }

    // 20. makeGroup toggle + ephemeral auto-unwrap + force_ephemeral
    {
        CPapyrusModel m(SModelConfig{}, eWorkspaceMode::Tree);
        m.insertWindow(1);
        m.insertWindow(2);
        assertTrue(m.makeGroup("v", false, eEphemeralArg::Ephemeral), "create staged ephemeral vertical subgroup on win 2");
        assertTrue(m.rootTree.root->children[1]->isGroup() && m.rootTree.root->children[1]->ephemeral == eEphemeral::Staged, "subgroup is staged");
        m.insertWindow(3); // transitions Staged -> Active
        assertTrue(m.rootTree.root->children[1]->ephemeral == eEphemeral::Active, "2nd child activates ephemeral group");
        m.removeWindow(3); // back to 1 child -> auto-unwraps!
        assertTrue(m.rootTree.root->children[1]->isWindow() && m.rootTree.root->children[1]->windowId == 2, "ephemeral group auto-unwrapped on collapse");

        // toggle unwraps matching single-child group
        assertTrue(m.makeGroup("v", true, eEphemeralArg::Default), "makeGroup v creates subgroup");
        assertTrue(m.rootTree.root->children[1]->isGroup(), "subgroup created");
        assertTrue(m.makeGroup("v", true, eEphemeralArg::Default), "makeGroup v toggle removes matching single-child subgroup");
        assertTrue(m.rootTree.root->children[1]->isWindow(), "toggle unwrapped subgroup cleanly");
    }

    // 21. node_collapse_policy 0 (RemoveAll), 1 (KeepAll), 2 (KeepIfParentTabbed)
    {
        // Policy 2: keeps sole child group when parent is Tabbed, collapses when parent is Split.
        SModelConfig c2;
        c2.tree.collapsePolicy = eCollapsePolicy::KeepIfParentTabbed;
        CPapyrusModel m2(c2, eWorkspaceMode::Tree);
        m2.insertWindow(1);
        m2.changeGroup("tab"); // Root(Tab) -> [1]
        m2.makeGroup("v");     // Root(Tab) -> [SplitV(1)]
        m2.makeGroup("h");     // Root(Tab) -> [SplitV(SplitH(1))]
        m2.insertWindow(2);    // Root(Tab) -> [SplitV(SplitH(1, 2))]
        m2.insertWindow(3);
        m2.removeWindow(3);
        // SplitV's parent is Tabbed, so SplitV wrapping SplitH is kept under Policy 2.
        assertTrue(m2.rootTree.root->children[0]->layout == eGroupLayout::SplitV && m2.rootTree.root->children[0]->children[0]->layout == eGroupLayout::SplitH,
                   "policy 2 keeps single-group child inside Tabbed parent");

        // Under a Split parent, Policy 2 collapses SplitV wrapping SplitH when SplitV drops to 1 child.
        CPapyrusModel m2s(c2, eWorkspaceMode::Tree);
        m2s.insertWindow(1);
        m2s.insertWindow(2);
        m2s.makeGroup("v"); // Root(H) -> [1, SplitV(2)]
        m2s.makeGroup("h"); // Root(H) -> [1, SplitV(SplitH(2))]
        m2s.insertWindow(3);
        m2s.insertWindow(4);
        m2s.removeWindow(4); // collapseFrom walks SplitH -> SplitV (parent Root is SplitH, sole child is SplitH group)
        assertTrue(m2s.rootTree.root->children[1]->layout == eGroupLayout::SplitH, "policy 2 collapses SplitV wrapper under SplitH parent");

        // Policy 1 (KeepAll): keeps SplitV wrapping SplitH even under Split parent.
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
        assertTrue(m1.rootTree.root->children[1]->layout == eGroupLayout::SplitV && m1.rootTree.root->children[1]->children[0]->layout == eGroupLayout::SplitH,
                   "policy 1 keeps single-group wrapper under Split parent");

        // Policy 0 (RemoveAll): collapses SplitV wrapping SplitH even under Tabbed parent.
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
        assertTrue(m0.rootTree.root->children[0]->layout == eGroupLayout::SplitH && m0.windowCount() == 2,
                   "policy 0 collapses single-group wrapper even inside Tabbed parent");
    }

    // 22. group_inset single-child split visual indicator vs workspace root
    {
        SModelConfig c;
        c.tree.groupInset = 10.0;
        CPapyrusModel m(c, eWorkspaceMode::Tree);
        m.insertWindow(1);
        auto pRoot = m.computePlacements(kArea, 4.0);
        assertNear(pRoot[1].w, 1920.0, 1.0, "root solo window in Tree mode has zero group_inset");

        m.insertWindow(2);
        m.makeGroup("v"); // nested single-child SplitV on win 2 (right half 960x1080)
        auto pIns = m.computePlacements(kArea, 4.0);
        assertNear(pIns[2].h, 1070.0, 1.0, "nested single-child SplitV applies 10px group_inset");
    }

    // 23. tab_first_window in papyrus-tree mode
    {
        SModelConfig c;
        c.tree.tabFirstWindow = true;
        CPapyrusModel m(c, eWorkspaceMode::Tree);
        m.insertWindow(1);
        assertTrue(m.rootTree.root->isTabbed(), "tab_first_window initializes root as Tabbed");
        m.insertWindow(2);
        auto p = m.computeDetailedPlacements(kArea, 4.0);
        assertTrue(m.lastTabBars.size() == 1 && m.lastTabBars[0].segments.size() == 2, "tab_first_window creates 2-tab bar automatically");
        assertTrue(p[1].hidden && !p[2].hidden, "win 1 hidden behind active tab win 2");
    }

    // 24. changeFocus (raise/lower/top/bottom/tab/tabnode) + raisedNodeRect + collectActiveNodeWindows
    {
        CPapyrusModel m(SModelConfig{}, eWorkspaceMode::Tree);
        m.insertWindow(1);
        m.insertWindow(2);
        m.makeGroup("v");
        m.insertWindow(3);
        m.computeDetailedPlacements(kArea, 4.0);
        assertTrue(!m.hasRaisedGroupFocus() && m.collectActiveNodeWindows().size() == 1, "initial leaf focus selects 1 window");

        assertTrue(m.changeFocus("raise") && m.hasRaisedGroupFocus(), "raise selects SplitV subgroup");
        assertTrue(m.collectActiveNodeWindows().size() == 2, "raised SplitV subgroup covers 2 windows (2 & 3)");
        m.computeDetailedPlacements(kArea, 4.0);
        assertTrue(m.lastRaisedNodeRect.has_value(), "raisedNodeRect computed for highlight");
        assertNear(m.lastRaisedNodeRect->w, 960.0, 1.5, "raised SplitV covers right half 960px");

        assertTrue(m.changeFocus("top"), "top selects root");
        assertTrue(m.collectActiveNodeWindows().size() == 3, "top covers all 3 workspace windows");

        assertTrue(m.changeFocus("lower"), "lower steps down one level to SplitV");
        assertTrue(m.collectActiveNodeWindows().size() == 2, "lower back to 2-window SplitV");

        assertTrue(m.changeFocus("bottom") && !m.hasRaisedGroupFocus(), "bottom returns to leaf");
    }

    // 25. moveDir (hy3 movewindow) with once vs descend-into-group + raised-group move
    {
        CPapyrusModel m(SModelConfig{}, eWorkspaceMode::Tree);
        m.insertWindow(1);
        m.insertWindow(2);
        m.makeGroup("v");
        m.insertWindow(3); // Root(H) -> [1, SplitV(2, 3)]
        m.focusWindow(1);

        // once=true swaps 1 past SplitV without descending inside SplitV
        m.moveDir("r", false, true, false);
        assertTrue(m.rootTree.root->children.size() == 2 && m.rootTree.root->children[1]->isWindow() && m.rootTree.root->children[1]->windowId == 1,
                   "movewindow once=true skips descending into SplitV");

        // once=false descends into SplitV
        m.moveDir("l", false, false, false);
        assertTrue(m.rootTree.root->children[0]->isGroup() && m.rootTree.root->children[0]->children.size() == 3,
                   "movewindow once=false descends into neighbor SplitV");
    }

    // 26. moveDir visibleOnly skips hidden tabs and crosses out of tabbed container
    {
        CPapyrusModel m(SModelConfig{}, eWorkspaceMode::Tree);
        m.insertWindow(1);
        m.insertWindow(2);
        m.makeGroup("tab");
        m.insertWindow(3); // Root(H) -> [1, Tab(2, 3)] active=3
        auto fVis = m.focusDir("l", true);
        assertTrue(fVis.has_value() && *fVis == 1, "focusDir visibleOnly=true skips hidden tab 2 and focuses visible win 1");
        m.focusWindow(3);
        auto fAll = m.focusDir("l", false);
        assertTrue(fAll.has_value() && *fAll == 2, "focusDir visibleOnly=false steps to previous tab 2");
    }

    // 27. Multi-level expand / shrink / base in nested tree
    {
        CPapyrusModel m(SModelConfig{}, eWorkspaceMode::Tree);
        m.insertWindow(1);
        m.insertWindow(2);
        m.makeGroup("v");
        m.insertWindow(3); // Root(H) -> [1, SplitV(2, 3)] active=3

        assertTrue(m.expand("expand"), "expand level 1 covers SplitV");
        auto p1 = m.computeDetailedPlacements(kArea, 4.0);
        assertTrue(!p1[1].hidden && p1[2].hidden && !p1[3].hidden, "level 1 hides sibling 2, keeps 1 visible");
        assertNear(p1[3].rect.h, 1080.0, 1.5, "level 1 win 3 fills full height");
        assertNear(p1[3].rect.w, 960.0, 1.5, "level 1 win 3 stays in right half");

        assertTrue(m.expand("expand"), "expand level 2 covers Root");
        auto p2 = m.computeDetailedPlacements(kArea, 4.0);
        assertTrue(p2[1].hidden && p2[2].hidden && !p2[3].hidden, "level 2 hides both 1 and 2");
        assertNear(p2[3].rect.w, 1920.0, 1.5, "level 2 win 3 fills full workspace width");

        assertTrue(m.expand("shrink"), "shrink returns to level 1");
        auto p3 = m.computeDetailedPlacements(kArea, 4.0);
        assertTrue(!p3[1].hidden && p3[2].hidden && !p3[3].hidden, "shrink restores win 1");

        assertTrue(m.expand("base"), "base clears expansion");
        auto p4 = m.computeDetailedPlacements(kArea, 4.0);
        assertTrue(!p4[1].hidden && !p4[2].hidden && !p4[3].hidden, "base restores all windows");
    }

    // 28. Tree resizeNode + equalize (group & workspace)
    {
        CPapyrusModel m(SModelConfig{}, eWorkspaceMode::Tree);
        m.insertWindow(1);
        m.insertWindow(2);
        m.focusWindow(1);
        m.resizeDelta(true, 0.2);
        auto pRes = m.computePlacements(kArea, 4.0);
        assertTrue(pRes[1].w > pRes[2].w + 200.0, "resizeDelta widens left tree node");

        assertTrue(m.equalize(false), "equalize group resets ratios to 1:1");
        auto pEq = m.computePlacements(kArea, 4.0);
        assertNear(pEq[1].w, 960.0, 1.5, "equalize restores 960px left");
        assertNear(pEq[2].w, 960.0, 1.5, "equalize restores 960px right");
    }

    // 29. Autotile trigger_width uses parent projected child width (no premature split) + rapid spawn
    {
        SModelConfig c;
        c.tree.autotileEnable    = true;
        c.tree.autotileEphemeral = true;
        c.tree.autotileTriggerW  = 600.0;
        c.tree.autotileTriggerH  = 200.0;
        CPapyrusModel m(c, eWorkspaceMode::Tree);
        m.insertWindow(1);
        m.computePlacements(kArea, 4.0); // 1920/2 = 960 >= 600
        m.insertWindow(2);
        m.computePlacements(kArea, 4.0); // 1920/3 = 640 >= 600 (must NOT split yet!)
        m.insertWindow(3);
        assertTrue(m.rootTree.root->children.size() == 3, "autotile keeps 3 equal 640px windows >= 600px threshold");
        // Rapid spawn of 4th window even without intermediate computePlacements: 1920/4 = 480 < 600 -> splits!
        m.insertWindow(4);
        auto p = m.computePlacements(kArea, 4.0);
        assertNear(p[3].x, p[4].x, 1.5, "autotile split win3 & win4 vertically at same x");
        assertNear(p[3].h, 540.0, 1.5, "autotile top half 540px");
        assertNear(p[4].h, 540.0, 1.5, "autotile bottom half 540px");

        // triggerW == 0.0 on 1-child fixed root puts 2nd window in Root(SplitH), then alternates on 3rd.
        SModelConfig cZero;
        cZero.tree.autotileEnable   = true;
        cZero.tree.autotileTriggerW = 0.0;
        cZero.tree.autotileTriggerH = 0.0;
        CPapyrusModel mz(cZero, eWorkspaceMode::Tree);
        mz.insertWindow(1);
        mz.insertWindow(2);
        assertTrue(mz.rootTree.root->layout == eGroupLayout::SplitH && mz.rootTree.root->children.size() == 2,
                   "triggerW=0 populates fixed root with 2 children before nesting");
        mz.insertWindow(3);
        assertTrue(mz.rootTree.root->children[1]->layout == eGroupLayout::SplitV, "triggerW=0 alternates to SplitV on 3rd window");
    }

    // 30. Hybrid boundary move extracts tab out of scrolling column into a new column
    {
        CPapyrusModel m;
        m.insertWindow(1);
        m.makeGroup("tab");
        m.insertWindow(2); // Col 1 = Tab(1, 2), active=2
        m.moveDir("r");    // At right boundary of Tab -> extracts win 2 into Col 2!
        assertTrue(m.strips.size() == 2, "boundary move extracted active tab into Col 2");
        assertTrue(m.strips[1].windows[0].id == 2, "Col 2 holds extracted win 2");
        assertTrue(m.strips[0].windows[0].tree.root->isTabbed(), "Col 1 retains its tab group");
    }

    // 31. Hybrid admit merges neighbor column directly into unlocked Tabbed column
    {
        CPapyrusModel m;
        m.insertWindow(1);
        m.insertWindow(2);
        m.focusWindow(1);
        m.makeGroup("tab");
        m.admit(1); // admits Col 2 (win 2) directly into Col 1's Tab group!
        assertTrue(m.strips.size() == 1 && m.strips[0].windows[0].tree.windowCount() == 2, "admit merged win 2 into tabbed Col 1");
    }

    // 32. Space save/restore preserves tabbed & nested subtrees across Hybrid and Tree modes
    {
        CPapyrusModel m;
        m.insertWindow(1);
        m.makeGroup("tab");
        m.insertWindow(2);
        m.saveSpace("tabs");
        m.changeGroup("untab");
        assertTrue(!m.strips[0].windows[0].tree.root->isTabbed(), "untabbed before restore");
        assertTrue(m.restoreSpace("tabs"), "restoreSpace returns true");
        assertTrue(m.strips[0].windows[0].tree.root->isTabbed() && m.strips[0].windows[0].tree.windowCount() == 2, "restoreSpace restored tabbed subtree");
    }

    // 33. C10: collapseFrom decrements focusedChild when erasing empty subgroup before focusedChild
    {
        CPapyrusModel m(SModelConfig{}, eWorkspaceMode::Tree);
        m.insertWindow(1);
        m.changeGroup("tab");
        m.makeGroup("v"); // Root(Tab) -> [SplitV(1)]
        m.changeFocus("tab");
        m.insertWindow(2);
        m.insertWindow(3);
        m.insertWindow(4); // Root(Tab) -> [SplitV(1), 2, 3, 4]
        m.focusWindow(3);
        assertTrue(m.rootTree.root->focusedChild == 2, "focusedChild initially points to win 3");
        m.removeWindow(1); // SplitV empties and is erased at index 0 -> focusedChild must decrement to 1!
        assertTrue(m.focusedWindowId() == 3 && m.rootTree.root->focusedChild == 1, "focusedChild decremented to stay on win 3");
        auto p = m.computeDetailedPlacements(kArea, 4.0);
        assertTrue(!p[3].hidden && p[4].hidden && p[2].hidden, "focused win 3 remains visible after background subgroup removal");
    }

    // 34. C11: swapWindows keeps focus path valid on same-slot Scrolling tabs & resets expand
    {
        CPapyrusModel m;
        m.insertWindow(1);
        m.makeGroup("tab");
        m.insertWindow(2);
        m.focusWindow(1);
        m.expand("expand");
        m.swapWindows(1, 2);
        assertTrue(m.focusedWindowId() == 1, "swapWindows preserves focused window id 1");
        assertTrue(m.strips[0].windows[0].tree.expandLevel == 0, "swapWindows resets expand on affected slot");
        auto p = m.computeDetailedPlacements(kArea, 4.0);
        assertTrue(!p[1].hidden && p[2].hidden, "focused win 1 stays visible and win 2 hidden after same-slot swap");
    }

    // 35. C12: dropAtPoint hits split siblings, skips hidden Tree tabs, prioritizes pinnedEnd over occluded unpinned
    {
        // Tree mode with hidden tab
        CPapyrusModel mt(SModelConfig{}, eWorkspaceMode::Tree);
        mt.insertWindow(1);
        mt.makeGroup("tab");
        mt.insertWindow(2); // active=2, hidden=1
        mt.changeFocus("top");
        mt.makeGroup("h");
        mt.insertWindow(3); // Root(H) -> [Tab(1, 2), 3]
        mt.computeDetailedPlacements(kArea, 4.0);
        mt.dropAtPoint(3, 200.0, 500.0, kArea, 4.0); // drop onto visible tab 2 (not hidden tab 1)
        assertTrue(mt.focusedWindowId() == 3 && mt.windowCount() == 3, "Tree dropAtPoint drops cleanly onto visible tab");

        // Scrolling mode: drop onto non-focused sibling inside SplitH slot
        CPapyrusModel ms;
        ms.insertWindow(1);
        ms.makeGroup("h");
        ms.insertWindow(2); // Col 0 = SplitH(1, 2), focus 1
        ms.focusWindow(1);
        ms.insertWindow(3, 1, std::nullopt); // Col 1 = [3]
        ms.computeDetailedPlacements(kArea, 4.0);
        auto p2 = ms.computeDetailedPlacements(kArea, 4.0);
        // Drop 3 onto center of win 2 (right half of Col 0) -> stacks inside Col 0 instead of empty canvas
        ms.dropAtPoint(3, p2[2].rect.x + p2[2].rect.w * 0.5, p2[2].rect.y + p2[2].rect.h * 0.5, kArea, 4.0);
        assertTrue(ms.strips.size() == 1 && ms.strips[0].windows.size() == 2 && ms.focusedWindowId() == 3,
                   "Scrolling dropAtPoint matches non-focused split sibling and focuses dropped window");
    }

    // 36. C13: moveNode perpendicular root split in papyrus-tree unwraps single-child oldRoot
    {
        CPapyrusModel m(SModelConfig{}, eWorkspaceMode::Tree);
        m.insertWindow(1);
        m.insertWindow(2); // Root(SplitH) -> [1, 2]
        m.moveDir("d");    // Root(SplitV) -> [1, 2] (no ghost SplitH([1])!)
        assertTrue(m.rootTree.root->layout == eGroupLayout::SplitV && m.rootTree.root->children[0]->isWindow(),
                   "perpendicular root split unwraps single-child oldRoot");
        auto p = m.computePlacements(kArea, 4.0);
        assertNear(p[1].w, 1920.0, 1.5, "unwrapped win 1 has full 1920 width with no ghost groupInset");
    }

    // 37. C14: autotileScrollingRoot splits narrow bare scrolling columns only when enabled
    {
        SModelConfig cOff;
        cOff.tree.autotileEnable        = true;
        cOff.tree.autotileScrollingRoot = false;
        cOff.tree.autotileTriggerW      = 600.0;
        CPapyrusModel mOff(cOff);
        mOff.insertWindow(1);
        mOff.computePlacements(kArea, 4.0); // width = 825.6 -> half = 412.8 < 600
        mOff.insertWindow(2);
        assertTrue(mOff.strips.size() == 2, "scrolling_root=false opens 2nd scrolling column");

        SModelConfig cOn = cOff;
        cOn.tree.autotileScrollingRoot = true;
        CPapyrusModel mOn(cOn);
        mOn.insertWindow(1);
        mOn.computePlacements(kArea, 4.0);
        mOn.insertWindow(2);
        assertTrue(mOn.strips.size() == 1 && mOn.strips[0].windows[0].tree.root->layout == eGroupLayout::SplitV,
                   "scrolling_root=true auto-splits narrow bare scrolling column into SplitV");
    }

    // 38. R5, R6, R14: untab clears raisedNodeId, focusFromEntryEdge resets expand, focusDir clears raisedNodeId
    {
        CPapyrusModel m;
        m.insertWindow(1);
        m.makeGroup("tab");
        m.changeFocus("tab");
        assertTrue(m.hasRaisedGroupFocus(), "raised on single-window tab root");
        m.changeGroup("untab");
        assertTrue(!m.hasRaisedGroupFocus(), "untab clears raisedNodeId on unwrap");

        CPapyrusModel me;
        me.insertWindow(1);
        me.makeGroup("h");
        me.insertWindow(2); // Col 0 = SplitH(1, 2)
        me.focusWindow(1);
        me.expand("expand");
        me.insertWindow(3, 1, std::nullopt); // Col 1 = [3]
        me.focusWindow(3);
        me.focusDir("l"); // enters Col 0 from right -> win 2, must reset expand!
        auto p = me.computeDetailedPlacements(kArea, 4.0);
        assertTrue(me.focusedWindowId() == 2 && !p[2].hidden && me.strips[0].windows[0].tree.expandLevel == 0,
                   "focusFromEntryEdge resets expand so newly focused win 2 is visible");
    }

    // 39. R7 + R8: expel from ePin::End keeps focus; makeGroup opposite/fixed-root toggle
    {
        CPapyrusModel m;
        m.insertWindow(1);
        m.insertWindow(2);
        m.pin("end");
        m.setMode("v");
        m.insertWindow(3); // Strip 1 (pinnedEnd) = [2, 3]
        m.focusWindow(2);
        m.expel(); // expels 3 into unpinned Strip 1, shifting pinnedEnd to index 2!
        assertTrue(m.focusedWindowId() == 2 && m.strips[m.focusedStrip].pin == ePin::End,
                   "expel from ePin::End preserves focus on source pinned strip");

        CPapyrusModel mt(SModelConfig{}, eWorkspaceMode::Tree);
        mt.insertWindow(1);
        assertTrue(mt.makeGroup("tab", true), "fixed root 1-win makeGroup tab toggle -> Tabbed");
        assertTrue(mt.rootTree.root->isTabbed(), "root is Tabbed");
        assertTrue(mt.makeGroup("tab", true), "2nd makeGroup tab toggle restores SplitH without double-wrap");
        assertTrue(mt.rootTree.root->layout == eGroupLayout::SplitH && mt.rootTree.root->children[0]->isWindow(),
                   "fixed root toggle unwrapped back to SplitH(1)");

        mt.insertWindow(2);
        assertTrue(mt.makeGroup("opposite", true), "makeGroup opposite creates SplitV(2)");
        assertTrue(mt.rootTree.root->children[1]->layout == eGroupLayout::SplitV, "SplitV created");
        assertTrue(mt.makeGroup("opposite", true), "2nd makeGroup opposite toggle unwraps SplitV(2)");
        assertTrue(mt.rootTree.root->children[1]->isWindow(), "opposite toggle unwrapped cleanly");
    }

    // 40. R9 + R10: restoreSpace mode check + focus + solo height; admit into nested-split tab & src.focusIdx
    {
        CPapyrusModel m;
        m.insertWindow(1);
        m.setMode("v");
        m.insertWindow(2);
        m.setSize(false, 0.4);
        m.saveSpace("s1");
        m.insertWindow(3); // new window not in snapshot
        m.focusWindow(2);
        assertTrue(m.restoreSpace("s1"), "restoreSpace succeeds in matching mode");
        assertTrue(m.focusedWindowId() == 2, "restoreSpace preserves focused window");
        auto loc3 = m.findWindow(3);
        assertTrue(loc3.has_value() && std::abs(m.strips[loc3->first].windows[loc3->second].height - 1.0) < 1e-4,
                   "newly created solo strip during restoreSpace gets height 1.0");

        // Cross-mode restore rejected
        m.workspaceMode = eWorkspaceMode::Tree;
        assertTrue(!m.restoreSpace("s1"), "restoreSpace rejects cross-mode snapshot");

        // admit into nested-split Tabbed root inserts top-level tab & preserves src.focusIdx
        CPapyrusModel ma;
        ma.insertWindow(1);
        ma.makeGroup("tab");
        ma.makeGroup("v");
        ma.insertWindow(2); // Col 0 = Tab([SplitV(1, 2)])
        ma.insertWindow(3, 1, std::nullopt);
        ma.focusWindow(3);
        ma.setMode("v");
        ma.insertWindow(4);
        ma.insertWindow(5); // Col 1 = [3, 4, 5]
        ma.focusWindow(4);  // Col 1 focusIdx = 1 (win 4)
        ma.focusWindow(1);
        ma.admit(1); // admits win 3 (index 0) from Col 1 into Col 0's Tab root!
        assertTrue(ma.strips[0].windows[0].tree.root->children.size() == 2, "admit added top-level tab to Tabbed root");
        assertTrue(ma.strips[1].focusIdx == 0 && ma.strips[1].windows[0].id == 4, "admit decremented src.focusIdx to stay on win 4");
    }

    // 41. R11 + R12 + R13: pinned tab bar order/clipping, moveNode Staged ephemeral, fitSize restore after tab switch
    {
        CPapyrusModel m;
        m.insertWindow(1);
        m.makeGroup("tab");
        m.insertWindow(2); // Col 0 = Tab(1, 2)
        m.insertWindow(3, 1, std::nullopt);
        m.focusWindow(1);
        m.fitSize(true, "all", true, kArea.w, kArea.h, 4.0);
        m.focusTab("r", std::nullopt, true); // switches slot.id from 1 to 2!
        m.fitSize(true, "all", true, kArea.w, kArea.h, 4.0); // toggle restore must match root nodeId!
        assertNear(m.strips[0].width, 0.43, 1e-4, "fitSize restore survives tab switch via stable root nodeId");

        // R12: moveNode Branch 3 does not destroy Staged ephemeral gp
        CPapyrusModel me(SModelConfig{}, eWorkspaceMode::Tree);
        me.insertWindow(1);
        me.changeGroup("v");
        me.makeGroup("h", false, eEphemeralArg::Ephemeral); // gp = SplitH(Staged)
        me.makeGroup("v", false, eEphemeralArg::Default);   // anc = SplitV
        me.moveDir("r");                                    // moves 1 into gp, anc collapses -> gp stays Staged with 1 child!
        assertTrue(me.rootTree.root->children[0]->layout == eGroupLayout::SplitH && me.rootTree.root->children[0]->ephemeral == eEphemeral::Staged,
                   "moveNode Branch 3 keeps Staged ephemeral ancestor alive when anc empties");
    }

    // 42. O13 + N4: atomic setMode, invalid setEphemeral, >20 sibling resizeNode, locked tab survival, boundary focusDir
    {
        CPapyrusModel m;
        m.insertWindow(1);
        assertTrue(!m.setMode("v bogus_token") && !m.mode.insertVertical, "setMode is atomic on invalid token");
        assertTrue(!m.focusDir("l").has_value(), "focusDir at boundary returns nullopt in Scrolling mode");

        CPapyrusModel mt(SModelConfig{}, eWorkspaceMode::Tree);
        for (uint64_t i = 1; i <= 25; ++i)
            mt.insertWindow(i);
        const double beforeSum = mt.rootTree.root->children[0]->sizeRatio + mt.rootTree.root->children[1]->sizeRatio;
        mt.focusWindow(1);
        mt.resizeDelta(true, 0.05);
        const double afterSum = mt.rootTree.root->children[0]->sizeRatio + mt.rootTree.root->children[1]->sizeRatio;
        assertNear(afterSum, beforeSum, 1e-6, "resizeNode with 25 siblings preserves pair ratio sum");

        // Locked Tabbed container with sole group child survives collapseFrom under RemoveAll
        SModelConfig c0;
        c0.tree.collapsePolicy = eCollapsePolicy::RemoveAll;
        CPapyrusModel ml(c0, eWorkspaceMode::Tree);
        ml.insertWindow(1);
        ml.insertWindow(2);
        ml.makeGroup("tab");
        ml.setTabLock(eTabLockOp::Lock);
        ml.makeGroup("v");
        ml.insertWindow(3); // Root(H) -> [1, LockedTab(SplitV(2, 3))]
        ml.insertWindow(4); // locked tab -> Root(H) -> [1, LockedTab(SplitV(2, 3)), 4]
        ml.removeWindow(3); // SplitV still group or unwraps; LockedTab must survive
        assertTrue(ml.rootTree.root->children[1]->isTabbed() && ml.rootTree.root->children[1]->locked,
                   "locked Tabbed container never unwraps during collapseFrom");
    }

    // 43. OverviewAnim cubic-bezier monotonicity, snappy early punch, and duration mapping
    {
        using namespace Papyrus::OverviewAnim;
        assertNear(kCurveSnappy.eval(0.0), 0.0, 1e-6, "snappy eval(0) == 0");
        assertNear(kCurveSnappy.eval(1.0), 1.0, 1e-6, "snappy eval(1) == 1");
        assertNear(kCurveSnappyOut.eval(0.0), 0.0, 1e-6, "snappyOut eval(0) == 0");
        assertNear(kCurveSnappyOut.eval(1.0), 1.0, 1e-6, "snappyOut eval(1) == 1");
        assertNear(kCurveSnappy.eval(-0.5), 0.0, 1e-6, "snappy clamps negative t");
        assertNear(kCurveSnappy.eval(1.5), 1.0, 1e-6, "snappy clamps t > 1");

        double prevSnappy = 0.0;
        double prevOut    = 0.0;
        for (int i = 1; i <= 20; ++i) {
            const double t  = static_cast<double>(i) / 20.0;
            const double ys = kCurveSnappy.eval(t);
            const double yo = kCurveSnappyOut.eval(t);
            assertTrue(ys >= prevSnappy - 1e-6 && ys <= 1.0 + 1e-6, "snappy curve monotonic");
            assertTrue(yo >= prevOut - 1e-6 && yo <= 1.0 + 1e-6, "snappyOut curve monotonic");
            prevSnappy = ys;
            prevOut    = yo;
        }

        // Snappy early-punch: >80% progress by t=0.25 and >94% by t=0.50.
        assertTrue(kCurveSnappy.eval(0.25) > 0.80, "snappy curve reaches >80% at t=0.25");
        assertTrue(kCurveSnappy.eval(0.50) > 0.94, "snappy curve reaches >94% at t=0.50");

        assertNear(durationFromAnimSpeed(24.0, false), 0.125, 1e-6, "anim_speed=24 enter == 125ms");
        assertNear(durationFromAnimSpeed(24.0, true), 0.100, 1e-6, "anim_speed=24 exit == 100ms");
        assertNear(durationFromAnimSpeed(0.0, false), 0.0, 1e-6, "anim_speed=0 -> instant");
        assertNear(retargetDuration(0.125, 0.2, 1.0), 0.125 * 0.45, 1e-6, "retargetDuration clamps floor at 0.45x");
        assertNear(retargetDuration(0.125, 0.8, 1.0), 0.125 * 0.8, 1e-6, "retargetDuration scales proportionally");
    }

    if (g_failures > 0) {
        std::cerr << g_failures << " test(s) failed\n";
        return 1;
    }
    std::cout << "ALL 43 PAPYRUS MODEL & TREE TEST SUITES PASSED\n";
    return 0;
}
