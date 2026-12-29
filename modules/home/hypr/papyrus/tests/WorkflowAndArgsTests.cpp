#include "CommonArgs.hpp"
#include "WorkflowCore.hpp"

#include <cmath>
#include <functional>
#include <iostream>
#include <string>
#include <unordered_set>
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

    void testCommonArgsTokenizationAndDir() {
        CHECK(trim("  \t hello \r\n ") == "hello", "trim strips whitespace");
        CHECK(trim("   ").empty(), "trim empty on whitespace-only");

        const auto [c1, r1] = splitCmd("  focus   left warp  ");
        CHECK(c1 == "focus" && r1 == "left warp", "splitCmd parses command and remainder");
        const auto [c2, r2] = splitCmd("sync");
        CHECK(c2 == "sync" && r2.empty(), "splitCmd single token");

        const auto toks = splitTokensCsv(" 1, 2 ,3   4 ");
        CHECK(toks == std::vector<std::string>({"1", "2", "3", "4"}), "splitTokensCsv splits commas and spaces");

        CHECK(normalizeDir("left") == "l" && normalizeDir(" l ") == "l", "normalizeDir left");
        CHECK(normalizeDir("right") == "r" && normalizeDir("r") == "r", "normalizeDir right");
        CHECK(normalizeDir("up") == "u" && normalizeDir("down") == "d", "normalizeDir up/down");
        CHECK(normalizeDir(" first ") == "first", "normalizeDir preserves non-dir tokens");
    }

    void testStrictNumericParsing() {
        auto d1 = parseStrictDouble("0.5");
        CHECK(d1.has_value(), "parseStrictDouble 0.5");
        if (d1)
            CHECK_NEAR(*d1, 0.5, 1e-9, "0.5 value");

        auto d2 = parseStrictDouble(" +0.15 ");
        CHECK(d2.has_value(), "parseStrictDouble +0.15");
        if (d2)
            CHECK_NEAR(*d2, 0.15, 1e-9, "+0.15 value");

        auto d3 = parseStrictDouble("-0.25");
        CHECK(d3.has_value(), "parseStrictDouble -0.25");
        if (d3)
            CHECK_NEAR(*d3, -0.25, 1e-9, "-0.25 value");

        // Reject trailing garbage, non-finite values, malformed signs, hex floats, empty strings.
        CHECK(!parseStrictDouble("").has_value(), "reject empty");
        CHECK(!parseStrictDouble("   ").has_value(), "reject spaces");
        CHECK(!parseStrictDouble("+").has_value(), "reject bare +");
        CHECK(!parseStrictDouble("-").has_value(), "reject bare -");
        CHECK(!parseStrictDouble("+ 1.0").has_value(), "reject space after +");
        CHECK(!parseStrictDouble("+-1.0").has_value(), "reject +-1.0");
        CHECK(!parseStrictDouble("0.5px").has_value(), "reject trailing px");
        CHECK(!parseStrictDouble("1.0abc").has_value(), "reject trailing abc");
        CHECK(!parseStrictDouble("1.2.3").has_value(), "reject double dot");
        CHECK(!parseStrictDouble("nan").has_value(), "reject nan");
        CHECK(!parseStrictDouble("NaN").has_value(), "reject NaN");
        CHECK(!parseStrictDouble("inf").has_value(), "reject inf");
        CHECK(!parseStrictDouble("-inf").has_value(), "reject -inf");
        CHECK(!parseStrictDouble("0x1p2").has_value(), "reject hex float");

        auto f1 = parseStrictFloat("+1.25");
        CHECK(f1.has_value() && std::abs(*f1 - 1.25f) < 1e-6f, "parseStrictFloat +1.25");
        CHECK(!parseStrictFloat("1.25x").has_value(), "parseStrictFloat rejects trailing x");
        CHECK(!parseStrictFloat("inf").has_value(), "parseStrictFloat rejects inf");

        CHECK(parseStrictInt64("42") == std::optional<int64_t>(42), "parseStrictInt64 42");
        CHECK(parseStrictInt64("-99") == std::optional<int64_t>(-99), "parseStrictInt64 -99");
        CHECK(parseStrictInt64("+7") == std::optional<int64_t>(7), "parseStrictInt64 +7");
        CHECK(!parseStrictInt64("1abc").has_value(), "parseStrictInt64 rejects 1abc");
        CHECK(!parseStrictInt64("99999999999999999999999999").has_value(), "parseStrictInt64 rejects overflow");

        const std::vector<double> fb = {0.5, 1.0};
        const auto                p1 = parsePresetList("0.333, 0.5px, nan, 0.01, 0.75, 2.5, 1.0", fb);
        CHECK(p1.size() == 3, "parsePresetList filters garbage and out-of-range");
        CHECK_NEAR(p1[0], 0.333, 1e-6, "preset 0");
        CHECK_NEAR(p1[1], 0.75, 1e-6, "preset 1");
        CHECK_NEAR(p1[2], 1.0, 1e-6, "preset 2");
        const auto p2 = parsePresetList("bad, nan, inf", fb);
        CHECK(p2 == fb, "parsePresetList falls back when all invalid");
    }

    void testAutotileWorkspaceAllowed() {
        CHECK(isAutotileWorkspaceAllowed("all", 1, "1", "1"), "all allows everything");
        CHECK(isAutotileWorkspaceAllowed("", 1, "1", "1"), "empty allows everything");
        CHECK(isAutotileWorkspaceAllowed("1, 2, 3", 2, "2", "2"), "numeric match");
        CHECK(!isAutotileWorkspaceAllowed("1, 2, 3", 4, "4", "4"), "numeric non-match");
        CHECK(!isAutotileWorkspaceAllowed("1abc, 2", 1, "1", "1"), "strict int prevents 1abc matching ws 1");
        CHECK(isAutotileWorkspaceAllowed("not: 7, 8, 9", 4, "4", "4"), "negated allows 4");
        CHECK(!isAutotileWorkspaceAllowed("not: 7, 8, 9", 8, "8", "8"), "negated blocks 8");
        CHECK(isAutotileWorkspaceAllowed("special:scratch", std::nullopt, "scratch", "special:scratch"), "addressableName match");
    }

    void testWorkflowTrailCursorOobRegressions() {
        CWorkflowCore wf;
        wf.toggleTrailmark(10);
        wf.toggleTrailmark(20);
        wf.toggleTrailmark(30);
        CHECK(wf.trailCursor == 2, "cursor at last mark 30 (idx 2)");

        // Regression 1: pruneDeadIds removes BOTH 20 and 30 -> trail shrinks to [10], trailCursor must clamp to 0!
        wf.pruneDeadIds({10});
        CHECK(wf.trails[0] == std::vector<uint64_t>({10}), "only 10 survived");
        CHECK(wf.trailCursor == 0, "trailCursor clamped to 0 after pruning 20 and 30");
        CHECK(wf.stepTrailmark(false, 0) == std::optional<uint64_t>(10), "prev after prune returns 10 safely (no OOB!)");
        CHECK(wf.stepTrailmark(true, 10) == std::optional<uint64_t>(10), "next on 1-element trail stays 10");

        // Regression 2: pruning items BEFORE cursor keeps cursor anchored to the same target!
        wf.clearTrail();
        wf.toggleTrailmark(10);
        wf.toggleTrailmark(20);
        wf.toggleTrailmark(30);
        wf.toggleTrailmark(40); // cursor = 3 (40)
        wf.pruneDeadIds({30, 40});
        CHECK(wf.trails[0] == std::vector<uint64_t>({30, 40}) && wf.trailCursor == 1, "cursor shifted 3 -> 1 staying on 40");

        // Regression 3: toggleTrailmark removing marks shrinks trailCursor safely before `prev`!
        wf.clearTrail();
        wf.toggleTrailmark(100);
        wf.toggleTrailmark(200);
        wf.toggleTrailmark(300); // cursor = 2 (300)
        auto rm1 = wf.toggleTrailmark(300);
        CHECK(!rm1.added && rm1.markCount == 2 && wf.trailCursor == 1, "removing 300 clamped cursor to 1");
        auto rm2 = wf.toggleTrailmark(200);
        CHECK(!rm2.added && rm2.markCount == 1 && wf.trailCursor == 0, "removing 200 clamped cursor to 0");
        CHECK(wf.stepTrailmark(false, 0) == std::optional<uint64_t>(100), "prev after toggles returns 100 safely");

        // Regression 4: onWindowDestroyed removes from all trails and selection cleanly
        wf.toggleSelection(100);
        CHECK(wf.isSelected(100) && wf.isInActiveTrail(100), "100 in selection and trail");
        wf.onWindowDestroyed(100);
        CHECK(!wf.isSelected(100) && !wf.isInActiveTrail(100) && wf.trailCursor == 0, "onWindowDestroyed cleaned 100");
        CHECK(!wf.stepTrailmark(true, 0).has_value(), "empty trail step returns nullopt");
    }

    void testWorkflowTrailsAndSelectionOps() {
        CWorkflowCore wf;
        wf.toggleTrailmark(1);
        wf.toggleTrailmark(2);
        wf.toggleTrailmark(3);
        // cursor at 2 (id 3); stepping next with activeId=1 skips 1 and lands on 2!
        CHECK(wf.stepTrailmark(true, 1) == std::optional<uint64_t>(2), "stepTrailmark skips activeId when >1 marks");

        CHECK(wf.newTrail() == 1 && wf.activeTrail == 1 && wf.trailCursor == 0, "newTrail creates trail #2");
        wf.toggleTrailmark(9);
        CHECK(wf.stepTrail(-1) == 0 && wf.isInActiveTrail(1) && !wf.isInActiveTrail(9), "stepTrail(-1) switches to trail #1");
        CHECK(wf.stepTrail(1) == 1 && wf.isInActiveTrail(9), "stepTrail(+1) switches back to trail #2");

        CHECK(wf.trailToSelection() == 1 && wf.isSelected(9), "trailToSelection adds 9");
        CHECK(wf.addSelection({5, 9, 2}) == 2, "addSelection counts newly added items");
        CHECK(wf.deleteTrail() == 0 && wf.trails.size() == 1, "deleteTrail deletes trail #2 and clamps activeTrail");
        CHECK(wf.selectionToTrail() == 2, "selectionToTrail adds 5 and 9 (skipping existing 2)");
        CHECK(wf.trails[0] == std::vector<uint64_t>({1, 2, 3, 5, 9}), "selectionToTrail appends deterministically");

        CHECK(wf.deleteTrail() == 0 && wf.trails.size() == 1 && wf.trails[0].empty(), "deleting last trail clears it while keeping 1 trail");
        wf.clearSelection();
        CHECK(wf.selection.empty(), "clearSelection empties selection");
    }
} // namespace

int main(int argc, char** argv) {
    std::string filter;
    for (int i = 1; i + 1 < argc; ++i) {
        if (std::string(argv[i]) == "--filter")
            filter = argv[i + 1];
    }

    const std::vector<std::pair<std::string, std::function<void()>>> suites = {
        {"common_args_tokens_and_dir", testCommonArgsTokenizationAndDir},
        {"strict_numeric_parsing", testStrictNumericParsing},
        {"autotile_workspace_allowed", testAutotileWorkspaceAllowed},
        {"workflow_trail_cursor_oob", testWorkflowTrailCursorOobRegressions},
        {"workflow_trails_and_selection", testWorkflowTrailsAndSelectionOps},
    };

    size_t executed = 0;
    for (const auto& [name, fn] : suites) {
        if (!filter.empty() && name.find(filter) == std::string::npos)
            continue;
        ++executed;
        fn();
    }

    if (g_failures > 0) {
        std::cerr << g_failures << " test assertion(s) failed.\n";
        return 1;
    }
    std::cout << "WORKFLOW_AND_ARGS_TESTS_PASS (" << executed << " suites)\n";
    return 0;
}
