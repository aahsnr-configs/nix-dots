#include "Engine.hpp"
#include "Parser.hpp"
#include "TestAssert.hpp"
#include "XkbResolver.hpp"

#include <iostream>
#include <string>

using namespace HyprSwhkd;

namespace {

    CHyprswhkdEngine buildEngine(const std::string& cfg, const IXkbLookup& xkb, EngineConfig ecfg = {}) {
        ParseResult pr;
        parseConfigString(cfg, "unit.hyprswhkdrc", xkb, pr);
        for (const auto& d : pr.diagnostics)
            CHECK(d.severity != Diagnostic::Severity::Error);
        CHyprswhkdEngine eng;
        eng.configure(ecfg, xkb);
        eng.loadHotkeys(std::move(pr.hotkeys), xkb);
        return eng;
    }

    void testBasicPressReleaseReplayAndLockStripping() {
        const auto   xkb = CXkbKeymapLookup::createFromRuleNames("us", "", "");
        CHyprswhkdEngine eng = buildEngine(R"(
super + Return
    kitty

~super + x
    replay-cmd

super + @f
    release-cmd

any + Print
    shot
)",
                                       xkb);

        // Press super + Return with NumLock + CapsLock active -> lock bits stripped, matches!
        auto r = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_Return, .modfield = kMod4 | kModLock | kMod2}, false);
        CHECK(r.grabbedByEngine && r.swallowEvent && !r.replayEvent && r.allowRepeat);
        CHECK(r.command.has_value() && r.command->command == "kitty");
        CHECK(r.statusEvents.size() == 2);
        CHECK(r.statusEvents[0].formatLine() == "Hsuper + Return\n");
        CHECK(r.statusEvents[1].formatLine() == "Ckitty\n");

        // Replay (~) sets replayEvent = true and swallowEvent = false.
        r = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_x, .modfield = kMod4}, false);
        CHECK(r.grabbedByEngine && !r.swallowEvent && r.replayEvent);
        CHECK(r.command.has_value() && r.command->command == "replay-cmd");

        // Release binding (@f): Press swallows without firing; Release fires with allowRepeat = false.
        r = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_f, .modfield = kMod4}, false);
        CHECK(r.grabbedByEngine && r.swallowEvent && !r.command.has_value());

        r = eng.processInput(InputEvent{.eventType = EventType::KeyRelease, .keysym = XKB_KEY_f, .modfield = kMod4}, false);
        CHECK(r.grabbedByEngine && r.swallowEvent && !r.allowRepeat);
        CHECK(r.command.has_value() && r.command->command == "release-cmd");

        // `any` matches 0 modifiers AND arbitrary combinations of modifiers (exact hyprswhkd parity).
        r = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_Print, .modfield = kModNone}, false);
        CHECK(r.command.has_value() && r.command->command == "shot");
        r = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_Print, .modfield = kModControl | kModShift | kMod1}, false);
        CHECK(r.command.has_value() && r.command->command == "shot");
    }

    void testChainsLockedChainsAbortTimeoutAndFallback() {
        const auto   xkb = CXkbKeymapLookup::createFromRuleNames("us", "", "");
        CHyprswhkdEngine eng = buildEngine(R"(
super + Return
    kitty

super + o ; {e,w}
    {emacs,firefox}

super + r : {h,l}
    resize {left,right}
)",
                                       xkb);

        // Enter chain super + o
        auto r = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_o, .modfield = kMod4}, false);
        CHECK(r.grabbedByEngine && r.swallowEvent && !r.command.has_value());
        CHECK(eng.isChained() && !eng.isLocked());
        CHECK(r.armTimeout && !r.allowRepeat);
        CHECK(r.statusEvents.size() == 2);
        CHECK(r.statusEvents[0].formatLine() == "Hsuper + o\n");
        CHECK(r.statusEvents[1].formatLine() == "BBegin chain\n");

        // Releasing 'o' must NOT disturb active chain.
        r = eng.processInput(InputEvent{.eventType = EventType::KeyRelease, .keysym = XKB_KEY_o, .modfield = kMod4}, false);
        CHECK(!r.grabbedByEngine && eng.isChained());

        // Complete chain with 'e'.
        r = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_e, .modfield = kModNone}, false);
        CHECK(r.command.has_value() && r.command->command == "emacs");
        CHECK(!eng.isChained() && r.disarmTimeout);
        CHECK(r.statusEvents.size() == 3);
        CHECK(r.statusEvents[0].formatLine() == "Hsuper + o;e\n");
        CHECK(r.statusEvents[1].formatLine() == "EEnd chain\n");
        CHECK(r.statusEvents[2].formatLine() == "Cemacs\n");

        // Enter chain again, then press top-level super + Return -> aborts chain AND runs kitty!
        r = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_o, .modfield = kMod4}, false);
        CHECK(eng.isChained());
        r = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_Return, .modfield = kMod4}, false);
        CHECK(!eng.isChained());
        CHECK(r.command.has_value() && r.command->command == "kitty");

        // Enter chain, then press Escape (abort_chord) -> swallows Escape and aborts chain.
        r = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_o, .modfield = kMod4}, false);
        CHECK(eng.isChained());
        r = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_Escape, .modfield = kModNone}, false);
        CHECK(r.grabbedByEngine && r.swallowEvent && !r.command.has_value() && !eng.isChained());

        // Enter locked chain super + r : {h,l}
        r = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_r, .modfield = kMod4}, false);
        CHECK(eng.isChained() && eng.isLocked() && r.disarmTimeout && !r.armTimeout);

        // Press h, then l, then h -> stays locked!
        r = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_h, .modfield = kModNone}, false);
        CHECK(r.command.has_value() && r.command->command == "resize left" && eng.isChained() && eng.isLocked());
        r = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_l, .modfield = kModNone}, false);
        CHECK(r.command.has_value() && r.command->command == "resize right" && eng.isChained() && eng.isLocked());

        // SIGALRM breaks even a locked chain and emits TTimeout reached + EEnd chain.
        auto alarmEvents = eng.handleTimeoutOrSigAlrm();
        CHECK(!eng.isChained() && !eng.isLocked());
        CHECK(alarmEvents.size() == 2);
        CHECK(alarmEvents[0].formatLine() == "TTimeout reached\n");
        CHECK(alarmEvents[1].formatLine() == "EEnd chain\n");
    }

    void testSequenceCycling() {
        const auto   xkb = CXkbKeymapLookup::createFromRuleNames("us", "", "");
        CHyprswhkdEngine eng = buildEngine(R"(
super + alt + p
    toggle {one,two,three}
)",
                                       xkb);

        const InputEvent press{.eventType = EventType::KeyPress, .keysym = XKB_KEY_p, .modfield = kMod4 | kMod1};
        auto             r1 = eng.processInput(press, false);
        auto             r2 = eng.processInput(press, false);
        auto             r3 = eng.processInput(press, false);
        auto             r4 = eng.processInput(press, false);

        CHECK(r1.command && r1.command->command == "toggle one");
        CHECK(r2.command && r2.command->command == "toggle two");
        CHECK(r3.command && r3.command->command == "toggle three");
        CHECK(r4.command && r4.command->command == "toggle one");
        // Verify only 1 H event + 1 C event per cycle press (no duplicate H spam).
        CHECK(r1.statusEvents.size() == 2);
    }

    void testGrabToggleAndSessionLockGating() {
        const auto   xkb = CXkbKeymapLookup::createFromRuleNames("us", "", "");
        EngineConfig ecfg;
        ecfg.lockedKeysyms = {XKB_KEY_XF86AudioRaiseVolume, XKB_KEY_XF86MonBrightnessUp};

        CHyprswhkdEngine eng = buildEngine(R"(
super + Return
    kitty

XF86AudioRaiseVolume
    vol-up

super + o ; e
    emacs
)",
                                       xkb, ecfg);

        // Toggle grab off (SIGUSR2) -> nothing matches.
        CHECK(eng.toggleGrab() == false);
        auto r = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_Return, .modfield = kMod4}, false);
        CHECK(!r.grabbedByEngine && !r.command.has_value());
        CHECK(eng.toggleGrab() == true);

        // Start a chain, then lock session -> chain aborts and normal binds are blocked.
        r = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_o, .modfield = kMod4}, false);
        CHECK(eng.isChained());
        r = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_Return, .modfield = kMod4}, true);
        CHECK(!eng.isChained());
        CHECK(!r.grabbedByEngine && !r.command.has_value());

        // Allowlisted media key STILL works while locked.
        r = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_XF86AudioRaiseVolume, .modfield = kModNone}, true);
        CHECK(r.grabbedByEngine && r.swallowEvent && r.allowRepeat);
        CHECK(r.command.has_value() && r.command->command == "vol-up");
    }

    void testAuditFixesChainCorruptionLockEscReplayAndProgressCap() {
        const auto xkb = CXkbKeymapLookup::createFromRuleNames("us", "", "");

        // C1: Prefix chain `~super + a ; b` followed by leaf `super + a` must NOT corrupt chain state
        // or leak `~` replay onto `super + a` or hijack plain `b`.
        {
            CHyprswhkdEngine eng = buildEngine(R"(
~super + a ; b
    echo chain-ab

super + a
    echo leaf-a

b
    echo plain-b
)",
                                               xkb);

            auto r = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_a, .modfield = kMod4}, false);
            CHECK(r.command.has_value() && r.command->command == "echo leaf-a");
            CHECK(!r.replayEvent && r.swallowEvent); // Replay must NOT leak from skipped prefix chord!
            CHECK(!eng.isChained());

            // Pressing plain `b` MUST fire `echo plain-b`, never hijacked by `echo chain-ab`!
            r = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_b, .modfield = kModNone}, false);
            CHECK(r.command.has_value() && r.command->command == "echo plain-b");
        }

        // H1 + Lockscreen privilege escalation: modified `super + XF86AudioMute` blocked while locked;
        // unmodified cycling + `@` release-only allowlisted keys work cleanly.
        {
            EngineConfig ecfg;
            ecfg.lockedKeysyms = {XKB_KEY_XF86AudioMute, XKB_KEY_XF86AudioPlay};
            CHyprswhkdEngine eng = buildEngine(R"(
super + XF86AudioMute
    echo priv-esc

XF86AudioMute
    mute {on,off}

@XF86AudioPlay
    echo play-release
)",
                                               xkb, ecfg);

            auto r = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_XF86AudioMute, .modfield = kMod4}, true);
            CHECK(!r.grabbedByEngine && !r.command.has_value());

            auto m1 = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_XF86AudioMute, .modfield = kModNone}, true);
            auto m2 = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_XF86AudioMute, .modfield = kModNone}, true);
            CHECK(m1.command && m1.command->command == "mute on");
            CHECK(m2.command && m2.command->command == "mute off");

            auto pPress = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_XF86AudioPlay, .modfield = kModNone}, true);
            CHECK(pPress.grabbedByEngine && pPress.swallowEvent && !pPress.command.has_value());
            auto pRel = eng.processInput(InputEvent{.eventType = EventType::KeyRelease, .keysym = XKB_KEY_XF86AudioPlay, .modfield = kModNone}, true);
            CHECK(pRel.command && pRel.command->command == "echo play-release");
        }

        // H2: `~@f` inside active chain replays Press consistently instead of swallowing Press.
        {
            CHyprswhkdEngine eng = buildEngine("super + o ; ~@f\n    echo rel-replay\n", xkb);
            (void)eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_o, .modfield = kMod4}, false);
            CHECK(eng.isChained());
            auto rPress = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_f, .modfield = kModNone}, false);
            CHECK(rPress.grabbedByEngine && rPress.replayEvent && !rPress.swallowEvent && !rPress.command.has_value());
            auto rRel = eng.processInput(InputEvent{.eventType = EventType::KeyRelease, .keysym = XKB_KEY_f, .modfield = kModNone}, false);
            CHECK(rRel.command && rRel.command->command == "echo rel-replay" && rRel.replayEvent);
        }

        // H3 + H4: `m_progress` stays <= 768 bytes in long locked chains, and `loadHotkeys` emits `EEnd chain`.
        {
            CHyprswhkdEngine eng = buildEngine("super + r : h\n    echo step\n", xkb);
            (void)eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_r, .modfield = kMod4}, false);
            for (int i = 0; i < 600; ++i)
                (void)eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_h, .modfield = kModNone}, false);
            CHECK(eng.progress().size() <= 768);

            std::vector<StatusEvent> reloadEvs;
            eng.loadHotkeys({}, xkb, &reloadEvs);
            CHECK(reloadEvs.size() == 1 && reloadEvs[0].formatLine() == "EEnd chain\n");
        }

        // M2 + M8 + wouldSwallowWheel
        {
            EngineConfig ecfg;
            ecfg.abortKeysym = XKB_KEY_NoSymbol; // Must fall back to Escape!
            CHyprswhkdEngine eng = buildEngine(R"(
any + ctrl + a
    echo any-ctrl-a

super + button4
    echo wheel-up
)",
                                               xkb, ecfg);

            auto bareA = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_a, .modfield = kModNone}, false);
            CHECK(!bareA.command.has_value());
            auto ctrlShiftA = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_a, .modfield = kModControl | kModShift}, false);
            CHECK(ctrlShiftA.command && ctrlShiftA.command->command == "echo any-ctrl-a");

            CHECK(eng.wouldSwallowWheel(4, kMod4 | kMod2, false)); // NumLock ignored!
            CHECK(!eng.wouldSwallowWheel(4, kMod4, true));         // Session locked -> never swallow!
            eng.setGrabbed(false);
            CHECK(!eng.wouldSwallowWheel(4, kMod4, false));        // Ungrabbed -> never swallow!
        }
    }

} // namespace

int main() {
    testBasicPressReleaseReplayAndLockStripping();
    testChainsLockedChainsAbortTimeoutAndFallback();
    testSequenceCycling();
    testGrabToggleAndSessionLockGating();
    testAuditFixesChainCorruptionLockEscReplayAndProgressCap();
    std::cout << "EngineStateMachineTests: ALL PASS\n";
    return 0;
}
