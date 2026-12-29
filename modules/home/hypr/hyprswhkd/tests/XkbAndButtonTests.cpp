#include "Engine.hpp"
#include "KeysymTable.hpp"
#include "Parser.hpp"
#include "TestAssert.hpp"
#include "XkbResolver.hpp"

#include <iostream>

using namespace HyprSwhkd;

namespace {

    void testImplicitShiftColumnExpansion() {
        const auto xkb = CXkbKeymapLookup::createFromRuleNames("us", "", "ctrl:nocaps");

        ParseResult pr;
        parseConfigString(R"(
super + exclam
    echo bang

super + A
    echo cap-a

@Super_L
    echo super-tap
)",
                          "xkb.hyprswhkdrc", xkb, pr);
        for (const auto& d : pr.diagnostics)
            CHECK(d.severity != Diagnostic::Severity::Error);
        CHECK(pr.hotkeys.size() == 3);

        // `super + exclam` on US keymap lives at col 1 of key `1`, so natural_keysym is `1` and implicit Shift is added!
        const auto& bangVariants = pr.hotkeys[0].chain.chords[0].variants;
        CHECK(!bangVariants.empty());
        CHECK(bangVariants[0].keysym == XKB_KEY_1);
        CHECK(bangVariants[0].modfield == (kMod4 | kModShift));

        // `super + A` lives at col 1 of key `a`, so natural_keysym is `a` + implicit Shift.
        const auto& capAVariants = pr.hotkeys[1].chain.chords[0].variants;
        CHECK(!capAVariants.empty());
        CHECK(capAVariants[0].keysym == XKB_KEY_a);
        CHECK(capAVariants[0].modfield == (kMod4 | kModShift));

        // `@Super_L`: verify modfieldFromKeycode strips Super mask on release (evdev KEY_LEFTMETA=125 -> xkb 133).
        const uint16_t superKeyBits = xkb.modfieldFromKeycode(125 + 8);
        CHECK((superKeyBits & kMod4) != 0);

        // Verify ctrl:nocaps maps CapsLock key (evdev KEY_CAPSLOCK=58 -> xkb 66) to Control!
        const uint16_t capsKeyBits = xkb.modfieldFromKeycode(58 + 8);
        CHECK((capsKeyBits & kModControl) != 0);

        CHyprswhkdEngine eng;
        eng.loadHotkeys(std::move(pr.hotkeys), xkb);

        // Match super + exclam when incoming event has level-0 keysym `1` and mods Super|Shift.
        auto r = eng.processInput(InputEvent{.eventType = EventType::KeyPress, .keysym = XKB_KEY_1, .modfield = kMod4 | kModShift}, false);
        CHECK(r.command.has_value() && r.command->command == "echo bang");

        // Match @Super_L when release modfield has Super stripped.
        const uint16_t releaseMod = static_cast<uint16_t>(kMod4 & ~superKeyBits);
        r                         = eng.processInput(InputEvent{.eventType = EventType::KeyRelease, .keysym = XKB_KEY_Super_L, .modfield = releaseMod}, false);
        CHECK(r.command.has_value() && r.command->command == "echo super-tap");
    }

    void testMappingCountLayoutReload() {
        const auto   usXkb = CXkbKeymapLookup::createFromRuleNames("us", "", "");
        const auto   deXkb = CXkbKeymapLookup::createFromRuleNames("de", "", "");
        EngineConfig ecfg;
        ecfg.mappingCount = 1;

        ParseResult pr;
        parseConfigString("super + y\n    echo y\n", "layout.hyprswhkdrc", usXkb, pr);
        CHECK(pr.hotkeys.size() == 1);

        CHyprswhkdEngine eng;
        eng.configure(ecfg, usXkb);
        eng.loadHotkeys(std::move(pr.hotkeys), usXkb);

        // First layout notify (mappingCount 1 -> 0) updates keymap.
        eng.rebuildForKeymap(deXkb, true);
        CHECK(eng.config().mappingCount == 0);

        // Second layout notify is ignored when mappingCount == 0.
        eng.rebuildForKeymap(usXkb, true);
        CHECK(eng.config().mappingCount == 0);
    }

    void testButtonAndKeysymTables() {
        uint8_t btn = 0;
        CHECK(parseButtonName("button1", btn) && btn == 1);
        CHECK(parseButtonName("button24", btn) && btn == 24);
        CHECK(!parseButtonName("button0", btn));
        CHECK(!parseButtonName("button25", btn));
        CHECK(!parseButtonName("button1x", btn));

        CHECK(evdevButtonToX11(272) == 1); // BTN_LEFT
        CHECK(evdevButtonToX11(274) == 2); // BTN_MIDDLE
        CHECK(evdevButtonToX11(273) == 3); // BTN_RIGHT
        CHECK(evdevButtonToX11(275) == 8); // BTN_SIDE
        CHECK(evdevButtonToX11(276) == 9); // BTN_EXTRA
        CHECK(evdevButtonToX11(279) == 12);
        CHECK(evdevButtonToX11(291) == 24);
        CHECK(!evdevButtonToX11(292).has_value());

        CHECK(x11ButtonToEvdev(1) == 272u);
        CHECK(x11ButtonToEvdev(2) == 274u);
        CHECK(x11ButtonToEvdev(3) == 273u);
        CHECK(!x11ButtonToEvdev(4).has_value()); // wheel up
        CHECK(!x11ButtonToEvdev(5).has_value()); // wheel down
        CHECK(!x11ButtonToEvdev(6).has_value()); // wheel left
        CHECK(!x11ButtonToEvdev(7).has_value()); // wheel right
        CHECK(x11ButtonToEvdev(8) == 275u);

        CHECK(axisDirectionToX11Button(false, false) == 4);
        CHECK(axisDirectionToX11Button(false, true) == 5);
        CHECK(axisDirectionToX11Button(true, false) == 6);
        CHECK(axisDirectionToX11Button(true, true) == 7);

        xkb_keysym_t sym = XKB_KEY_NoSymbol;
        CHECK(parseKeysymName("Prior", sym) && sym == XKB_KEY_Prior);
        CHECK(parseKeysymName("Page_Up", sym) && sym == XKB_KEY_Page_Up);
        CHECK(parseKeysymName("XF86AudioRaiseVolume", sym) && sym == XKB_KEY_XF86AudioRaiseVolume);
        CHECK(parseKeysymName("VoidSymbol", sym) && sym == 0xffffffu);
        CHECK(parseKeysymName("bracketleft", sym) && sym == XKB_KEY_bracketleft);
        CHECK(!parseKeysymName("return", sym)); // hyprswhkd keysyms are case-sensitive (`Return`, not `return`).
    }

} // namespace

int main() {
    testImplicitShiftColumnExpansion();
    testMappingCountLayoutReload();
    testButtonAndKeysymTables();
    std::cout << "XkbAndButtonTests: ALL PASS\n";
    return 0;
}
