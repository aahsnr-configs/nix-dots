#include "Parser.hpp"
#include "TestAssert.hpp"
#include "XkbResolver.hpp"

#include <iostream>
#include <string>
#include <vector>

using namespace HyprSwhkd;

namespace {

    void testLeftmostFastestExpansion() {
        // Exact baskerville/sxhkd README example:
        // {_,shift + ,super + }XF86MonBrightness{Down,Up}
        //   bright {-1,-10,min,+1,+10,max}
        const auto hk = expandSequenceString("{_,shift + ,super + }XF86MonBrightness{Down,Up}");
        const auto cm = expandSequenceString("bright {-1,-10,min,+1,+10,max}");

        CHECK(hk.size() == 6);
        CHECK(hk[0] == "XF86MonBrightnessDown");
        CHECK(hk[1] == "shift + XF86MonBrightnessDown");
        CHECK(hk[2] == "super + XF86MonBrightnessDown");
        CHECK(hk[3] == "XF86MonBrightnessUp");
        CHECK(hk[4] == "shift + XF86MonBrightnessUp");
        CHECK(hk[5] == "super + XF86MonBrightnessUp");

        CHECK(cm.size() == 6);
        CHECK(cm[0] == "bright -1");
        CHECK(cm[1] == "bright -10");
        CHECK(cm[2] == "bright min");
        CHECK(cm[3] == "bright +1");
        CHECK(cm[4] == "bright +10");
        CHECK(cm[5] == "bright max");
    }

    void testRangesEmptyAndEscapes() {
        const auto digits = expandSequenceString("super + {0-9}");
        CHECK(digits.size() == 10);
        CHECK(digits[0] == "super + 0");
        CHECK(digits[9] == "super + 9");

        // Reverse-order 3-char token like "e-1" must NOT expand as a range ('e' > '1').
        const auto ws = expandSequenceString("ws {e-1,e+1}");
        CHECK(ws.size() == 2);
        CHECK(ws[0] == "ws e-1");
        CHECK(ws[1] == "ws e+1");

        // Escaped braces and commas inside sequences.
        const auto escaped = expandSequenceString(R"(cmd \{literal\} {\,,.,\\})");
        CHECK(escaped.size() == 3);
        CHECK(escaped[0] == "cmd {literal} ,");
        CHECK(escaped[1] == "cmd {literal} .");
        CHECK(escaped[2] == R"(cmd {literal} \)");

        // Underscore empty sequence element.
        const auto mods = expandSequenceString("super + {_,shift + }{h,j}");
        CHECK(mods.size() == 4);
        CHECK(mods[0] == "super + h");
        CHECK(mods[1] == "super + shift + h");
        CHECK(mods[2] == "super + j");
        CHECK(mods[3] == "super + shift + j");
    }

    void testReadmeConfigParsingAndContinuations() {
        const auto xkb = CXkbKeymapLookup::createFromRuleNames("us", "", "");
        const std::string cfg = R"(# Comment line
XF86Audio{Prev,Next}
    mpc -q {prev,next}

@XF86LaunchA
    scrot -s -e 'image_viewer $f'

super + {_,shift + }{h,j,k,l}
    bspc node -{f,s} {west,south,north,east}

super + o ; {e,w,m}
    {gvim,firefox,thunderbird}

super + r : {h,j,k,l}
    resize {l,d,u,r}

super + alt + p
    bspc config focus_follows_pointer {true,false}

super + ctrl + alt + {Left,Down,Up,Right}
  n=10; \
  { d1=left;   d2=right;  dx=-$n; dy=0;   \
  , d1=bottom; d2=top;    dx=0;   dy=$n;  \
  , d1=top;    d2=bottom; dx=0;   dy=-$n; \
  , d1=right;  d2=left;   dx=$n;  dy=0;   \
  } \
  bspc node --resize $d1 $dx $dy || bspc node --resize $d2 $dx $dy

~super + button1
    ;echo sync-click
)";

        ParseResult res;
        parseConfigString(cfg, "test.hyprswhkdrc", xkb, res);

        // Verify zero errors.
        for (const auto& d : res.diagnostics) {
            CHECK(d.severity != Diagnostic::Severity::Error);
        }

        // 2 + 1 + 8 + 3 + 4 + 2 (cycle) + 4 (multiline) + 1 (button) = 25 hotkeys.
        CHECK(res.hotkeys.size() == 25);

        // Check @XF86LaunchA release event.
        CHECK(res.hotkeys[2].chain.chords.size() == 1);
        CHECK(res.hotkeys[2].chain.chords[0].eventType == EventType::KeyRelease);

        // Check chord chain super + o ; e.
        CHECK(res.hotkeys[11].chain.chords.size() == 2);
        CHECK(!res.hotkeys[11].chain.chords[0].lockChain);
        CHECK(res.hotkeys[11].command == "gvim");

        // Check locked chain super + r : h.
        CHECK(res.hotkeys[14].chain.chords.size() == 2);
        CHECK(res.hotkeys[14].chain.chords[0].lockChain);
        CHECK(res.hotkeys[14].command == "resize l");

        // Check cycle hotkeys for super + alt + p.
        CHECK(res.hotkeys[18].cycle.has_value());
        CHECK(res.hotkeys[19].cycle.has_value());
        CHECK(res.hotkeys[18].cycle->period == 2 && res.hotkeys[18].cycle->delay == 0);
        CHECK(res.hotkeys[19].cycle->period == 2 && res.hotkeys[19].cycle->delay == 1);
        CHECK(res.hotkeys[18].command == "bspc config focus_follows_pointer true");
        CHECK(res.hotkeys[19].command == "bspc config focus_follows_pointer false");

        // Check multiline continuation preserved spacing before `\`.
        CHECK(res.hotkeys[20].command.find("n=10;  d1=left;") != std::string::npos);
        CHECK(res.hotkeys[20].command.find("bspc node --resize") != std::string::npos);

        // Check ~ replay + button1 + `;` sync command.
        const auto& btnHk = res.hotkeys[24];
        CHECK(btnHk.chain.chords[0].rawButton == 1);
        CHECK(btnHk.chain.chords[0].eventType == EventType::ButtonPress);
        CHECK(btnHk.chain.chords[0].replayEvent == true);
        CHECK(btnHk.sync == true);
        CHECK(btnHk.command == "echo sync-click");
    }

    void testInterferenceAndInvalidSyntaxDiagnostics() {
        const auto xkb = CXkbKeymapLookup::createFromRuleNames("us", "", "");
        const std::string cfg = R"(
super + a
    echo one

super + a ; b
    echo two

super + NotARealKeysymName
    echo bad

super + shift
    echo missing-key
)";

        ParseResult res;
        parseConfigString(cfg, "diag.hyprswhkdrc", xkb, res);

        size_t warnings = 0;
        size_t errors   = 0;
        for (const auto& d : res.diagnostics) {
            if (d.severity == Diagnostic::Severity::Warning)
                ++warnings;
            else
                ++errors;
        }
        CHECK(warnings == 1); // super + a interferes with super + a ; b
        CHECK(errors == 2);   // NotARealKeysymName + modifier-only chord
        CHECK(res.hotkeys.size() == 2);
    }

    void testAllModifiersAndReplayReleaseOrders() {
        const auto xkb = CXkbKeymapLookup::createFromRuleNames("us", "", "");
        const std::string cfg = R"(
shift + ctrl + control + alt + super + hyper + meta + mode_switch + lock + mod1 + mod2 + mod3 + mod4 + mod5 + a
    echo allmods

any + ~@b
    echo any-replay-release

@~c
    echo alt-prefix-order
)";
        ParseResult res;
        parseConfigString(cfg, "mods.hyprswhkdrc", xkb, res);
        for (const auto& d : res.diagnostics) {
            CHECK(d.severity != Diagnostic::Severity::Error);
        }
        CHECK(res.hotkeys.size() == 3);
        CHECK((res.hotkeys[1].chain.chords[0].resolvedModfield & kModAny) != 0);
        CHECK(res.hotkeys[1].chain.chords[0].replayEvent == true);
        CHECK(res.hotkeys[1].chain.chords[0].eventType == EventType::KeyRelease);
        CHECK(res.hotkeys[2].chain.chords[0].replayEvent == true);
        CHECK(res.hotkeys[2].chain.chords[0].eventType == EventType::KeyRelease);
    }

    void testAuditEdgeCasesUtf8BomDoSAndDiagnostics() {
        const auto xkb = CXkbKeymapLookup::createFromRuleNames("us", "", "");

        // C3: UTF-8 BOM + UTF-8 trailing bytes in commands must never be truncated.
        {
            const std::string utf8Cfg = "\xEF\xBB\xBFsuper + a\n    notify-send Café 🔊\n\nsuper + b\n    ;notify-send 日本語\n";
            ParseResult       pr;
            parseConfigString(utf8Cfg, "utf8.rc", xkb, pr);
            CHECK(pr.diagnostics.empty());
            CHECK(pr.hotkeys.size() == 2);
            CHECK(pr.hotkeys[0].command == "notify-send Café 🔊");
            CHECK(pr.hotkeys[1].sync && pr.hotkeys[1].command == "notify-send 日本語");
        }

        // H6: Non-trailing duplicate hotkey cycles ONLY the matching run, not following distinct keys.
        {
            ParseResult pr;
            parseConfigString("super + {a,a,b}\n    echo {1,2,3}\n", "cycle-run.rc", xkb, pr);
            CHECK(pr.hotkeys.size() == 3);
            CHECK(pr.hotkeys[0].cycle.has_value() && pr.hotkeys[0].cycle->period == 2 && pr.hotkeys[0].cycle->delay == 0);
            CHECK(pr.hotkeys[1].cycle.has_value() && pr.hotkeys[1].cycle->period == 2 && pr.hotkeys[1].cycle->delay == 1);
            CHECK(!pr.hotkeys[2].cycle.has_value());
        }

        // H7: Indented backslash-continuation on hotkey line stays part of hotkey, never executed as command.
        {
            ParseResult pr;
            parseConfigString("super + a ; \\\n    b\n    echo real-cmd\n", "cont.rc", xkb, pr);
            CHECK(pr.diagnostics.empty());
            CHECK(pr.hotkeys.size() == 1);
            CHECK(pr.hotkeys[0].chain.chords.size() == 2);
            CHECK(pr.hotkeys[0].command == "echo real-cmd");
        }

        // H8: Per-token ~ and @ prefixes (e.g. ~super + ~button1, @super + @a).
        {
            ParseResult pr;
            parseConfigString("~super + ~button1\n    echo btn\n\n@super + @a\n    echo rel\n", "prefix.rc", xkb, pr);
            CHECK(pr.diagnostics.empty());
            CHECK(pr.hotkeys.size() == 2);
            CHECK(pr.hotkeys[0].chain.chords[0].replayEvent && pr.hotkeys[0].chain.chords[0].rawButton == 1);
            CHECK(pr.hotkeys[1].chain.chords[0].eventType == EventType::KeyRelease);
        }

        // H5 / M3 / M4 / M6 / M7 / M9 / M1 diagnostics.
        {
            ParseResult pr;
            parseConfigString("super + a\n    echo {}\n", "empty-brace.rc", xkb, pr);
            CHECK(pr.hotkeys.empty() && !pr.diagnostics.empty() && pr.diagnostics[0].severity == Diagnostic::Severity::Error);
        }
        {
            ParseResult pr;
            parseConfigString("super + a\n    ;   \n", "empty-sync.rc", xkb, pr);
            CHECK(pr.hotkeys.empty() && !pr.diagnostics.empty() && pr.diagnostics[0].severity == Diagnostic::Severity::Error);
        }
        {
            ParseResult pr;
            parseConfigString(": super + a\n    echo leading-colon\n", "lead-colon.rc", xkb, pr);
            CHECK(pr.hotkeys.size() == 1 && !pr.hotkeys[0].chain.chords[0].lockChain);
        }
        {
            ParseResult pr;
            parseConfigString("super + {a,b,c}\n    echo {1,2}\n", "mismatch.rc", xkb, pr);
            bool sawWarn = false;
            for (const auto& d : pr.diagnostics)
                if (d.severity == Diagnostic::Severity::Warning)
                    sawWarn = true;
            CHECK(pr.hotkeys.size() == 2 && sawWarn);
        }
        {
            ParseResult pr;
            std::string nulCfg("super + a\n    echo hi");
            nulCfg.push_back('\0');
            nulCfg.append("tail\n");
            parseConfigString(nulCfg, "nul.rc", xkb, pr);
            CHECK(pr.hotkeys.empty() && !pr.diagnostics.empty() && pr.diagnostics[0].severity == Diagnostic::Severity::Error);
        }
        // C2: Exponential brace expansion capped cleanly without OOM.
        {
            ParseResult pr;
            parseConfigString("super + {a,b}{a,b}{a,b}{a,b}{a,b}{a,b}{a,b}{a,b}{a,b}{a,b}{a,b}{a,b}{a,b}\n    echo x\n", "dos.rc", xkb, pr);
            bool sawLimitErr = false;
            for (const auto& d : pr.diagnostics) {
                if (d.severity == Diagnostic::Severity::Error && d.message.find("limit") != std::string::npos)
                    sawLimitErr = true;
            }
            CHECK(sawLimitErr);
        }
    }

} // namespace

int main() {
    testLeftmostFastestExpansion();
    testRangesEmptyAndEscapes();
    testReadmeConfigParsingAndContinuations();
    testInterferenceAndInvalidSyntaxDiagnostics();
    testAllModifiersAndReplayReleaseOrders();
    testAuditEdgeCasesUtf8BomDoSAndDiagnostics();
    std::cout << "ParserAndExpanderTests: ALL PASS\n";
    return 0;
}
