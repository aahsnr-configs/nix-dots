#pragma once

#include <xkbcommon/xkbcommon.h>

#include <cstdint>
#include <optional>
#include <string>
#include <vector>

namespace HyprSwhkd {

    constexpr uint16_t kModNone      = 0;
    constexpr uint16_t kModShift     = 1u << 0;
    constexpr uint16_t kModLock      = 1u << 1;
    constexpr uint16_t kModControl   = 1u << 2;
    constexpr uint16_t kMod1         = 1u << 3;
    constexpr uint16_t kMod2         = 1u << 4;
    constexpr uint16_t kMod3         = 1u << 5;
    constexpr uint16_t kMod4         = 1u << 6;
    constexpr uint16_t kMod5         = 1u << 7;
    constexpr uint16_t kModStateMask = 0x00FFu;
    constexpr uint16_t kModAny       = 0x8000u;

    constexpr xkb_keysym_t kEscapeKeysym = XKB_KEY_Escape;
    constexpr int          kDefaultTimeoutSec = 3;

    enum class EventType : uint8_t {
        KeyPress = 0,
        KeyRelease,
        ButtonPress,
        ButtonRelease,
    };

    inline bool isButtonEvent(EventType t) {
        return t == EventType::ButtonPress || t == EventType::ButtonRelease;
    }

    inline bool isReleaseEvent(EventType t) {
        return t == EventType::KeyRelease || t == EventType::ButtonRelease;
    }

    inline EventType keyEventToButtonEvent(EventType t) {
        if (t == EventType::KeyPress)
            return EventType::ButtonPress;
        if (t == EventType::KeyRelease)
            return EventType::ButtonRelease;
        return t;
    }

    struct ModifierSpec {
        uint16_t staticMask = kModNone;
        bool     alt        = false;
        bool     super      = false;
        bool     hyper      = false;
        bool     meta       = false;
        bool     modeSwitch = false;

        void clear() {
            staticMask = kModNone;
            alt        = false;
            super      = false;
            hyper      = false;
            meta       = false;
            modeSwitch = false;
        }
    };

    struct ChordVariant {
        xkb_keysym_t keysym      = XKB_KEY_NoSymbol;
        uint8_t      button      = 0;
        uint16_t     modfield    = kModNone;
        EventType    eventType   = EventType::KeyPress;
        bool         replayEvent = false;
        bool         lockChain   = false;
    };

    struct Chord {
        std::string               repr;
        xkb_keysym_t              rawKeysym = XKB_KEY_NoSymbol;
        uint8_t                   rawButton = 0;
        ModifierSpec              modSpec;
        uint16_t                  resolvedModfield = kModNone;
        EventType                 eventType        = EventType::KeyPress;
        bool                      replayEvent      = false;
        bool                      lockChain        = false;
        std::vector<ChordVariant> variants;
    };

    struct Chain {
        std::vector<Chord> chords;
        size_t             stateIdx = 0;

        bool empty() const {
            return chords.empty();
        }

        bool atHead() const {
            return stateIdx == 0;
        }

        bool atTail() const {
            return !chords.empty() && stateIdx + 1 == chords.size();
        }

        const Chord& current() const {
            return chords[stateIdx];
        }

        Chord& current() {
            return chords[stateIdx];
        }

        const Chord& head() const {
            return chords.front();
        }

        void reset() {
            stateIdx = 0;
        }
    };

    struct CycleState {
        int delay  = 0;
        int period = 1;
    };

    struct Hotkey {
        Chain                     chain;
        std::string               command;
        bool                      sync = false;
        std::optional<CycleState> cycle;
        std::string               sourceSpec;
        std::string               sourceFile;
        size_t                    sourceLine = 0;
    };

    struct Diagnostic {
        enum class Severity : uint8_t {
            Warning = 0,
            Error,
        };

        Severity    severity = Severity::Warning;
        std::string file;
        size_t      line = 0;
        std::string message;
    };

    struct StatusEvent {
        char        prefix = 'H'; // 'H', 'C', 'B', 'E', 'T'
        std::string payload;

        std::string formatLine() const {
            std::string out;
            out.reserve(payload.size() + 2);
            out.push_back(prefix);
            for (const char ch : payload) {
                if (ch == '\n' || ch == '\r' || ch == '\0')
                    out.push_back(' ');
                else
                    out.push_back(ch);
            }
            out.push_back('\n');
            return out;
        }
    };

    struct InputEvent {
        EventType    eventType = EventType::KeyPress;
        xkb_keysym_t keysym    = XKB_KEY_NoSymbol;
        uint8_t      button    = 0;
        uint16_t     modfield  = kModNone;
        uint32_t     keycode   = 0; // evdev keycode (0 if not applicable)
    };

    struct MatchedCommand {
        std::string command;
        bool        sync = false;
    };

    struct MatchResult {
        bool                          grabbedByEngine  = false;
        bool                          swallowEvent     = false;
        bool                          replayEvent      = false;
        std::optional<MatchedCommand> command;
        std::vector<StatusEvent>      statusEvents;
        bool                          armTimeout       = false;
        bool                          disarmTimeout    = false;
        bool                          allowRepeat      = false;
        bool                          stopRepeat       = false;
        xkb_keysym_t                  matchedRawKeysym = XKB_KEY_NoSymbol;
    };

} // namespace HyprSwhkd
