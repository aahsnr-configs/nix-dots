#pragma once

#include "Parser.hpp"
#include "Types.hpp"
#include "XkbResolver.hpp"

#include <string>
#include <unordered_set>
#include <vector>

namespace HyprSwhkd {

    struct EngineConfig {
        int                              timeoutSec    = kDefaultTimeoutSec;
        xkb_keysym_t                     abortKeysym   = kEscapeKeysym;
        int                              mappingCount  = -1; // -1 infinite, 0 ignore, >0 remaining count
        std::unordered_set<xkb_keysym_t> lockedKeysyms;
    };

    // Pure, Hyprland-independent 1-to-1 hyprswhkd matching and chain state machine.
    class CHyprswhkdEngine {
      public:
        CHyprswhkdEngine();

        void configure(const EngineConfig& cfg, const IXkbLookup& xkb);
        void loadHotkeys(std::vector<Hotkey> hotkeys, const IXkbLookup& xkb, std::vector<StatusEvent>* outEvents = nullptr);
        void rebuildForKeymap(const IXkbLookup& xkb, bool respectMappingCount);

        const EngineConfig&        config() const { return m_cfg; }
        const std::vector<Hotkey>& hotkeys() const { return m_hotkeys; }
        bool                       isGrabbed() const { return m_grabbed; }
        bool                       isChained() const { return m_chained; }
        bool                       isLocked() const { return m_locked; }
        const std::string&         progress() const { return m_progress; }

        // Pause / resume matching (SIGUSR2 parity).
        void setGrabbed(bool grabbed, std::vector<StatusEvent>* outEvents = nullptr);
        bool toggleGrab(std::vector<StatusEvent>* outEvents = nullptr);

        // Read-only probe used for high-res sub-detent & scroll-debounce swallow decisions.
        bool wouldSwallowWheel(uint8_t x11Button, uint16_t rawModfield, bool sessionLocked) const;

        // Main input entry point for keyboard press/release and mouse button/wheel press/release.
        MatchResult processInput(const InputEvent& ev, bool sessionLocked);

        // Timeout timer or SIGALRM handler ("TTimeout reached" + "EEnd chain").
        std::vector<StatusEvent> handleTimeoutOrSigAlrm();

        // Explicit chain abort (e.g., session lock, ungrab, or API call).
        std::vector<StatusEvent> abortChain();

        static bool matchChord(const Chord& chord, EventType evType, xkb_keysym_t keysym, uint8_t button, uint16_t modfield);

      private:
        void    rebuildAbortChord(const IXkbLookup& xkb);
        bool    isEventInActiveGrabSet(EventType evType, xkb_keysym_t keysym, uint8_t button, uint16_t modfield, bool& outSwallowPendingRelease, bool& outPendingReplay) const;
        Hotkey* findHotkeyRecursive(EventType evType, xkb_keysym_t keysym, uint8_t button, uint16_t modfield, bool& outReplay, std::vector<StatusEvent>& outEvents,
                                    bool& outArmTimeout, bool& outDisarmTimeout, int depth);
        void    abortChainInternal(std::vector<StatusEvent>& outEvents);

        EngineConfig        m_cfg;
        std::vector<Hotkey> m_hotkeys;
        Chord               m_abortChord;
        uint16_t            m_lockField = kModLock | kMod2;
        bool                m_grabbed   = true;
        bool                m_chained   = false;
        bool                m_locked    = false;
        std::string         m_progress;
    };

} // namespace HyprSwhkd
