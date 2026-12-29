#include "Engine.hpp"

#include <utility>

namespace HyprSwhkd {

    namespace {
        constexpr const char* kBeginChainMsg    = "Begin chain";
        constexpr const char* kEndChainMsg      = "End chain";
        constexpr const char* kTimeoutMsg       = "Timeout reached";
        constexpr size_t      kMaxProgressBytes = 768; // Matches baskerville/sxhkd 3 * MAXLEN cap.

        bool matchVariantMods(uint16_t expected, uint16_t actual) {
            if ((expected & kModAny) != 0) {
                const uint16_t requiredImplicit = expected & kModStateMask;
                return (actual & requiredImplicit) == requiredImplicit;
            }
            return expected == actual;
        }

        EventType matchingReleaseForPress(EventType pressType) {
            if (pressType == EventType::KeyPress)
                return EventType::KeyRelease;
            if (pressType == EventType::ButtonPress)
                return EventType::ButtonRelease;
            return pressType;
        }
    } // namespace

    CHyprswhkdEngine::CHyprswhkdEngine() {
        CDefaultXkbLookup fallback;
        rebuildAbortChord(fallback);
    }

    void CHyprswhkdEngine::rebuildAbortChord(const IXkbLookup& xkb) {
        const xkb_keysym_t sym = (m_cfg.abortKeysym != XKB_KEY_NoSymbol) ? m_cfg.abortKeysym : kEscapeKeysym;
        char               nameBuf[64]{};
        const int          n = xkb_keysym_get_name(sym, nameBuf, sizeof(nameBuf));

        m_abortChord                  = {};
        m_abortChord.repr             = (n > 0) ? std::string(nameBuf, static_cast<size_t>(n)) : std::string("Escape");
        m_abortChord.rawKeysym        = sym;
        m_abortChord.rawButton        = 0;
        m_abortChord.eventType        = EventType::KeyPress;
        m_abortChord.replayEvent      = false;
        m_abortChord.lockChain        = false;
        m_abortChord.resolvedModfield = kModNone;
        m_abortChord.variants         = xkb.expandChord(m_abortChord);
    }

    void CHyprswhkdEngine::configure(const EngineConfig& cfg, const IXkbLookup& xkb) {
        m_cfg = cfg;
        if (m_cfg.abortKeysym == XKB_KEY_NoSymbol)
            m_cfg.abortKeysym = kEscapeKeysym;
        m_lockField = xkb.lockField();
        rebuildAbortChord(xkb);
    }

    void CHyprswhkdEngine::loadHotkeys(std::vector<Hotkey> hotkeys, const IXkbLookup& xkb, std::vector<StatusEvent>* outEvents) {
        if (m_chained && outEvents)
            outEvents->push_back(StatusEvent{.prefix = 'E', .payload = kEndChainMsg});
        m_hotkeys   = std::move(hotkeys);
        m_lockField = xkb.lockField();
        m_chained   = false;
        m_locked    = false;
        m_progress.clear();
        rebuildAbortChord(xkb);
    }

    void CHyprswhkdEngine::rebuildForKeymap(const IXkbLookup& xkb, bool respectMappingCount) {
        if (respectMappingCount && m_cfg.mappingCount == 0)
            return;

        m_lockField = xkb.lockField();
        reexpandHotkeysForKeymap(m_hotkeys, xkb);
        rebuildAbortChord(xkb);

        if (respectMappingCount && m_cfg.mappingCount > 0)
            --m_cfg.mappingCount;
    }

    void CHyprswhkdEngine::setGrabbed(bool grabbed, std::vector<StatusEvent>* outEvents) {
        if (m_grabbed == grabbed)
            return;
        if (!grabbed && m_chained) {
            std::vector<StatusEvent> evs;
            abortChainInternal(evs);
            if (outEvents) {
                for (auto& e : evs)
                    outEvents->push_back(std::move(e));
            }
        }
        m_grabbed = grabbed;
    }

    bool CHyprswhkdEngine::toggleGrab(std::vector<StatusEvent>* outEvents) {
        setGrabbed(!m_grabbed, outEvents);
        return m_grabbed;
    }

    bool CHyprswhkdEngine::matchChord(const Chord& chord, EventType evType, xkb_keysym_t keysym, uint8_t button, uint16_t modfield) {
        for (const auto& v : chord.variants) {
            if (v.eventType == evType && v.keysym == keysym && v.button == button && matchVariantMods(v.modfield, modfield))
                return true;
        }
        return false;
    }

    bool CHyprswhkdEngine::isEventInActiveGrabSet(EventType evType, xkb_keysym_t keysym, uint8_t button, uint16_t modfield, bool& outSwallowPendingRelease,
                                              bool& outPendingReplay) const {
        outSwallowPendingRelease = false;
        outPendingReplay         = false;

        auto inspectChord = [&](const Chord& chord) -> bool {
            if (matchChord(chord, evType, keysym, button, modfield))
                return true;
            // On Press, if a grabbed Release chord exists for the same (keysym/button, modfield),
            // X11 passive grabs consume the Press too (unless `~` replay is set on that chord).
            if (!isReleaseEvent(evType)) {
                const EventType relType = matchingReleaseForPress(evType);
                for (const auto& v : chord.variants) {
                    if (v.eventType == relType && v.keysym == keysym && v.button == button && matchVariantMods(v.modfield, modfield)) {
                        if (v.replayEvent)
                            outPendingReplay = true;
                        else
                            outSwallowPendingRelease = true;
                        return true;
                    }
                }
            }
            return false;
        };

        if (m_chained && inspectChord(m_abortChord))
            return true;

        bool grabbed = false;
        for (const auto& hk : m_hotkeys) {
            if (hk.chain.empty())
                continue;
            // Head chords are always passively grabbed (exact hyprswhkd grab() behavior).
            if (inspectChord(hk.chain.head()))
                grabbed = true;
            // Active next chord in any in-progress chain is also grabbed (grab_chord(c->state)).
            if (m_chained && !hk.chain.atHead() && inspectChord(hk.chain.current()))
                grabbed = true;
        }
        return grabbed;
    }

    void CHyprswhkdEngine::abortChainInternal(std::vector<StatusEvent>& outEvents) {
        outEvents.push_back(StatusEvent{.prefix = 'E', .payload = kEndChainMsg});
        for (auto& hk : m_hotkeys)
            hk.chain.reset();
        m_chained = false;
        m_locked  = false;
        m_progress.clear();
    }

    std::vector<StatusEvent> CHyprswhkdEngine::abortChain() {
        std::vector<StatusEvent> events;
        if (m_chained)
            abortChainInternal(events);
        return events;
    }

    std::vector<StatusEvent> CHyprswhkdEngine::handleTimeoutOrSigAlrm() {
        std::vector<StatusEvent> events;
        events.push_back(StatusEvent{.prefix = 'T', .payload = kTimeoutMsg});
        abortChainInternal(events);
        return events;
    }

    bool CHyprswhkdEngine::wouldSwallowWheel(uint8_t x11Button, uint16_t rawModfield, bool sessionLocked) const {
        if (!m_grabbed || sessionLocked || x11Button == 0)
            return false;

        const uint16_t modfield = static_cast<uint16_t>(rawModfield & ~m_lockField & kModStateMask);

        auto chordSwallows = [&](const Chord& chord) -> bool {
            if (chord.replayEvent)
                return false;
            return matchChord(chord, EventType::ButtonPress, XKB_KEY_NoSymbol, x11Button, modfield) ||
                   matchChord(chord, EventType::ButtonRelease, XKB_KEY_NoSymbol, x11Button, modfield);
        };

        for (const auto& hk : m_hotkeys) {
            if (hk.chain.empty())
                continue;
            if (chordSwallows(hk.chain.head()))
                return true;
            if (m_chained && !hk.chain.atHead() && chordSwallows(hk.chain.current()))
                return true;
        }
        return false;
    }

    Hotkey* CHyprswhkdEngine::findHotkeyRecursive(EventType evType, xkb_keysym_t keysym, uint8_t button, uint16_t modfield, bool& outReplay,
                                              std::vector<StatusEvent>& outEvents, bool& outArmTimeout, bool& outDisarmTimeout, int depth) {
        if (depth > 2)
            return nullptr;

        int     numActive       = 0;
        int     numLocked       = 0;
        bool    progressEmitted = false;
        bool    activeReplay    = false;
        Hotkey* result          = nullptr;

        auto finalizeMatchedTail = [&](Hotkey* winning) -> Hotkey* {
            outReplay = winning->chain.current().replayEvent;
            if (m_chained && !m_locked) {
                abortChainInternal(outEvents);
                outDisarmTimeout = true;
            } else if (!m_chained && numActive > 0) {
                // Reset any earlier prefix chains that speculatively advanced before this leaf match.
                for (auto& h : m_hotkeys)
                    h.chain.reset();
            }
            return winning;
        };

        for (auto& hk : m_hotkeys) {
            auto& c = hk.chain;
            if (c.empty())
                continue;
            if ((m_chained && c.atHead()) || (m_locked && !c.atTail()))
                continue;

            if (matchChord(c.current(), evType, keysym, button, modfield)) {
                if (!progressEmitted) {
                    progressEmitted = true;
                    if (!m_chained) {
                        m_progress = c.current().repr.substr(0, kMaxProgressBytes);
                    } else if (m_progress.size() + 1 + c.current().repr.size() <= kMaxProgressBytes) {
                        m_progress.push_back(';');
                        m_progress.append(c.current().repr);
                    }
                    outEvents.push_back(StatusEvent{.prefix = 'H', .payload = m_progress});
                }

                if (c.current().lockChain) {
                    ++numLocked;
                    if (m_cfg.timeoutSec > 0)
                        outDisarmTimeout = true;
                }

                if (c.atTail()) {
                    if (hk.cycle.has_value()) {
                        const int period = std::max(1, hk.cycle->period);
                        const int delay  = hk.cycle->delay;
                        hk.cycle->delay  = (delay <= 0 ? period - 1 : delay - 1);
                        if (delay == 0)
                            result = &hk;
                        continue;
                    }
                    return finalizeMatchedTail(&hk);
                } else {
                    if (c.current().replayEvent)
                        activeReplay = true;
                    ++c.stateIdx;
                    ++numActive;
                }
            } else if (m_chained) {
                if (!m_locked && c.current().eventType == evType)
                    c.reset();
                else
                    ++numActive;
            }
        }

        if (result != nullptr) {
            return finalizeMatchedTail(result);
        }

        if (activeReplay)
            outReplay = true;

        if (numLocked > 0)
            m_locked = true;

        if (!m_chained) {
            if (numActive > 0) {
                m_chained = true;
                outEvents.push_back(StatusEvent{.prefix = 'B', .payload = kBeginChainMsg});
            }
        } else if (numActive == 0 || matchChord(m_abortChord, evType, keysym, button, modfield)) {
            abortChainInternal(outEvents);
            outDisarmTimeout = true;
            return findHotkeyRecursive(evType, keysym, button, modfield, outReplay, outEvents, outArmTimeout, outDisarmTimeout, depth + 1);
        }

        if (m_chained && !m_locked && m_cfg.timeoutSec > 0)
            outArmTimeout = true;
        else if (m_locked)
            outDisarmTimeout = true;

        return nullptr;
    }

    MatchResult CHyprswhkdEngine::processInput(const InputEvent& ev, bool sessionLocked) {
        MatchResult res;
        if (!m_grabbed)
            return res;

        if (ev.keysym == XKB_KEY_NoSymbol && ev.button == 0)
            return res;

        const uint16_t modfield = static_cast<uint16_t>(ev.modfield & ~m_lockField & kModStateMask);

        // Security gate: while Wayland session lock is active, abort any chain and allow ONLY
        // unmodified single-chord top-level bindings whose keysym is explicitly in m_cfg.lockedKeysyms.
        if (sessionLocked) {
            if (m_chained) {
                abortChainInternal(res.statusEvents);
                res.disarmTimeout = true;
                res.stopRepeat    = true;
            }
            if (ev.button != 0 || m_cfg.lockedKeysyms.empty())
                return res;

            Hotkey* matchedLocked        = nullptr;
            bool    swallowLockedRelease = false;
            bool    replayLockedRelease  = false;
            const EventType relType      = matchingReleaseForPress(ev.eventType);

            for (auto& hk : m_hotkeys) {
                if (hk.chain.chords.size() != 1)
                    continue;
                const Chord& head = hk.chain.head();
                if (head.resolvedModfield != kModNone || !m_cfg.lockedKeysyms.contains(head.rawKeysym))
                    continue;

                if (matchChord(head, ev.eventType, ev.keysym, 0, modfield)) {
                    if (hk.cycle.has_value()) {
                        const int period = std::max(1, hk.cycle->period);
                        const int delay  = hk.cycle->delay;
                        hk.cycle->delay  = (delay <= 0 ? period - 1 : delay - 1);
                        if (delay == 0 && !matchedLocked)
                            matchedLocked = &hk;
                        continue;
                    }
                    if (!matchedLocked) {
                        matchedLocked = &hk;
                        break;
                    }
                } else if (!isReleaseEvent(ev.eventType) && matchChord(head, relType, ev.keysym, 0, modfield)) {
                    if (head.replayEvent)
                        replayLockedRelease = true;
                    else
                        swallowLockedRelease = true;
                }
            }

            if (matchedLocked != nullptr) {
                const Chord& head    = matchedLocked->chain.head();
                res.grabbedByEngine  = true;
                res.replayEvent      = head.replayEvent;
                res.swallowEvent     = !head.replayEvent;
                res.matchedRawKeysym = head.rawKeysym;
                res.statusEvents.push_back(StatusEvent{.prefix = 'H', .payload = head.repr});
                res.statusEvents.push_back(StatusEvent{.prefix = 'C', .payload = matchedLocked->command});
                res.command     = MatchedCommand{.command = matchedLocked->command, .sync = matchedLocked->sync};
                res.allowRepeat = (ev.eventType == EventType::KeyPress);
                return res;
            }
            if (swallowLockedRelease || replayLockedRelease) {
                res.grabbedByEngine = true;
                res.replayEvent     = replayLockedRelease && !swallowLockedRelease;
                res.swallowEvent    = !res.replayEvent;
                res.stopRepeat      = true;
            }
            return res;
        }

        bool swallowPendingRelease = false;
        bool pendingReplay         = false;
        if (!isEventInActiveGrabSet(ev.eventType, ev.keysym, ev.button, modfield, swallowPendingRelease, pendingReplay)) {
            return res;
        }

        res.grabbedByEngine       = true;
        const bool wasChained     = m_chained;
        bool       replay         = false;
        Hotkey*    matched        = findHotkeyRecursive(ev.eventType, ev.keysym, ev.button, modfield, replay, res.statusEvents, res.armTimeout, res.disarmTimeout, 0);
        const bool chainChanged   = (m_chained != wasChained) || res.disarmTimeout;

        if (matched != nullptr) {
            res.command          = MatchedCommand{.command = matched->command, .sync = matched->sync};
            res.matchedRawKeysym = matched->chain.chords.back().rawKeysym;
            res.statusEvents.push_back(StatusEvent{.prefix = 'C', .payload = matched->command});
            res.replayEvent  = replay;
            res.swallowEvent = !replay;
            // Repeat only press-bound leaf hotkeys (never @ release bindings, never non-tail prefix chords).
            res.allowRepeat = (ev.eventType == EventType::KeyPress);
        } else {
            if (pendingReplay && !swallowPendingRelease && !chainChanged) {
                res.replayEvent  = true;
                res.swallowEvent = false;
            } else {
                res.replayEvent  = replay;
                res.swallowEvent = !replay;
            }
            res.stopRepeat = true;
        }

        return res;
    }

} // namespace HyprSwhkd
