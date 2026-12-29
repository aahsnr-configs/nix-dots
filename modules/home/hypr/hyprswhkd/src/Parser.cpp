#include "Parser.hpp"
#include "KeysymTable.hpp"

#include <cctype>
#include <fstream>
#include <sstream>

namespace HyprSwhkd {

    namespace {
        constexpr char             kReleasePrefix = '@';
        constexpr char             kReplayPrefix  = '~';
        constexpr char             kStartComment  = '#';
        constexpr char             kMagicInhibit  = '\\';
        constexpr char             kPartialLine   = '\\';
        constexpr char             kSyncChar      = ';';
        constexpr char             kSeqBegin      = '{';
        constexpr char             kSeqEnd        = '}';
        constexpr char             kSeqNone       = '_';
        constexpr std::string_view kGrpSep        = ":";
        constexpr std::string_view kLnkSep        = ";:";
        constexpr std::string_view kSymSep        = "+ ";
        constexpr std::string_view kSeqSep        = ",";

        struct Chunk {
            std::string text;
            std::string item;
            size_t      advancePos = 0;
            bool        started    = false;
            bool        sequence   = false;
            int         rangeCur   = 1;
            int         rangeMax   = 0;
        };

        std::string_view trimGraph(std::string_view sv) {
            size_t start = 0;
            while (start < sv.size() && !std::isgraph(static_cast<unsigned char>(sv[start])))
                ++start;
            if (start == sv.size())
                return {};
            size_t end = sv.size();
            while (end > start && !std::isgraph(static_cast<unsigned char>(sv[end - 1])))
                --end;
            return sv.substr(start, end - start);
        }

        // Exact port of get_token() from baskerville/sxhkd src/parse.c.
        size_t getToken(std::string& dst, std::string* ign, std::string_view src, size_t startPos, std::string_view sep) {
            dst.clear();
            if (ign)
                ign->clear();

            size_t i       = startPos;
            bool   inhibit = false;
            bool   found   = false;

            while (i < src.size() && !found) {
                const char ch = src[i];
                if (inhibit) {
                    dst.push_back(ch);
                    inhibit = false;
                } else if (ch == kMagicInhibit) {
                    inhibit = true;
                    const char next = (i + 1 < src.size()) ? src[i + 1] : '\0';
                    if (next != kMagicInhibit && (next == '\0' || sep.find(next) == std::string_view::npos))
                        dst.push_back(ch);
                } else if (sep.find(ch) != std::string_view::npos) {
                    if (!dst.empty())
                        found = true;
                    do {
                        if (ign)
                            ign->push_back(src[i]);
                        ++i;
                    } while (i < src.size() && sep.find(src[i]) != std::string_view::npos);
                    --i;
                } else {
                    dst.push_back(ch);
                }
                ++i;
            }
            return i;
        }

        // Exact port of extract_chunks() from baskerville/sxhkd src/parse.c.
        std::vector<Chunk> extractChunks(std::string_view s) {
            std::vector<Chunk> chunks;
            chunks.emplace_back();

            bool inhibit = false;
            for (size_t i = 0; i < s.size(); ++i) {
                const char ch = s[i];
                Chunk&     c  = chunks.back();

                if (inhibit) {
                    c.text.push_back(ch);
                    inhibit = false;
                } else if (ch == kMagicInhibit) {
                    inhibit         = true;
                    const char next = (i + 1 < s.size()) ? s[i + 1] : '\0';
                    if ((next != kMagicInhibit || c.sequence) && next != kSeqBegin && next != kSeqEnd)
                        c.text.push_back(ch);
                } else if (ch == kSeqBegin) {
                    if (!c.text.empty()) {
                        chunks.emplace_back();
                    }
                    chunks.back().sequence = true;
                } else if (ch == kSeqEnd) {
                    if (!c.text.empty()) {
                        chunks.emplace_back();
                    }
                    chunks.back().sequence = false;
                } else {
                    c.text.push_back(ch);
                }
            }
            return chunks;
        }

        // Exact port of render_next() from baskerville/sxhkd src/parse.c (leftmost group varies fastest).
        bool renderNext(std::vector<Chunk>& chunks, std::string& dest) {
            dest.clear();
            bool incr = false;

            for (auto& c : chunks) {
                if (c.sequence) {
                    if (!incr) {
                        if (c.rangeCur < c.rangeMax) {
                            ++c.rangeCur;
                            incr = true;
                        } else {
                            c.rangeCur = 1;
                            c.rangeMax = 0;
                        }
                    }

                    if (!c.started) {
                        incr         = true;
                        c.started    = true;
                        c.advancePos = getToken(c.item, nullptr, c.text, 0, kSeqSep);
                    } else if (!incr && c.rangeCur > c.rangeMax) {
                        if (c.advancePos >= c.text.size()) {
                            c.advancePos = getToken(c.item, nullptr, c.text, 0, kSeqSep);
                        } else {
                            c.advancePos = getToken(c.item, nullptr, c.text, c.advancePos, kSeqSep);
                            incr         = true;
                        }
                    }

                    if (c.rangeCur > c.rangeMax && c.item.size() == 3 && c.item[1] == '-') {
                        const int lo = static_cast<unsigned char>(c.item[0]);
                        const int hi = static_cast<unsigned char>(c.item[2]);
                        c.rangeCur   = lo;
                        c.rangeMax   = hi;
                    }

                    if (c.rangeCur <= c.rangeMax) {
                        dest.push_back(static_cast<char>(c.rangeCur));
                    } else {
                        if (c.item.size() == 1 && c.item[0] == kSeqNone)
                            continue;
                        dest.append(c.item);
                    }
                } else {
                    dest.append(c.text);
                }
            }

            if (!incr) {
                dest.clear();
                return false;
            }
            return true;
        }

        bool isConstantChunks(const std::vector<Chunk>& chunks) {
            return chunks.size() == 1 && !chunks[0].sequence;
        }

        bool matchChordVariantForInterference(const Chord& chord, const ChordVariant& probe) {
            for (const auto& v : chord.variants) {
                if (v.eventType == probe.eventType && v.keysym == probe.keysym && v.button == probe.button) {
                    if ((v.modfield & kModAny) != 0 || (probe.modfield & kModAny) != 0) {
                        const uint16_t reqA = v.modfield & kModStateMask;
                        const uint16_t reqB = probe.modfield & kModStateMask;
                        if ((v.modfield & kModAny) != 0 && (probe.modfield & kModAny) != 0)
                            return true;
                        if ((v.modfield & kModAny) != 0 && (reqB & reqA) == reqA)
                            return true;
                        if ((probe.modfield & kModAny) != 0 && (reqA & reqB) == reqB)
                            return true;
                    } else if (v.modfield == probe.modfield) {
                        return true;
                    }
                }
            }
            return false;
        }

        Hotkey makeHotkey(Chain chain, std::string_view rawCommand, std::string_view sourceSpec, std::string_view sourceFile, size_t sourceLine) {
            Hotkey hk;
            hk.chain      = std::move(chain);
            hk.sourceSpec = std::string(sourceSpec);
            hk.sourceFile = std::string(sourceFile);
            hk.sourceLine = sourceLine;
            if (!rawCommand.empty() && rawCommand[0] == kSyncChar) {
                hk.sync    = true;
                hk.command = std::string(trimGraph(rawCommand.substr(1)));
            } else {
                hk.sync    = false;
                hk.command = std::string(rawCommand);
            }
            return hk;
        }

        void processHotkeyEntry(std::string_view hotkeyString, std::string_view commandString, std::string_view sourceFile, size_t sourceLine,
                                const IXkbLookup& xkb, ParseResult& outResult) {
            std::vector<Chunk> hkChunks = extractChunks(hotkeyString);
            std::vector<Chunk> cmChunks = extractChunks(commandString);

            const bool  hkConst = isConstantChunks(hkChunks);
            const bool  cmConst = isConstantChunks(cmChunks);
            std::string hotkey  = hkConst ? hkChunks[0].text : std::string{};
            std::string command = cmConst ? cmChunks[0].text : std::string{};

            bool hkOk = hkConst ? true : renderNext(hkChunks, hotkey);
            bool cmOk = cmConst ? true : renderNext(cmChunks, command);

            std::string lastHotkey;
            size_t      numSame = 0;

            while (hkOk && cmOk && (hkConst || !hotkey.empty()) && (cmConst || !command.empty())) {
                Chain       chain;
                std::string parseErr;
                if (parseChainString(hotkey, xkb, chain, parseErr)) {
                    const bool isSameAsPrevious = !lastHotkey.empty() && (hotkey == lastHotkey);
                    Hotkey     hk               = makeHotkey(std::move(chain), command, hotkeyString, sourceFile, sourceLine);

                    // Warn on hotkey interference (skip self-rule cycling duplicates where hotkey == lastHotkey).
                    if (!isSameAsPrevious) {
                        for (const auto& existing : outResult.hotkeys) {
                            if (chainsInterfere(existing.chain, hk.chain)) {
                                outResult.diagnostics.push_back(Diagnostic{
                                    .severity = Diagnostic::Severity::Warning,
                                    .file     = std::string(sourceFile),
                                    .line     = sourceLine,
                                    .message  = "Hotkey interference found and may not be matched: '" + hotkey + "' (from '" + std::string(hotkeyString) + "').",
                                });
                                break;
                            }
                        }
                    }

                    outResult.hotkeys.push_back(std::move(hk));
                    if (isSameAsPrevious)
                        ++numSame;
                } else {
                    outResult.diagnostics.push_back(Diagnostic{
                        .severity = Diagnostic::Severity::Error,
                        .file     = std::string(sourceFile),
                        .line     = sourceLine,
                        .message  = parseErr + " (hotkey '" + hotkey + "' from '" + std::string(hotkeyString) + "')",
                    });
                }

                if (hkConst && cmConst)
                    break;

                lastHotkey = hotkey;
                if (!hkConst)
                    hkOk = renderNext(hkChunks, hotkey);
                if (!cmConst)
                    cmOk = renderNext(cmChunks, command);
            }

            if (numSame > 0 && outResult.hotkeys.size() > numSame) {
                const int period = static_cast<int>(numSame + 1);
                int       delay  = static_cast<int>(numSame);
                for (size_t idx = outResult.hotkeys.size(); idx-- > 0 && delay >= 0; --delay) {
                    outResult.hotkeys[idx].cycle = CycleState{.delay = delay, .period = period};
                }
            }
        }
    } // namespace

    bool parseModifierName(std::string_view name, ModifierSpec& spec) {
        if (name == "shift") {
            spec.staticMask |= kModShift;
            return true;
        }
        if (name == "control" || name == "ctrl") {
            spec.staticMask |= kModControl;
            return true;
        }
        if (name == "alt") {
            spec.alt = true;
            return true;
        }
        if (name == "super") {
            spec.super = true;
            return true;
        }
        if (name == "hyper") {
            spec.hyper = true;
            return true;
        }
        if (name == "meta") {
            spec.meta = true;
            return true;
        }
        if (name == "mode_switch") {
            spec.staticMask |= kMod5;
            return true;
        }
        if (name == "mod1") {
            spec.staticMask |= kMod1;
            return true;
        }
        if (name == "mod2") {
            spec.staticMask |= kMod2;
            return true;
        }
        if (name == "mod3") {
            spec.staticMask |= kMod3;
            return true;
        }
        if (name == "mod4") {
            spec.staticMask |= kMod4;
            return true;
        }
        if (name == "mod5") {
            spec.staticMask |= kMod5;
            return true;
        }
        if (name == "lock") {
            spec.staticMask |= kModLock;
            return true;
        }
        if (name == "any") {
            spec.staticMask |= kModAny;
            return true;
        }
        return false;
    }

    std::vector<std::string> expandSequenceString(std::string_view input) {
        std::vector<Chunk> chunks = extractChunks(input);
        if (isConstantChunks(chunks))
            return {chunks[0].text};

        std::vector<std::string> out;
        std::string              cur;
        while (renderNext(chunks, cur)) {
            out.push_back(cur);
        }
        return out;
    }

    bool chainsInterfere(const Chain& a, const Chain& b) {
        if (a.empty() || b.empty())
            return false;
        size_t i = 0;
        size_t j = 0;
        for (; i < a.chords.size() && j < b.chords.size(); ++i, ++j) {
            bool match = false;
            for (const auto& variant : a.chords[i].variants) {
                if (matchChordVariantForInterference(b.chords[j], variant)) {
                    match = true;
                    break;
                }
            }
            if (!match)
                break;
        }
        return i == a.chords.size() || j == b.chords.size();
    }

    bool parseChainString(std::string_view chainStr, const IXkbLookup& xkb, Chain& outChain, std::string& outError) {
        outChain.chords.clear();
        outChain.stateIdx = 0;

        std::string chordTok;
        std::string ignoredSep;
        std::string nameTok;

        size_t outerPos = getToken(chordTok, &ignoredSep, chainStr, 0, kLnkSep);
        while (!chordTok.empty()) {
            Chord chord;
            chord.repr      = std::string(trimGraph(chordTok));
            chord.eventType = EventType::KeyPress;

            size_t innerPos = getToken(nameTok, nullptr, chordTok, 0, kSymSep);
            while (!nameTok.empty()) {
                size_t offset = 0;
                // Accept documented `~@` as well as `@~` prefix order cleanly.
                for (int pass = 0; pass < 2 && offset < nameTok.size(); ++pass) {
                    if (nameTok[offset] == kReplayPrefix && !chord.replayEvent) {
                        chord.replayEvent = true;
                        ++offset;
                    } else if (nameTok[offset] == kReleasePrefix && chord.eventType == EventType::KeyPress) {
                        chord.eventType = EventType::KeyRelease;
                        ++offset;
                    } else {
                        break;
                    }
                }

                const std::string_view nm = std::string_view(nameTok).substr(offset);
                if (!parseModifierName(nm, chord.modSpec) && !parseKeysymName(nm, chord.rawKeysym) && !parseButtonName(nm, chord.rawButton)) {
                    outError = "Unknown keysym name: '" + std::string(nm) + "'";
                    return false;
                }

                innerPos = getToken(nameTok, nullptr, chordTok, innerPos, kSymSep);
            }

            if (ignoredSep.find(kGrpSep) != std::string::npos)
                chord.lockChain = true;

            if (chord.rawButton != 0) {
                chord.eventType = keyEventToButtonEvent(chord.eventType);
                chord.rawKeysym = XKB_KEY_NoSymbol;
            }

            if (chord.rawKeysym == XKB_KEY_NoSymbol && chord.rawButton == 0) {
                outError = "Chord has no keysym or button: '" + chordTok + "'";
                return false;
            }

            chord.resolvedModfield = xkb.resolveModifierSpec(chord.modSpec);
            chord.variants         = xkb.expandChord(chord);
            if (chord.variants.empty()) {
                outError = "Failed to resolve chord: '" + chordTok + "'";
                return false;
            }

            outChain.chords.push_back(std::move(chord));
            outerPos = getToken(chordTok, &ignoredSep, chainStr, outerPos, kLnkSep);
        }

        if (outChain.empty()) {
            outError = "Empty hotkey chain";
            return false;
        }
        return true;
    }

    void parseConfigString(std::string_view content, std::string_view sourceName, const IXkbLookup& xkb, ParseResult& outResult) {
        std::string chainBuf;
        std::string cmdBuf;
        bool        chainCont    = false;
        bool        cmdCont      = false;
        size_t      hotkeyLineNo = 0;

        size_t pos    = 0;
        size_t lineNo = 0;

        while (pos < content.size()) {
            ++lineNo;
            const size_t     nl   = content.find('\n', pos);
            std::string_view line = (nl == std::string_view::npos) ? content.substr(pos) : content.substr(pos, nl - pos);
            pos                   = (nl == std::string_view::npos) ? content.size() : nl + 1;

            if (!line.empty() && line.back() == '\r')
                line.remove_suffix(1);

            if (line.empty() || line[0] == kStartComment)
                continue;

            const char             first   = line[0];
            const std::string_view trimmed = trimGraph(line);
            if (trimmed.empty())
                continue;

            const bool isPartial = (trimmed.back() == kPartialLine);
            const std::string_view piece = isPartial ? trimmed.substr(0, trimmed.size() - 1) : trimmed;

            if (std::isgraph(static_cast<unsigned char>(first))) {
                if (!chainCont) {
                    chainBuf.clear();
                    hotkeyLineNo = lineNo;
                }
                chainBuf.append(piece);
                chainCont = isPartial;
                cmdCont   = false;
            } else {
                if (!cmdCont)
                    cmdBuf.clear();
                cmdBuf.append(piece);
                cmdCont = isPartial;
                if (!isPartial && !chainBuf.empty() && !cmdBuf.empty()) {
                    processHotkeyEntry(chainBuf, cmdBuf, sourceName, hotkeyLineNo > 0 ? hotkeyLineNo : lineNo, xkb, outResult);
                    chainBuf.clear();
                    cmdBuf.clear();
                    chainCont = false;
                }
            }
        }
    }

    bool parseConfigFile(const std::string& path, const IXkbLookup& xkb, ParseResult& outResult) {
        std::ifstream file(path);
        if (!file.is_open()) {
            outResult.fileOpenError = true;
            outResult.diagnostics.push_back(Diagnostic{
                .severity = Diagnostic::Severity::Error,
                .file     = path,
                .line     = 0,
                .message  = "Can't open configuration file: '" + path + "'.",
            });
            return false;
        }

        std::ostringstream ss;
        ss << file.rdbuf();
        parseConfigString(ss.str(), path, xkb, outResult);
        return true;
    }

    void reexpandHotkeysForKeymap(std::vector<Hotkey>& hotkeys, const IXkbLookup& xkb) {
        for (auto& hk : hotkeys) {
            for (auto& chord : hk.chain.chords) {
                chord.resolvedModfield = xkb.resolveModifierSpec(chord.modSpec);
                chord.variants         = xkb.expandChord(chord);
            }
        }
    }

} // namespace HyprSwhkd
