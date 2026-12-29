#include "Parser.hpp"
#include "KeysymTable.hpp"

#include <cctype>
#include <errno.h>
#include <fcntl.h>
#include <sys/stat.h>
#include <unistd.h>
#include <unordered_map>
#include <unordered_set>

namespace HyprSwhkd {

    namespace {
        constexpr char             kReleasePrefix      = '@';
        constexpr char             kReplayPrefix       = '~';
        constexpr char             kStartComment       = '#';
        constexpr char             kMagicInhibit       = '\\';
        constexpr char             kPartialLine        = '\\';
        constexpr char             kSyncChar           = ';';
        constexpr char             kSeqBegin           = '{';
        constexpr char             kSeqEnd             = '}';
        constexpr char             kSeqNone            = '_';
        constexpr std::string_view kGrpSep             = ":";
        constexpr std::string_view kLnkSep             = ";:";
        constexpr std::string_view kSymSep             = "+ ";
        constexpr std::string_view kSeqSep             = ",";
        constexpr size_t           kMaxConfigFileBytes = 4u * 1024u * 1024u;
        constexpr size_t           kMaxRuleExpansions  = 4096;
        constexpr size_t           kMaxTotalHotkeys    = 16384;

        struct Chunk {
            std::string text;
            std::string item;
            size_t      advancePos = 0;
            bool        started    = false;
            bool        sequence   = false;
            int         rangeCur   = 1;
            int         rangeMax   = 0;
        };

        struct ChunkDiagnostics {
            bool hasEmptyBraces     = false;
            bool hasUnclosedBrace   = false;
            bool hasStrayCloseBrace = false;
            bool hasNestedBrace     = false;
        };

        bool isAsciiSpace(unsigned char c) {
            return c == ' ' || c == '\t' || c == '\r' || c == '\n' || c == '\v' || c == '\f';
        }

        // UTF-8 safe graph check: treats all non-ASCII UTF-8 bytes (>= 0x80) as graphic characters,
        // preventing silent truncation of UTF-8 commands/labels ending in accented letters or icons.
        bool isGraphByte(unsigned char c) {
            return c >= 0x80u || (c > 0x20u && c < 0x7fu);
        }

        std::string_view trimGraph(std::string_view sv) {
            size_t start = 0;
            while (start < sv.size() && !isGraphByte(static_cast<unsigned char>(sv[start])))
                ++start;
            if (start == sv.size())
                return {};
            size_t end = sv.size();
            while (end > start && !isGraphByte(static_cast<unsigned char>(sv[end - 1])))
                --end;
            return sv.substr(start, end - start);
        }

        // Exact port of get_token() from baskerville/sxhkd src/parse.c, recording ONLY trailing separators.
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
                        if (ign && found)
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

        // Exact port of extract_chunks() from baskerville/sxhkd src/parse.c with brace diagnostics.
        std::vector<Chunk> extractChunks(std::string_view s, ChunkDiagnostics* diag = nullptr) {
            std::vector<Chunk> chunks;
            chunks.emplace_back();

            bool inhibit = false;
            bool inBrace = false;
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
                    if (inBrace && diag)
                        diag->hasNestedBrace = true;
                    if (!c.text.empty()) {
                        chunks.emplace_back();
                    }
                    chunks.back().sequence = true;
                    inBrace                = true;
                } else if (ch == kSeqEnd) {
                    if (!inBrace && diag)
                        diag->hasStrayCloseBrace = true;
                    if (inBrace && c.sequence && c.text.empty() && diag)
                        diag->hasEmptyBraces = true;
                    if (!c.text.empty()) {
                        chunks.emplace_back();
                    }
                    chunks.back().sequence = false;
                    inBrace                = false;
                } else {
                    c.text.push_back(ch);
                }
            }
            if (inBrace && diag)
                diag->hasUnclosedBrace = true;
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

        struct InterferenceIndex {
            std::unordered_map<uint64_t, std::vector<size_t>> buckets;

            static uint64_t makeKey(EventType ev, uint8_t button, xkb_keysym_t sym) {
                return (static_cast<uint64_t>(ev) << 40) | (static_cast<uint64_t>(button) << 32) | static_cast<uint64_t>(sym);
            }

            void seed(const std::vector<Hotkey>& existing) {
                buckets.clear();
                for (size_t i = 0; i < existing.size(); ++i)
                    add(i, existing[i].chain);
            }

            void add(size_t idx, const Chain& chain) {
                if (chain.empty())
                    return;
                for (const auto& v : chain.head().variants) {
                    auto& vec = buckets[makeKey(v.eventType, v.button, v.keysym)];
                    if (vec.empty() || vec.back() != idx)
                        vec.push_back(idx);
                }
            }

            bool hasInterference(const Chain& candidate, const std::vector<Hotkey>& existing) const {
                if (candidate.empty())
                    return false;
                std::unordered_set<size_t> seen;
                for (const auto& v : candidate.head().variants) {
                    const auto it = buckets.find(makeKey(v.eventType, v.button, v.keysym));
                    if (it == buckets.end())
                        continue;
                    for (const size_t idx : it->second) {
                        if (seen.insert(idx).second && chainsInterfere(existing[idx].chain, candidate))
                            return true;
                    }
                }
                return false;
            }
        };

        bool hasAnySequenceChunk(const std::vector<Chunk>& chunks) {
            for (const auto& c : chunks) {
                if (c.sequence)
                    return true;
            }
            return false;
        }

        void flushCycleRun(std::vector<Hotkey>& hotkeys, size_t runStartIdx, size_t runLen) {
            if (runLen < 2 || runStartIdx + runLen > hotkeys.size())
                return;
            const int period = static_cast<int>(runLen);
            for (size_t offset = 0; offset < runLen; ++offset) {
                hotkeys[runStartIdx + offset].cycle = CycleState{
                    .delay  = static_cast<int>(offset),
                    .period = period,
                };
            }
        }

        void emitChunkDiagnostics(const ChunkDiagnostics& d, std::string_view kind, std::string_view sourceFile, size_t sourceLine, ParseResult& outResult) {
            if (d.hasEmptyBraces) {
                outResult.diagnostics.push_back(Diagnostic{
                    .severity = Diagnostic::Severity::Error,
                    .file     = std::string(sourceFile),
                    .line     = sourceLine,
                    .message  = "Empty brace sequence '{}' in " + std::string(kind) + " (escape literal braces as '\\{\\}').",
                });
            }
            if (d.hasStrayCloseBrace) {
                outResult.diagnostics.push_back(Diagnostic{
                    .severity = Diagnostic::Severity::Warning,
                    .file     = std::string(sourceFile),
                    .line     = sourceLine,
                    .message  = "Unmatched '}' in " + std::string(kind) + " (escape literal brace as '\\}').",
                });
            }
            if (d.hasUnclosedBrace) {
                outResult.diagnostics.push_back(Diagnostic{
                    .severity = Diagnostic::Severity::Warning,
                    .file     = std::string(sourceFile),
                    .line     = sourceLine,
                    .message  = "Unclosed '{' in " + std::string(kind) + " (escape literal brace as '\\{').",
                });
            }
            if (d.hasNestedBrace) {
                outResult.diagnostics.push_back(Diagnostic{
                    .severity = Diagnostic::Severity::Warning,
                    .file     = std::string(sourceFile),
                    .line     = sourceLine,
                    .message  = "Nested '{' inside brace sequence in " + std::string(kind) + ".",
                });
            }
        }

        void processHotkeyEntry(std::string_view hotkeyString, std::string_view commandString, std::string_view sourceFile, size_t sourceLine,
                                const IXkbLookup& xkb, ParseResult& outResult, InterferenceIndex& index) {
            ChunkDiagnostics   hkDiag{};
            ChunkDiagnostics   cmDiag{};
            std::vector<Chunk> hkChunks = extractChunks(hotkeyString, &hkDiag);
            std::vector<Chunk> cmChunks = extractChunks(commandString, &cmDiag);

            emitChunkDiagnostics(hkDiag, "hotkey", sourceFile, sourceLine, outResult);
            emitChunkDiagnostics(cmDiag, "command", sourceFile, sourceLine, outResult);

            if (hkDiag.hasEmptyBraces || cmDiag.hasEmptyBraces)
                return;

            const bool hkConst = isConstantChunks(hkChunks);
            const bool cmConst = isConstantChunks(cmChunks);

            // Detect stray '}' producing multiple constant chunks with zero sequence chunks.
            if ((!hkConst && !hasAnySequenceChunk(hkChunks)) || (!cmConst && !hasAnySequenceChunk(cmChunks))) {
                outResult.diagnostics.push_back(Diagnostic{
                    .severity = Diagnostic::Severity::Error,
                    .file     = std::string(sourceFile),
                    .line     = sourceLine,
                    .message  = "Malformed brace expression produced zero expansions for '" + std::string(hotkeyString) + "'.",
                });
                return;
            }

            std::string hotkey  = hkConst ? hkChunks[0].text : std::string{};
            std::string command = cmConst ? cmChunks[0].text : std::string{};

            bool hkOk = hkConst ? true : renderNext(hkChunks, hotkey);
            bool cmOk = cmConst ? true : renderNext(cmChunks, command);

            std::string lastHotkey;
            size_t      runStartIdx = outResult.hotkeys.size();
            size_t      runLen      = 0;
            size_t      expansions  = 0;

            while (hkOk && cmOk && (hkConst || !hotkey.empty()) && (cmConst || !command.empty())) {
                if (expansions >= kMaxRuleExpansions) {
                    outResult.diagnostics.push_back(Diagnostic{
                        .severity = Diagnostic::Severity::Error,
                        .file     = std::string(sourceFile),
                        .line     = sourceLine,
                        .message  = "Rule expansion limit (" + std::to_string(kMaxRuleExpansions) + ") exceeded for '" + std::string(hotkeyString) + "'.",
                    });
                    break;
                }
                if (outResult.hotkeys.size() >= kMaxTotalHotkeys) {
                    outResult.diagnostics.push_back(Diagnostic{
                        .severity = Diagnostic::Severity::Error,
                        .file     = std::string(sourceFile),
                        .line     = sourceLine,
                        .message  = "Total hotkey limit (" + std::to_string(kMaxTotalHotkeys) + ") exceeded.",
                    });
                    break;
                }
                ++expansions;

                Chain                    chain;
                std::string              parseErr;
                std::vector<std::string> chainWarnings;
                if (parseChainString(hotkey, xkb, chain, parseErr, &chainWarnings)) {
                    for (const auto& w : chainWarnings) {
                        outResult.diagnostics.push_back(Diagnostic{
                            .severity = Diagnostic::Severity::Warning,
                            .file     = std::string(sourceFile),
                            .line     = sourceLine,
                            .message  = w + " (hotkey '" + hotkey + "' from '" + std::string(hotkeyString) + "').",
                        });
                    }

                    Hotkey hk = makeHotkey(std::move(chain), command, hotkeyString, sourceFile, sourceLine);
                    if (hk.sync && hk.command.empty()) {
                        outResult.diagnostics.push_back(Diagnostic{
                            .severity = Diagnostic::Severity::Error,
                            .file     = std::string(sourceFile),
                            .line     = sourceLine,
                            .message  = "Empty synchronous ';' command for hotkey '" + hotkey + "'.",
                        });
                    } else {
                        const bool isSameAsPrevious = !lastHotkey.empty() && (hotkey == lastHotkey) && runLen > 0;

                        if (!isSameAsPrevious) {
                            flushCycleRun(outResult.hotkeys, runStartIdx, runLen);
                            runStartIdx = outResult.hotkeys.size();
                            runLen      = 1;

                            if (index.hasInterference(hk.chain, outResult.hotkeys)) {
                                outResult.diagnostics.push_back(Diagnostic{
                                    .severity = Diagnostic::Severity::Warning,
                                    .file     = std::string(sourceFile),
                                    .line     = sourceLine,
                                    .message  = "Hotkey interference found and may not be matched: '" + hotkey + "' (from '" + std::string(hotkeyString) + "').",
                                });
                            }
                        } else {
                            ++runLen;
                        }

                        const size_t newIdx = outResult.hotkeys.size();
                        outResult.hotkeys.push_back(std::move(hk));
                        index.add(newIdx, outResult.hotkeys[newIdx].chain);
                    }
                } else {
                    flushCycleRun(outResult.hotkeys, runStartIdx, runLen);
                    runStartIdx = outResult.hotkeys.size();
                    runLen      = 0;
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

            flushCycleRun(outResult.hotkeys, runStartIdx, runLen);

            if (!cmConst && cmOk && command.empty()) {
                outResult.diagnostics.push_back(Diagnostic{
                    .severity = Diagnostic::Severity::Warning,
                    .file     = std::string(sourceFile),
                    .line     = sourceLine,
                    .message  = "Empty expanded command element stopped rule expansion for '" + std::string(hotkeyString) + "'.",
                });
            } else if (!hkConst && !cmConst && (hkOk != cmOk) && expansions < kMaxRuleExpansions && outResult.hotkeys.size() < kMaxTotalHotkeys) {
                outResult.diagnostics.push_back(Diagnostic{
                    .severity = Diagnostic::Severity::Warning,
                    .file     = std::string(sourceFile),
                    .line     = sourceLine,
                    .message  = "Mismatched brace sequence counts between hotkey and command for '" + std::string(hotkeyString) + "'.",
                });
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
            spec.modeSwitch = true;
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
        while (out.size() < kMaxRuleExpansions && renderNext(chunks, cur)) {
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

    bool parseChainString(std::string_view chainStr, const IXkbLookup& xkb, Chain& outChain, std::string& outError,
                          std::vector<std::string>* outWarnings) {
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

            size_t keysymCount = 0;
            size_t buttonCount = 0;
            size_t innerPos    = getToken(nameTok, nullptr, chordTok, 0, kSymSep);
            while (!nameTok.empty()) {
                size_t offset     = 0;
                bool   tokReplay  = false;
                bool   tokRelease = false;
                // Accept documented `~@` as well as `@~` per token (matching baskerville/sxhkd).
                for (int pass = 0; pass < 2 && offset < nameTok.size(); ++pass) {
                    if (nameTok[offset] == kReplayPrefix && !tokReplay) {
                        tokReplay         = true;
                        chord.replayEvent = true;
                        ++offset;
                    } else if (nameTok[offset] == kReleasePrefix && !tokRelease) {
                        tokRelease      = true;
                        chord.eventType = EventType::KeyRelease;
                        ++offset;
                    } else {
                        break;
                    }
                }

                const std::string_view nm = std::string_view(nameTok).substr(offset);
                if (parseModifierName(nm, chord.modSpec)) {
                    // Modifier recorded.
                } else if (parseKeysymName(nm, chord.rawKeysym)) {
                    ++keysymCount;
                } else if (parseButtonName(nm, chord.rawButton)) {
                    ++buttonCount;
                } else {
                    outError = "Unknown keysym name: '" + std::string(nm) + "'";
                    return false;
                }

                innerPos = getToken(nameTok, nullptr, chordTok, innerPos, kSymSep);
            }

            if (outWarnings) {
                if (keysymCount > 1)
                    outWarnings->push_back("Multiple keysyms specified in single chord (only last takes effect)");
                if (buttonCount > 1)
                    outWarnings->push_back("Multiple buttons specified in single chord (only last takes effect)");
                if (keysymCount > 0 && buttonCount > 0)
                    outWarnings->push_back("Both keysym and mouse button specified in single chord (button overrides keysym)");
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
            if (outWarnings && (chord.resolvedModfield & kModAny) == 0 && (chord.resolvedModfield & xkb.lockField()) != 0) {
                outWarnings->push_back("Explicit lock modifier (lock/mod2) is ignored at runtime and cannot match");
            }

            chord.variants = xkb.expandChord(chord);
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

        // Trailing ':' on the final chord has no following chord to lock; ':' before a non-penultimate
        // chord (e.g. `a : b ; c`) is unmatchable in baskerville/sxhkd semantics.
        if (outChain.chords.back().lockChain) {
            outChain.chords.back().lockChain = false;
            if (outWarnings)
                outWarnings->push_back("Trailing ':' without a following chord has no effect");
        }
        if (outWarnings && outChain.chords.size() >= 3) {
            for (size_t i = 0; i + 2 < outChain.chords.size(); ++i) {
                if (outChain.chords[i].lockChain)
                    outWarnings->push_back("Lock operator ':' before a non-final chord cannot advance past intermediate chords");
            }
        }
        return true;
    }

    void parseConfigString(std::string_view content, std::string_view sourceName, const IXkbLookup& xkb, ParseResult& outResult) {
        if (content.find('\0') != std::string_view::npos) {
            outResult.diagnostics.push_back(Diagnostic{
                .severity = Diagnostic::Severity::Error,
                .file     = std::string(sourceName),
                .line     = 0,
                .message  = "Configuration file contains embedded NUL byte(s).",
            });
            return;
        }

        // Strip UTF-8 BOM if present so line 1 is not misclassified as a command line.
        if (content.size() >= 3 && static_cast<unsigned char>(content[0]) == 0xEFu && static_cast<unsigned char>(content[1]) == 0xBBu &&
            static_cast<unsigned char>(content[2]) == 0xBFu) {
            content.remove_prefix(3);
        }

        InterferenceIndex index;
        index.seed(outResult.hotkeys);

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

            const unsigned char    first   = static_cast<unsigned char>(line[0]);
            const std::string_view trimmed = trimGraph(line);
            if (trimmed.empty())
                continue;

            const bool             isPartial = (trimmed.back() == kPartialLine);
            const std::string_view piece     = isPartial ? trimmed.substr(0, trimmed.size() - 1) : trimmed;

            if (chainCont || !isAsciiSpace(first)) {
                if (!chainCont) {
                    chainBuf.clear();
                    hotkeyLineNo = lineNo;
                } else if (!chainBuf.empty() && !piece.empty() && !isAsciiSpace(static_cast<unsigned char>(chainBuf.back())) &&
                           !isAsciiSpace(static_cast<unsigned char>(piece.front()))) {
                    chainBuf.push_back(' ');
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
                    processHotkeyEntry(chainBuf, cmdBuf, sourceName, hotkeyLineNo > 0 ? hotkeyLineNo : lineNo, xkb, outResult, index);
                    chainBuf.clear();
                    cmdBuf.clear();
                    chainCont = false;
                }
            }
        }
    }

    bool parseConfigFile(const std::string& path, const IXkbLookup& xkb, ParseResult& outResult) {
        const int fd = open(path.c_str(), O_RDONLY | O_NONBLOCK | O_CLOEXEC);
        if (fd < 0) {
            outResult.fileOpenError = true;
            outResult.diagnostics.push_back(Diagnostic{
                .severity = Diagnostic::Severity::Error,
                .file     = path,
                .line     = 0,
                .message  = "Can't open configuration file: '" + path + "'.",
            });
            return false;
        }

        struct stat st{};
        if (fstat(fd, &st) != 0 || !S_ISREG(st.st_mode)) {
            close(fd);
            outResult.fileOpenError = true;
            outResult.diagnostics.push_back(Diagnostic{
                .severity = Diagnostic::Severity::Error,
                .file     = path,
                .line     = 0,
                .message  = "Configuration path is not a regular file: '" + path + "'.",
            });
            return false;
        }

        if (st.st_size < 0 || static_cast<uint64_t>(st.st_size) > kMaxConfigFileBytes) {
            close(fd);
            outResult.fileOpenError = true;
            outResult.diagnostics.push_back(Diagnostic{
                .severity = Diagnostic::Severity::Error,
                .file     = path,
                .line     = 0,
                .message  = "Configuration file exceeds maximum size (" + std::to_string(kMaxConfigFileBytes) + " bytes): '" + path + "'.",
            });
            return false;
        }

        std::string content;
        content.reserve(static_cast<size_t>(st.st_size));
        char buf[8192];
        while (true) {
            const ssize_t n = read(fd, buf, sizeof(buf));
            if (n > 0) {
                if (content.size() + static_cast<size_t>(n) > kMaxConfigFileBytes) {
                    close(fd);
                    outResult.fileOpenError = true;
                    outResult.diagnostics.push_back(Diagnostic{
                        .severity = Diagnostic::Severity::Error,
                        .file     = path,
                        .line     = 0,
                        .message  = "Configuration file exceeded maximum size while reading: '" + path + "'.",
                    });
                    return false;
                }
                content.append(buf, static_cast<size_t>(n));
                continue;
            }
            if (n == 0)
                break;
            if (errno == EINTR)
                continue;
            close(fd);
            outResult.fileOpenError = true;
            outResult.diagnostics.push_back(Diagnostic{
                .severity = Diagnostic::Severity::Error,
                .file     = path,
                .line     = 0,
                .message  = "Failed reading configuration file: '" + path + "'.",
            });
            return false;
        }
        close(fd);

        parseConfigString(content, path, xkb, outResult);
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
