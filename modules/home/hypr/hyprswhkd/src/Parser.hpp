#pragma once

#include "Types.hpp"
#include "XkbResolver.hpp"

#include <string>
#include <string_view>
#include <vector>

namespace HyprSwhkd {

    struct ParseResult {
        std::vector<Hotkey>     hotkeys;
        std::vector<Diagnostic> diagnostics;
        bool                    fileOpenError = false;
    };

    // Exact baskerville/sxhkd modifier token parser (all 15 valid modifier names).
    bool parseModifierName(std::string_view name, ModifierSpec& spec);

    // Exact baskerville/sxhkd brace/range expander helpers (exposed for unit tests).
    std::vector<std::string> expandSequenceString(std::string_view input);

    // Checks whether two hotkey chains interfere (exact port of chains_interfere in types.c).
    bool chainsInterfere(const Chain& a, const Chain& b);

    // Parses a single hotkey chain string into a Chain, expanding chord variants via xkb.
    bool parseChainString(std::string_view chainStr, const IXkbLookup& xkb, Chain& outChain, std::string& outError,
                          std::vector<std::string>* outWarnings = nullptr);

    // Parses an hyprswhkdrc string (appending into outResult to support multiple config files).
    void parseConfigString(std::string_view content, std::string_view sourceName, const IXkbLookup& xkb, ParseResult& outResult);

    // Loads and parses an hyprswhkdrc file from disk (appending into outResult).
    bool parseConfigFile(const std::string& path, const IXkbLookup& xkb, ParseResult& outResult);

    // Re-expands all chords in loaded hotkeys after an XKB keymap/layout change.
    void reexpandHotkeysForKeymap(std::vector<Hotkey>& hotkeys, const IXkbLookup& xkb);

} // namespace HyprSwhkd
