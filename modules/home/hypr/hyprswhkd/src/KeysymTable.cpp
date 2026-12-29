#include "KeysymTable.hpp"

#include <xkbcommon/xkbcommon-keysyms.h>

#include <charconv>
#include <string>
#include <unordered_map>

namespace HyprSwhkd {

    namespace {
        // Legacy X11 aliases present in baskerville/sxhkd's nks_dict[] that may not be
        // resolved uniformly across all libxkbcommon builds.
        const std::unordered_map<std::string_view, xkb_keysym_t>& legacyKeysymAliases() {
            static const std::unordered_map<std::string_view, xkb_keysym_t> kAliases = {
                {"VoidSymbol", 0xffffffu},
                {"Prior", XKB_KEY_Prior},
                {"Page_Up", XKB_KEY_Page_Up},
                {"Next", XKB_KEY_Next},
                {"Page_Down", XKB_KEY_Page_Down},
                {"KP_Prior", XKB_KEY_KP_Prior},
                {"KP_Page_Up", XKB_KEY_KP_Page_Up},
                {"KP_Next", XKB_KEY_KP_Next},
                {"KP_Page_Down", XKB_KEY_KP_Page_Down},
                {"quoteright", XKB_KEY_quoteright},
                {"quoteleft", XKB_KEY_quoteleft},
                {"script_switch", XKB_KEY_Mode_switch},
                {"ISO_Group_Shift", XKB_KEY_Mode_switch},
                {"Henkan", XKB_KEY_Henkan},
                {"Henkan_Mode", XKB_KEY_Henkan_Mode},
                {"dead_perispomeni", XKB_KEY_dead_tilde},
                {"dead_psili", XKB_KEY_dead_abovecomma},
                {"dead_dasia", XKB_KEY_dead_abovereversedcomma},
                {"L1", XKB_KEY_L1},
                {"L2", XKB_KEY_L2},
                {"L3", XKB_KEY_L3},
                {"L4", XKB_KEY_L4},
                {"L5", XKB_KEY_L5},
                {"L6", XKB_KEY_L6},
                {"L7", XKB_KEY_L7},
                {"L8", XKB_KEY_L8},
                {"L9", XKB_KEY_L9},
                {"L10", XKB_KEY_L10},
                {"R1", XKB_KEY_R1},
                {"R2", XKB_KEY_R2},
                {"R3", XKB_KEY_R3},
                {"R4", XKB_KEY_R4},
                {"R5", XKB_KEY_R5},
                {"R6", XKB_KEY_R6},
                {"R7", XKB_KEY_R7},
                {"R8", XKB_KEY_R8},
                {"R9", XKB_KEY_R9},
                {"R10", XKB_KEY_R10},
                {"R11", XKB_KEY_R11},
                {"R12", XKB_KEY_R12},
                {"R13", XKB_KEY_R13},
                {"R14", XKB_KEY_R14},
                {"R15", XKB_KEY_R15},
            };
            return kAliases;
        }

        constexpr uint32_t kBtnLeft    = 272; // BTN_LEFT
        constexpr uint32_t kBtnRight   = 273; // BTN_RIGHT
        constexpr uint32_t kBtnMiddle  = 274; // BTN_MIDDLE
        constexpr uint32_t kBtnSide    = 275; // BTN_SIDE
        constexpr uint32_t kBtnExtra   = 276; // BTN_EXTRA
        constexpr uint32_t kBtnForward = 277; // BTN_FORWARD
        constexpr uint32_t kBtnBack    = 278; // BTN_BACK
        constexpr uint32_t kBtnTask    = 279; // BTN_TASK
    } // namespace

    bool parseKeysymName(std::string_view name, xkb_keysym_t& out) {
        if (name.empty() || name.find('\0') != std::string_view::npos)
            return false;

        if (const auto& aliases = legacyKeysymAliases(); aliases.contains(name)) {
            out = aliases.at(name);
            return true;
        }

        // Exact case-sensitive lookup matching baskerville/sxhkd's parse_keysym().
        const std::string nullTerminated(name);
        const xkb_keysym_t sym = xkb_keysym_from_name(nullTerminated.c_str(), XKB_KEYSYM_NO_FLAGS);
        if (sym != XKB_KEY_NoSymbol) {
            out = sym;
            return true;
        }
        return false;
    }

    bool parseButtonName(std::string_view name, uint8_t& outButton) {
        constexpr std::string_view kPrefix = "button";
        if (!name.starts_with(kPrefix) || name.size() == kPrefix.size())
            return false;

        const std::string_view numPart = name.substr(kPrefix.size());
        unsigned int           val     = 0;
        const auto [ptr, ec]           = std::from_chars(numPart.data(), numPart.data() + numPart.size(), val);
        if (ec != std::errc{} || ptr != numPart.data() + numPart.size())
            return false;
        if (val < 1 || val > 24)
            return false;

        outButton = static_cast<uint8_t>(val);
        return true;
    }

    std::optional<uint8_t> evdevButtonToX11(uint32_t evdevButton) {
        switch (evdevButton) {
            case kBtnLeft: return 1;
            case kBtnMiddle: return 2;
            case kBtnRight: return 3;
            case kBtnSide: return 8;
            case kBtnExtra: return 9;
            case kBtnForward: return 10;
            case kBtnBack: return 11;
            case kBtnTask: return 12;
            default: break;
        }
        if (evdevButton > kBtnTask && evdevButton <= kBtnTask + 12) {
            return static_cast<uint8_t>(12 + (evdevButton - kBtnTask));
        }
        return std::nullopt;
    }

    std::optional<uint32_t> x11ButtonToEvdev(uint8_t x11Button) {
        switch (x11Button) {
            case 1: return kBtnLeft;
            case 2: return kBtnMiddle;
            case 3: return kBtnRight;
            case 8: return kBtnSide;
            case 9: return kBtnExtra;
            case 10: return kBtnForward;
            case 11: return kBtnBack;
            case 12: return kBtnTask;
            default: break;
        }
        if (x11Button >= 13 && x11Button <= 24) {
            return kBtnTask + static_cast<uint32_t>(x11Button - 12);
        }
        return std::nullopt;
    }

    uint8_t axisDirectionToX11Button(bool horizontal, bool positiveDelta) {
        if (!horizontal)
            return positiveDelta ? 5 : 4;
        return positiveDelta ? 7 : 6;
    }

} // namespace HyprSwhkd
