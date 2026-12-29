#pragma once

#include <xkbcommon/xkbcommon.h>

#include <cstdint>
#include <optional>
#include <string_view>

namespace HyprSwhkd {

    // Exact hyprswhkd keysym resolution (case-sensitive XKB + legacy X11 nks_dict aliases).
    bool parseKeysymName(std::string_view name, xkb_keysym_t& out);

    // Parses "button1".."button24" (exact hyprswhkd pointer hotkey syntax).
    bool parseButtonName(std::string_view name, uint8_t& outButton);

    // Maps Linux evdev button codes (BTN_LEFT=272, etc.) to X11 button numbers (1..3, 8..24).
    std::optional<uint8_t> evdevButtonToX11(uint32_t evdevButton);

    // Maps X11 button numbers (1..3, 8..24) to Linux evdev button codes (wheel 4..7 return nullopt).
    std::optional<uint32_t> x11ButtonToEvdev(uint8_t x11Button);

    // Maps Wayland pointer axis scroll direction to X11 wheel buttons (4=up, 5=down, 6=left, 7=right).
    uint8_t axisDirectionToX11Button(bool horizontal, bool positiveDelta);

} // namespace HyprSwhkd
