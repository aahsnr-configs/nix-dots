#pragma once

#include "Types.hpp"

#include <xkbcommon/xkbcommon.h>

#include <array>
#include <cstdint>
#include <unordered_map>
#include <vector>

namespace HyprSwhkd {

    class IXkbLookup {
      public:
        virtual ~IXkbLookup() = default;

        virtual uint16_t                  lockField() const = 0;
        virtual uint16_t                  resolveModifierSpec(const ModifierSpec& spec) const = 0;
        virtual uint16_t                  modfieldFromKeycode(uint32_t xkbKeycode) const = 0;
        virtual xkb_keysym_t              baseKeysymForKeycode(uint32_t xkbKeycode) const = 0;
        virtual std::vector<ChordVariant> expandChord(const Chord& chord) const = 0;
    };

    // Real libxkbcommon-backed keymap resolver implementing hyprswhkd's exact
    // dynamic modifier resolution (Alt/Super/Hyper/Meta/NumLock/ScrollLock),
    // release-keycode modifier stripping, and col 0..3 implicit Shift/Mod5 expansion.
    class CXkbKeymapLookup final : public IXkbLookup {
      public:
        CXkbKeymapLookup(xkb_keymap* keymap, xkb_layout_index_t layout = 0);
        ~CXkbKeymapLookup() override;

        CXkbKeymapLookup(const CXkbKeymapLookup&)            = delete;
        CXkbKeymapLookup& operator=(const CXkbKeymapLookup&) = delete;
        CXkbKeymapLookup(CXkbKeymapLookup&& other) noexcept;
        CXkbKeymapLookup& operator=(CXkbKeymapLookup&& other) noexcept;

        uint16_t                  lockField() const override;
        uint16_t                  resolveModifierSpec(const ModifierSpec& spec) const override;
        uint16_t                  modfieldFromKeycode(uint32_t xkbKeycode) const override;
        xkb_keysym_t              baseKeysymForKeycode(uint32_t xkbKeycode) const override;
        std::vector<ChordVariant> expandChord(const Chord& chord) const override;

        bool               valid() const { return m_keymap != nullptr; }
        xkb_keymap*        keymap() const { return m_keymap; }
        xkb_layout_index_t layout() const { return m_layout; }

        // Creates a default US XKB lookup (useful for offline --check validation and tests).
        static CXkbKeymapLookup createFromRuleNames(const char* layout = "us", const char* variant = "", const char* options = "");

      private:
        uint16_t mapXkbModsToBitfield(xkb_mod_mask_t xkbMask) const;
        uint16_t modfieldFromKeysym(xkb_keysym_t sym) const;
        void     initCaches();

        xkb_keymap*                            m_keymap = nullptr;
        xkb_layout_index_t                     m_layout = 0;
        std::array<xkb_mod_index_t, 8>         m_modIndices{};
        std::unordered_map<uint32_t, uint16_t> m_keycodeMods;
        uint16_t                               m_altMask        = kMod1;
        uint16_t                               m_superMask      = kMod4;
        uint16_t                               m_hyperMask      = kMod3;
        uint16_t                               m_metaMask       = kMod1;
        uint16_t                               m_modeSwitchMask = kMod5;
        uint16_t                               m_lockField      = kModLock | kMod2;
    };

    // Minimal deterministic lookup with no external XKB keymap required (fallback when no keyboard is attached yet).
    class CDefaultXkbLookup final : public IXkbLookup {
      public:
        uint16_t                  lockField() const override;
        uint16_t                  resolveModifierSpec(const ModifierSpec& spec) const override;
        uint16_t                  modfieldFromKeycode(uint32_t xkbKeycode) const override;
        xkb_keysym_t              baseKeysymForKeycode(uint32_t xkbKeycode) const override;
        std::vector<ChordVariant> expandChord(const Chord& chord) const override;
    };

} // namespace HyprSwhkd
