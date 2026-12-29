#include "XkbResolver.hpp"

#include <xkbcommon/xkbcommon-keysyms.h>

#include <algorithm>
#include <bit>

namespace HyprSwhkd {

    namespace {
        constexpr std::array<const char*, 8> kXkbModNames = {
            XKB_MOD_NAME_SHIFT,
            XKB_MOD_NAME_CAPS,
            XKB_MOD_NAME_CTRL,
            XKB_MOD_NAME_ALT,
            XKB_MOD_NAME_NUM,
            "Mod3",
            XKB_MOD_NAME_LOGO,
            "Mod5",
        };
    } // namespace

    CXkbKeymapLookup::CXkbKeymapLookup(xkb_keymap* keymap, xkb_layout_index_t layout)
        : m_keymap(keymap ? xkb_keymap_ref(keymap) : nullptr), m_layout(layout) {
        m_modIndices.fill(XKB_MOD_INVALID);
        if (m_keymap) {
            const xkb_layout_index_t numLayouts = xkb_keymap_num_layouts(m_keymap);
            if (numLayouts == 0 || m_layout >= numLayouts)
                m_layout = 0;
            initCaches();
        }
    }

    CXkbKeymapLookup::~CXkbKeymapLookup() {
        if (m_keymap) {
            xkb_keymap_unref(m_keymap);
            m_keymap = nullptr;
        }
    }

    CXkbKeymapLookup::CXkbKeymapLookup(CXkbKeymapLookup&& other) noexcept
        : m_keymap(other.m_keymap), m_layout(other.m_layout), m_modIndices(other.m_modIndices), m_keycodeMods(std::move(other.m_keycodeMods)),
          m_altMask(other.m_altMask), m_superMask(other.m_superMask), m_hyperMask(other.m_hyperMask), m_metaMask(other.m_metaMask),
          m_modeSwitchMask(other.m_modeSwitchMask), m_lockField(other.m_lockField) {
        other.m_keymap = nullptr;
    }

    CXkbKeymapLookup& CXkbKeymapLookup::operator=(CXkbKeymapLookup&& other) noexcept {
        if (this != &other) {
            if (m_keymap)
                xkb_keymap_unref(m_keymap);
            m_keymap         = other.m_keymap;
            other.m_keymap   = nullptr;
            m_layout         = other.m_layout;
            m_modIndices     = other.m_modIndices;
            m_keycodeMods    = std::move(other.m_keycodeMods);
            m_altMask        = other.m_altMask;
            m_superMask      = other.m_superMask;
            m_hyperMask      = other.m_hyperMask;
            m_metaMask       = other.m_metaMask;
            m_modeSwitchMask = other.m_modeSwitchMask;
            m_lockField      = other.m_lockField;
        }
        return *this;
    }

    CXkbKeymapLookup CXkbKeymapLookup::createFromRuleNames(const char* layout, const char* variant, const char* options) {
        xkb_context* ctx = xkb_context_new(XKB_CONTEXT_NO_FLAGS);
        if (!ctx)
            return CXkbKeymapLookup(nullptr, 0);

        xkb_rule_names rules{};
        rules.layout  = (layout && *layout) ? layout : "us";
        rules.variant = (variant && *variant) ? variant : "";
        rules.options = (options && *options) ? options : "";

        xkb_keymap* km = xkb_keymap_new_from_names(ctx, &rules, XKB_KEYMAP_COMPILE_NO_FLAGS);
        CXkbKeymapLookup lookup(km, 0);
        if (km)
            xkb_keymap_unref(km);
        xkb_context_unref(ctx);
        return lookup;
    }

    uint16_t CXkbKeymapLookup::mapXkbModsToBitfield(xkb_mod_mask_t xkbMask) const {
        uint16_t out = kModNone;
        for (size_t i = 0; i < m_modIndices.size(); ++i) {
            if (m_modIndices[i] != XKB_MOD_INVALID && m_modIndices[i] < 32u && (xkbMask & (1u << m_modIndices[i])) != 0)
                out |= static_cast<uint16_t>(1u << i);
        }
        return out;
    }

    void CXkbKeymapLookup::initCaches() {
        for (size_t i = 0; i < kXkbModNames.size(); ++i) {
            m_modIndices[i] = xkb_keymap_mod_get_index(m_keymap, kXkbModNames[i]);
        }

        const xkb_keycode_t minKc = xkb_keymap_min_keycode(m_keymap);
        const xkb_keycode_t maxKc = xkb_keymap_max_keycode(m_keymap);

        // Determine exact modifier mask triggered by each keycode on active layout m_layout.
        if (xkb_state* st = xkb_state_new(m_keymap)) {
            for (uint32_t kc = minKc; kc <= maxKc; ++kc) {
                if (!xkb_keymap_key_get_name(m_keymap, kc))
                    continue;
                xkb_state_update_mask(st, 0, 0, 0, 0, 0, m_layout);
                xkb_state_update_key(st, kc, XKB_KEY_DOWN);
                const xkb_mod_mask_t mask =
                    xkb_state_serialize_mods(st, static_cast<xkb_state_component>(XKB_STATE_MODS_DEPRESSED | XKB_STATE_MODS_LATCHED | XKB_STATE_MODS_LOCKED));

                const uint16_t bits = mapXkbModsToBitfield(mask);
                if (bits != kModNone)
                    m_keycodeMods[kc] = bits;
            }
            xkb_state_unref(st);
        }

        const uint16_t alt        = static_cast<uint16_t>(modfieldFromKeysym(XKB_KEY_Alt_L) | modfieldFromKeysym(XKB_KEY_Alt_R));
        const uint16_t super      = static_cast<uint16_t>(modfieldFromKeysym(XKB_KEY_Super_L) | modfieldFromKeysym(XKB_KEY_Super_R));
        const uint16_t hyper      = static_cast<uint16_t>(modfieldFromKeysym(XKB_KEY_Hyper_L) | modfieldFromKeysym(XKB_KEY_Hyper_R));
        const uint16_t meta       = static_cast<uint16_t>(modfieldFromKeysym(XKB_KEY_Meta_L) | modfieldFromKeysym(XKB_KEY_Meta_R));
        const uint16_t modeSwitch = static_cast<uint16_t>(modfieldFromKeysym(XKB_KEY_Mode_switch) | modfieldFromKeysym(XKB_KEY_ISO_Level3_Shift));

        m_altMask        = (alt != kModNone) ? alt : kMod1;
        m_superMask      = (super != kModNone) ? super : kMod4;
        m_hyperMask      = (hyper != kModNone) ? hyper : kMod3;
        m_metaMask       = (meta != kModNone) ? meta : kMod1;
        m_modeSwitchMask = (modeSwitch != kModNone) ? modeSwitch : kMod5;

        const uint16_t numLock    = modfieldFromKeysym(XKB_KEY_Num_Lock);
        const uint16_t scrollLock = modfieldFromKeysym(XKB_KEY_Scroll_Lock);
        m_lockField               = static_cast<uint16_t>(kModLock | numLock | scrollLock);
    }

    uint16_t CXkbKeymapLookup::modfieldFromKeysym(xkb_keysym_t sym) const {
        if (!m_keymap || sym == XKB_KEY_NoSymbol)
            return kModNone;

        uint16_t out = kModNone;
        for (const auto& [kc, modBits] : m_keycodeMods) {
            const xkb_level_index_t numLevels = std::min<xkb_level_index_t>(4, xkb_keymap_num_levels_for_key(m_keymap, kc, m_layout));
            for (xkb_level_index_t lvl = 0; lvl < numLevels; ++lvl) {
                const xkb_keysym_t* syms  = nullptr;
                const int           count = xkb_keymap_key_get_syms_by_level(m_keymap, kc, m_layout, lvl, &syms);
                for (int i = 0; i < count; ++i) {
                    if (syms[i] == sym) {
                        out |= modBits;
                        break;
                    }
                }
            }
        }
        return out;
    }

    uint16_t CXkbKeymapLookup::lockField() const {
        return m_lockField;
    }

    uint16_t CXkbKeymapLookup::resolveModifierSpec(const ModifierSpec& spec) const {
        uint16_t out = spec.staticMask;
        if (spec.alt)
            out |= m_altMask;
        if (spec.super)
            out |= m_superMask;
        if (spec.hyper)
            out |= m_hyperMask;
        if (spec.meta)
            out |= m_metaMask;
        if (spec.modeSwitch)
            out |= m_modeSwitchMask;
        return out;
    }

    uint16_t CXkbKeymapLookup::modfieldFromKeycode(uint32_t xkbKeycode) const {
        const auto it = m_keycodeMods.find(xkbKeycode);
        return (it != m_keycodeMods.end()) ? it->second : kModNone;
    }

    xkb_keysym_t CXkbKeymapLookup::baseKeysymForKeycode(uint32_t xkbKeycode) const {
        if (!m_keymap)
            return XKB_KEY_NoSymbol;
        const xkb_keysym_t* syms  = nullptr;
        const int           count = xkb_keymap_key_get_syms_by_level(m_keymap, xkbKeycode, m_layout, 0, &syms);
        if (count > 0 && syms != nullptr)
            return syms[0];
        return XKB_KEY_NoSymbol;
    }

    std::vector<ChordVariant> CXkbKeymapLookup::expandChord(const Chord& chord) const {
        std::vector<ChordVariant> result;
        const uint16_t            modfield = resolveModifierSpec(chord.modSpec);

        if (chord.rawButton != 0) {
            result.push_back(ChordVariant{
                .keysym      = XKB_KEY_NoSymbol,
                .button      = chord.rawButton,
                .modfield    = modfield,
                .eventType   = chord.eventType,
                .replayEvent = chord.replayEvent,
                .lockChain   = chord.lockChain,
            });
            return result;
        }

        if (chord.rawKeysym == XKB_KEY_NoSymbol)
            return result;

        if (m_keymap) {
            const xkb_keycode_t minKc = xkb_keymap_min_keycode(m_keymap);
            const xkb_keycode_t maxKc = xkb_keymap_max_keycode(m_keymap);

            for (uint32_t kc = minKc; kc <= maxKc; ++kc) {
                const xkb_level_index_t numLevels = std::min<xkb_level_index_t>(4, xkb_keymap_num_levels_for_key(m_keymap, kc, m_layout));
                if (numLevels == 0)
                    continue;

                const xkb_keysym_t* baseSyms  = nullptr;
                const int           baseCount = xkb_keymap_key_get_syms_by_level(m_keymap, kc, m_layout, 0, &baseSyms);
                if (baseCount <= 0 || baseSyms == nullptr)
                    continue;
                const xkb_keysym_t naturalKeysym = baseSyms[0];

                for (xkb_level_index_t col = 0; col < numLevels; ++col) {
                    const xkb_keysym_t* syms  = nullptr;
                    const int           count = xkb_keymap_key_get_syms_by_level(m_keymap, kc, m_layout, col, &syms);
                    bool                found = false;
                    for (int i = 0; i < count; ++i) {
                        if (syms[i] == chord.rawKeysym) {
                            found = true;
                            break;
                        }
                    }
                    if (!found)
                        continue;

                    uint16_t implicitMod = kModNone;
                    if (col > 0) {
                        std::array<xkb_mod_mask_t, 8> levelMasks{};
                        const size_t nMasks = xkb_keymap_key_get_mods_for_level(m_keymap, kc, m_layout, col, levelMasks.data(), levelMasks.size());
                        bool         foundNonLock = false;
                        int          bestPop      = 99;
                        for (size_t mi = 0; mi < nMasks; ++mi) {
                            const uint16_t nonLock = static_cast<uint16_t>(mapXkbModsToBitfield(levelMasks[mi]) & ~m_lockField);
                            if (nonLock == kModNone)
                                continue;
                            const int pop = std::popcount(nonLock);
                            if (!foundNonLock || pop < bestPop) {
                                implicitMod  = nonLock;
                                bestPop      = pop;
                                foundNonLock = true;
                            }
                        }
                        if (!foundNonLock) {
                            implicitMod = static_cast<uint16_t>(((col & 1u) ? kModShift : 0u) | ((col & 2u) ? m_modeSwitchMask : 0u));
                        }
                    }
                    const uint16_t explicitMod = static_cast<uint16_t>(modfield | implicitMod);

                    bool duplicate = false;
                    for (const auto& existing : result) {
                        if (existing.keysym == naturalKeysym && existing.modfield == explicitMod) {
                            duplicate = true;
                            break;
                        }
                    }
                    if (!duplicate) {
                        result.push_back(ChordVariant{
                            .keysym      = naturalKeysym,
                            .button      = 0,
                            .modfield    = explicitMod,
                            .eventType   = chord.eventType,
                            .replayEvent = chord.replayEvent,
                            .lockChain   = chord.lockChain,
                        });
                    }
                    break; // Exact match to baskerville/sxhkd types.c:167
                }
            }
        }

        // Fallback when keysym is not in current physical keymap (e.g. virtual keyboard or XF86 keysym).
        if (result.empty()) {
            result.push_back(ChordVariant{
                .keysym      = chord.rawKeysym,
                .button      = 0,
                .modfield    = modfield,
                .eventType   = chord.eventType,
                .replayEvent = chord.replayEvent,
                .lockChain   = chord.lockChain,
            });
        }

        return result;
    }

    uint16_t CDefaultXkbLookup::lockField() const {
        return kModLock | kMod2;
    }

    uint16_t CDefaultXkbLookup::resolveModifierSpec(const ModifierSpec& spec) const {
        uint16_t out = spec.staticMask;
        if (spec.alt)
            out |= kMod1;
        if (spec.super)
            out |= kMod4;
        if (spec.hyper)
            out |= kMod3;
        if (spec.meta)
            out |= kMod1;
        if (spec.modeSwitch)
            out |= kMod5;
        return out;
    }

    uint16_t CDefaultXkbLookup::modfieldFromKeycode(uint32_t /*xkbKeycode*/) const {
        return kModNone;
    }

    xkb_keysym_t CDefaultXkbLookup::baseKeysymForKeycode(uint32_t /*xkbKeycode*/) const {
        return XKB_KEY_NoSymbol;
    }

    std::vector<ChordVariant> CDefaultXkbLookup::expandChord(const Chord& chord) const {
        const uint16_t modfield = resolveModifierSpec(chord.modSpec);
        return {ChordVariant{
            .keysym      = chord.rawKeysym,
            .button      = chord.rawButton,
            .modfield    = modfield,
            .eventType   = chord.eventType,
            .replayEvent = chord.replayEvent,
            .lockChain   = chord.lockChain,
        }};
    }

} // namespace HyprSwhkd
