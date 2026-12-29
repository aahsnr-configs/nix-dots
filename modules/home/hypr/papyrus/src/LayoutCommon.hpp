#pragma once

#include "State.hpp"

#include <algorithm>
#include <cmath>
#include <cstdint>
#include <string>
#include <unordered_map>
#include <vector>

namespace __attribute__((visibility("hidden"))) Papyrus {
    namespace LayoutCommon {

    inline PHLWORKSPACE ownerWorkspace(const WP<Layout::CAlgorithm>& parentRef) {
        const auto parent = parentRef.lock();
        const auto space  = parent ? parent->space() : nullptr;
        return space ? space->workspace() : nullptr;
    }

    inline SRect workAreaRect(const WP<Layout::CAlgorithm>& parentRef) {
        const auto parent = parentRef.lock();
        const auto space  = parent ? parent->space() : nullptr;
        if (!space)
            return {0.0, 0.0, 1920.0, 1080.0};
        const CBox& box = space->workArea();
        return {box.x, box.y, box.width, box.height};
    }

    inline Config::CCssGapData currentGapsData(const PHLWORKSPACE& ws, double fallbackGaps) {
        if (ws) {
            if (const auto rule = Config::workspaceRuleMgr()->getWorkspaceRuleFor(ws); rule && rule->m_gapsIn.has_value())
                return *rule->m_gapsIn;
        }
        static auto PGAPSINDATA = CConfigValue<Config::IComplexConfigValue>("general:gaps_in");
        if (auto* const ptr = sc<Config::CCssGapData*>(PGAPSINDATA.ptr()))
            return *ptr;
        return Config::CCssGapData(static_cast<int64_t>(std::llround(fallbackGaps)));
    }

    inline SGaps toModelGaps(const Config::CCssGapData& g) {
        return SGaps{
            std::max(0.0, static_cast<double>(g.m_left)),
            std::max(0.0, static_cast<double>(g.m_top)),
            std::max(0.0, static_cast<double>(g.m_right)),
            std::max(0.0, static_cast<double>(g.m_bottom)),
        };
    }

    inline uint64_t targetId(const SP<Layout::ITarget>& t) {
        if (!t)
            return 0;
        const auto w = t->window();
        return w ? w->metadata().stableID() : 0;
    }

    inline bool hasCoveringFullscreen(const PHLWORKSPACE& ws) {
        if (!ws)
            return false;
        if (const auto fsWin = Fullscreen::controller()->getFullscreenWindow(ws, true); fsWin && !Fullscreen::controller()->layoutManagedFS(fsWin)) {
            setWindowManagedHidden(fsWin, false);
            return true;
        }
        return false;
    }

    inline void focusWindowById(const std::unordered_map<uint64_t, WP<Layout::ITarget>>& targets, uint64_t sid, bool warp = false) {
        PHLWINDOW targetW = nullptr;
        if (auto it = targets.find(sid); it != targets.end()) {
            if (auto t = it->second.lock())
                targetW = t->window();
        }
        if (!targetW)
            targetW = findWindowByStableId(sid);
        if (!targetW)
            return;

        setWindowManagedHidden(targetW, false);
        Desktop::focusState()->fullWindowFocus(targetW, Desktop::FOCUS_REASON_KEYBIND);
        if (warp)
            warpCursorToWindow(targetW, true);
    }

    inline std::vector<uint64_t> purgeTargetAndExpired(std::unordered_map<uint64_t, WP<Layout::ITarget>>& targets, const SP<Layout::ITarget>& target) {
        std::vector<uint64_t> removed;
        for (auto it = targets.begin(); it != targets.end();) {
            const auto locked = it->second.lock();
            if (!locked || locked == target) {
                removed.push_back(it->first);
                it = targets.erase(it);
            } else {
                ++it;
            }
        }
        return removed;
    }

    template <typename AlgoT, typename OwnMapT, typename OppositeMapT>
    inline bool ensureRegistered(AlgoT* self, const PHLWORKSPACE& ws, PHLWORKSPACEREF& registeredWs, OwnMapT& ownMap, OppositeMapT& oppositeMap) {
        if (!ws)
            return false;
        const PHLWORKSPACEREF ref(ws);
        if (hasWeakRef(registeredWs) && registeredWs == ref)
            return false;
        if (hasWeakRef(registeredWs)) {
            if (auto it = ownMap.find(registeredWs); it != ownMap.end() && it->second == self)
                ownMap.erase(it);
        }
        oppositeMap.erase(ref);
        registeredWs = ref;
        ownMap[ref]  = self;
        return true;
    }

    template <typename AlgoT, typename OwnMapT>
    inline void unregisterAlgo(AlgoT* self, PHLWORKSPACEREF& registeredWs, OwnMapT& ownMap) {
        if (hasWeakRef(registeredWs)) {
            if (auto it = ownMap.find(registeredWs); it != ownMap.end() && it->second == self)
                ownMap.erase(it);
            registeredWs.reset();
        }
    }

    inline std::string dirToString(Math::eDirection d) {
        switch (d) {
            case Math::DIRECTION_LEFT: return "l";
            case Math::DIRECTION_RIGHT: return "r";
            case Math::DIRECTION_UP: return "u";
            case Math::DIRECTION_DOWN: return "d";
            default: return "";
        }
    }

    } // namespace LayoutCommon
} // namespace Papyrus
