#pragma once

#include "PapyrusModel.hpp"
#include "OverviewAnim.hpp"
#include "WorkflowCore.hpp"

#include <hyprland/src/plugins/PluginAPI.hpp>
#include <hyprland/src/plugins/HookSystem.hpp>
#include <hyprland/src/layout/algorithm/TiledAlgorithm.hpp>
#include <hyprland/src/layout/algorithm/Algorithm.hpp>
#include <hyprland/src/layout/space/Space.hpp>
#include <hyprland/src/layout/target/Target.hpp>
#include <hyprland/src/layout/target/WindowTarget.hpp>
#include <hyprland/src/layout/LayoutManager.hpp>
#include <hyprland/src/render/Renderer.hpp>
#include <hyprland/src/render/Texture.hpp>
#include <hyprland/src/render/pass/Pass.hpp>
#include <hyprland/src/render/pass/RectPassElement.hpp>
#include <hyprland/src/render/pass/RendererHintsPassElement.hpp>
#include <hyprland/src/render/pass/TexPassElement.hpp>
#include <hyprland/src/render/scene/SceneSelection.hpp>
#include <hyprland/src/desktop/view/window/Window.hpp>
#include <hyprland/src/desktop/view/window/WindowPresentation.hpp>
#include <hyprland/src/desktop/view/LayerSurface.hpp>
#include <hyprland/src/desktop/state/WindowState.hpp>
#include <hyprland/src/desktop/state/FocusState.hpp>
#include <hyprland/src/desktop/state/GlobalWindowController.hpp>
#include <hyprland/src/desktop/state/ViewState.hpp>
#include <hyprland/src/desktop/state/ViewHitTester.hpp>
#if __has_include(<hyprland/src/fullscreen/FullscreenController.hpp>)
#include <hyprland/src/fullscreen/FullscreenController.hpp>
#else
#include <hyprland/src/managers/fullscreen/FullscreenController.hpp>
#endif
#if __has_include(<hyprland/src/sessionLock/SessionLockManager.hpp>)
#include <hyprland/src/sessionLock/SessionLockManager.hpp>
#else
#include <hyprland/src/managers/SessionLockManager.hpp>
#endif
#include <hyprland/src/config/shared/complex/ComplexDataTypes.hpp>
#include <hyprland/src/config/shared/workspace/WorkspaceRuleManager.hpp>
#include <hyprland/src/output/Monitor.hpp>
#if __has_include(<hyprland/src/output/Damage.hpp>)
#include <hyprland/src/output/Damage.hpp>
#define PAPYRUS_HAS_OUTPUT_DAMAGE 1
#else
#define PAPYRUS_HAS_OUTPUT_DAMAGE 0
#endif
#include <hyprland/src/state/MonitorState.hpp>
#include <hyprland/src/state/workspace/State.hpp>
#include <hyprland/src/state/workspace/Resolver.hpp>
#include <hyprland/src/workspace/HLWorkspace.hpp>
#include <hyprland/src/debug/log/Logger.hpp>
#if __has_include(<hyprland/src/input/InputManager.hpp>)
#include <hyprland/src/input/InputManager.hpp>
#else
#include <hyprland/src/managers/input/InputManager.hpp>
#endif
#include <hyprland/src/pointer/PointerController.hpp>
#include <hyprland/src/pointer/PointerManager.hpp>
#if __has_include(<hyprland/src/seat/SeatManager.hpp>)
#include <hyprland/src/seat/SeatManager.hpp>
#else
#include <hyprland/src/managers/SeatManager.hpp>
#endif
#include <hyprland/src/event/EventBus.hpp>
#include <hyprland/src/config/values/types/BoolValue.hpp>
#include <hyprland/src/config/values/types/ColorValue.hpp>
#include <hyprland/src/config/values/types/FloatValue.hpp>
#include <hyprland/src/config/values/types/IntValue.hpp>
#include <hyprland/src/config/values/types/StringValue.hpp>

#include <xkbcommon/xkbcommon.h>

#include <chrono>
#include <cmath>
#include <cstdint>
#include <list>
#include <optional>
#include <string>
#include <unordered_map>
#include <unordered_set>
#include <vector>

#if __has_include(<hyprland/src/eventLoop/EventLoopManager.hpp>)
#define PAPYRUS_NEW_API 1
#else
#define PAPYRUS_NEW_API 0
#include <hyprland/src/devices/IKeyboard.hpp>
#include <hyprland/src/devices/IPointer.hpp>
namespace Input {
    using SKeyEvent           = IKeyboard::SKeyEvent;
    using SPointerButtonEvent = IPointer::SButtonEvent;
    using SPointerAxisEvent   = IPointer::SAxisEvent;
    inline auto& mgr() {
        return g_pInputManager;
    }
}
namespace Layout {
    inline auto& mgr() {
        return g_layoutManager;
    }
}
namespace Seat {
    inline auto& mgr() {
        return g_pSeatManager;
    }
}
namespace SessionLock {
    inline auto& mgr() {
        return g_pSessionLockManager;
    }
}
namespace Math {
    inline int SCornerRadii(float r) {
        return static_cast<int>(std::lround(r));
    }
}
namespace Render {
    inline auto& renderer() {
        return g_pHyprRenderer;
    }
    inline int borderSizeInPixels(int logicalBorder, float monScale) {
        return std::max(0, static_cast<int>(std::lround(static_cast<double>(logicalBorder) * static_cast<double>(monScale))));
    }
}
#endif

#if !PAPYRUS_HAS_OUTPUT_DAMAGE
namespace Monitor::Damage {
    inline void monitor(PHLMONITOR m) {
        if (g_pHyprRenderer)
            g_pHyprRenderer->damageMonitor(m);
    }
    inline void window(PHLWINDOW w, bool forceFull = false) {
        if (g_pHyprRenderer)
            g_pHyprRenderer->damageWindow(w, forceFull);
    }
}
#endif

namespace __attribute__((visibility("hidden"))) Papyrus {

    inline auto& hyprLogger() {
#if PAPYRUS_NEW_API
        return Log::logger();
#else
        return Log::logger;
#endif
    }

    inline PHLWORKSPACE windowPresentationWorkspace(const PHLWINDOW& w) {
        if (!w)
            return nullptr;
#if PAPYRUS_NEW_API
        return w->presentation().workspace();
#else
        return w->m_workspace;
#endif
    }

    inline bool windowOnSpecialWorkspace(const PHLWINDOW& w) {
        if (!w)
            return false;
#if PAPYRUS_NEW_API
        return w->presentation().onSpecialWorkspace();
#else
        return w->onSpecialWorkspace();
#endif
    }

    inline bool windowShouldRenderOverFullscreen(const PHLWINDOW& w) {
        if (!w)
            return false;
#if PAPYRUS_NEW_API
        return w->presentation().shouldRenderOverFullscreen();
#else
        return w->shouldRenderOverFullscreen();
#endif
    }

    inline double windowBorderExtent(const PHLWINDOW& w) {
        if (!w)
            return 0.0;
#if PAPYRUS_NEW_API
        return w->presentation().borderExtent();
#else
        return static_cast<double>(w->presentation().borderSize());
#endif
    }

    inline PHLWINDOW presentedFullscreenWindow(const PHLWORKSPACE& ws) {
        if (!Fullscreen::controller())
            return nullptr;
#if PAPYRUS_NEW_API
        return Fullscreen::controller()->getPresentedFullscreenWindow(ws);
#else
        return Fullscreen::controller()->getFullscreenWindow(ws);
#endif
    }

    inline Fullscreen::SFullscreenMode presentedFullscreenModes(const PHLWORKSPACE& ws) {
        if (!Fullscreen::controller())
            return {};
#if PAPYRUS_NEW_API
        return Fullscreen::controller()->getPresentedFullscreenModes(ws);
#else
        return Fullscreen::controller()->getFullscreenModes(ws);
#endif
    }

    inline auto& seatState() {
#if PAPYRUS_NEW_API
        return Seat::mgr()->state();
#else
        return Seat::mgr()->m_state;
#endif
    }

    class CPapyrusAlgorithm;
    class CLeftscrollAlgorithm;

    struct SWorkspaceViewState {
        bool                                  overview                = false;
        float                                 manualScale             = 1.0f;
        float                                 startScale              = 1.0f;
        float                                 targetScale             = 1.0f;
        float                                 curScale                = 1.0f;
        Vector2D                              startTranslate          = {0.0, 0.0};
        Vector2D                              targetTranslate         = {0.0, 0.0}; // monitor-local logical coords
        Vector2D                              curTranslate            = {0.0, 0.0}; // monitor-local logical coords
        std::chrono::steady_clock::time_point animStart{};
        double                                animDurationSec         = 0.125;
        bool                                  animExiting             = false;
        bool                                  firstFramePending       = false;
        bool                                  targetComputedThisFrame = false;
        bool                                  animating               = false;
    };

    struct SGridWindowRect {
        PHLWINDOWREF window;
        CBox         screenLogicalBox; // monitor-local logical coords
    };

    struct SWorkspaceTile {
        PHLWORKSPACEREF                       workspace;
        CBox                                  cardBox;    // monitor-local logical coords
        CBox                                  contentBox; // inner area minus title header
        float                                 scale     = 1.0f;
        Vector2D                              translate = {0.0, 0.0};
        std::vector<SGridWindowRect>          windows;
        std::string                           title;
        bool                                  fbDirty = true;
        std::chrono::steady_clock::time_point lastRenderTime{};
    };

    struct SWorkspaceGridState {
        bool                                  active            = false;
        MONITORID                             monitorId         = MONITOR_INVALID;
        std::vector<SWorkspaceTile>           tiles;
        int                                   hoveredTile       = -1;
        bool                                  layoutDirty       = true;
        bool                                  animating         = false;
        bool                                  firstFramePending = false;
        float                                 curScale          = 1.0f;
        float                                 curAlpha          = 1.0f;
        std::chrono::steady_clock::time_point openTime{};
    };

    enum class eJumpMode : uint8_t {
        NONE = 0,
        WINDOWS,
        TILING,
        WORKSPACES,
        FLOATING,
        TRAILMARK,
        ALL,
        TABS,
    };

    struct SJumpTarget {
        std::string     label;
        PHLWINDOWREF    window;
        PHLWORKSPACEREF workspace;
        uint64_t        tabGroupNodeId      = 0;
        size_t          tabIndex            = 0;
        Vector2D        screenCenterLogical = {0.0, 0.0};
    };

    struct SJumpState {
        bool                         active             = false;
        eJumpMode                    mode               = eJumpMode::NONE;
        MONITORID                    monitorId          = MONITOR_INVALID;
        bool                         autoOpenedOverview = false;
        bool                         autoOpenedGrid     = false;
        PHLWORKSPACEREF              originWorkspace;
        std::string                  typedPrefix;
        std::vector<SJumpTarget>     targets;
        std::unordered_set<uint32_t> swallowedKeys;
    };

    struct SPanDragState {
        bool            active    = false;
        MONITORID       monitorId = MONITOR_INVALID;
        PHLWORKSPACEREF ws;
        Vector2D        lastPos   = {0.0, 0.0};
    };

    struct SVerticalScrollState {
        bool                                  active      = false;
        bool                                  held        = false;
        int                                   dir         = 0; // -1 = Up, +1 = Down
        uint32_t                              heldKeycode = 0;
        PHLWORKSPACEREF                       ws;
        MONITORID                             monitorId   = MONITOR_INVALID;
        double                                velocityPx  = 0.0; // signed px/sec
        double                                remTargetPx = 0.0; // remaining smooth tap glide distance
        std::chrono::steady_clock::time_point lastTick{};
    };

    struct SClickTracker {
        PHLWINDOWREF                          lastWindow;
        std::chrono::steady_clock::time_point lastClickTime{};
    };

    struct STabHitResult {
        uint64_t groupNodeId = 0;
        size_t   tabIndex    = 0; // original STabSegment::childIndex in parent SNode::children
        uint64_t windowId    = 0;
    };

    struct SForwardedButtonOwner {
        PHLWINDOWREF           window;
        WP<CWLSurfaceResource> surface;
    };

    struct STextCacheEntry {
        SP<Render::ITexture>             texture;
        std::list<std::string>::iterator lruIt;
    };

    struct SConfig {
        // Scrolling & overview config
        SP<Config::Values::CFloatValue>  defaultWidth;
        SP<Config::Values::CFloatValue>  defaultHeight;
        SP<Config::Values::CStringValue> widths;
        SP<Config::Values::CStringValue> heights;
        SP<Config::Values::CBoolValue>   centerHorizIfFits;
        SP<Config::Values::CBoolValue>   centerVertIfFits;
        SP<Config::Values::CBoolValue>   maximizeIfSingle;
        SP<Config::Values::CBoolValue>   alignResetAuto;
        SP<Config::Values::CBoolValue>   cycleSizeWrap;
        SP<Config::Values::CBoolValue>   wrapFocus;
        SP<Config::Values::CFloatValue>  verticalScrollStep;
        SP<Config::Values::CFloatValue>  verticalScrollSpeed;
        SP<Config::Values::CBoolValue>   notifications;
        SP<Config::Values::CFloatValue>  padding;
        SP<Config::Values::CBoolValue>   exitOnClick;
        SP<Config::Values::CFloatValue>  animSpeed;
        SP<Config::Values::CIntValue>    animDurationMs;
        SP<Config::Values::CBoolValue>   showIndicators;
        SP<Config::Values::CStringValue> jumpKeys;
        SP<Config::Values::CStringValue> jumpFont;
        SP<Config::Values::CColorValue>  jumpBgColor;
        SP<Config::Values::CColorValue>  jumpFgColor;
        SP<Config::Values::CColorValue>  jumpBorderColor;
        SP<Config::Values::CColorValue>  indicatorColor;
        SP<Config::Values::CColorValue>  selectionColor;
        SP<Config::Values::CColorValue>  trailmarkColor;

        // Integrated hy3 tree, tab bar & autotile config
        SP<Config::Values::CIntValue>    nodeCollapsePolicy;
        SP<Config::Values::CIntValue>    groupInset;
        SP<Config::Values::CBoolValue>   tabFirstWindow;

        SP<Config::Values::CIntValue>    tabsHeight;
        SP<Config::Values::CFloatValue>  tabsWidthRatio;
        SP<Config::Values::CBoolValue>   tabsCenterBar;
        SP<Config::Values::CFloatValue>  tabsNestedWidthDecay;
        SP<Config::Values::CIntValue>    tabsPadding;
        SP<Config::Values::CIntValue>    tabsPaddingHoriz;
        SP<Config::Values::CBoolValue>   tabsPaddingOuter;
        SP<Config::Values::CIntValue>    tabsRadius;
        SP<Config::Values::CIntValue>    tabsBorderWidth;
        SP<Config::Values::CBoolValue>   tabsRenderText;
        SP<Config::Values::CBoolValue>   tabsTextCenter;
        SP<Config::Values::CStringValue> tabsTextFont;
        SP<Config::Values::CIntValue>    tabsTextHeight;
        SP<Config::Values::CIntValue>    tabsTextPadding;
        SP<Config::Values::CFloatValue>  tabsOpacity;

        SP<Config::Values::CColorValue>  tabsColActive;
        SP<Config::Values::CColorValue>  tabsColActiveBorder;
        SP<Config::Values::CColorValue>  tabsColActiveText;
        SP<Config::Values::CColorValue>  tabsColActiveAltMon;
        SP<Config::Values::CColorValue>  tabsColActiveAltMonBorder;
        SP<Config::Values::CColorValue>  tabsColActiveAltMonText;
        SP<Config::Values::CColorValue>  tabsColFocused;
        SP<Config::Values::CColorValue>  tabsColFocusedBorder;
        SP<Config::Values::CColorValue>  tabsColFocusedText;
        SP<Config::Values::CColorValue>  tabsColInactive;
        SP<Config::Values::CColorValue>  tabsColInactiveBorder;
        SP<Config::Values::CColorValue>  tabsColInactiveText;
        SP<Config::Values::CColorValue>  tabsColUrgent;
        SP<Config::Values::CColorValue>  tabsColUrgentBorder;
        SP<Config::Values::CColorValue>  tabsColUrgentText;
        SP<Config::Values::CColorValue>  tabsColLocked;
        SP<Config::Values::CColorValue>  tabsColLockedBorder;
        SP<Config::Values::CColorValue>  tabsColLockedText;
        SP<Config::Values::CStringValue> tabsColConsecutiveAccents;

        SP<Config::Values::CBoolValue>   autotileEnable;
        SP<Config::Values::CBoolValue>   autotileEphemeral;
        SP<Config::Values::CIntValue>    autotileTriggerW;
        SP<Config::Values::CIntValue>    autotileTriggerH;
        SP<Config::Values::CStringValue> autotileWorkspaces;
        SP<Config::Values::CBoolValue>   autotileScrollingRoot;

        // Integrated Niri-inspired leftscroll config
        SP<Config::Values::CFloatValue>  leftscrollDefaultWidth;
        SP<Config::Values::CFloatValue>  leftscrollMinWidth;
        SP<Config::Values::CFloatValue>  leftscrollMaxWidth;
        SP<Config::Values::CFloatValue>  leftscrollWidthStep;
        SP<Config::Values::CStringValue> leftscrollWidths;
        SP<Config::Values::CBoolValue>   leftscrollWrapFocus;
        SP<Config::Values::CIntValue>    leftscrollFallbackGaps;
    };

    struct SPluginState {
        static constexpr size_t kMaxTextCacheEntries = 256;

        HANDLE handle = nullptr;

        SConfig cfg;

        // Live CPapyrusAlgorithm & CLeftscrollAlgorithm registries keyed by control-block-safe PHLWORKSPACEREF.
        std::unordered_map<PHLWORKSPACEREF, CPapyrusAlgorithm*>    algos;
        std::unordered_set<CPapyrusAlgorithm*>                     liveAlgos;
        std::unordered_map<PHLWORKSPACEREF, CLeftscrollAlgorithm*> leftscrollAlgos;
        std::unordered_set<CLeftscrollAlgorithm*>                  liveLeftscrollAlgos;

        // Per-workspace GPU overview/scale state keyed by PHLWORKSPACEREF.
        std::unordered_map<PHLWORKSPACEREF, SWorkspaceViewState> workspaces;

        // Per-window content scale and Papyrus-owned hidden state keyed by stableID().
        std::unordered_map<uint64_t, float> windowScales;
        std::unordered_set<uint64_t>        managedHiddenWindows;

        // Cross-workspace trails, trailmarks, and selections.
        CWorkflowCore workflow;
        bool          suppressFocusRingPush = false;

        // Interactive modes & pointer button/axis tracking.
        SWorkspaceGridState                                  grid;
        SJumpState                                           jump;
        SPanDragState                                        pan;
        SVerticalScrollState                                 vscroll;
        std::string                                          activeSubmap;
        SClickTracker                                        clickTracker;
        std::unordered_set<uint32_t>                         swallowedButtons;
        std::unordered_map<uint32_t, SForwardedButtonOwner>  forwardedButtonOwners;
        double                                               tabScrollAccum   = 0.0;
        uint64_t                                             tabScrollGroupId = 0;

        // Post-exit swapchain cleanup countdown & VFR dirty flag per monitor.
        std::unordered_map<MONITORID, int>  cleanupFrames;
        std::unordered_map<MONITORID, bool> monitorDirty;

        // Reusable per-tile offscreen FBO pool for Multi-Workspace Grid (hardware card clipping).
        std::vector<SP<Render::IFramebuffer>> gridTileFBs;

        // Bounded O(1) LRU text texture cache.
        std::list<std::string>                           textCacheLru;
        std::unordered_map<std::string, STextCacheEntry> textCache;

        // Cached US XKB fallback state for physical-key jump mode on non-Latin layouts.
        xkb_context* usXkbContext = nullptr;
        xkb_keymap*  usXkbKeymap  = nullptr;
        xkb_state*   usXkbState   = nullptr;

        // Render-pass re-entrancy flags (compositor rendering is single-threaded; kept off thread_local to avoid __cxa_thread_atexit / RTLD_NODELETE).
        bool            inOverviewPass = false;
        bool            inGridSubpass  = false;
        PHLWORKSPACEREF overviewWorkspace;
        PHLWORKSPACEREF gridWorkspace;

        // Function hooks.
        CFunctionHook* hkRenderWorkspaceWindows           = nullptr;
        CFunctionHook* hkRenderWorkspaceWindowsFullscreen = nullptr;
        CFunctionHook* hkShouldRenderWindow               = nullptr;
        CFunctionHook* hkSendWindowSize                   = nullptr;
        CFunctionHook* hkCalculateUVForSurface            = nullptr;
        CFunctionHook* hkWindowSubsurfaceScale            = nullptr;
        CFunctionHook* hkDamageSurface                    = nullptr;
        CFunctionHook* hkMatchesPendingResize             = nullptr;
        CFunctionHook* hkDrawTransformedWindow            = nullptr;
        CFunctionHook* hkRenderRectWithBlur               = nullptr;
        CFunctionHook* hkRenderTextureWithBlur            = nullptr;

        // Event bus listeners.
        CHyprSignalListener onRenderPreChecks;
        CHyprSignalListener onRenderStage;
        CHyprSignalListener onMouseMove;
        CHyprSignalListener onMouseButton;
        CHyprSignalListener onMouseAxis;
        CHyprSignalListener onKeyboardKey;
        CHyprSignalListener onSubmap;
        CHyprSignalListener onWindowActive;
        CHyprSignalListener onWindowDestroy;
        CHyprSignalListener onWindowClose;
        CHyprSignalListener onWorkspaceRemoved;
        CHyprSignalListener onMonitorRemoved;
        CHyprSignalListener onMonitorDestroy;
        CHyprSignalListener onConfigReloaded;

        void clearTextCache() {
            textCache.clear();
            textCacheLru.clear();
        }
    };

    extern SPluginState g_state;

    // Safe PHLWORKSPACEREF helpers (control-block identity survives referent destruction without ABA/UAF).
    inline bool hasWeakRef(const PHLWORKSPACEREF& ref) {
        return ref.impl_ != nullptr;
    }

    inline PHLWORKSPACEREF wsKey(const PHLWORKSPACE& ws) {
        return PHLWORKSPACEREF(ws);
    }

    inline void markMonitorDirty(MONITORID id) {
        if (id != MONITOR_INVALID)
            g_state.monitorDirty[id] = true;
    }

    inline void setWindowManagedHidden(const PHLWINDOW& w, bool hidden) {
        if (!w)
            return;
        const uint64_t sid = w->metadata().stableID();
        if (hidden) {
            if (!w->isHidden())
                w->setHidden(true);
            if (sid != 0)
                g_state.managedHiddenWindows.insert(sid);
        } else {
            if (w->isHidden())
                w->setHidden(false);
            if (sid != 0)
                g_state.managedHiddenWindows.erase(sid);
        }
    }

    inline Vector2D computeScaledClientSize(const Vector2D& goalSize, float scale) {
        return {
            std::max(100.0, std::round(goalSize.x / static_cast<double>(scale))),
            std::max(100.0, std::round(goalSize.y / static_cast<double>(scale))),
        };
    }

    // Shared helpers
    SModelConfig                 loadModelConfig(const PHLWORKSPACE& ws = nullptr, eWorkspaceMode mode = eWorkspaceMode::Scrolling);
    CPapyrusAlgorithm*           findAlgoForWorkspace(const PHLWORKSPACE& ws);
    CLeftscrollAlgorithm*        findLeftscrollForWorkspace(const PHLWORKSPACE& ws);
    CPapyrusAlgorithm*           activeAlgo();
    PHLWINDOW                    findWindowByStableId(uint64_t sid);
    void                         notifyUser(const std::string& text);
    float                        getContentScale(const PHLWINDOW& w);
    float                        setContentScale(const PHLWINDOW& w, const std::string& op, float value);
    bool                         isWorkspaceZoomed(const PHLWORKSPACE& ws);
    bool                         isWorkspaceCameraHeld(const PHLWORKSPACE& ws);
    bool                         isMonitorInSpecialView(const PHLMONITOR& mon);
    void                         syncWorkspaceLayout(const PHLWORKSPACE& ws);
    void                         damageMonitorById(MONITORID id);
    void                         damageActiveMonitor();
    void                         scheduleCleanupFrames(const PHLMONITOR& mon, int frames = 3);
    void                         releaseGridFramebuffers();
    void                         releaseAllForwardedButtons();
    void                         resetPanState();
    void                         resetVerticalScrollState();
    void                         triggerSmoothVerticalScrollStep(const PHLWORKSPACE& ws, bool down, bool visibleOnly = false);
    bool                         isWindowInActiveTrail(uint64_t sid);
    void                         warpCursorToPoint(const Vector2D& target, bool force = false);
    void                         warpCursorToWindow(const PHLWINDOW& w, bool force = false);
    std::optional<STabHitResult> hitTestWorkspaceTabBar(const PHLWORKSPACE& ws, const Vector2D& worldGlobalPos);
    uint64_t                     hoveredTabGroupForMonitor(const PHLMONITOR& mon);

    // Public command handlers shared by layoutMsg and Lua API.
    bool                         cmdOverview(const std::string& op, const PHLMONITOR& targetMon = nullptr);
    bool                         cmdOverviewWorkspaces(const std::string& op, const PHLMONITOR& targetMon = nullptr);
    float                        cmdScaleWorkspace(const std::string& op, float value);
    float                        cmdScaleContent(const std::string& op, float value);
    bool                         cmdJump(const std::string& mode);
    void                         cancelJump(bool restoreView);
    void                         cmdTrail(const std::string& op);
    void                         cmdTrailmark(const std::string& op);
    void                         cmdSelection(const std::string& op);
    void                         cmdSpace(const std::string& op, const std::string& slot, CPapyrusAlgorithm* targetAlgo = nullptr,
                                          CLeftscrollAlgorithm* targetLeftscroll = nullptr);
    void                         cmdFocusRing(const std::string& op, CPapyrusAlgorithm* targetAlgo = nullptr, CLeftscrollAlgorithm* targetLeftscroll = nullptr);
    void                         pruneDeadWorkflowIds();

    // Integrated hy3 tree/tab/node command handlers.
    bool                         cmdMakeGroup(const std::string& layout, bool toggle = false, eEphemeralArg ephArg = eEphemeralArg::Default,
                                              CPapyrusAlgorithm* targetAlgo = nullptr);
    bool                         cmdChangeGroup(const std::string& op, CPapyrusAlgorithm* targetAlgo = nullptr);
    bool                         cmdSetEphemeral(const std::string& arg, CPapyrusAlgorithm* targetAlgo = nullptr);
    bool                         cmdChangeFocus(const std::string& op, CPapyrusAlgorithm* targetAlgo = nullptr);
    bool                         cmdFocusTab(const std::string& dir, std::optional<int> oneBasedIndex, const std::string& mouseMode, bool wrap,
                                             CPapyrusAlgorithm* targetAlgo = nullptr);
    bool                         cmdLockTab(eTabLockOp op, CPapyrusAlgorithm* targetAlgo = nullptr);
    bool                         cmdEqualize(bool recursive, CPapyrusAlgorithm* targetAlgo = nullptr);
    bool                         cmdExpand(const std::string& op, CPapyrusAlgorithm* targetAlgo = nullptr);
    void                         cmdKillActive();
    bool                         cmdMoveToWorkspace(const std::string& wsSelector, bool follow, std::optional<bool> warpOverride);
    void                         cmdToggleFocusLayer(bool warp);
    void                         cmdWarpCursor();
    std::string                  cmdDebugNodes(CPapyrusAlgorithm* targetAlgo = nullptr);

    // Hook lifecycle.
    bool                         installRenderHooks();
    void                         removeRenderHooks();
    void                         installInputHooks();
    void                         removeInputHooks();

    // Geometry helpers shared by RenderHooks and InputHooks.
    struct SWorkspaceBounds {
        bool     valid = false;
        Vector2D minPt = {0.0, 0.0};
        Vector2D maxPt = {0.0, 0.0};
    };

    SWorkspaceBounds computeWorkspaceBoundsLocal(const PHLWORKSPACE& ws, const PHLMONITOR& mon);
    void             computeWorkspaceTargetTransform(const PHLWORKSPACE& ws, const PHLMONITOR& mon, SWorkspaceViewState& st);
    void             startWorkspaceTransformAnim(const PHLWORKSPACE& ws, const PHLMONITOR& mon, SWorkspaceViewState& st, bool exiting);
    void             markGridDirty(bool invalidateFbs = true);
    void             rebuildWorkspaceGrid(const PHLMONITOR& mon);
    void             rebuildJumpTargets(const PHLMONITOR& mon);
    void             updateJumpTargetPositions(const PHLMONITOR& mon);

} // namespace Papyrus
