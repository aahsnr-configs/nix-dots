#include "Engine.hpp"
#include "KeysymTable.hpp"
#include "Parser.hpp"
#include "Protocol.hpp"
#include "Runner.hpp"
#include "Types.hpp"
#include "XkbResolver.hpp"

#include <hyprland/src/Compositor.hpp>
#include <hyprland/src/config/values/types/BoolValue.hpp>
#include <hyprland/src/config/values/types/IntValue.hpp>
#include <hyprland/src/config/values/types/StringValue.hpp>
#include <hyprland/src/debug/log/Logger.hpp>
#include <hyprland/src/desktop/state/FocusState.hpp>
#include <hyprland/src/desktop/state/ViewHitTester.hpp>
#include <hyprland/src/desktop/state/ViewState.hpp>
#include <hyprland/src/desktop/view/window/Window.hpp>
#include <hyprland/src/devices/IKeyboard.hpp>
#include <hyprland/src/event/EventBus.hpp>
#if __has_include(<hyprland/src/eventLoop/EventLoopManager.hpp>)
#include <hyprland/src/eventLoop/EventLoopManager.hpp>
#else
#include <hyprland/src/managers/eventLoop/EventLoopManager.hpp>
#endif
#if __has_include(<hyprland/src/eventLoop/EventLoopTimer.hpp>)
#include <hyprland/src/eventLoop/EventLoopTimer.hpp>
#else
#include <hyprland/src/managers/eventLoop/EventLoopTimer.hpp>
#endif
#if __has_include(<hyprland/src/input/InputManager.hpp>)
#include <hyprland/src/input/InputManager.hpp>
#else
#include <hyprland/src/managers/input/InputManager.hpp>
#endif
#include <hyprland/src/ipc/s1/S1.hpp>
#if __has_include(<hyprland/src/keybinds/MouseBindMode.hpp>)
#include <hyprland/src/keybinds/MouseBindMode.hpp>
#endif
#include <hyprland/src/layout/LayoutManager.hpp>
#include <hyprland/src/layout/supplementary/DragController.hpp>
#include <hyprland/src/plugins/PluginAPI.hpp>
#if __has_include(<hyprland/src/seat/SeatManager.hpp>)
#include <hyprland/src/seat/SeatManager.hpp>
#else
#include <hyprland/src/managers/SeatManager.hpp>
#endif
#if __has_include(<hyprland/src/sessionLock/SessionLockManager.hpp>)
#include <hyprland/src/sessionLock/SessionLockManager.hpp>
#else
#include <hyprland/src/managers/SessionLockManager.hpp>
#endif
#include <hyprutils/utils/ScopeGuard.hpp>

#if __has_include(<hyprland/src/eventLoop/EventLoopManager.hpp>)
#define HYPRSWHKD_NEW_API 1
#else
#define HYPRSWHKD_NEW_API 0
#include <hyprland/src/devices/IPointer.hpp>
namespace Core {
    inline auto& compositor() {
        return g_pCompositor;
    }
}
namespace EventLoop {
    using CEventLoopTimer = ::CEventLoopTimer;
    inline auto& mgr() {
        return g_pEventLoopManager;
    }
}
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
#endif

static inline auto& hyprLogger() {
#if HYPRSWHKD_NEW_API
    return Log::logger();
#else
    return Log::logger;
#endif
}

#include <wayland-server.h>

extern "C" {
#include <lauxlib.h>
#include <lua.h>
}

#include <algorithm>
#include <array>
#include <cctype>
#include <chrono>
#include <cmath>
#include <cstdint>
#include <cstring>
#include <errno.h>
#include <fcntl.h>
#include <filesystem>
#include <format>
#include <limits.h>
#include <memory>
#include <optional>
#include <stdexcept>
#include <string>
#include <string_view>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/un.h>
#include <unistd.h>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <vector>

#ifndef HYPRSWHKD_VERSION
#define HYPRSWHKD_VERSION "0.6.3"
#endif

namespace __attribute__((visibility("hidden"))) HyprSwhkdPlugin {

    using namespace HyprSwhkd;

    struct SPluginConfig {
        SP<Config::Values::CBoolValue>   enabled;
        SP<Config::Values::CStringValue> configPath;
        SP<Config::Values::CStringValue> extraConfigs;
        SP<Config::Values::CIntValue>    timeout;
        SP<Config::Values::CStringValue> abortKeysym;
        SP<Config::Values::CIntValue>    mappingCount;
        SP<Config::Values::CStringValue> statusFifo;
        SP<Config::Values::CStringValue> redirFile;
        SP<Config::Values::CStringValue> shell;
        SP<Config::Values::CStringValue> lockedKeysyms;
        SP<Config::Values::CBoolValue>   hyprctlFastPath;
        SP<Config::Values::CIntValue>    scrollEventDelayMs;
        SP<Config::Values::CBoolValue>   notifications;
    };

    constexpr size_t kMaxProxyWriteBufBytes = 256u * 1024u;
    constexpr size_t kMaxPendingSyncToProxy = 256;

    struct SPendingProxy {
        int              clientFd = -1;
        int              peerPid  = 0;
        std::string      readBuf;
        wl_event_source* source = nullptr;
    };

    struct SProxySession {
        bool                           attached        = false;
        int                            clientFd        = -1;
        int                            pid             = 0;
        std::string                    readBuf;
        std::string                    writeBuf;
        Proto::AttachPayload           config;
        bool                           syncInFlight    = false;
        uint64_t                       inFlightSyncSeq = 0;
        uint64_t                       nextSeq         = 1;
        std::deque<Proto::ExecPayload> pendingSyncToProxy;
        wl_event_source*               source = nullptr;
    };

    struct SRunnerPidfdWatch {
        pid_t            pid     = -1;
        int              pidfd   = -1;
        bool             isSync  = false;
        uint64_t         syncSeq = 0;
        wl_event_source* source  = nullptr;
    };

    struct SRepeatState {
        bool           active  = false;
        uint32_t       keycode = 0;
        xkb_keysym_t   keysym  = XKB_KEY_NoSymbol;
        WP<IKeyboard>  sourceKb;
        MatchedCommand command;
        int            rateHz = 40;
    };

    struct SAxisAccumState {
        bool                                                 lastAxis = false;
        bool                                                 lastSign = false;
        uint32_t                                             lastTime = 0;
        int64_t                                              accum    = 0;
        std::array<std::chrono::steady_clock::time_point, 4> lastFireByBtn{};
    };

    struct SPluginState {
        HANDLE        handle = nullptr;
        SPluginConfig cfg;

        CHyprswhkdEngine            engine;
        CCommandRunner              runner;
        std::unique_ptr<IXkbLookup> xkbLookup;
        bool                        usingFallbackLookup = true;
        xkb_keymap*                 cachedKeymap        = nullptr;
        xkb_layout_index_t          cachedLayout        = 0;

        int                      statusFifoFd   = -1;
        dev_t                    statusFifoDev  = 0;
        ino_t                    statusFifoIno  = 0;
        std::string              statusFifoPath;
        std::string              activeConfigPath;
        std::vector<std::string> activeExtraConfigs;
        size_t                   lastWarningCount = 0;
        size_t                   lastErrorCount   = 0;
        uint64_t                 reloadCount      = 0;
        bool                     lastCfgEnabled   = true;
        std::string              lastError;

        // Unix socket server for companion `hyprswhkd` CLI/signal proxy.
        int              listenFd = -1;
        std::string      socketPath;
        wl_event_source* listenSource = nullptr;
        SProxySession    proxy;
        SPendingProxy    pendingProxy;

        // Tracked runner pidfd watchers and pending doLater sequences (guaranteed cleanup on PLUGIN_EXIT).
        std::unordered_map<pid_t, std::unique_ptr<SRunnerPidfdWatch>> runnerWatches;
        std::unordered_set<uint64_t>                                  pendingDoLaterSeqs;

        // Input tracking & interactive drag bridge.
        std::unordered_set<uint32_t>                 swallowedKeycodes;
        std::unordered_set<uint32_t>                 swallowedButtons;
        std::unordered_set<uint32_t>                 heldEvdevButtons;
        std::unordered_map<uint32_t, WP<IKeyboard>>  pressedKeySources;
        uint32_t                                     lastPressedEvdevButton = 0;
        uint32_t                                     activeDragButton       = 0;
        bool                                         hyprSubmapActive       = false;
        SAxisAccumState                              axisState;
        SRepeatState                                 repeat;

        // EventLoop timers.
        SP<EventLoop::CEventLoopTimer> chainTimeoutTimer;
        SP<EventLoop::CEventLoopTimer> repeatTimer;
        SP<EventLoop::CEventLoopTimer> fallbackReaperTimer;

        // Hyprctl & EventBus subscriptions.
        SP<IPC::Socket1::SCommand> hyprctlCmd;
        CHyprSignalListener        onKeyboardKey;
        CHyprSignalListener        onKeyboardLayout;
        CHyprSignalListener        onMouseButton;
        CHyprSignalListener        onMouseAxis;
        CHyprSignalListener        onConfigReloaded;
        CHyprSignalListener        onSubmap;
        CHyprSignalListener        onSessionLock;
    };

    SPluginState g_state;

    namespace {
        wl_event_loop* getWlEventLoop() {
            const auto& comp = Core::compositor();
            return comp ? comp->m_wlEventLoop : nullptr;
        }

        std::string trimCopy(std::string_view sv) {
            size_t s = 0;
            while (s < sv.size() && (sv[s] == ' ' || sv[s] == '\t' || sv[s] == '\r' || sv[s] == '\n'))
                ++s;
            size_t e = sv.size();
            while (e > s && (sv[e - 1] == ' ' || sv[e - 1] == '\t' || sv[e - 1] == '\r' || sv[e - 1] == '\n'))
                --e;
            return std::string(sv.substr(s, e - s));
        }

        std::vector<std::string> splitList(std::string_view sv, char delim) {
            std::vector<std::string> out;
            size_t                   pos = 0;
            while (pos < sv.size()) {
                const size_t next = sv.find(delim, pos);
                std::string  item = trimCopy((next == std::string_view::npos) ? sv.substr(pos) : sv.substr(pos, next - pos));
                if (!item.empty())
                    out.push_back(std::move(item));
                if (next == std::string_view::npos)
                    break;
                pos = next + 1;
            }
            return out;
        }

        void notifyUser(const std::string& msg, bool isErr) {
            if (g_state.cfg.notifications && !g_state.cfg.notifications->value())
                return;
            if (!g_state.handle)
                return;
            const CHyprColor col = isErr ? CHyprColor{0.95f, 0.35f, 0.35f, 1.0f} : CHyprColor{0.54f, 0.68f, 0.96f, 1.0f};
            HyprlandAPI::addNotification(g_state.handle, "[hyprswhkd] " + msg, col, isErr ? 4500.0f : 1800.0f);
        }

        void closeStatusFifo() {
            if (g_state.statusFifoFd >= 0) {
                close(g_state.statusFifoFd);
                g_state.statusFifoFd = -1;
            }
            g_state.statusFifoDev = 0;
            g_state.statusFifoIno = 0;
            g_state.statusFifoPath.clear();
        }

        void openStatusFifo(const std::string& path) {
            if (path.empty()) {
                closeStatusFifo();
                return;
            }
            if (path == g_state.statusFifoPath && g_state.statusFifoFd >= 0) {
                struct stat curSt{};
                if (lstat(path.c_str(), &curSt) == 0 && S_ISFIFO(curSt.st_mode) && curSt.st_dev == g_state.statusFifoDev &&
                    curSt.st_ino == g_state.statusFifoIno) {
                    return;
                }
            }
            closeStatusFifo();

            const int fd = open(path.c_str(), O_RDWR | O_NONBLOCK | O_CLOEXEC | O_NOFOLLOW);
            if (fd < 0) {
                hyprLogger()->log(Log::WARN, "hyprswhkd", "[hyprswhkd] Couldn't open status fifo '{}': {}", path, strerror(errno));
                return;
            }

            struct stat st{};
            if (fstat(fd, &st) != 0 || !S_ISFIFO(st.st_mode) || st.st_uid != geteuid()) {
                hyprLogger()->log(Log::WARN, "hyprswhkd", "[hyprswhkd] Rejecting status_fifo '{}': not a user-owned FIFO", path);
                close(fd);
                return;
            }

            g_state.statusFifoFd   = fd;
            g_state.statusFifoDev  = st.st_dev;
            g_state.statusFifoIno  = st.st_ino;
            g_state.statusFifoPath = path;
        }

        void writeStatusEvents(const std::vector<StatusEvent>& events) {
            if (g_state.statusFifoFd < 0 || events.empty())
                return;
            for (const auto& ev : events) {
                std::string line = ev.formatLine();
                if (line.size() > static_cast<size_t>(PIPE_BUF)) {
                    line.resize(static_cast<size_t>(PIPE_BUF) - 1);
                    line.push_back('\n');
                }
                ssize_t rc = -1;
                do {
                    rc = write(g_state.statusFifoFd, line.data(), line.size());
                } while (rc < 0 && errno == EINTR);
            }
        }

        void disarmChainTimeout() {
            if (g_state.chainTimeoutTimer) {
                g_state.chainTimeoutTimer->updateTimeout(std::nullopt);
                if (EventLoop::mgr())
                    EventLoop::mgr()->scheduleRecalc();
            }
        }

        void armChainTimeout(int timeoutSec) {
            if (!g_state.chainTimeoutTimer)
                return;
            if (timeoutSec <= 0) {
                disarmChainTimeout();
                return;
            }
            g_state.chainTimeoutTimer->updateTimeout(std::chrono::seconds(timeoutSec));
            if (EventLoop::mgr())
                EventLoop::mgr()->scheduleRecalc();
        }

        void stopRepeat() {
            g_state.repeat.active  = false;
            g_state.repeat.keycode = 0;
            g_state.repeat.keysym  = XKB_KEY_NoSymbol;
            g_state.repeat.sourceKb.reset();
            if (g_state.repeatTimer) {
                g_state.repeatTimer->updateTimeout(std::nullopt);
                if (EventLoop::mgr())
                    EventLoop::mgr()->scheduleRecalc();
            }
        }

        void endActiveDragIfAny() {
            if (g_state.activeDragButton != 0) {
                if (Layout::mgr() && Layout::mgr()->dragController() && Layout::mgr()->dragController()->target())
                    Layout::mgr()->endDragTarget();
                g_state.activeDragButton = 0;
            }
        }

        bool isUsableKeyboard(const SP<IKeyboard>& kb) {
            if (!kb)
                return false;
            if (!kb->m_enabled || !kb->m_allowed || !kb->m_allowBinds)
                return false;
            if (kb->isVirtual() && Input::mgr() && Input::mgr()->shouldIgnoreVirtualKeyboard(kb))
                return false;
            return true;
        }

        xkb_layout_index_t safeKeyboardLayoutIndex(const SP<IKeyboard>& kb) {
            if (!kb)
                return 0;
            if (kb->m_xkbState != nullptr)
                return kb->getActiveLayoutIndex().value_or(kb->m_activeLayout);
            return kb->m_activeLayout;
        }

        SP<IKeyboard> resolveActiveKeyboard() {
            if (Seat::mgr()) {
                if (auto kb = Seat::mgr()->m_keyboard.lock(); isUsableKeyboard(kb) && kb->m_xkbKeymap)
                    return kb;
            }
            if (Input::mgr()) {
                for (const auto& kb : Input::mgr()->m_keyboards) {
                    if (isUsableKeyboard(kb) && kb->m_xkbKeymap)
                        return kb;
                }
            }
            return nullptr;
        }

        SP<IKeyboard> resolveEventKeyboard(uint32_t keycode, bool pressed) {
            if (pressed && Input::mgr()) {
                SP<IKeyboard> seatKb = Seat::mgr() ? Seat::mgr()->m_keyboard.lock() : nullptr;
                if (seatKb && seatKb->getPressed(keycode)) {
                    g_state.pressedKeySources[keycode] = seatKb;
                    return seatKb;
                }
                SP<IKeyboard> ignoredMatch;
                for (const auto& kb : Input::mgr()->m_keyboards) {
                    if (!kb || !kb->getPressed(keycode))
                        continue;
                    if (!isUsableKeyboard(kb)) {
                        ignoredMatch = kb;
                        continue;
                    }
                    g_state.pressedKeySources[keycode] = kb;
                    return kb;
                }
                if (ignoredMatch) {
                    g_state.pressedKeySources[keycode] = ignoredMatch;
                    return ignoredMatch;
                }
            } else if (!pressed) {
                if (const auto it = g_state.pressedKeySources.find(keycode); it != g_state.pressedKeySources.end()) {
                    auto kb = it->second.lock();
                    g_state.pressedKeySources.erase(it);
                    if (kb)
                        return kb;
                }
            }
            return resolveActiveKeyboard();
        }

        void ensureXkbLookupSynced(const SP<IKeyboard>& kb, bool rebuildEngineIfChanged) {
            if (!kb || !kb->m_xkbKeymap) {
                if (!g_state.xkbLookup) {
                    g_state.xkbLookup           = std::make_unique<CDefaultXkbLookup>();
                    g_state.usingFallbackLookup = true;
                }
                return;
            }

            const xkb_layout_index_t layout = safeKeyboardLayoutIndex(kb);
            if (!g_state.usingFallbackLookup && g_state.xkbLookup && g_state.cachedKeymap == kb->m_xkbKeymap && g_state.cachedLayout == layout)
                return;

            const bool upgradingFromFallback = g_state.usingFallbackLookup;
            if (!upgradingFromFallback && rebuildEngineIfChanged && g_state.engine.config().mappingCount == 0)
                return;

            g_state.xkbLookup           = std::make_unique<CXkbKeymapLookup>(kb->m_xkbKeymap, layout);
            g_state.usingFallbackLookup = false;
            g_state.cachedKeymap        = kb->m_xkbKeymap;
            g_state.cachedLayout        = layout;

            if (rebuildEngineIfChanged) {
                g_state.engine.rebuildForKeymap(*g_state.xkbLookup, /*respectMappingCount=*/!upgradingFromFallback);
            }
        }

        std::unordered_set<xkb_keysym_t> parseLockedKeysymsConfig() {
            std::unordered_set<xkb_keysym_t> out;
            if (!g_state.cfg.lockedKeysyms)
                return out;
            for (const auto& name : splitList(g_state.cfg.lockedKeysyms->value(), ',')) {
                xkb_keysym_t sym = XKB_KEY_NoSymbol;
                if (parseKeysymName(name, sym))
                    out.insert(sym);
                else
                    hyprLogger()->log(Log::WARN, "hyprswhkd", "[hyprswhkd] Ignoring unknown locked_keysyms entry '{}'", name);
            }
            return out;
        }

        bool reloadConfiguration(bool fromProxy);
        bool sendToProxy(const std::string& payload);
        void detachProxy(bool reloadDefaults, bool sendShutdownNotice = false);
        void closePendingProxy();
        void clearAllRunnerWatches();
        void cancelAllDoLater();
        void armFallbackReaperIfNeeded();
        std::string handleHyprswhkdCommand(std::string_view args);

        void startWindowDrag(eMouseBindMode mode) {
            if (SessionLock::mgr() && SessionLock::mgr()->isSessionLocked())
                return;
            if (!Input::mgr() || !Layout::mgr())
                return;
            if (Layout::mgr()->dragController() && Layout::mgr()->dragController()->target())
                return;

            const uint32_t btn = g_state.lastPressedEvdevButton;
            if (btn == 0 || !g_state.heldEvdevButtons.contains(btn))
                return;

            const Vector2D mousePos = Input::mgr()->getMouseCoordsInternal();
            PHLWINDOW      win      = nullptr;
            if (Desktop::viewState()) {
                win = Desktop::viewState()->hitTest().windowAt(mousePos,
                                                               Desktop::View::RESERVED_EXTENTS | Desktop::View::INPUT_EXTENTS | Desktop::View::ALLOW_FLOATING);
            }

            if (!win || !win->mapped() || !win->layoutTarget())
                return;

            Layout::mgr()->beginDragTarget(win->layoutTarget(), mode);
            if (Layout::mgr()->dragController() && Layout::mgr()->dragController()->target())
                g_state.activeDragButton = btn;
        }

        void dispatchCommand(const MatchedCommand& cmd) {
            const bool fastPathEnabled = !g_state.cfg.hyprctlFastPath || g_state.cfg.hyprctlFastPath->value();
            const bool hasRedir        = g_state.proxy.attached ? !g_state.proxy.config.redirFile.empty() : g_state.runner.hasRedirFile();

            // Skip fast path for synchronous `;COMMAND` entries to preserve strict FIFO ordering.
            if (!cmd.sync && fastPathEnabled && !hasRedir) {
                if (auto fp = tryParsePureHyprctlFastPath(cmd.command)) {
                    auto payload = std::move(*fp);
                    if (EventLoop::mgr()) {
                        auto           seqBox = std::make_shared<uint64_t>(0);
                        const uint64_t seq    = EventLoop::mgr()->doLater([seqBox, p = std::move(payload)]() {
                            g_state.pendingDoLaterSeqs.erase(*seqBox);
                            std::string out;
                            switch (p.kind) {
                                case FastPathKind::Eval: out = HyprlandAPI::invokeHyprctlCommand("eval", p.payload); break;
                                case FastPathKind::HyprswhkdInternal: out = handleHyprswhkdCommand(p.payload); break;
                                case FastPathKind::Dispatch: out = HyprlandAPI::invokeHyprctlCommand("dispatch", p.payload); break;
                            }
                            if (!out.empty() && out != "ok" && out != "grabbed" && out != "ungrabbed" && out[0] != '{' && out[0] != '[')
                                hyprLogger()->log(Log::WARN, "hyprswhkd", "[hyprswhkd] fast-path hyprctl returned: {}", out);
                        });
                        *seqBox = seq;
                        g_state.pendingDoLaterSeqs.insert(seq);
                    }
                    return;
                }
            }

            if (g_state.proxy.attached && g_state.proxy.clientFd >= 0) {
                const uint64_t     seq = g_state.proxy.nextSeq++;
                Proto::ExecPayload ep{.seq = seq, .command = cmd.command, .sync = cmd.sync};
                if (cmd.sync && g_state.proxy.syncInFlight) {
                    if (g_state.proxy.pendingSyncToProxy.size() >= kMaxPendingSyncToProxy) {
                        hyprLogger()->log(Log::WARN, "hyprswhkd", "[hyprswhkd] Sync proxy queue full; dropping command");
                        return;
                    }
                    g_state.proxy.pendingSyncToProxy.push_back(std::move(ep));
                    return;
                }
                if (cmd.sync) {
                    g_state.proxy.syncInFlight    = true;
                    g_state.proxy.inFlightSyncSeq = seq;
                }
                if (!sendToProxy(Proto::encodeExec(ep))) {
                    detachProxy(true);
                    (void)g_state.runner.submit(cmd.command, cmd.sync, seq);
                    armFallbackReaperIfNeeded();
                }
                return;
            }

            (void)g_state.runner.submit(cmd.command, cmd.sync, 0);
            armFallbackReaperIfNeeded();
        }

        bool isSyncBusyNow() {
            if (g_state.proxy.attached)
                return g_state.proxy.syncInFlight;
            return g_state.runner.isSyncBusy();
        }

        void armFallbackReaperIfNeeded() {
            if (!g_state.fallbackReaperTimer)
                return;
            if (g_state.runner.hasUnwatchedChildren()) {
                g_state.fallbackReaperTimer->updateTimeout(std::chrono::milliseconds(250));
                if (EventLoop::mgr())
                    EventLoop::mgr()->scheduleRecalc();
            } else {
                g_state.fallbackReaperTimer->updateTimeout(std::nullopt);
            }
        }

        int onRunnerPidfdEvent(int /*fd*/, uint32_t /*mask*/, void* data) {
            auto* watch = static_cast<SRunnerPidfdWatch*>(data);
            if (!watch)
                return 0;
            const pid_t    pid     = watch->pid;
            const int      pidfd   = watch->pidfd;
            const bool     isSync  = watch->isSync;
            const uint64_t syncSeq = watch->syncSeq;
            if (watch->source) {
                wl_event_source_remove(watch->source);
                watch->source = nullptr;
            }
            g_state.runnerWatches.erase(pid);
            g_state.runner.onChildExited(pid, pidfd, isSync, syncSeq);
            armFallbackReaperIfNeeded();
            return 0;
        }

        bool watchRunnerPidfd(int pidfd, pid_t pid, bool isSync, uint64_t syncSeq) {
            wl_event_loop* loop = getWlEventLoop();
            if (!loop || pidfd < 0)
                return false;

            auto watch     = std::make_unique<SRunnerPidfdWatch>();
            watch->pid     = pid;
            watch->pidfd   = pidfd;
            watch->isSync  = isSync;
            watch->syncSeq = syncSeq;
            watch->source  = wl_event_loop_add_fd(loop, pidfd, WL_EVENT_READABLE, onRunnerPidfdEvent, watch.get());
            if (!watch->source)
                return false;

            if (const auto it = g_state.runnerWatches.find(pid); it != g_state.runnerWatches.end()) {
                if (it->second && it->second->source)
                    wl_event_source_remove(it->second->source);
                g_state.runnerWatches.erase(it);
            }
            g_state.runnerWatches.emplace(pid, std::move(watch));
            return true;
        }

        void clearAllRunnerWatches() {
            for (auto& [pid, w] : g_state.runnerWatches) {
                if (w && w->source) {
                    wl_event_source_remove(w->source);
                    w->source = nullptr;
                }
            }
            g_state.runnerWatches.clear();
        }

        void cancelAllDoLater() {
            if (EventLoop::mgr()) {
                const auto seqs = g_state.pendingDoLaterSeqs;
                for (const uint64_t seq : seqs)
                    EventLoop::mgr()->removeDoLater(seq);
            }
            g_state.pendingDoLaterSeqs.clear();
        }

        bool reloadConfiguration(bool fromProxy) {
            stopRepeat();
            disarmChainTimeout();

            const auto kb = resolveActiveKeyboard();
            ensureXkbLookupSynced(kb, /*rebuildEngineIfChanged=*/false);
            if (!g_state.xkbLookup) {
                g_state.xkbLookup           = std::make_unique<CDefaultXkbLookup>();
                g_state.usingFallbackLookup = true;
            }

            EngineConfig ecfg;
            ecfg.lockedKeysyms = parseLockedKeysymsConfig();

            std::string              mainCfg;
            std::vector<std::string> extras;
            std::string              abortName;
            std::string              fifoPath;
            std::string              redirPath;
            std::string              shellPath;

            if (fromProxy && g_state.proxy.attached) {
                const auto& p     = g_state.proxy.config;
                mainCfg           = p.configPath.empty() ? Proto::resolveDefaultConfigPath() : p.configPath;
                extras            = p.extraConfigs;
                ecfg.timeoutSec   = p.timeoutSec;
                ecfg.mappingCount = p.mappingCount;
                abortName         = p.abortKeysymName.empty() ? "Escape" : p.abortKeysymName;
                fifoPath          = p.statusFifo;
                redirPath         = p.redirFile;
                shellPath         = p.shell;
                g_state.runner.setHyprswhkdPid(g_state.proxy.pid);
            } else {
                const std::string cfgOpt = g_state.cfg.configPath ? trimCopy(g_state.cfg.configPath->value()) : std::string{};
                mainCfg                  = cfgOpt.empty() ? Proto::resolveDefaultConfigPath() : cfgOpt;
                if (g_state.cfg.extraConfigs)
                    extras = splitList(g_state.cfg.extraConfigs->value(), ':');
                ecfg.timeoutSec   = g_state.cfg.timeout ? static_cast<int>(g_state.cfg.timeout->value()) : kDefaultTimeoutSec;
                ecfg.mappingCount = g_state.cfg.mappingCount ? static_cast<int>(g_state.cfg.mappingCount->value()) : -1;
                abortName         = g_state.cfg.abortKeysym ? trimCopy(g_state.cfg.abortKeysym->value()) : std::string("Escape");
                fifoPath          = g_state.cfg.statusFifo ? trimCopy(g_state.cfg.statusFifo->value()) : std::string{};
                redirPath         = g_state.cfg.redirFile ? trimCopy(g_state.cfg.redirFile->value()) : std::string{};
                shellPath         = g_state.cfg.shell ? trimCopy(g_state.cfg.shell->value()) : std::string{};
                // Detached mode: NEVER expose Hyprland compositor's own PID as HYPRSWHKD_PID.
                g_state.runner.setHyprswhkdPid(0);
            }

            xkb_keysym_t abortSym = kEscapeKeysym;
            if (!abortName.empty() && !parseKeysymName(abortName, abortSym)) {
                hyprLogger()->log(Log::WARN, "hyprswhkd", "[hyprswhkd] Invalid abort_keysym '{}', using Escape", abortName);
                abortSym = kEscapeKeysym;
            }
            ecfg.abortKeysym = abortSym;

            g_state.runner.setShell(shellPath);
            if (!g_state.proxy.attached) {
                if (!g_state.runner.setRedirFile(redirPath))
                    hyprLogger()->log(Log::WARN, "hyprswhkd", "[hyprswhkd] Failed to open redir_file '{}'", redirPath);
            } else {
                g_state.runner.closeRedirFile();
            }
            openStatusFifo(fifoPath);

            ParseResult pr;
            parseConfigFile(mainCfg, *g_state.xkbLookup, pr);
            for (const auto& extra : extras)
                parseConfigFile(extra, *g_state.xkbLookup, pr);

            size_t      warnings = 0;
            size_t      errors   = 0;
            std::string firstErr;
            for (const auto& d : pr.diagnostics) {
                if (d.severity == Diagnostic::Severity::Warning) {
                    ++warnings;
                    hyprLogger()->log(Log::WARN, "hyprswhkd", "[hyprswhkd] {}:{}: {}", d.file, d.line, d.message);
                } else {
                    ++errors;
                    if (firstErr.empty())
                        firstErr = std::format("{}:{}: {}", d.file, d.line, d.message);
                    hyprLogger()->log(Log::ERR, "hyprswhkd", "[hyprswhkd] {}:{}: {}", d.file, d.line, d.message);
                }
            }

            g_state.activeConfigPath   = mainCfg;
            g_state.activeExtraConfigs = extras;
            g_state.lastWarningCount   = warnings;
            g_state.lastErrorCount     = errors;
            g_state.lastError          = firstErr;
            ++g_state.reloadCount;

            std::vector<StatusEvent> reloadEvents;
            g_state.engine.configure(ecfg, *g_state.xkbLookup);
            g_state.engine.loadHotkeys(std::move(pr.hotkeys), *g_state.xkbLookup, &reloadEvents);
            writeStatusEvents(reloadEvents);

            const bool enabled = !g_state.cfg.enabled || g_state.cfg.enabled->value();
            if (!fromProxy)
                g_state.engine.setGrabbed(enabled);

            hyprLogger()->log(Log::INFO, "hyprswhkd", "[hyprswhkd] Loaded {} hotkeys from '{}' (+{} extra, {} warnings, {} errors)",
                               g_state.engine.hotkeys().size(), mainCfg, extras.size(), warnings, errors);

            if (errors > 0 && !pr.fileOpenError) {
                notifyUser(std::format("{} config error(s): {}", errors, firstErr), true);
            }
            return !pr.fileOpenError && errors == 0;
        }

        void updateProxySourceMask() {
            if (!g_state.proxy.source)
                return;
            const uint32_t mask = WL_EVENT_READABLE | (g_state.proxy.writeBuf.empty() ? 0u : WL_EVENT_WRITABLE);
            wl_event_source_fd_update(g_state.proxy.source, mask);
        }

        bool flushProxyWriteBuf() {
            if (g_state.proxy.clientFd < 0)
                return false;
            while (!g_state.proxy.writeBuf.empty()) {
                const ssize_t n = send(g_state.proxy.clientFd, g_state.proxy.writeBuf.data(), g_state.proxy.writeBuf.size(), MSG_NOSIGNAL | MSG_DONTWAIT);
                if (n > 0) {
                    g_state.proxy.writeBuf.erase(0, static_cast<size_t>(n));
                    continue;
                }
                if (n < 0 && errno == EINTR)
                    continue;
                if (n < 0 && (errno == EAGAIN || errno == EWOULDBLOCK)) {
                    updateProxySourceMask();
                    return true;
                }
                return false;
            }
            updateProxySourceMask();
            return true;
        }

        bool sendToProxy(const std::string& payload) {
            if (g_state.proxy.clientFd < 0 || !Proto::isValidEncodedLine(payload))
                return false;
            if (g_state.proxy.writeBuf.size() + payload.size() > kMaxProxyWriteBufBytes) {
                hyprLogger()->log(Log::ERR, "hyprswhkd", "[hyprswhkd] Proxy outbound buffer overflow; disconnecting");
                return false;
            }
            g_state.proxy.writeBuf.append(payload);
            return flushProxyWriteBuf();
        }

        void closePendingProxy() {
            if (g_state.pendingProxy.source) {
                wl_event_source_remove(g_state.pendingProxy.source);
                g_state.pendingProxy.source = nullptr;
            }
            if (g_state.pendingProxy.clientFd >= 0) {
                close(g_state.pendingProxy.clientFd);
                g_state.pendingProxy.clientFd = -1;
            }
            g_state.pendingProxy.peerPid = 0;
            g_state.pendingProxy.readBuf.clear();
        }

        void detachProxy(bool reloadDefaults, bool sendShutdownNotice) {
            if (sendShutdownNotice && g_state.proxy.clientFd >= 0) {
                const std::string msg = Proto::encodeSimple("shutdown");
                (void)send(g_state.proxy.clientFd, msg.data(), msg.size(), MSG_NOSIGNAL | MSG_DONTWAIT);
            }
            if (g_state.proxy.source) {
                wl_event_source_remove(g_state.proxy.source);
                g_state.proxy.source = nullptr;
            }
            if (g_state.proxy.clientFd >= 0) {
                close(g_state.proxy.clientFd);
                g_state.proxy.clientFd = -1;
            }
            const bool wasAttached        = g_state.proxy.attached;
            g_state.proxy.attached        = false;
            g_state.proxy.pid             = 0;
            g_state.proxy.readBuf.clear();
            g_state.proxy.writeBuf.clear();
            g_state.proxy.syncInFlight    = false;
            g_state.proxy.inFlightSyncSeq = 0;
            g_state.proxy.pendingSyncToProxy.clear();

            if (wasAttached && reloadDefaults && g_state.handle) {
                hyprLogger()->log(Log::INFO, "hyprswhkd", "[hyprswhkd] Companion hyprswhkd detached; reverting to plugin config");
                reloadConfiguration(false);
            }
        }

        int onProxyFdEvent(int fd, uint32_t mask, void* data);

        void handleProxyMessage(const Proto::Message& msg) {
            if (msg.type == "attach" && msg.attach.has_value()) {
                g_state.proxy.attached   = true;
                g_state.proxy.config     = *msg.attach;
                g_state.proxy.config.pid = g_state.proxy.pid; // Trust kernel SO_PEERCRED PID, never client-claimed JSON pid.
                const bool ok            = reloadConfiguration(true);
                const bool enabled       = !g_state.cfg.enabled || g_state.cfg.enabled->value();
                g_state.engine.setGrabbed(enabled);
                if (!sendToProxy(Proto::encodeAck(Proto::AckPayload{
                        .ok       = ok,
                        .hotkeys  = g_state.engine.hotkeys().size(),
                        .warnings = g_state.lastWarningCount,
                        .error    = g_state.lastError,
                    }))) {
                    detachProxy(true);
                }
                return;
            }

            if (msg.type == "reload") {
                const bool ok = reloadConfiguration(true);
                if (!sendToProxy(Proto::encodeAck(Proto::AckPayload{
                        .ok       = ok,
                        .hotkeys  = g_state.engine.hotkeys().size(),
                        .warnings = g_state.lastWarningCount,
                        .error    = g_state.lastError,
                    }))) {
                    detachProxy(true);
                }
                return;
            }

            if (msg.type == "toggle_grab") {
                std::vector<StatusEvent> evs;
                stopRepeat();
                disarmChainTimeout();
                endActiveDragIfAny();
                g_state.engine.toggleGrab(&evs);
                writeStatusEvents(evs);
                if (!sendToProxy(Proto::encodeAck(Proto::AckPayload{.ok = true, .hotkeys = g_state.engine.hotkeys().size(), .warnings = 0, .error = {}})))
                    detachProxy(true);
                return;
            }

            if (msg.type == "abort_chain") {
                stopRepeat();
                disarmChainTimeout();
                const auto evs = msg.emitTimeout ? g_state.engine.handleTimeoutOrSigAlrm() : g_state.engine.abortChain();
                writeStatusEvents(evs);
                if (!sendToProxy(Proto::encodeAck(Proto::AckPayload{.ok = true, .hotkeys = g_state.engine.hotkeys().size(), .warnings = 0, .error = {}})))
                    detachProxy(true);
                return;
            }

            if (msg.type == "sync_done") {
                if (!g_state.proxy.syncInFlight || (msg.seq != 0 && msg.seq != g_state.proxy.inFlightSyncSeq))
                    return;
                g_state.proxy.syncInFlight    = false;
                g_state.proxy.inFlightSyncSeq = 0;
                if (!g_state.proxy.pendingSyncToProxy.empty()) {
                    Proto::ExecPayload next = std::move(g_state.proxy.pendingSyncToProxy.front());
                    g_state.proxy.pendingSyncToProxy.pop_front();
                    g_state.proxy.syncInFlight    = true;
                    g_state.proxy.inFlightSyncSeq = next.seq;
                    if (!sendToProxy(Proto::encodeExec(next)))
                        detachProxy(true);
                }
                return;
            }

            if (msg.type == "detach") {
                detachProxy(true);
                return;
            }
        }

        int onProxyFdEvent(int /*fd*/, uint32_t mask, void* /*data*/) {
            if (g_state.proxy.clientFd < 0)
                return 0;

            bool peerClosed = false;
            bool readErr    = false;

            // Always drain WL_EVENT_READABLE before checking HANGUP so a final "detach" frame is never lost.
            if ((mask & WL_EVENT_READABLE) != 0) {
                char buf[4096];
                while (true) {
                    const ssize_t n = recv(g_state.proxy.clientFd, buf, sizeof(buf), MSG_DONTWAIT);
                    if (n > 0) {
                        if (g_state.proxy.readBuf.size() + static_cast<size_t>(n) > Proto::kMaxLineBytes * 4) {
                            hyprLogger()->log(Log::ERR, "hyprswhkd", "[hyprswhkd] Proxy line buffer overflow; disconnecting");
                            detachProxy(true);
                            return 0;
                        }
                        g_state.proxy.readBuf.append(buf, static_cast<size_t>(n));
                        continue;
                    }
                    if (n == 0) {
                        peerClosed = true;
                        break;
                    }
                    if (errno == EINTR)
                        continue;
                    if (errno == EAGAIN || errno == EWOULDBLOCK)
                        break;
                    readErr = true;
                    break;
                }

                while (g_state.proxy.clientFd >= 0) {
                    const size_t nl = g_state.proxy.readBuf.find('\n');
                    if (nl == std::string::npos)
                        break;
                    const std::string line = g_state.proxy.readBuf.substr(0, nl);
                    g_state.proxy.readBuf.erase(0, nl + 1);
                    if (auto msg = Proto::decodeMessage(line))
                        handleProxyMessage(*msg);
                }
            }

            if (g_state.proxy.clientFd < 0)
                return 0;

            if ((mask & WL_EVENT_WRITABLE) != 0 && !g_state.proxy.writeBuf.empty()) {
                if (!flushProxyWriteBuf()) {
                    detachProxy(true);
                    return 0;
                }
            }

            if (peerClosed || readErr || (mask & (WL_EVENT_HANGUP | WL_EVENT_ERROR)) != 0) {
                detachProxy(true);
            }
            return 0;
        }

        int onPendingProxyFdEvent(int /*fd*/, uint32_t mask, void* /*data*/) {
            if (g_state.pendingProxy.clientFd < 0)
                return 0;

            bool peerClosed = false;
            bool readErr    = false;

            if ((mask & WL_EVENT_READABLE) != 0) {
                char buf[4096];
                while (true) {
                    const ssize_t n = recv(g_state.pendingProxy.clientFd, buf, sizeof(buf), MSG_DONTWAIT);
                    if (n > 0) {
                        if (g_state.pendingProxy.readBuf.size() + static_cast<size_t>(n) > Proto::kMaxLineBytes * 2) {
                            closePendingProxy();
                            return 0;
                        }
                        g_state.pendingProxy.readBuf.append(buf, static_cast<size_t>(n));
                        continue;
                    }
                    if (n == 0) {
                        peerClosed = true;
                        break;
                    }
                    if (errno == EINTR)
                        continue;
                    if (errno == EAGAIN || errno == EWOULDBLOCK)
                        break;
                    readErr = true;
                    break;
                }

                const size_t nl = g_state.pendingProxy.readBuf.find('\n');
                if (nl != std::string::npos) {
                    const std::string line = g_state.pendingProxy.readBuf.substr(0, nl);
                    std::string       rest = g_state.pendingProxy.readBuf.substr(nl + 1);
                    auto              msg  = Proto::decodeMessage(line);
                    if (!msg || msg->type != "attach" || !msg->attach.has_value()) {
                        hyprLogger()->log(Log::WARN, "hyprswhkd", "[hyprswhkd] Dropping unattached client that did not send valid attach");
                        closePendingProxy();
                        return 0;
                    }

                    wl_event_loop* loop = getWlEventLoop();
                    if (!loop) {
                        closePendingProxy();
                        return 0;
                    }

                    // Notify previous attached proxy of replacement cleanly before promoting new client.
                    if (g_state.proxy.clientFd >= 0) {
                        const std::string replacedMsg = Proto::encodeSimple("replaced");
                        (void)send(g_state.proxy.clientFd, replacedMsg.data(), replacedMsg.size(), MSG_NOSIGNAL | MSG_DONTWAIT);
                        detachProxy(false, false);
                    }

                    const int newFd  = g_state.pendingProxy.clientFd;
                    const int newPid = g_state.pendingProxy.peerPid;
                    if (g_state.pendingProxy.source) {
                        wl_event_source_remove(g_state.pendingProxy.source);
                        g_state.pendingProxy.source = nullptr;
                    }
                    g_state.pendingProxy.clientFd = -1;
                    g_state.pendingProxy.peerPid  = 0;
                    g_state.pendingProxy.readBuf.clear();

                    g_state.proxy.clientFd = newFd;
                    g_state.proxy.pid      = newPid;
                    g_state.proxy.readBuf  = std::move(rest);
                    g_state.proxy.source   = wl_event_loop_add_fd(loop, newFd, WL_EVENT_READABLE, onProxyFdEvent, nullptr);
                    if (!g_state.proxy.source) {
                        detachProxy(true);
                        return 0;
                    }

                    handleProxyMessage(*msg);

                    // Process any pipelined frames that arrived alongside "attach".
                    while (g_state.proxy.clientFd >= 0) {
                        const size_t nextNl = g_state.proxy.readBuf.find('\n');
                        if (nextNl == std::string::npos)
                            break;
                        const std::string nextLine = g_state.proxy.readBuf.substr(0, nextNl);
                        g_state.proxy.readBuf.erase(0, nextNl + 1);
                        if (auto nextMsg = Proto::decodeMessage(nextLine))
                            handleProxyMessage(*nextMsg);
                    }
                    return 0;
                }
            }

            if (peerClosed || readErr || (mask & (WL_EVENT_HANGUP | WL_EVENT_ERROR)) != 0)
                closePendingProxy();
            return 0;
        }

        int onListenFdEvent(int /*fd*/, uint32_t mask, void* /*data*/) {
            if (g_state.listenFd < 0)
                return 0;
            if ((mask & (WL_EVENT_HANGUP | WL_EVENT_ERROR)) != 0)
                return 0;

            wl_event_loop* loop = getWlEventLoop();
            if (!loop)
                return 0;

            while (true) {
                const int cfd = accept4(g_state.listenFd, nullptr, nullptr, SOCK_NONBLOCK | SOCK_CLOEXEC);
                if (cfd < 0) {
                    if (errno == EINTR)
                        continue;
                    break;
                }

                // Enforce same-UID peer credentials and capture kernel-verified PID.
                struct ucred cred{};
                socklen_t    credLen = sizeof(cred);
                if (getsockopt(cfd, SOL_SOCKET, SO_PEERCRED, &cred, &credLen) != 0 || cred.uid != geteuid() || cred.pid <= 0) {
                    hyprLogger()->log(Log::WARN, "hyprswhkd", "[hyprswhkd] Rejected unauthorized socket client uid={} pid={}", cred.uid, cred.pid);
                    close(cfd);
                    continue;
                }

                // Stage in pendingProxy until a valid "attach" frame arrives so an unattached probe
                // cannot disconnect or hijack an already-attached companion proxy.
                closePendingProxy();
                g_state.pendingProxy.clientFd = cfd;
                g_state.pendingProxy.peerPid  = static_cast<int>(cred.pid);
                g_state.pendingProxy.readBuf.clear();
                g_state.pendingProxy.source = wl_event_loop_add_fd(loop, cfd, WL_EVENT_READABLE, onPendingProxyFdEvent, nullptr);
                if (!g_state.pendingProxy.source)
                    closePendingProxy();
            }
            return 0;
        }

        bool isSocketLive(const std::string& path) {
            const int probe = socket(AF_UNIX, SOCK_STREAM | SOCK_NONBLOCK | SOCK_CLOEXEC, 0);
            if (probe < 0)
                return false;
            sockaddr_un addr{};
            addr.sun_family = AF_UNIX;
            std::memcpy(addr.sun_path, path.c_str(), path.size() + 1);
            const int rc  = connect(probe, reinterpret_cast<const sockaddr*>(&addr), sizeof(addr));
            const int err = errno;
            close(probe);
            return rc == 0 || err == EINPROGRESS;
        }

        void setupSocketServer() {
            wl_event_loop* loop = getWlEventLoop();
            if (!loop) {
                hyprLogger()->log(Log::WARN, "hyprswhkd", "[hyprswhkd] Wayland event loop unavailable; companion CLI disabled");
                return;
            }

            auto pathOpt = Proto::resolveSocketPath();
            if (!pathOpt) {
                hyprLogger()->log(Log::WARN, "hyprswhkd", "[hyprswhkd] Cannot resolve runtime socket path; companion CLI disabled");
                return;
            }
            const std::string& path = *pathOpt;
            if (path.size() >= sizeof(sockaddr_un::sun_path)) {
                hyprLogger()->log(Log::ERR, "hyprswhkd", "[hyprswhkd] Socket path too long: '{}'", path);
                return;
            }

            // Verify parent directory is user-owned and not group/world-writable (avoids shared /tmp TOCTOU
            // and removes any need for mutating process-wide umask() inside multithreaded Hyprland).
            const std::string parentDir = std::filesystem::path(path).parent_path().string();
            struct stat       parentSt{};
            if (parentDir.empty() || stat(parentDir.c_str(), &parentSt) != 0 || !S_ISDIR(parentSt.st_mode) || parentSt.st_uid != geteuid() ||
                (parentSt.st_mode & 0022u) != 0) {
                hyprLogger()->log(Log::ERR, "hyprswhkd", "[hyprswhkd] Refusing to bind socket in insecure parent directory '{}'", parentDir);
                return;
            }

            struct stat existingSt{};
            if (lstat(path.c_str(), &existingSt) == 0) {
                if (!S_ISSOCK(existingSt.st_mode) || existingSt.st_uid != geteuid()) {
                    hyprLogger()->log(Log::ERR, "hyprswhkd", "[hyprswhkd] Refusing to unlink non-socket or foreign path '{}'", path);
                    return;
                }
                if (isSocketLive(path)) {
                    hyprLogger()->log(Log::ERR, "hyprswhkd", "[hyprswhkd] Socket '{}' is already served by a live process", path);
                    return;
                }
                if (unlink(path.c_str()) != 0) {
                    hyprLogger()->log(Log::ERR, "hyprswhkd", "[hyprswhkd] Failed to remove stale socket '{}': {}", path, strerror(errno));
                    return;
                }
            }

            const int fd = socket(AF_UNIX, SOCK_STREAM | SOCK_NONBLOCK | SOCK_CLOEXEC, 0);
            if (fd < 0) {
                hyprLogger()->log(Log::ERR, "hyprswhkd", "[hyprswhkd] Failed to create Unix socket: {}", strerror(errno));
                return;
            }

            sockaddr_un addr{};
            addr.sun_family = AF_UNIX;
            std::memcpy(addr.sun_path, path.c_str(), path.size() + 1);

            if (bind(fd, reinterpret_cast<const sockaddr*>(&addr), sizeof(addr)) != 0) {
                hyprLogger()->log(Log::ERR, "hyprswhkd", "[hyprswhkd] Failed to bind '{}': {}", path, strerror(errno));
                close(fd);
                return;
            }
            if (lstat(path.c_str(), &existingSt) == 0 && S_ISSOCK(existingSt.st_mode) && existingSt.st_uid == geteuid())
                (void)chmod(path.c_str(), 0600);

            if (listen(fd, 4) != 0) {
                hyprLogger()->log(Log::ERR, "hyprswhkd", "[hyprswhkd] Failed to listen on '{}': {}", path, strerror(errno));
                close(fd);
                unlink(path.c_str());
                return;
            }

            wl_event_source* src = wl_event_loop_add_fd(loop, fd, WL_EVENT_READABLE, onListenFdEvent, nullptr);
            if (!src) {
                hyprLogger()->log(Log::ERR, "hyprswhkd", "[hyprswhkd] Failed to register Wayland event source for '{}'", path);
                close(fd);
                unlink(path.c_str());
                return;
            }

            g_state.listenFd     = fd;
            g_state.socketPath   = path;
            g_state.listenSource = src;
            hyprLogger()->log(Log::INFO, "hyprswhkd", "[hyprswhkd] Listening for companion hyprswhkd on '{}'", path);
        }

        void teardownSocketServer() {
            closePendingProxy();
            detachProxy(false, /*sendShutdownNotice=*/true);
            if (g_state.listenSource) {
                wl_event_source_remove(g_state.listenSource);
                g_state.listenSource = nullptr;
            }
            if (g_state.listenFd >= 0) {
                close(g_state.listenFd);
                g_state.listenFd = -1;
            }
            if (!g_state.socketPath.empty()) {
                struct stat st{};
                if (lstat(g_state.socketPath.c_str(), &st) == 0 && S_ISSOCK(st.st_mode) && st.st_uid == geteuid())
                    unlink(g_state.socketPath.c_str());
                g_state.socketPath.clear();
            }
        }

        void handleMatchSideEffects(const MatchResult& res, uint32_t keycode, xkb_keysym_t keysym, const SP<IKeyboard>& kb) {
            writeStatusEvents(res.statusEvents);

            if (res.disarmTimeout)
                disarmChainTimeout();
            if (res.armTimeout)
                armChainTimeout(g_state.engine.config().timeoutSec);
            if (res.stopRepeat)
                stopRepeat();

            if (res.command.has_value()) {
                dispatchCommand(*res.command);
                if (res.allowRepeat && keycode != 0) {
                    const int delayMs      = (kb && kb->m_repeatDelay > 0) ? kb->m_repeatDelay : 260;
                    const int rateHz       = (kb && kb->m_repeatRate > 0) ? kb->m_repeatRate : 40;
                    g_state.repeat.active  = true;
                    g_state.repeat.keycode = keycode;
                    g_state.repeat.keysym  = (res.matchedRawKeysym != XKB_KEY_NoSymbol) ? res.matchedRawKeysym : keysym;
                    g_state.repeat.sourceKb = kb;
                    g_state.repeat.command = *res.command;
                    g_state.repeat.rateHz  = std::max(1, rateHz);
                    if (g_state.repeatTimer) {
                        g_state.repeatTimer->updateTimeout(std::chrono::milliseconds(delayMs));
                        if (EventLoop::mgr())
                            EventLoop::mgr()->scheduleRecalc();
                    }
                } else {
                    stopRepeat();
                }
            }
        }

        void onKeyboardKeyEvent(Input::SKeyEvent e, Event::SCallbackInfo& info) {
            const bool pressed = (e.state == WL_KEYBOARD_KEY_STATE_PRESSED);
            if (info.cancelled || g_state.hyprSubmapActive) {
                if (pressed) {
                    stopRepeat();
                } else {
                    g_state.pressedKeySources.erase(e.keycode);
                    if (!info.cancelled && g_state.swallowedKeycodes.erase(e.keycode) > 0)
                        info.cancelled = true;
                }
                return;
            }

            const auto kb = resolveEventKeyboard(e.keycode, pressed);
            if (kb && !isUsableKeyboard(kb)) {
                if (!pressed && g_state.swallowedKeycodes.erase(e.keycode) > 0)
                    info.cancelled = true;
                return;
            }

            const auto activeKb = resolveActiveKeyboard();
            ensureXkbLookupSynced(activeKb ? activeKb : kb, /*rebuildEngineIfChanged=*/true);
            if (!g_state.xkbLookup)
                return;

            const uint32_t xkbKc = e.keycode + 8;

            if (!pressed) {
                if (g_state.repeat.active && (g_state.repeat.keycode == e.keycode || g_state.xkbLookup->modfieldFromKeycode(xkbKc) != 0))
                    stopRepeat();
            } else if (g_state.repeat.active && g_state.repeat.keycode != e.keycode) {
                stopRepeat();
            }

            xkb_keysym_t baseSym = XKB_KEY_NoSymbol;
            if (kb && kb->m_xkbKeymap && kb->m_xkbKeymap != g_state.cachedKeymap) {
                const xkb_keysym_t* syms  = nullptr;
                const int           count = xkb_keymap_key_get_syms_by_level(kb->m_xkbKeymap, xkbKc, safeKeyboardLayoutIndex(kb), 0, &syms);
                if (count > 0 && syms != nullptr)
                    baseSym = syms[0];
            } else {
                baseSym = g_state.xkbLookup->baseKeysymForKeycode(xkbKc);
            }
            if (baseSym == XKB_KEY_NoSymbol && kb) {
                if (xkb_state* st = kb->m_xkbSymState ? kb->m_xkbSymState : kb->m_xkbState)
                    baseSym = xkb_state_key_get_one_sym(st, xkbKc);
            }
            if (baseSym == XKB_KEY_NoSymbol) {
                if (pressed)
                    g_state.swallowedKeycodes.erase(e.keycode);
                else if (g_state.swallowedKeycodes.erase(e.keycode) > 0)
                    info.cancelled = true;
                return;
            }

            uint16_t mods = Input::mgr() ? static_cast<uint16_t>(Input::mgr()->getModsFromAllKBs()) : kModNone;
            if (!pressed) {
                // Exact baskerville/sxhkd parse_event() parity: strip modifier bits owned by the released keycode.
                mods = static_cast<uint16_t>(mods & ~g_state.xkbLookup->modfieldFromKeycode(xkbKc));
            }

            const InputEvent ev{
                .eventType = pressed ? EventType::KeyPress : EventType::KeyRelease,
                .keysym    = baseSym,
                .button    = 0,
                .modfield  = mods,
                .keycode   = e.keycode,
            };

            const bool sessionLocked = SessionLock::mgr() && SessionLock::mgr()->isSessionLocked();
            const auto res           = g_state.engine.processInput(ev, sessionLocked);

            handleMatchSideEffects(res, pressed ? e.keycode : 0, baseSym, kb);

            if (res.grabbedByEngine) {
                if (res.swallowEvent) {
                    if (pressed)
                        g_state.swallowedKeycodes.insert(e.keycode);
                    else
                        g_state.swallowedKeycodes.erase(e.keycode);
                    info.cancelled = true;
                } else {
                    g_state.swallowedKeycodes.erase(e.keycode);
                }
                return;
            }

            if (pressed)
                g_state.swallowedKeycodes.erase(e.keycode);
            else if (g_state.swallowedKeycodes.erase(e.keycode) > 0)
                info.cancelled = true;
        }

        void onMouseButtonEvent(Input::SPointerButtonEvent e, Event::SCallbackInfo& info) {
            const bool pressed = (e.state == WL_POINTER_BUTTON_STATE_PRESSED);
            if (info.cancelled || g_state.hyprSubmapActive) {
                if (!pressed) {
                    g_state.heldEvdevButtons.erase(e.button);
                    if (g_state.activeDragButton != 0 && e.button == g_state.activeDragButton) {
                        const bool hadTarget = Layout::mgr() && Layout::mgr()->dragController() && Layout::mgr()->dragController()->target();
                        endActiveDragIfAny();
                        if (!info.cancelled && (hadTarget || g_state.swallowedButtons.erase(e.button) > 0))
                            info.cancelled = true;
                        return;
                    }
                    if (!info.cancelled && g_state.swallowedButtons.erase(e.button) > 0)
                        info.cancelled = true;
                } else {
                    stopRepeat();
                    if (!info.cancelled) {
                        g_state.heldEvdevButtons.insert(e.button);
                        g_state.lastPressedEvdevButton = e.button;
                    }
                }
                return;
            }

            if (pressed) {
                stopRepeat();
                g_state.heldEvdevButtons.insert(e.button);
                g_state.lastPressedEvdevButton = e.button;
            } else {
                g_state.heldEvdevButtons.erase(e.button);
            }

            // Always end an active drag started via `hyprctl hyprswhkd drag` on release of its initiating button,
            // even if Super was released earlier.
            if (!pressed && g_state.activeDragButton != 0 && e.button == g_state.activeDragButton) {
                const bool hadTarget = Layout::mgr() && Layout::mgr()->dragController() && Layout::mgr()->dragController()->target();
                endActiveDragIfAny();
                const bool wasSwallowed = g_state.swallowedButtons.erase(e.button) > 0;
                if (hadTarget || wasSwallowed)
                    info.cancelled = true;
                return;
            }

            const auto x11BtnOpt = evdevButtonToX11(e.button);
            if (!x11BtnOpt) {
                if (pressed)
                    g_state.swallowedButtons.erase(e.button);
                else if (g_state.swallowedButtons.erase(e.button) > 0)
                    info.cancelled = true;
                return;
            }

            const uint16_t   mods          = Input::mgr() ? static_cast<uint16_t>(Input::mgr()->getModsFromAllKBs()) : kModNone;
            const bool       sessionLocked = SessionLock::mgr() && SessionLock::mgr()->isSessionLocked();
            const InputEvent ev{
                .eventType = pressed ? EventType::ButtonPress : EventType::ButtonRelease,
                .keysym    = XKB_KEY_NoSymbol,
                .button    = *x11BtnOpt,
                .modfield  = mods,
                .keycode   = 0,
            };

            const auto res = g_state.engine.processInput(ev, sessionLocked);
            handleMatchSideEffects(res, 0, XKB_KEY_NoSymbol, nullptr);

            if (res.grabbedByEngine) {
                if (res.swallowEvent) {
                    if (pressed)
                        g_state.swallowedButtons.insert(e.button);
                    else
                        g_state.swallowedButtons.erase(e.button);
                    info.cancelled = true;
                } else {
                    g_state.swallowedButtons.erase(e.button);
                }
                return;
            }

            if (pressed)
                g_state.swallowedButtons.erase(e.button);
            else if (g_state.swallowedButtons.erase(e.button) > 0)
                info.cancelled = true;
        }

        void onMouseAxisEvent(Input::SPointerAxisEvent e, Event::SCallbackInfo& info) {
            if (info.cancelled || g_state.hyprSubmapActive)
                return;

            const bool horizontal = (e.axis == WL_POINTER_AXIS_HORIZONTAL_SCROLL);
            int64_t    v120       = static_cast<int64_t>(e.deltaDiscrete);
            if (v120 == 0 && std::abs(e.delta) > 0.001)
                v120 = static_cast<int64_t>(std::llround(e.delta * 8.0));
            if (v120 == 0) {
                g_state.axisState.accum = 0;
                return;
            }

            const bool positive = (v120 > 0);
            const bool timedOut = (e.timeMs < g_state.axisState.lastTime) || ((e.timeMs - g_state.axisState.lastTime) > 500u);
            if (horizontal != g_state.axisState.lastAxis || positive != g_state.axisState.lastSign || timedOut)
                g_state.axisState.accum = 0;

            g_state.axisState.lastAxis = horizontal;
            g_state.axisState.lastSign = positive;
            g_state.axisState.lastTime = e.timeMs;

            const uint8_t  x11Btn        = axisDirectionToX11Button(horizontal, positive);
            const uint16_t mods          = Input::mgr() ? static_cast<uint16_t>(Input::mgr()->getModsFromAllKBs()) : kModNone;
            const bool     sessionLocked = SessionLock::mgr() && SessionLock::mgr()->isSessionLocked();
            const size_t   btnSlot       = (x11Btn >= 4 && x11Btn <= 7) ? static_cast<size_t>(x11Btn - 4) : 0;

            const int64_t absV120 = (v120 < 0) ? -v120 : v120;
            g_state.axisState.accum = std::min<int64_t>(g_state.axisState.accum + absV120, 120 * 16);
            if (g_state.axisState.accum < 120) {
                // Swallow high-res/touchpad sub-detent ticks if this wheel chord is grabbed without replay.
                if (g_state.engine.wouldSwallowWheel(x11Btn, mods, sessionLocked))
                    info.cancelled = true;
                return;
            }

            const int64_t detents = std::min<int64_t>(g_state.axisState.accum / 120, 16);
            g_state.axisState.accum %= 120;

            const auto    now     = std::chrono::steady_clock::now();
            const int64_t delayMs = g_state.cfg.scrollEventDelayMs ? std::max<int64_t>(0, g_state.cfg.scrollEventDelayMs->value()) : 120;
            const auto&   lastTp  = g_state.axisState.lastFireByBtn[btnSlot];
            if (delayMs > 0 && lastTp.time_since_epoch().count() != 0 &&
                std::chrono::duration_cast<std::chrono::milliseconds>(now - lastTp).count() < delayMs) {
                if (g_state.engine.wouldSwallowWheel(x11Btn, mods, sessionLocked))
                    info.cancelled = true;
                return;
            }

            bool anySwallowed = false;
            for (int64_t i = 0; i < detents; ++i) {
                const InputEvent pressEv{
                    .eventType = EventType::ButtonPress,
                    .keysym    = XKB_KEY_NoSymbol,
                    .button    = x11Btn,
                    .modfield  = mods,
                };
                const auto pressRes = g_state.engine.processInput(pressEv, sessionLocked);
                handleMatchSideEffects(pressRes, 0, XKB_KEY_NoSymbol, nullptr);
                if (pressRes.swallowEvent)
                    anySwallowed = true;

                const InputEvent relEv{
                    .eventType = EventType::ButtonRelease,
                    .keysym    = XKB_KEY_NoSymbol,
                    .button    = x11Btn,
                    .modfield  = mods,
                };
                const auto relRes = g_state.engine.processInput(relEv, sessionLocked);
                handleMatchSideEffects(relRes, 0, XKB_KEY_NoSymbol, nullptr);
                if (relRes.swallowEvent)
                    anySwallowed = true;

                if (pressRes.grabbedByEngine || relRes.grabbedByEngine) {
                    stopRepeat();
                    g_state.axisState.lastFireByBtn[btnSlot] = now;
                    if (delayMs > 0)
                        break;
                }
            }

            if (anySwallowed)
                info.cancelled = true;
        }

        std::string statusJson() {
            const int activePid = g_state.proxy.attached ? g_state.proxy.pid : 0;
            return std::format(
                "{{\"version\":\"{}\",\"attached\":{},\"pid\":{},\"grabbed\":{},\"chained\":{},\"locked\":{},\"hotkeys\":{},\"warnings\":{},\"errors\":{},\"reloads\":{},\"config\":\"{}\",\"socket\":\"{}\"}}",
                HYPRSWHKD_VERSION, g_state.proxy.attached ? "true" : "false", activePid, g_state.engine.isGrabbed() ? "true" : "false",
                g_state.engine.isChained() ? "true" : "false", g_state.engine.isLocked() ? "true" : "false", g_state.engine.hotkeys().size(),
                g_state.lastWarningCount, g_state.lastErrorCount, g_state.reloadCount, Proto::jsonEscape(g_state.activeConfigPath),
                Proto::jsonEscape(g_state.socketPath));
        }

        std::string hotkeysJson() {
            std::string out = "[";
            const auto& hks = g_state.engine.hotkeys();
            for (size_t i = 0; i < hks.size(); ++i) {
                if (i > 0)
                    out.push_back(',');
                std::string chainRepr;
                for (size_t j = 0; j < hks[i].chain.chords.size(); ++j) {
                    if (j > 0)
                        chainRepr.append(hks[i].chain.chords[j - 1].lockChain ? " : " : " ; ");
                    chainRepr.append(hks[i].chain.chords[j].repr);
                }
                out.append(std::format("{{\"chain\":\"{}\",\"command\":\"{}\",\"sync\":{}}}", Proto::jsonEscape(chainRepr), Proto::jsonEscape(hks[i].command),
                                       hks[i].sync ? "true" : "false"));
            }
            out.push_back(']');
            return out;
        }

        std::string handleHyprswhkdCommand(std::string_view rawArgs) {
            const std::string trimmed = trimCopy(rawArgs);
            size_t            sp      = 0;
            while (sp < trimmed.size() && std::isspace(static_cast<unsigned char>(trimmed[sp])) == 0)
                ++sp;
            const std::string sub  = trimmed.substr(0, sp);
            const std::string rest = (sp == trimmed.size()) ? std::string{} : trimCopy(trimmed.substr(sp));

            if (sub.empty() || sub == "status")
                return statusJson();

            if (sub == "hotkeys")
                return hotkeysJson();

            if (sub == "reload") {
                const bool ok = reloadConfiguration(g_state.proxy.attached);
                return ok ? "ok" : ("error: " + g_state.lastError);
            }

            if (sub == "toggle_grab") {
                std::vector<StatusEvent> evs;
                stopRepeat();
                disarmChainTimeout();
                endActiveDragIfAny();
                const bool grabbed = g_state.engine.toggleGrab(&evs);
                writeStatusEvents(evs);
                return grabbed ? "grabbed" : "ungrabbed";
            }

            if (sub == "grab") {
                g_state.engine.setGrabbed(true);
                return "grabbed";
            }

            if (sub == "ungrab") {
                std::vector<StatusEvent> evs;
                stopRepeat();
                disarmChainTimeout();
                endActiveDragIfAny();
                g_state.engine.setGrabbed(false, &evs);
                writeStatusEvents(evs);
                return "ungrabbed";
            }

            if (sub == "abort_chain") {
                stopRepeat();
                disarmChainTimeout();
                const auto evs = g_state.engine.abortChain();
                writeStatusEvents(evs);
                return "ok";
            }

            if (sub == "drag") {
                if (rest == "move") {
                    startWindowDrag(MBIND_MOVE);
                    return "ok";
                }
                if (rest == "resize") {
                    startWindowDrag(MBIND_RESIZE);
                    return "ok";
                }
                if (rest == "end") {
                    endActiveDragIfAny();
                    return "ok";
                }
                return "error: expected 'drag move|resize|end'";
            }

            return "error: unknown hyprswhkd command '" + sub + "' (expected status|hotkeys|reload|toggle_grab|grab|ungrab|abort_chain|drag)";
        }

        // Lua API under hl.plugin.hyprswhkd.*
        const char* luaOptStr(lua_State* L, int idx, const char* def) {
            if (lua_gettop(L) < idx || lua_isnoneornil(L, idx))
                return def;
            return (lua_type(L, idx) == LUA_TSTRING) ? lua_tostring(L, idx) : def;
        }

        int luaReload(lua_State* L) {
            lua_pushboolean(L, reloadConfiguration(g_state.proxy.attached) ? 1 : 0);
            return 1;
        }

        int luaToggleGrab(lua_State* L) {
            std::vector<StatusEvent> evs;
            stopRepeat();
            disarmChainTimeout();
            endActiveDragIfAny();
            const bool grabbed = g_state.engine.toggleGrab(&evs);
            writeStatusEvents(evs);
            lua_pushboolean(L, grabbed ? 1 : 0);
            return 1;
        }

        int luaSetGrab(lua_State* L) {
            const bool target = (lua_gettop(L) >= 1 && lua_isboolean(L, 1)) ? (lua_toboolean(L, 1) != 0) : true;
            std::vector<StatusEvent> evs;
            if (!target) {
                stopRepeat();
                disarmChainTimeout();
                endActiveDragIfAny();
            }
            g_state.engine.setGrabbed(target, &evs);
            writeStatusEvents(evs);
            lua_pushboolean(L, g_state.engine.isGrabbed() ? 1 : 0);
            return 1;
        }

        int luaAbortChain(lua_State* /*L*/) {
            stopRepeat();
            disarmChainTimeout();
            writeStatusEvents(g_state.engine.abortChain());
            return 0;
        }

        int luaStatus(lua_State* L) {
            const std::string json = statusJson();
            lua_pushlstring(L, json.data(), json.size());
            return 1;
        }

        int luaHotkeys(lua_State* L) {
            const std::string json = hotkeysJson();
            lua_pushlstring(L, json.data(), json.size());
            return 1;
        }

        int luaDrag(lua_State* L) {
            const std::string mode = luaOptStr(L, 1, "move");
            bool              ok   = true;
            if (mode == "move")
                startWindowDrag(MBIND_MOVE);
            else if (mode == "resize")
                startWindowDrag(MBIND_RESIZE);
            else if (mode == "end")
                endActiveDragIfAny();
            else
                ok = false;
            lua_pushboolean(L, ok ? 1 : 0);
            return 1;
        }

        constexpr std::array<std::pair<const char*, PLUGIN_LUA_FN>, 7> kLuaFunctions = {{
            {"reload", luaReload},
            {"toggle_grab", luaToggleGrab},
            {"set_grab", luaSetGrab},
            {"abort_chain", luaAbortChain},
            {"status", luaStatus},
            {"hotkeys", luaHotkeys},
            {"drag", luaDrag},
        }};

    } // namespace

} // namespace HyprSwhkdPlugin

APICALL EXPORT std::string PLUGIN_API_VERSION() {
    return HYPRLAND_API_VERSION;
}

APICALL EXPORT PLUGIN_DESCRIPTION_INFO PLUGIN_INIT(HANDLE handle) {
    using namespace HyprSwhkdPlugin;

    g_state.handle = handle;

    const std::string hash       = __hyprland_api_get_hash();
    const std::string clientHash = __hyprland_api_get_client_hash();
    if (hash != clientHash) {
        HyprlandAPI::addNotification(handle, "[hyprswhkd] Hyprland ABI version mismatch!", CHyprColor{1.0f, 0.25f, 0.25f, 1.0f}, 5000.0f);
        throw std::runtime_error("[hyprswhkd] Hyprland ABI version mismatch");
    }

    bool                     committed = false;
    std::vector<std::string> regLuaNames;
    Hyprutils::Utils::CScopeGuard rollback([&]() {
        if (committed)
            return;
        for (const auto& name : regLuaNames)
            HyprlandAPI::removeLuaFunction(handle, "hyprswhkd", name);
        if (g_state.hyprctlCmd) {
            HyprlandAPI::unregisterHyprCtlCommand(handle, g_state.hyprctlCmd);
            g_state.hyprctlCmd.reset();
        }
        teardownSocketServer();
        cancelAllDoLater();
        clearAllRunnerWatches();
        g_state.onKeyboardKey.reset();
        g_state.onKeyboardLayout.reset();
        g_state.onMouseButton.reset();
        g_state.onMouseAxis.reset();
        g_state.onConfigReloaded.reset();
        g_state.onSubmap.reset();
        g_state.onSessionLock.reset();
        g_state.hyprSubmapActive = false;
        if (EventLoop::mgr()) {
            if (g_state.chainTimeoutTimer)
                EventLoop::mgr()->removeTimer(g_state.chainTimeoutTimer);
            if (g_state.repeatTimer)
                EventLoop::mgr()->removeTimer(g_state.repeatTimer);
            if (g_state.fallbackReaperTimer)
                EventLoop::mgr()->removeTimer(g_state.fallbackReaperTimer);
        }
        g_state.chainTimeoutTimer.reset();
        g_state.repeatTimer.reset();
        g_state.fallbackReaperTimer.reset();
        closeStatusFifo();
        g_state.runner.reset();
        g_state.runner.closeRedirFile();
        g_state.cfg    = {};
        g_state.handle = nullptr;
    });

    auto& cfg              = g_state.cfg;
    cfg.enabled            = makeShared<Config::Values::CBoolValue>("plugin:hyprswhkd:enabled", "Enable hyprswhkd hotkey matching", true);
    cfg.configPath         = makeShared<Config::Values::CStringValue>("plugin:hyprswhkd:config_path", "Main hyprswhkdrc configuration path", "");
    cfg.extraConfigs       = makeShared<Config::Values::CStringValue>("plugin:hyprswhkd:extra_configs", "Colon-separated extra hyprswhkdrc files", "");
    cfg.timeout            = makeShared<Config::Values::CIntValue>("plugin:hyprswhkd:timeout", "Chord chain timeout in seconds (0 disables)", HyprSwhkd::kDefaultTimeoutSec,
                                                                   Config::Values::SIntValueOptions{.min = 0, .max = 3600});
    cfg.abortKeysym        = makeShared<Config::Values::CStringValue>("plugin:hyprswhkd:abort_keysym", "Keysym name to abort chord chains", "Escape");
    cfg.mappingCount       = makeShared<Config::Values::CIntValue>("plugin:hyprswhkd:mapping_count", "Number of layout change events to handle (-1 = infinite)", -1,
                                                                   Config::Values::SIntValueOptions{.min = -1, .max = 100000});
    cfg.statusFifo         = makeShared<Config::Values::CStringValue>("plugin:hyprswhkd:status_fifo", "Optional status FIFO path (H/C/B/E/T protocol)", "");
    cfg.redirFile          = makeShared<Config::Values::CStringValue>("plugin:hyprswhkd:redir_file", "Optional command stdout/stderr redirection file", "");
    cfg.shell              = makeShared<Config::Values::CStringValue>("plugin:hyprswhkd:shell", "Shell executable override (defaults to HYPRSWHKD_SHELL then SHELL)", "");
    cfg.lockedKeysyms      = makeShared<Config::Values::CStringValue>("plugin:hyprswhkd:locked_keysyms", "Comma-separated keysyms allowed while session is locked", "");
    cfg.hyprctlFastPath    = makeShared<Config::Values::CBoolValue>("plugin:hyprswhkd:hyprctl_fast_path", "In-process fast path for pure literal hyprctl eval/hyprswhkd/dispatch commands", true);
    cfg.scrollEventDelayMs = makeShared<Config::Values::CIntValue>("plugin:hyprswhkd:scroll_event_delay_ms", "Minimum interval in ms between bound wheel detent firings", 120,
                                                                   Config::Values::SIntValueOptions{.min = 0, .max = 2000});
    cfg.notifications      = makeShared<Config::Values::CBoolValue>("plugin:hyprswhkd:notifications", "Show Hyprland notifications for hyprswhkdrc parse errors", true);

    auto regCfg = [&](const auto& v) {
        if (!v || !HyprlandAPI::addConfigValueV2(handle, v)) {
            hyprLogger()->log(Log::ERR, "hyprswhkd", "[hyprswhkd] Failed to register config value '{}'", v ? v->name() : "<null>");
            throw std::runtime_error("[hyprswhkd] Failed to register config value");
        }
    };
    regCfg(cfg.enabled);
    regCfg(cfg.configPath);
    regCfg(cfg.extraConfigs);
    regCfg(cfg.timeout);
    regCfg(cfg.abortKeysym);
    regCfg(cfg.mappingCount);
    regCfg(cfg.statusFifo);
    regCfg(cfg.redirFile);
    regCfg(cfg.shell);
    regCfg(cfg.lockedKeysyms);
    regCfg(cfg.hyprctlFastPath);
    regCfg(cfg.scrollEventDelayMs);
    regCfg(cfg.notifications);

    g_state.runner.setCallbacks(watchRunnerPidfd, nullptr);

    // EventLoop timers for chord chain timeout (-t) and press-only key auto-repeat.
    g_state.chainTimeoutTimer = makeShared<EventLoop::CEventLoopTimer>(
        std::nullopt,
        [](SP<EventLoop::CEventLoopTimer> /*self*/, void* /*data*/) {
            if (!g_state.engine.isChained() || g_state.engine.isLocked())
                return;
            stopRepeat();
            const auto evs = g_state.engine.handleTimeoutOrSigAlrm();
            writeStatusEvents(evs);
        },
        nullptr);

    g_state.repeatTimer = makeShared<EventLoop::CEventLoopTimer>(
        std::nullopt,
        [](SP<EventLoop::CEventLoopTimer> self, void* /*data*/) {
            if (!g_state.repeat.active || !g_state.engine.isGrabbed()) {
                stopRepeat();
                return;
            }
#if HYPRSWHKD_NEW_API
            if (Core::compositor() && !Core::compositor()->isSessionActive()) {
#else
            if (Core::compositor() && !Core::compositor()->m_sessionActive) {
#endif
                stopRepeat();
                return;
            }
            if (auto srcKb = g_state.repeat.sourceKb.lock()) {
                if (!srcKb->getPressed(g_state.repeat.keycode)) {
                    stopRepeat();
                    return;
                }
            } else {
                stopRepeat();
                return;
            }
            const bool locked = SessionLock::mgr() && SessionLock::mgr()->isSessionLocked();
            if (locked && !g_state.engine.config().lockedKeysyms.contains(g_state.repeat.keysym)) {
                stopRepeat();
                return;
            }
            if (!(g_state.repeat.command.sync && isSyncBusyNow())) {
                writeStatusEvents({StatusEvent{.prefix = 'C', .payload = g_state.repeat.command.command}});
                dispatchCommand(g_state.repeat.command);
            }
            if (!g_state.repeat.active)
                return;
            const int intervalMs = std::max(10, 1000 / std::max(1, g_state.repeat.rateHz));
            self->updateTimeout(std::chrono::milliseconds(intervalMs));
            if (EventLoop::mgr())
                EventLoop::mgr()->scheduleRecalc();
        },
        nullptr);

    g_state.fallbackReaperTimer = makeShared<EventLoop::CEventLoopTimer>(
        std::nullopt,
        [](SP<EventLoop::CEventLoopTimer> self, void* /*data*/) {
            g_state.runner.reapUnwatchedNonBlocking();
            if (g_state.runner.hasUnwatchedChildren()) {
                self->updateTimeout(std::chrono::milliseconds(250));
                if (EventLoop::mgr())
                    EventLoop::mgr()->scheduleRecalc();
            } else {
                self->updateTimeout(std::nullopt);
            }
        },
        nullptr);

    if (EventLoop::mgr()) {
        EventLoop::mgr()->addTimer(g_state.chainTimeoutTimer);
        EventLoop::mgr()->addTimer(g_state.repeatTimer);
        EventLoop::mgr()->addTimer(g_state.fallbackReaperTimer);
    }

    // EventBus input & lifecycle subscriptions.
    g_state.onKeyboardKey    = Event::bus()->m_events.input.keyboard.key.listen(onKeyboardKeyEvent);
    g_state.onMouseButton    = Event::bus()->m_events.input.mouse.button.listen(onMouseButtonEvent);
    g_state.onMouseAxis      = Event::bus()->m_events.input.mouse.axis.listen(onMouseAxisEvent);
    g_state.onKeyboardLayout = Event::bus()->m_events.input.keyboard.layout.listen([](SP<IKeyboard> kb, const std::string& /*layout*/) {
        if (!isUsableKeyboard(kb) || !kb->m_xkbKeymap)
            return;
        if (Seat::mgr()) {
            if (auto seatKb = Seat::mgr()->m_keyboard.lock(); seatKb && seatKb != kb)
                return;
        }
        if (g_state.engine.config().mappingCount == 0)
            return;
        const xkb_layout_index_t idx = safeKeyboardLayoutIndex(kb);
        g_state.xkbLookup            = std::make_unique<CXkbKeymapLookup>(kb->m_xkbKeymap, idx);
        g_state.usingFallbackLookup  = false;
        g_state.cachedKeymap         = kb->m_xkbKeymap;
        g_state.cachedLayout         = idx;
        g_state.engine.rebuildForKeymap(*g_state.xkbLookup, /*respectMappingCount=*/true);
    });

    g_state.onConfigReloaded = Event::bus()->m_events.config.reloaded.listen([]() {
        g_state.hyprSubmapActive = false;
        const bool cfgEnabled     = !g_state.cfg.enabled || g_state.cfg.enabled->value();
        const bool wasCfgEnabled  = g_state.lastCfgEnabled;
        g_state.lastCfgEnabled    = cfgEnabled;

        // Reload hyprswhkdrc on Hyprland config reload (`Super+Shift+R` / `hyprctl reload`) even when
        // a companion hyprswhkd proxy is attached, while preserving all proxy CLI options and grab state.
        if (!g_state.proxy.attached) {
            reloadConfiguration(false);
        } else {
            reloadConfiguration(true);
            if (!cfgEnabled) {
                std::vector<StatusEvent> evs;
                stopRepeat();
                disarmChainTimeout();
                endActiveDragIfAny();
                g_state.engine.setGrabbed(false, &evs);
                writeStatusEvents(evs);
            } else if (!wasCfgEnabled) {
                g_state.engine.setGrabbed(true);
            }
        }
    });

    // Yield input and abort any active hyprswhkd chain whenever Hyprland enters a native `define_submap`
    // (e.g. `binds.nix` Papyrus submaps), resuming automatically when Hyprland resets to default submap.
    g_state.onSubmap = Event::bus()->m_events.keybinds.submap.listen([](const std::string& submap) {
        g_state.hyprSubmapActive = !submap.empty();
        if (g_state.hyprSubmapActive) {
            stopRepeat();
            disarmChainTimeout();
            writeStatusEvents(g_state.engine.abortChain());
        }
    });

    if (SessionLock::mgr()) {
        g_state.onSessionLock = SessionLock::mgr()->m_events.lock.listen([]() {
            stopRepeat();
            disarmChainTimeout();
            endActiveDragIfAny();
            writeStatusEvents(g_state.engine.abortChain());
        });
    }

    // Register `hyprctl hyprswhkd ...` Socket1 IPC command.
    g_state.hyprctlCmd = HyprlandAPI::registerHyprCtlCommand(
        handle,
        IPC::Socket1::SCommand{
            .name    = "hyprswhkd",
            .match   = IPC::Socket1::COMMAND_MATCH_PREFIX,
            .handler = [](const IPC::Socket1::SRequest& req) -> IPC::Socket1::SResponse {
                constexpr std::string_view kCmdPrefix = "hyprswhkd";
                std::string_view           args       = req.command;
                if (args.starts_with(kCmdPrefix)) {
                    args.remove_prefix(kCmdPrefix.size());
                    if (!args.empty() && std::isspace(static_cast<unsigned char>(args[0])) == 0)
                        return IPC::Socket1::SResponse{"error: unknown command"};
                }
                return IPC::Socket1::SResponse{handleHyprswhkdCommand(args)};
            },
        });
    if (!g_state.hyprctlCmd) {
        hyprLogger()->log(Log::ERR, "hyprswhkd", "[hyprswhkd] Failed to register hyprctl 'hyprswhkd' command");
        throw std::runtime_error("[hyprswhkd] Failed to register hyprctl command");
    }

    // Register Lua API under hl.plugin.hyprswhkd.*
    regLuaNames.reserve(kLuaFunctions.size());
    for (const auto& [name, fn] : kLuaFunctions) {
        if (!HyprlandAPI::addLuaFunction(handle, "hyprswhkd", name, fn)) {
            hyprLogger()->log(Log::ERR, "hyprswhkd", "[hyprswhkd] Failed to register Lua function 'hl.plugin.hyprswhkd.{}'", name);
            throw std::runtime_error(std::format("[hyprswhkd] Failed to register Lua function '{}'", name));
        }
        regLuaNames.emplace_back(name);
    }

    setupSocketServer();
    reloadConfiguration(false);

    committed = true;
    return {"hyprswhkd", "1-1 baskerville/sxhkd v0.6.3 parity hotkey engine for Hyprland/Wayland", "nix-dots", HYPRSWHKD_VERSION};
}

APICALL EXPORT void PLUGIN_EXIT() {
    using namespace HyprSwhkdPlugin;

    HANDLE const handle = g_state.handle;

    stopRepeat();
    disarmChainTimeout();
    endActiveDragIfAny();
    teardownSocketServer();
    cancelAllDoLater();
    clearAllRunnerWatches();

    g_state.onKeyboardKey.reset();
    g_state.onKeyboardLayout.reset();
    g_state.onMouseButton.reset();
    g_state.onMouseAxis.reset();
    g_state.onConfigReloaded.reset();
    g_state.onSubmap.reset();
    g_state.onSessionLock.reset();

    if (EventLoop::mgr()) {
        if (g_state.chainTimeoutTimer)
            EventLoop::mgr()->removeTimer(g_state.chainTimeoutTimer);
        if (g_state.repeatTimer)
            EventLoop::mgr()->removeTimer(g_state.repeatTimer);
        if (g_state.fallbackReaperTimer)
            EventLoop::mgr()->removeTimer(g_state.fallbackReaperTimer);
    }
    g_state.chainTimeoutTimer.reset();
    g_state.repeatTimer.reset();
    g_state.fallbackReaperTimer.reset();

    if (handle) {
        if (g_state.hyprctlCmd) {
            HyprlandAPI::unregisterHyprCtlCommand(handle, g_state.hyprctlCmd);
            g_state.hyprctlCmd.reset();
        }
        for (const auto& [name, _] : kLuaFunctions)
            HyprlandAPI::removeLuaFunction(handle, "hyprswhkd", name);
    }

    closeStatusFifo();
    g_state.runner.reset();
    g_state.runner.closeRedirFile();
    g_state.engine.loadHotkeys({}, CDefaultXkbLookup{});
    g_state.swallowedKeycodes.clear();
    g_state.swallowedButtons.clear();
    g_state.heldEvdevButtons.clear();
    g_state.pressedKeySources.clear();
    g_state.lastPressedEvdevButton = 0;
    g_state.activeDragButton       = 0;
    g_state.hyprSubmapActive       = false;
    g_state.axisState              = {};
    g_state.repeat                 = {};
    g_state.activeConfigPath.clear();
    g_state.activeExtraConfigs.clear();
    g_state.lastWarningCount    = 0;
    g_state.lastErrorCount      = 0;
    g_state.reloadCount         = 0;
    g_state.lastCfgEnabled      = true;
    g_state.lastError.clear();
    g_state.xkbLookup.reset();
    g_state.usingFallbackLookup = true;
    g_state.cachedKeymap        = nullptr;
    g_state.cachedLayout        = 0;
    g_state.cfg                 = {};
    g_state.handle              = nullptr;
}
