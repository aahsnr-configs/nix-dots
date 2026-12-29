#include "Engine.hpp"
#include "KeysymTable.hpp"
#include "Parser.hpp"
#include "Protocol.hpp"
#include "Runner.hpp"
#include "Types.hpp"
#include "XkbResolver.hpp"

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
#include <hyprland/src/eventLoop/EventLoopManager.hpp>
#include <hyprland/src/eventLoop/EventLoopTimer.hpp>
#include <hyprland/src/input/InputManager.hpp>
#include <hyprland/src/ipc/s1/S1.hpp>
#include <hyprland/src/keybinds/MouseBindMode.hpp>
#include <hyprland/src/layout/LayoutManager.hpp>
#include <hyprland/src/layout/supplementary/DragController.hpp>
#include <hyprland/src/plugins/PluginAPI.hpp>
#include <hyprland/src/seat/SeatManager.hpp>
#include <hyprland/src/sessionLock/SessionLockManager.hpp>
#include <hyprutils/os/FileDescriptor.hpp>
#include <hyprutils/utils/ScopeGuard.hpp>

extern "C" {
#include <lauxlib.h>
#include <lua.h>
}

#include <algorithm>
#include <array>
#include <chrono>
#include <cmath>
#include <cstdint>
#include <cstring>
#include <errno.h>
#include <fcntl.h>
#include <format>
#include <memory>
#include <optional>
#include <stdexcept>
#include <string>
#include <string_view>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/un.h>
#include <unistd.h>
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

    struct SProxySession {
        bool                 attached       = false;
        int                  clientFd       = -1;
        int                  pid            = 0;
        std::string          readBuf;
        Proto::AttachPayload config;
        bool                 syncInFlight   = false;
        uint64_t             nextSeq        = 1;
        std::deque<Proto::ExecPayload> pendingSyncToProxy;
        WP<EventLoop::SReadableWaiter> waiter;
    };

    struct SRepeatState {
        bool           active  = false;
        uint32_t       keycode = 0;
        xkb_keysym_t   keysym  = XKB_KEY_NoSymbol;
        MatchedCommand command;
        int            rateHz = 40;
    };

    struct SAxisAccumState {
        bool     lastAxis = false;
        bool     lastSign = false;
        uint32_t lastTime = 0;
        int32_t  accum    = 0;
        uint32_t lastFire = 0;
    };

    struct SPluginState {
        HANDLE        handle = nullptr;
        SPluginConfig cfg;

        CHyprswhkdEngine                     engine;
        CCommandRunner                   runner;
        std::unique_ptr<IXkbLookup>      xkbLookup;
        xkb_keymap*                      cachedKeymap = nullptr;
        xkb_layout_index_t               cachedLayout = 0;

        int                              statusFifoFd = -1;
        std::string                      statusFifoPath;
        std::string                      activeConfigPath;
        std::vector<std::string>         activeExtraConfigs;
        size_t                           lastWarningCount = 0;
        size_t                           lastErrorCount   = 0;
        std::string                      lastError;

        // Unix socket server for companion `hyprswhkd` CLI/signal proxy.
        int                              listenFd = -1;
        std::string                      socketPath;
        WP<EventLoop::SReadableWaiter>   listenWaiter;
        SProxySession                    proxy;

        // Input tracking & interactive drag bridge.
        std::unordered_set<uint32_t>     swallowedKeycodes;
        std::unordered_set<uint32_t>     swallowedButtons;
        std::unordered_set<uint32_t>     heldEvdevButtons;
        uint32_t                         lastPressedEvdevButton = 0;
        uint32_t                         activeDragButton       = 0;
        SAxisAccumState                  axisState;
        SRepeatState                     repeat;

        // EventLoop timers.
        SP<EventLoop::CEventLoopTimer>   chainTimeoutTimer;
        SP<EventLoop::CEventLoopTimer>   repeatTimer;

        // Hyprctl & EventBus subscriptions.
        SP<IPC::Socket1::SCommand>       hyprctlCmd;
        CHyprSignalListener              onKeyboardKey;
        CHyprSignalListener              onKeyboardLayout;
        CHyprSignalListener              onMouseButton;
        CHyprSignalListener              onMouseAxis;
        CHyprSignalListener              onConfigReloaded;
        CHyprSignalListener              onSessionLock;
    };

    SPluginState g_state;

    namespace {
        int dupCloexec(int fd) {
            if (fd < 0)
                return -1;
            return fcntl(fd, F_DUPFD_CLOEXEC, 0);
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
            g_state.statusFifoPath.clear();
        }

        void openStatusFifo(const std::string& path) {
            if (path == g_state.statusFifoPath && (path.empty() || g_state.statusFifoFd >= 0))
                return;
            closeStatusFifo();
            if (path.empty())
                return;
            const int fd = open(path.c_str(), O_RDWR | O_NONBLOCK | O_CLOEXEC);
            if (fd < 0) {
                Log::logger()->log(Log::WARN, "hyprswhkd", "[hyprswhkd] Couldn't open status fifo '{}': {}", path, strerror(errno));
                return;
            }
            g_state.statusFifoFd   = fd;
            g_state.statusFifoPath = path;
        }

        void writeStatusEvents(const std::vector<StatusEvent>& events) {
            if (g_state.statusFifoFd < 0 || events.empty())
                return;
            for (const auto& ev : events) {
                const std::string line = ev.formatLine();
                const ssize_t     rc   = write(g_state.statusFifoFd, line.data(), line.size());
                (void)rc;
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

        SP<IKeyboard> resolveActiveKeyboard() {
            if (Seat::mgr()) {
                if (auto kb = Seat::mgr()->m_keyboard.lock(); kb && kb->m_xkbKeymap)
                    return kb;
            }
            if (Input::mgr()) {
                for (const auto& kb : Input::mgr()->m_keyboards) {
                    if (kb && kb->m_xkbKeymap)
                        return kb;
                }
            }
            return nullptr;
        }

        void ensureXkbLookupSynced(const SP<IKeyboard>& kb) {
            if (!kb || !kb->m_xkbKeymap) {
                if (!g_state.xkbLookup)
                    g_state.xkbLookup = std::make_unique<CDefaultXkbLookup>();
                return;
            }

            const xkb_layout_index_t layout = kb->getActiveLayoutIndex().value_or(kb->m_activeLayout);
            if (g_state.xkbLookup && g_state.cachedKeymap == kb->m_xkbKeymap && g_state.cachedLayout == layout)
                return;

            g_state.xkbLookup    = std::make_unique<CXkbKeymapLookup>(kb->m_xkbKeymap, layout);
            g_state.cachedKeymap = kb->m_xkbKeymap;
            g_state.cachedLayout = layout;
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
                    Log::logger()->log(Log::WARN, "hyprswhkd", "[hyprswhkd] Ignoring unknown locked_keysyms entry '{}'", name);
            }
            return out;
        }

        bool reloadConfiguration(bool fromProxy);
        bool sendToProxy(const std::string& payload);
        void detachProxy(bool reloadDefaults);
        void armClientWaiter();
        void armListenWaiter();
        std::string handleHyprswhkdCommand(std::string_view args);

        void startWindowDrag(eMouseBindMode mode) {
            if (!Input::mgr() || !Layout::mgr())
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
            if (!win && Desktop::focusState())
                win = Desktop::focusState()->window();

            if (!win || !win->mapped() || !win->layoutTarget())
                return;

            Layout::mgr()->beginDragTarget(win->layoutTarget(), mode);
            g_state.activeDragButton = btn;
        }

        void dispatchCommand(const MatchedCommand& cmd) {
            const bool fastPathEnabled = !g_state.cfg.hyprctlFastPath || g_state.cfg.hyprctlFastPath->value();
            const bool hasRedir        = g_state.proxy.attached ? !g_state.proxy.config.redirFile.empty() : g_state.runner.hasRedirFile();

            if (fastPathEnabled && !hasRedir) {
                if (auto fp = tryParsePureHyprctlFastPath(cmd.command)) {
                    auto payload = std::move(*fp);
                    if (EventLoop::mgr()) {
                        EventLoop::mgr()->doLater([p = std::move(payload)]() {
                            switch (p.kind) {
                                case FastPathKind::Eval: HyprlandAPI::invokeHyprctlCommand("eval", p.payload); break;
                                case FastPathKind::HyprswhkdInternal: (void)handleHyprswhkdCommand(p.payload); break;
                                case FastPathKind::Dispatch: HyprlandAPI::invokeHyprctlCommand("dispatch", p.payload); break;
                            }
                        });
                    }
                    return;
                }
            }

            if (g_state.proxy.attached && g_state.proxy.clientFd >= 0) {
                const uint64_t seq = g_state.proxy.nextSeq++;
                Proto::ExecPayload ep{.seq = seq, .command = cmd.command, .sync = cmd.sync};
                if (cmd.sync && g_state.proxy.syncInFlight) {
                    g_state.proxy.pendingSyncToProxy.push_back(std::move(ep));
                    return;
                }
                if (cmd.sync)
                    g_state.proxy.syncInFlight = true;
                if (!sendToProxy(Proto::encodeExec(ep))) {
                    detachProxy(true);
                    g_state.runner.submit(cmd.command, cmd.sync, seq);
                }
                return;
            }

            g_state.runner.submit(cmd.command, cmd.sync, 0);
        }

        bool isSyncBusyNow() {
            if (g_state.proxy.attached)
                return g_state.proxy.syncInFlight;
            return g_state.runner.isSyncBusy();
        }

        void watchRunnerPidfd(int pidfd, pid_t pid, bool isSync, uint64_t syncSeq) {
            if (!EventLoop::mgr() || pidfd < 0)
                return;
            const int dupFd = dupCloexec(pidfd);
            if (dupFd < 0)
                return;
            EventLoop::mgr()->doOnReadable(Hyprutils::OS::CFileDescriptor{dupFd}, [pid, pidfd, isSync, syncSeq]() {
                g_state.runner.onChildExited(pid, pidfd, isSync, syncSeq);
            });
        }

        bool reloadConfiguration(bool fromProxy) {
            stopRepeat();
            disarmChainTimeout();

            const auto kb = resolveActiveKeyboard();
            ensureXkbLookupSynced(kb);
            if (!g_state.xkbLookup)
                g_state.xkbLookup = std::make_unique<CDefaultXkbLookup>();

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
                g_state.runner.setHyprswhkdPid(p.pid);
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
                g_state.runner.setHyprswhkdPid(getpid());
            }

            xkb_keysym_t abortSym = kEscapeKeysym;
            if (!abortName.empty() && !parseKeysymName(abortName, abortSym)) {
                Log::logger()->log(Log::WARN, "hyprswhkd", "[hyprswhkd] Invalid abort_keysym '{}', using Escape", abortName);
                abortSym = kEscapeKeysym;
            }
            ecfg.abortKeysym = abortSym;

            g_state.runner.setShell(shellPath);
            if (!g_state.proxy.attached) {
                if (!g_state.runner.setRedirFile(redirPath))
                    Log::logger()->log(Log::WARN, "hyprswhkd", "[hyprswhkd] Failed to open redir_file '{}'", redirPath);
            } else {
                g_state.runner.closeRedirFile();
            }
            openStatusFifo(fifoPath);

            ParseResult pr;
            parseConfigFile(mainCfg, *g_state.xkbLookup, pr);
            for (const auto& extra : extras)
                parseConfigFile(extra, *g_state.xkbLookup, pr);

            size_t warnings = 0;
            size_t errors   = 0;
            std::string firstErr;
            for (const auto& d : pr.diagnostics) {
                if (d.severity == Diagnostic::Severity::Warning) {
                    ++warnings;
                    Log::logger()->log(Log::WARN, "hyprswhkd", "[hyprswhkd] {}:{}: {}", d.file, d.line, d.message);
                } else {
                    ++errors;
                    if (firstErr.empty())
                        firstErr = std::format("{}:{}: {}", d.file, d.line, d.message);
                    Log::logger()->log(Log::ERR, "hyprswhkd", "[hyprswhkd] {}:{}: {}", d.file, d.line, d.message);
                }
            }

            g_state.activeConfigPath   = mainCfg;
            g_state.activeExtraConfigs = extras;
            g_state.lastWarningCount   = warnings;
            g_state.lastErrorCount     = errors;
            g_state.lastError          = firstErr;

            g_state.engine.configure(ecfg, *g_state.xkbLookup);
            g_state.engine.loadHotkeys(std::move(pr.hotkeys), *g_state.xkbLookup);

            const bool enabled = !g_state.cfg.enabled || g_state.cfg.enabled->value();
            if (!fromProxy)
                g_state.engine.setGrabbed(enabled);

            Log::logger()->log(Log::INFO, "hyprswhkd", "[hyprswhkd] Loaded {} hotkeys from '{}' (+{} extra, {} warnings, {} errors)",
                               g_state.engine.hotkeys().size(), mainCfg, extras.size(), warnings, errors);

            if (errors > 0 && !pr.fileOpenError) {
                notifyUser(std::format("{} config error(s): {}", errors, firstErr), true);
            }
            return !pr.fileOpenError && errors == 0;
        }

        bool sendToProxy(const std::string& payload) {
            if (g_state.proxy.clientFd < 0)
                return false;
            size_t written = 0;
            while (written < payload.size()) {
                const ssize_t n = send(g_state.proxy.clientFd, payload.data() + written, payload.size() - written, MSG_NOSIGNAL);
                if (n < 0) {
                    if (errno == EINTR)
                        continue;
                    return false;
                }
                if (n == 0)
                    return false;
                written += static_cast<size_t>(n);
            }
            return true;
        }

        void detachProxy(bool reloadDefaults) {
            if (EventLoop::mgr() && !g_state.proxy.waiter.expired())
                EventLoop::mgr()->removeReadableWaiter(g_state.proxy.waiter);
            g_state.proxy.waiter.reset();
            if (g_state.proxy.clientFd >= 0) {
                close(g_state.proxy.clientFd);
                g_state.proxy.clientFd = -1;
            }
            const bool wasAttached = g_state.proxy.attached;
            g_state.proxy.attached     = false;
            g_state.proxy.pid          = 0;
            g_state.proxy.readBuf.clear();
            g_state.proxy.syncInFlight = false;
            g_state.proxy.pendingSyncToProxy.clear();

            if (wasAttached && reloadDefaults && g_state.handle) {
                Log::logger()->log(Log::INFO, "hyprswhkd", "[hyprswhkd] Companion hyprswhkd detached; reverting to plugin config");
                reloadConfiguration(false);
            }
        }

        void handleProxyMessage(const Proto::Message& msg) {
            if (msg.type == "attach" && msg.attach.has_value()) {
                g_state.proxy.attached = true;
                g_state.proxy.pid      = msg.attach->pid;
                g_state.proxy.config   = *msg.attach;
                const bool ok          = reloadConfiguration(true);
                g_state.engine.setGrabbed(true);
                sendToProxy(Proto::encodeAck(Proto::AckPayload{
                    .ok       = ok,
                    .hotkeys  = g_state.engine.hotkeys().size(),
                    .warnings = g_state.lastWarningCount,
                    .error    = g_state.lastError,
                }));
                return;
            }

            if (msg.type == "reload") {
                const bool ok = reloadConfiguration(true);
                sendToProxy(Proto::encodeAck(Proto::AckPayload{
                    .ok       = ok,
                    .hotkeys  = g_state.engine.hotkeys().size(),
                    .warnings = g_state.lastWarningCount,
                    .error    = g_state.lastError,
                }));
                return;
            }

            if (msg.type == "toggle_grab") {
                std::vector<StatusEvent> evs;
                stopRepeat();
                disarmChainTimeout();
                endActiveDragIfAny();
                g_state.engine.toggleGrab(&evs);
                writeStatusEvents(evs);
                sendToProxy(Proto::encodeAck(Proto::AckPayload{.ok = true, .hotkeys = g_state.engine.hotkeys().size(), .warnings = 0, .error = {}}));
                return;
            }

            if (msg.type == "abort_chain") {
                stopRepeat();
                disarmChainTimeout();
                const auto evs = msg.emitTimeout ? g_state.engine.handleTimeoutOrSigAlrm() : g_state.engine.abortChain();
                writeStatusEvents(evs);
                sendToProxy(Proto::encodeAck(Proto::AckPayload{.ok = true, .hotkeys = g_state.engine.hotkeys().size(), .warnings = 0, .error = {}}));
                return;
            }

            if (msg.type == "sync_done") {
                g_state.proxy.syncInFlight = false;
                if (!g_state.proxy.pendingSyncToProxy.empty()) {
                    Proto::ExecPayload next = std::move(g_state.proxy.pendingSyncToProxy.front());
                    g_state.proxy.pendingSyncToProxy.pop_front();
                    g_state.proxy.syncInFlight = true;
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

        void onProxyReadable() {
            if (g_state.proxy.clientFd < 0)
                return;

            char buf[4096];
            while (true) {
                const ssize_t n = recv(g_state.proxy.clientFd, buf, sizeof(buf), MSG_DONTWAIT);
                if (n > 0) {
                    if (g_state.proxy.readBuf.size() + static_cast<size_t>(n) > Proto::kMaxLineBytes * 4) {
                        Log::logger()->log(Log::ERR, "hyprswhkd", "[hyprswhkd] Proxy line buffer overflow; disconnecting");
                        detachProxy(true);
                        return;
                    }
                    g_state.proxy.readBuf.append(buf, static_cast<size_t>(n));
                    continue;
                }
                if (n == 0) {
                    detachProxy(true);
                    return;
                }
                if (errno == EINTR)
                    continue;
                if (errno == EAGAIN || errno == EWOULDBLOCK)
                    break;
                detachProxy(true);
                return;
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

            if (g_state.proxy.clientFd >= 0)
                armClientWaiter();
        }

        void armClientWaiter() {
            if (!EventLoop::mgr() || g_state.proxy.clientFd < 0)
                return;
            const int dupFd = dupCloexec(g_state.proxy.clientFd);
            if (dupFd < 0)
                return;
            g_state.proxy.waiter = EventLoop::mgr()->doOnReadable(Hyprutils::OS::CFileDescriptor{dupFd}, []() { onProxyReadable(); });
        }

        void onListenSocketReadable() {
            if (g_state.listenFd < 0)
                return;

            while (true) {
                const int cfd = accept4(g_state.listenFd, nullptr, nullptr, SOCK_NONBLOCK | SOCK_CLOEXEC);
                if (cfd < 0) {
                    if (errno == EINTR)
                        continue;
                    break;
                }

                // Enforce same-UID peer credentials (zero privilege boundary leak).
                struct ucred cred{};
                socklen_t    credLen = sizeof(cred);
                if (getsockopt(cfd, SOL_SOCKET, SO_PEERCRED, &cred, &credLen) != 0 || cred.uid != geteuid()) {
                    Log::logger()->log(Log::WARN, "hyprswhkd", "[hyprswhkd] Rejected unauthorized socket client uid={}", cred.uid);
                    close(cfd);
                    continue;
                }

                // Replace any previous companion proxy cleanly.
                if (g_state.proxy.clientFd >= 0)
                    detachProxy(false);

                g_state.proxy.clientFd = cfd;
                g_state.proxy.readBuf.clear();
                armClientWaiter();
            }

            if (g_state.listenFd >= 0)
                armListenWaiter();
        }

        void armListenWaiter() {
            if (!EventLoop::mgr() || g_state.listenFd < 0)
                return;
            const int dupFd = dupCloexec(g_state.listenFd);
            if (dupFd < 0)
                return;
            g_state.listenWaiter = EventLoop::mgr()->doOnReadable(Hyprutils::OS::CFileDescriptor{dupFd}, []() { onListenSocketReadable(); });
        }

        void setupSocketServer() {
            auto pathOpt = Proto::resolveSocketPath();
            if (!pathOpt) {
                Log::logger()->log(Log::WARN, "hyprswhkd", "[hyprswhkd] Cannot resolve runtime socket path; companion CLI disabled");
                return;
            }
            const std::string& path = *pathOpt;
            if (path.size() >= sizeof(sockaddr_un::sun_path)) {
                Log::logger()->log(Log::ERR, "hyprswhkd", "[hyprswhkd] Socket path too long: '{}'", path);
                return;
            }

            const int fd = socket(AF_UNIX, SOCK_STREAM | SOCK_NONBLOCK | SOCK_CLOEXEC, 0);
            if (fd < 0) {
                Log::logger()->log(Log::ERR, "hyprswhkd", "[hyprswhkd] Failed to create Unix socket: {}", strerror(errno));
                return;
            }

            unlink(path.c_str());

            sockaddr_un addr{};
            addr.sun_family = AF_UNIX;
            std::memcpy(addr.sun_path, path.c_str(), path.size() + 1);

            const mode_t oldMask = umask(0177);
            const int    bindRc  = bind(fd, reinterpret_cast<const sockaddr*>(&addr), sizeof(addr));
            umask(oldMask);

            if (bindRc != 0) {
                Log::logger()->log(Log::ERR, "hyprswhkd", "[hyprswhkd] Failed to bind '{}': {}", path, strerror(errno));
                close(fd);
                return;
            }
            chmod(path.c_str(), 0600);

            if (listen(fd, 4) != 0) {
                Log::logger()->log(Log::ERR, "hyprswhkd", "[hyprswhkd] Failed to listen on '{}': {}", path, strerror(errno));
                close(fd);
                unlink(path.c_str());
                return;
            }

            g_state.listenFd   = fd;
            g_state.socketPath = path;
            armListenWaiter();
            Log::logger()->log(Log::INFO, "hyprswhkd", "[hyprswhkd] Listening for companion hyprswhkd on '{}'", path);
        }

        void teardownSocketServer() {
            detachProxy(false);
            if (EventLoop::mgr() && !g_state.listenWaiter.expired())
                EventLoop::mgr()->removeReadableWaiter(g_state.listenWaiter);
            g_state.listenWaiter.reset();
            if (g_state.listenFd >= 0) {
                close(g_state.listenFd);
                g_state.listenFd = -1;
            }
            if (!g_state.socketPath.empty()) {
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
                    const int delayMs     = (kb && kb->m_repeatDelay > 0) ? kb->m_repeatDelay : 260;
                    const int rateHz      = (kb && kb->m_repeatRate > 0) ? kb->m_repeatRate : 40;
                    g_state.repeat.active = true;
                    g_state.repeat.keycode = keycode;
                    g_state.repeat.keysym  = keysym;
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
            if (info.cancelled)
                return;

            const auto kb = resolveActiveKeyboard();
            if (kb && (!kb->m_enabled || !kb->m_allowed || !kb->m_allowBinds))
                return;
            if (kb && kb->isVirtual() && Input::mgr() && Input::mgr()->shouldIgnoreVirtualKeyboard(kb))
                return;

            ensureXkbLookupSynced(kb);
            if (!g_state.xkbLookup)
                return;

            const uint32_t xkbKc   = e.keycode + 8;
            const bool     pressed = (e.state == WL_KEYBOARD_KEY_STATE_PRESSED);

            if (!pressed) {
                if (g_state.repeat.active && (g_state.repeat.keycode == e.keycode || g_state.xkbLookup->modfieldFromKeycode(xkbKc) != 0))
                    stopRepeat();
            } else if (g_state.repeat.active && g_state.repeat.keycode != e.keycode) {
                stopRepeat();
            }

            xkb_keysym_t baseSym = g_state.xkbLookup->baseKeysymForKeycode(xkbKc);
            if (baseSym == XKB_KEY_NoSymbol && kb) {
                if (xkb_state* st = kb->m_xkbSymState ? kb->m_xkbSymState : kb->m_xkbState)
                    baseSym = xkb_state_key_get_one_sym(st, xkbKc);
            }
            if (baseSym == XKB_KEY_NoSymbol) {
                if (!pressed && g_state.swallowedKeycodes.erase(e.keycode) > 0)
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

            const bool  sessionLocked = SessionLock::mgr() && SessionLock::mgr()->isSessionLocked();
            const auto  res           = g_state.engine.processInput(ev, sessionLocked);

            handleMatchSideEffects(res, pressed ? e.keycode : 0, baseSym, kb);

            if (res.grabbedByEngine) {
                if (res.swallowEvent) {
                    if (pressed)
                        g_state.swallowedKeycodes.insert(e.keycode);
                    else
                        g_state.swallowedKeycodes.erase(e.keycode);
                    info.cancelled = true;
                } else if (!pressed) {
                    g_state.swallowedKeycodes.erase(e.keycode);
                }
                return;
            }

            if (!pressed && g_state.swallowedKeycodes.erase(e.keycode) > 0)
                info.cancelled = true;
        }

        void onMouseButtonEvent(Input::SPointerButtonEvent e, Event::SCallbackInfo& info) {
            if (info.cancelled)
                return;

            const bool pressed = (e.state == WL_POINTER_BUTTON_STATE_PRESSED);
            if (pressed) {
                g_state.heldEvdevButtons.insert(e.button);
                g_state.lastPressedEvdevButton = e.button;
            } else {
                g_state.heldEvdevButtons.erase(e.button);
            }

            // Always end an active drag started via `hyprctl hyprswhkd drag` on release of its initiating button,
            // even if Super was released earlier.
            if (!pressed && g_state.activeDragButton != 0 && e.button == g_state.activeDragButton) {
                endActiveDragIfAny();
                g_state.swallowedButtons.erase(e.button);
                info.cancelled = true;
                return;
            }

            const auto x11BtnOpt = evdevButtonToX11(e.button);
            if (!x11BtnOpt) {
                if (!pressed && g_state.swallowedButtons.erase(e.button) > 0)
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
                } else if (!pressed) {
                    g_state.swallowedButtons.erase(e.button);
                }
                return;
            }

            if (!pressed && g_state.swallowedButtons.erase(e.button) > 0)
                info.cancelled = true;
        }

        void onMouseAxisEvent(Input::SPointerAxisEvent e, Event::SCallbackInfo& info) {
            if (info.cancelled)
                return;

            const bool horizontal = (e.axis == WL_POINTER_AXIS_HORIZONTAL_SCROLL);
            int32_t    v120       = e.deltaDiscrete;
            if (v120 == 0 && std::abs(e.delta) > 0.001)
                v120 = static_cast<int32_t>(std::round(e.delta * 8.0));
            if (v120 == 0)
                return;

            const bool positive = (v120 > 0);
            const bool timedOut = (e.timeMs < g_state.axisState.lastTime) || ((e.timeMs - g_state.axisState.lastTime) > 500u);
            if (horizontal != g_state.axisState.lastAxis || positive != g_state.axisState.lastSign || timedOut)
                g_state.axisState.accum = 0;

            g_state.axisState.lastAxis = horizontal;
            g_state.axisState.lastSign = positive;
            g_state.axisState.lastTime = e.timeMs;

            // Check whether this scroll button is actually grabbed before swallowing high-res ticks.
            const uint8_t  x11Btn        = axisDirectionToX11Button(horizontal, positive);
            const uint16_t mods          = Input::mgr() ? static_cast<uint16_t>(Input::mgr()->getModsFromAllKBs()) : kModNone;
            const bool     sessionLocked = SessionLock::mgr() && SessionLock::mgr()->isSessionLocked();

            g_state.axisState.accum += std::abs(v120);
            if (g_state.axisState.accum < 120)
                return;

            const int detents = g_state.axisState.accum / 120;
            g_state.axisState.accum %= 120;

            const int64_t delayMs = g_state.cfg.scrollEventDelayMs ? std::max<int64_t>(0, g_state.cfg.scrollEventDelayMs->value()) : 120;
            if (delayMs > 0 && g_state.axisState.lastFire != 0 && e.timeMs >= g_state.axisState.lastFire &&
                static_cast<int64_t>(e.timeMs - g_state.axisState.lastFire) < delayMs) {
                // Still consume scroll event if a press binding exists on this wheel button + mods so rapid scroll doesn't leak.
                const InputEvent probe{
                    .eventType = EventType::ButtonPress,
                    .keysym    = XKB_KEY_NoSymbol,
                    .button    = x11Btn,
                    .modfield  = mods,
                };
                for (const auto& hk : g_state.engine.hotkeys()) {
                    if (!hk.chain.empty() && CHyprswhkdEngine::matchChord(hk.chain.head(), probe.eventType, XKB_KEY_NoSymbol, x11Btn,
                                                                      static_cast<uint16_t>(mods & kModStateMask))) {
                        if (!hk.chain.head().replayEvent)
                            info.cancelled = true;
                        break;
                    }
                }
                return;
            }

            bool anySwallowed = false;
            for (int i = 0; i < detents; ++i) {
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
                    g_state.axisState.lastFire = e.timeMs;
                    if (delayMs > 0)
                        break;
                }
            }

            if (anySwallowed)
                info.cancelled = true;
        }

        std::string statusJson() {
            const int activePid = g_state.proxy.attached ? g_state.proxy.pid : static_cast<int>(getpid());
            return std::format(
                "{{\"version\":\"{}\",\"attached\":{},\"pid\":{},\"grabbed\":{},\"chained\":{},\"locked\":{},\"hotkeys\":{},\"warnings\":{},\"errors\":{},\"config\":\"{}\",\"socket\":\"{}\"}}",
                HYPRSWHKD_VERSION, g_state.proxy.attached ? "true" : "false", activePid, g_state.engine.isGrabbed() ? "true" : "false",
                g_state.engine.isChained() ? "true" : "false", g_state.engine.isLocked() ? "true" : "false", g_state.engine.hotkeys().size(),
                g_state.lastWarningCount, g_state.lastErrorCount, Proto::jsonEscape(g_state.activeConfigPath), Proto::jsonEscape(g_state.socketPath));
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
            const size_t      sp      = trimmed.find(' ');
            const std::string sub     = (sp == std::string::npos) ? trimmed : trimmed.substr(0, sp);
            const std::string rest    = (sp == std::string::npos) ? std::string{} : trimCopy(trimmed.substr(sp + 1));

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
            if (mode == "move")
                startWindowDrag(MBIND_MOVE);
            else if (mode == "resize")
                startWindowDrag(MBIND_RESIZE);
            else if (mode == "end")
                endActiveDragIfAny();
            return 0;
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
        g_state.onKeyboardKey.reset();
        g_state.onKeyboardLayout.reset();
        g_state.onMouseButton.reset();
        g_state.onMouseAxis.reset();
        g_state.onConfigReloaded.reset();
        g_state.onSessionLock.reset();
        if (EventLoop::mgr()) {
            if (g_state.chainTimeoutTimer)
                EventLoop::mgr()->removeTimer(g_state.chainTimeoutTimer);
            if (g_state.repeatTimer)
                EventLoop::mgr()->removeTimer(g_state.repeatTimer);
        }
        g_state.chainTimeoutTimer.reset();
        g_state.repeatTimer.reset();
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
            Log::logger()->log(Log::ERR, "hyprswhkd", "[hyprswhkd] Failed to register config value '{}'", v ? v->name() : "<null>");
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
            const bool locked = SessionLock::mgr() && SessionLock::mgr()->isSessionLocked();
            if (locked && !g_state.engine.config().lockedKeysyms.contains(g_state.repeat.keysym)) {
                stopRepeat();
                return;
            }
            if (!(g_state.repeat.command.sync && isSyncBusyNow())) {
                writeStatusEvents({StatusEvent{.prefix = 'C', .payload = g_state.repeat.command.command}});
                dispatchCommand(g_state.repeat.command);
            }
            const int intervalMs = std::max(10, 1000 / std::max(1, g_state.repeat.rateHz));
            self->updateTimeout(std::chrono::milliseconds(intervalMs));
            if (EventLoop::mgr())
                EventLoop::mgr()->scheduleRecalc();
        },
        nullptr);

    if (EventLoop::mgr()) {
        EventLoop::mgr()->addTimer(g_state.chainTimeoutTimer);
        EventLoop::mgr()->addTimer(g_state.repeatTimer);
    }

    // EventBus input & lifecycle subscriptions.
    g_state.onKeyboardKey    = Event::bus()->m_events.input.keyboard.key.listen(onKeyboardKeyEvent);
    g_state.onMouseButton    = Event::bus()->m_events.input.mouse.button.listen(onMouseButtonEvent);
    g_state.onMouseAxis      = Event::bus()->m_events.input.mouse.axis.listen(onMouseAxisEvent);
    g_state.onKeyboardLayout = Event::bus()->m_events.input.keyboard.layout.listen([](SP<IKeyboard> kb, const std::string& /*layout*/) {
        if (!kb || !kb->m_xkbKeymap)
            return;
        const xkb_layout_index_t idx = kb->getActiveLayoutIndex().value_or(kb->m_activeLayout);
        g_state.xkbLookup            = std::make_unique<CXkbKeymapLookup>(kb->m_xkbKeymap, idx);
        g_state.cachedKeymap         = kb->m_xkbKeymap;
        g_state.cachedLayout         = idx;
        g_state.engine.rebuildForKeymap(*g_state.xkbLookup, /*respectMappingCount=*/true);
    });

    g_state.onConfigReloaded = Event::bus()->m_events.config.reloaded.listen([]() {
        // When a companion hyprswhkd proxy owns active options, preserve its flags while refreshing lockscreen allowlist.
        if (!g_state.proxy.attached) {
            reloadConfiguration(false);
        } else {
            EngineConfig ecfg = g_state.engine.config();
            ecfg.lockedKeysyms = parseLockedKeysymsConfig();
            if (g_state.xkbLookup)
                g_state.engine.configure(ecfg, *g_state.xkbLookup);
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
                if (args.starts_with(kCmdPrefix))
                    args.remove_prefix(kCmdPrefix.size());
                return IPC::Socket1::SResponse{handleHyprswhkdCommand(args)};
            },
        });
    if (!g_state.hyprctlCmd) {
        Log::logger()->log(Log::ERR, "hyprswhkd", "[hyprswhkd] Failed to register hyprctl 'hyprswhkd' command");
        throw std::runtime_error("[hyprswhkd] Failed to register hyprctl command");
    }

    // Register Lua API under hl.plugin.hyprswhkd.*
    regLuaNames.reserve(kLuaFunctions.size());
    for (const auto& [name, fn] : kLuaFunctions) {
        if (!HyprlandAPI::addLuaFunction(handle, "hyprswhkd", name, fn)) {
            Log::logger()->log(Log::ERR, "hyprswhkd", "[hyprswhkd] Failed to register Lua function 'hl.plugin.hyprswhkd.{}'", name);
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

    g_state.onKeyboardKey.reset();
    g_state.onKeyboardLayout.reset();
    g_state.onMouseButton.reset();
    g_state.onMouseAxis.reset();
    g_state.onConfigReloaded.reset();
    g_state.onSessionLock.reset();

    if (EventLoop::mgr()) {
        if (g_state.chainTimeoutTimer)
            EventLoop::mgr()->removeTimer(g_state.chainTimeoutTimer);
        if (g_state.repeatTimer)
            EventLoop::mgr()->removeTimer(g_state.repeatTimer);
    }
    g_state.chainTimeoutTimer.reset();
    g_state.repeatTimer.reset();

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
    g_state.swallowedKeycodes.clear();
    g_state.swallowedButtons.clear();
    g_state.heldEvdevButtons.clear();
    g_state.xkbLookup.reset();
    g_state.cachedKeymap = nullptr;
    g_state.cfg          = {};
    g_state.handle       = nullptr;
}
