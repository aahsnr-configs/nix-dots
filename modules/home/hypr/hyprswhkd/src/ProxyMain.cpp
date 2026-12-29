#include "KeysymTable.hpp"
#include "Parser.hpp"
#include "Protocol.hpp"
#include "Runner.hpp"
#include "Types.hpp"
#include "XkbResolver.hpp"

#include <charconv>
#include <chrono>
#include <csignal>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <errno.h>
#include <fcntl.h>
#include <filesystem>
#include <getopt.h>
#include <iostream>
#include <poll.h>
#include <string>
#include <string_view>
#include <sys/signalfd.h>
#include <sys/socket.h>
#include <sys/un.h>
#include <thread>
#include <unistd.h>
#include <vector>

#ifndef HYPRSWHKD_VERSION
#define HYPRSWHKD_VERSION "0.6.3"
#endif

namespace {

    using namespace HyprSwhkd;

    constexpr size_t kMaxWriteBufBytes = 256u * 1024u;

    void printUsage() {
        std::printf("hyprswhkd [-h|-v|-m COUNT|-t TIMEOUT|-c CONFIG_FILE|-r REDIR_FILE|-s STATUS_FIFO|-a ABORT_KEYSYM] [EXTRA_CONFIG ...]\n");
    }

    bool parseStrictInt(std::string_view sv, int minVal, int maxVal, int& out) {
        if (sv.empty())
            return false;
        int val = 0;
        const auto [ptr, ec] = std::from_chars(sv.data(), sv.data() + sv.size(), val);
        if (ec != std::errc{} || ptr != sv.data() + sv.size())
            return false;
        if (val < minVal || val > maxVal)
            return false;
        out = val;
        return true;
    }

    std::string toAbsolutePath(const std::string& p) {
        if (p.empty() || p[0] == '/')
            return p;
        std::error_code ec;
        const auto      abs = std::filesystem::absolute(p, ec);
        return ec ? p : abs.string();
    }

    bool flushWriteBuffer(int fd, std::string& writeBuf, bool blockingFallback = false) {
        while (!writeBuf.empty()) {
            const int     flags = MSG_NOSIGNAL | (blockingFallback ? 0 : MSG_DONTWAIT);
            const ssize_t n     = send(fd, writeBuf.data(), writeBuf.size(), flags);
            if (n > 0) {
                writeBuf.erase(0, static_cast<size_t>(n));
                continue;
            }
            if (n < 0 && errno == EINTR)
                continue;
            if (!blockingFallback && n < 0 && (errno == EAGAIN || errno == EWOULDBLOCK))
                return true;
            return false;
        }
        return true;
    }

    bool queueMessage(int fd, std::string& writeBuf, std::string_view data) {
        if (!Proto::isValidEncodedLine(data))
            return false;
        if (writeBuf.size() + data.size() > kMaxWriteBufBytes)
            return false;
        writeBuf.append(data);
        return flushWriteBuffer(fd, writeBuf, false);
    }

    bool isTransientConnectError(int err) {
        return err == ENOENT || err == ECONNREFUSED || err == EAGAIN || err == EINTR;
    }

    bool isReconnectEnabled() {
        const char* env = std::getenv("HYPRSWHKD_RECONNECT");
        return env != nullptr && std::string_view(env) == "1";
    }

    int tryConnectOnce(const std::string& socketPath, int& outErrno) {
        if (socketPath.size() >= sizeof(sockaddr_un::sun_path)) {
            outErrno = ENAMETOOLONG;
            return -1;
        }

        sockaddr_un addr{};
        addr.sun_family = AF_UNIX;
        std::memcpy(addr.sun_path, socketPath.c_str(), socketPath.size() + 1);

        const int fd = socket(AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC, 0);
        if (fd < 0) {
            outErrno = errno;
            return -1;
        }
        if (connect(fd, reinterpret_cast<const sockaddr*>(&addr), sizeof(addr)) == 0) {
            const int fl = fcntl(fd, F_GETFL, 0);
            if (fl < 0 || fcntl(fd, F_SETFL, fl | O_NONBLOCK) < 0) {
                outErrno = errno;
                close(fd);
                return -1;
            }
            outErrno = 0;
            return fd;
        }
        outErrno = errno;
        close(fd);
        return -1;
    }

    int connectWithRetry(const std::string& socketPath, int maxRetries = 30) {
        int lastErrno = ENOENT;
        for (int attempt = 0; attempt < maxRetries; ++attempt) {
            const int fd = tryConnectOnce(socketPath, lastErrno);
            if (fd >= 0)
                return fd;
            if (!isTransientConnectError(lastErrno))
                break;
            if (attempt + 1 < maxRetries)
                std::this_thread::sleep_for(std::chrono::milliseconds(100));
        }
        errno = lastErrno;
        return -1;
    }

    int runCheckMode(const std::string& mainCfg, const std::vector<std::string>& extraCfgs, const std::string& abortKeysymName, bool strictWarnings,
                     bool dumpJson) {
        xkb_keysym_t abortSym = kEscapeKeysym;
        if (!parseKeysymName(abortKeysymName, abortSym)) {
            std::fprintf(stderr, "Invalid abort keysym name: %s.\n", abortKeysymName.c_str());
            return EXIT_FAILURE;
        }

        const char* layoutEnv  = std::getenv("XKB_DEFAULT_LAYOUT");
        const char* variantEnv = std::getenv("XKB_DEFAULT_VARIANT");
        const char* optionsEnv = std::getenv("XKB_DEFAULT_OPTIONS");
        const auto  xkb        = CXkbKeymapLookup::createFromRuleNames((layoutEnv && *layoutEnv) ? layoutEnv : "us", variantEnv ? variantEnv : "",
                                                                       optionsEnv ? optionsEnv : "");
        if (!xkb.valid()) {
            std::fprintf(stderr, "hyprswhkd: failed to compile XKB keymap (check XKB_CONFIG_ROOT / XKB_DEFAULT_LAYOUT).\n");
            return EXIT_FAILURE;
        }

        ParseResult pr;
        parseConfigFile(mainCfg, xkb, pr);
        for (const auto& extra : extraCfgs)
            parseConfigFile(extra, xkb, pr);

        size_t warnings = 0;
        size_t errors   = 0;
        for (const auto& d : pr.diagnostics) {
            if (d.severity == Diagnostic::Severity::Warning) {
                ++warnings;
                std::fprintf(stderr, "warning: %s:%zu: %s\n", d.file.c_str(), d.line, d.message.c_str());
            } else {
                ++errors;
                std::fprintf(stderr, "error: %s:%zu: %s\n", d.file.c_str(), d.line, d.message.c_str());
            }
        }

        const bool failed = pr.fileOpenError || errors > 0 || (strictWarnings && warnings > 0);

        if (dumpJson) {
            std::printf("{\"hotkeys\":[");
            for (size_t i = 0; i < pr.hotkeys.size(); ++i) {
                if (i > 0)
                    std::printf(",");
                std::string chainRepr;
                for (size_t j = 0; j < pr.hotkeys[i].chain.chords.size(); ++j) {
                    if (j > 0)
                        chainRepr.append(pr.hotkeys[i].chain.chords[j - 1].lockChain ? " : " : " ; ");
                    chainRepr.append(pr.hotkeys[i].chain.chords[j].repr);
                }
                std::printf("{\"chain\":\"%s\",\"command\":\"%s\",\"sync\":%s}", Proto::jsonEscape(chainRepr).c_str(),
                            Proto::jsonEscape(pr.hotkeys[i].command).c_str(), pr.hotkeys[i].sync ? "true" : "false");
            }
            std::printf("],\"count\":%zu,\"warnings\":%zu,\"errors\":%zu}\n", pr.hotkeys.size(), warnings, errors);
        } else {
            std::printf("hyprswhkdrc %s: %zu hotkeys, %zu warnings, %zu errors\n", failed ? "FAILED" : "OK", pr.hotkeys.size(), warnings, errors);
        }

        return failed ? EXIT_FAILURE : EXIT_SUCCESS;
    }

} // namespace

int main(int argc, char* argv[]) {
    bool        checkOnly       = false;
    bool        strictWarnings  = false;
    bool        dumpJson        = false;
    int         mappingCount    = 0;
    int         timeoutSec      = kDefaultTimeoutSec;
    std::string configPath;
    std::string redirFile;
    std::string statusFifo;
    std::string abortKeysymName = "Escape";

    enum LongOpt : int {
        kOptCheck = 1000,
        kOptStrictWarnings,
        kOptDumpJson,
    };

    static constexpr option kLongOpts[] = {
        {"check", no_argument, nullptr, kOptCheck},
        {"strict-warnings", no_argument, nullptr, kOptStrictWarnings},
        {"dump-json", no_argument, nullptr, kOptDumpJson},
        {nullptr, 0, nullptr, 0},
    };

    int opt = 0;
    while ((opt = getopt_long(argc, argv, "hvm:t:c:r:s:a:", kLongOpts, nullptr)) != -1) {
        switch (opt) {
            case 'v': std::printf("%s\n", HYPRSWHKD_VERSION); return EXIT_SUCCESS;
            case 'h': printUsage(); return EXIT_SUCCESS;
            case kOptCheck: checkOnly = true; break;
            case kOptStrictWarnings: strictWarnings = true; break;
            case kOptDumpJson: dumpJson = true; break;
            case 'm':
                if (!parseStrictInt(optarg, -1, 100000, mappingCount)) {
                    std::fprintf(stderr, "hyprswhkd: invalid mapping count: '%s' (expected -1..100000).\n", optarg);
                    return EXIT_FAILURE;
                }
                break;
            case 't':
                if (!parseStrictInt(optarg, 0, 3600, timeoutSec)) {
                    std::fprintf(stderr, "hyprswhkd: invalid timeout: '%s' (expected 0..3600).\n", optarg);
                    return EXIT_FAILURE;
                }
                break;
            case 'c': configPath = optarg; break;
            case 'r': redirFile = optarg; break;
            case 's': statusFifo = optarg; break;
            case 'a': {
                xkb_keysym_t sym = XKB_KEY_NoSymbol;
                if (!parseKeysymName(optarg, sym)) {
                    std::fprintf(stderr, "hyprswhkd: invalid abort keysym name: '%s'.\n", optarg);
                    return EXIT_FAILURE;
                }
                abortKeysymName = optarg;
                break;
            }
            default: printUsage(); return EXIT_FAILURE;
        }
    }

    if (!checkOnly && (strictWarnings || dumpJson)) {
        std::fprintf(stderr, "hyprswhkd: --strict-warnings and --dump-json require --check.\n");
        return EXIT_FAILURE;
    }

    if (configPath.empty())
        configPath = Proto::resolveDefaultConfigPath();

    std::vector<std::string> extraConfigs;
    for (int i = optind; i < argc; ++i)
        extraConfigs.emplace_back(argv[i]);

    if (checkOnly)
        return runCheckMode(configPath, extraConfigs, abortKeysymName, strictWarnings, dumpJson);

    // Resolve relative paths in proxy CWD before transmitting to the Hyprland plugin.
    configPath = toAbsolutePath(configPath);
    for (auto& extra : extraConfigs)
        extra = toAbsolutePath(extra);
    if (!statusFifo.empty())
        statusFifo = toAbsolutePath(statusFifo);
    if (!redirFile.empty())
        redirFile = toAbsolutePath(redirFile);

    const char* hyprswhkdShellEnv = std::getenv("HYPRSWHKD_SHELL");
    const char* shellEnv          = std::getenv("SHELL");
    if ((!hyprswhkdShellEnv || !*hyprswhkdShellEnv) && (!shellEnv || !*shellEnv)) {
        std::fprintf(stderr, "The 'SHELL' environment variable is not defined.\n");
        return EXIT_FAILURE;
    }
    const std::string resolvedShell = resolveShellPath();

    const auto socketPathOpt = Proto::resolveSocketPath();
    if (!socketPathOpt) {
        std::fprintf(stderr, "hyprswhkd: HYPRLAND_INSTANCE_SIGNATURE or XDG_RUNTIME_DIR not set (is Hyprland running with libhyprswhkd.so loaded?).\n");
        return EXIT_FAILURE;
    }

    int sockFd = connectWithRetry(*socketPathOpt);
    if (sockFd < 0) {
        std::fprintf(stderr, "hyprswhkd: failed to connect to hyprswhkd plugin socket '%s': %s\n", socketPathOpt->c_str(), strerror(errno));
        return EXIT_FAILURE;
    }

    const bool reconnectOnShutdown = isReconnectEnabled();

    CCommandRunner runner;
    runner.setShell(resolvedShell);
    runner.setHyprswhkdPid(getpid());
    if (!redirFile.empty() && !runner.setRedirFile(redirFile))
        std::fprintf(stderr, "Failed to open the command redirection file: %s\n", redirFile.c_str());

    struct WatchedChild {
        int      pidfd   = -1;
        pid_t    pid     = -1;
        bool     isSync  = false;
        uint64_t syncSeq = 0;
    };
    std::vector<WatchedChild> watchedChildren;
    std::string               writeBuf;
    bool                      running         = true;
    bool                      pendingReconnect = false;
    int                       exitCode        = EXIT_SUCCESS;

    runner.setCallbacks(
        [&](int pidfd, pid_t pid, bool isSync, uint64_t syncSeq) -> bool {
            watchedChildren.push_back(WatchedChild{.pidfd = pidfd, .pid = pid, .isSync = isSync, .syncSeq = syncSeq});
            return true;
        },
        [&](uint64_t syncSeq) {
            if (sockFd < 0)
                return;
            if (!queueMessage(sockFd, writeBuf, Proto::encodeSyncDone(syncSeq))) {
                running  = false;
                exitCode = EXIT_FAILURE;
            }
        });

    // Block control signals + SIGCHLD and handle them synchronously via signalfd.
    // Note: CCommandRunner passes POSIX_SPAWN_SETSIGMASK with an empty set so child shells inherit unblocked signals.
    sigset_t sigMask;
    sigemptyset(&sigMask);
    sigaddset(&sigMask, SIGUSR1);
    sigaddset(&sigMask, SIGUSR2);
    sigaddset(&sigMask, SIGALRM);
    sigaddset(&sigMask, SIGCHLD);
    sigaddset(&sigMask, SIGINT);
    sigaddset(&sigMask, SIGTERM);
    sigaddset(&sigMask, SIGHUP);
    if (sigprocmask(SIG_BLOCK, &sigMask, nullptr) != 0) {
        std::fprintf(stderr, "hyprswhkd: sigprocmask failed: %s\n", strerror(errno));
        close(sockFd);
        return EXIT_FAILURE;
    }

    const int sigFd = signalfd(-1, &sigMask, SFD_NONBLOCK | SFD_CLOEXEC);
    if (sigFd < 0) {
        std::fprintf(stderr, "hyprswhkd: signalfd failed: %s\n", strerror(errno));
        close(sockFd);
        return EXIT_FAILURE;
    }

    // Attach to the Hyprland plugin with our PID and CLI options.
    const Proto::AttachPayload attachPayload{
        .pid             = static_cast<int>(getpid()),
        .configPath      = configPath,
        .extraConfigs    = extraConfigs,
        .timeoutSec      = timeoutSec,
        .abortKeysymName = abortKeysymName,
        .mappingCount    = mappingCount,
        .statusFifo      = statusFifo,
        .redirFile       = redirFile,
        .shell           = resolvedShell,
    };

    if (!queueMessage(sockFd, writeBuf, Proto::encodeAttach(attachPayload))) {
        std::fprintf(stderr, "hyprswhkd: failed to send attach payload to plugin.\n");
        close(sigFd);
        close(sockFd);
        return EXIT_FAILURE;
    }

    std::string readBuf;

    auto waitAndReconnect = [&]() -> bool {
        // Retry for up to 3s at 100ms intervals while staying immediately responsive to SIGTERM/SIGINT/SIGHUP
        // and reaping any exited children. Gives an unloading plugin time to unlink its old socket and a
        // hot-swapped plugin time to bind without burning attempts on child-exit wakeups.
        using Clock             = std::chrono::steady_clock;
        const auto overallEnd   = Clock::now() + std::chrono::seconds(3);
        auto       nextTry      = Clock::now() + std::chrono::milliseconds(100);

        while (true) {
            const auto now       = Clock::now();
            const int  timeoutMs = (now >= nextTry)
                                       ? 0
                                       : static_cast<int>(std::chrono::duration_cast<std::chrono::milliseconds>(nextTry - now).count());

            std::vector<pollfd> rpfds;
            rpfds.reserve(1 + watchedChildren.size());
            rpfds.push_back(pollfd{.fd = sigFd, .events = POLLIN, .revents = 0});
            for (const auto& wc : watchedChildren)
                rpfds.push_back(pollfd{.fd = wc.pidfd, .events = POLLIN, .revents = 0});

            const int prc = poll(rpfds.data(), static_cast<nfds_t>(rpfds.size()), timeoutMs);
            if (prc > 0) {
                if ((rpfds[0].revents & (POLLERR | POLLHUP | POLLNVAL)) != 0)
                    return false;
                if ((rpfds[0].revents & POLLIN) != 0) {
                    signalfd_siginfo info{};
                    while (read(sigFd, &info, sizeof(info)) == static_cast<ssize_t>(sizeof(info))) {
                        if (info.ssi_signo == SIGINT || info.ssi_signo == SIGTERM || info.ssi_signo == SIGHUP)
                            return false;
                        if (info.ssi_signo == SIGCHLD)
                            runner.reapUnwatchedNonBlocking();
                    }
                }
                if (!watchedChildren.empty()) {
                    std::vector<WatchedChild> exited;
                    for (size_t i = 0; i < watchedChildren.size(); ++i) {
                        if ((rpfds[1 + i].revents & (POLLIN | POLLHUP | POLLERR | POLLNVAL)) != 0)
                            exited.push_back(watchedChildren[i]);
                    }
                    for (const auto& wc : exited) {
                        for (auto it = watchedChildren.begin(); it != watchedChildren.end(); ++it) {
                            if (it->pid == wc.pid && it->pidfd == wc.pidfd) {
                                watchedChildren.erase(it);
                                break;
                            }
                        }
                        runner.onChildExited(wc.pid, wc.pidfd, wc.isSync, wc.syncSeq);
                    }
                }
            } else if (prc < 0 && errno != EINTR) {
                return false;
            }

            if (Clock::now() < nextTry)
                continue;

            int       err   = 0;
            const int newFd = tryConnectOnce(*socketPathOpt, err);
            if (newFd >= 0) {
                sockFd = newFd;
                readBuf.clear();
                writeBuf.clear();
                if (queueMessage(sockFd, writeBuf, Proto::encodeAttach(attachPayload)))
                    return true;
                close(sockFd);
                sockFd = -1;
            } else if (!isTransientConnectError(err)) {
                return false;
            }

            const auto after = Clock::now();
            if (after >= overallEnd)
                return false;
            nextTry = std::min(overallEnd, after + std::chrono::milliseconds(100));
        }
    };

    while (running) {
        if (pendingReconnect) {
            pendingReconnect = false;
            if (sockFd >= 0) {
                close(sockFd);
                sockFd = -1;
            }
            readBuf.clear();
            writeBuf.clear();
            if (!waitAndReconnect()) {
                running  = false;
                exitCode = EXIT_SUCCESS;
                break;
            }
        }

        std::vector<pollfd> pfds;
        pfds.reserve(2 + watchedChildren.size());
        const short sockEvents = static_cast<short>(POLLIN | (writeBuf.empty() ? 0 : POLLOUT));
        pfds.push_back(pollfd{.fd = sockFd, .events = sockEvents, .revents = 0});
        pfds.push_back(pollfd{.fd = sigFd, .events = POLLIN, .revents = 0});
        for (const auto& wc : watchedChildren)
            pfds.push_back(pollfd{.fd = wc.pidfd, .events = POLLIN, .revents = 0});

        const int prc = poll(pfds.data(), static_cast<nfds_t>(pfds.size()), -1);
        if (prc < 0) {
            if (errno == EINTR)
                continue;
            exitCode = EXIT_FAILURE;
            break;
        }

        // 1. Handle signals (SIGUSR1 reload, SIGUSR2 toggle grab, SIGALRM abort chain, SIGCHLD reap, SIGINT/SIGTERM/SIGHUP exit).
        if ((pfds[1].revents & (POLLERR | POLLHUP | POLLNVAL)) != 0) {
            exitCode = EXIT_FAILURE;
            break;
        }
        if ((pfds[1].revents & POLLIN) != 0) {
            signalfd_siginfo info{};
            while (read(sigFd, &info, sizeof(info)) == static_cast<ssize_t>(sizeof(info))) {
                switch (info.ssi_signo) {
                    case SIGUSR1:
                        if (!queueMessage(sockFd, writeBuf, Proto::encodeSimple("reload"))) {
                            running  = false;
                            exitCode = EXIT_FAILURE;
                        }
                        break;
                    case SIGUSR2:
                        if (!queueMessage(sockFd, writeBuf, Proto::encodeSimple("toggle_grab"))) {
                            running  = false;
                            exitCode = EXIT_FAILURE;
                        }
                        break;
                    case SIGALRM:
                        if (!queueMessage(sockFd, writeBuf, Proto::encodeAbortChain(true))) {
                            running  = false;
                            exitCode = EXIT_FAILURE;
                        }
                        break;
                    case SIGCHLD:
                        runner.reapUnwatchedNonBlocking();
                        break;
                    case SIGINT:
                    case SIGTERM:
                    case SIGHUP:
                        (void)queueMessage(sockFd, writeBuf, Proto::encodeSimple("detach"));
                        (void)flushWriteBuffer(sockFd, writeBuf, false);
                        running  = false;
                        exitCode = EXIT_SUCCESS;
                        break;
                    default: break;
                }
                if (!running)
                    break;
            }
        }
        if (!running)
            break;

        // 2. Reap exited child pidfds (unlocks next queued `;COMMAND` sync entry cleanly).
        if (!watchedChildren.empty()) {
            std::vector<WatchedChild> exited;
            for (size_t i = 0; i < watchedChildren.size(); ++i) {
                if ((pfds[2 + i].revents & (POLLIN | POLLHUP | POLLERR | POLLNVAL)) != 0)
                    exited.push_back(watchedChildren[i]);
            }
            for (const auto& wc : exited) {
                for (auto it = watchedChildren.begin(); it != watchedChildren.end(); ++it) {
                    if (it->pid == wc.pid && it->pidfd == wc.pidfd) {
                        watchedChildren.erase(it);
                        break;
                    }
                }
                runner.onChildExited(wc.pid, wc.pidfd, wc.isSync, wc.syncSeq);
            }
        }
        if (!running)
            break;

        // 3. Flush queued outbound socket frames if writable.
        if ((pfds[0].revents & POLLOUT) != 0 && !writeBuf.empty()) {
            if (!flushWriteBuffer(sockFd, writeBuf, false)) {
                running  = false;
                exitCode = EXIT_FAILURE;
                break;
            }
        }

        // 4. Process inbound messages from Hyprland plugin (exec / ack / shutdown / replaced).
        if ((pfds[0].revents & POLLNVAL) != 0) {
            running  = false;
            exitCode = EXIT_FAILURE;
            break;
        }
        if ((pfds[0].revents & (POLLIN | POLLHUP | POLLERR)) != 0) {
            bool peerClosed = false;
            bool recvFailed = false;
            char buf[4096];
            while (true) {
                const ssize_t n = recv(sockFd, buf, sizeof(buf), MSG_DONTWAIT);
                if (n > 0) {
                    if (readBuf.size() + static_cast<size_t>(n) > Proto::kMaxLineBytes * 4) {
                        std::fprintf(stderr, "hyprswhkd: inbound socket buffer overflow; disconnecting.\n");
                        recvFailed = true;
                        break;
                    }
                    readBuf.append(buf, static_cast<size_t>(n));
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
                recvFailed = true;
                break;
            }

            while (running) {
                const size_t nl = readBuf.find('\n');
                if (nl == std::string::npos)
                    break;
                const std::string line = readBuf.substr(0, nl);
                readBuf.erase(0, nl + 1);
                if (auto msg = Proto::decodeMessage(line)) {
                    if (msg->type == "exec" && msg->exec.has_value()) {
                        (void)runner.submit(msg->exec->command, msg->exec->sync, msg->exec->seq);
                    } else if (msg->type == "ack" && msg->ack.has_value() && !msg->ack->ok && !msg->ack->error.empty()) {
                        std::fprintf(stderr, "hyprswhkd: %s\n", msg->ack->error.c_str());
                    } else if (msg->type == "shutdown") {
                        if (reconnectOnShutdown) {
                            pendingReconnect = true;
                            break;
                        }
                        running  = false;
                        exitCode = EXIT_SUCCESS;
                    } else if (msg->type == "replaced") {
                        running  = false;
                        exitCode = EXIT_SUCCESS;
                    }
                }
            }

            if (running && !pendingReconnect && (recvFailed || peerClosed || (pfds[0].revents & (POLLHUP | POLLERR)) != 0)) {
                running  = false;
                exitCode = EXIT_FAILURE;
            }
        }
    }

    runner.reset();
    runner.closeRedirFile();
    close(sigFd);
    if (sockFd >= 0)
        close(sockFd);
    return exitCode;
}
