#include "KeysymTable.hpp"
#include "Parser.hpp"
#include "Protocol.hpp"
#include "Runner.hpp"
#include "Types.hpp"
#include "XkbResolver.hpp"

#include <chrono>
#include <csignal>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <errno.h>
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

    void printUsage() {
        std::printf("hyprswhkd [-h|-v|-m COUNT|-t TIMEOUT|-c CONFIG_FILE|-r REDIR_FILE|-s STATUS_FIFO|-a ABORT_KEYSYM] [EXTRA_CONFIG ...]\n");
    }

    bool sendAll(int fd, std::string_view data) {
        size_t sent = 0;
        while (sent < data.size()) {
            const ssize_t n = send(fd, data.data() + sent, data.size() - sent, MSG_NOSIGNAL);
            if (n < 0) {
                if (errno == EINTR)
                    continue;
                return false;
            }
            if (n == 0)
                return false;
            sent += static_cast<size_t>(n);
        }
        return true;
    }

    int connectWithRetry(const std::string& socketPath, int maxRetries = 30) {
        if (socketPath.size() >= sizeof(sockaddr_un::sun_path)) {
            std::fprintf(stderr, "hyprswhkd: socket path too long: %s\n", socketPath.c_str());
            return -1;
        }

        sockaddr_un addr{};
        addr.sun_family = AF_UNIX;
        std::memcpy(addr.sun_path, socketPath.c_str(), socketPath.size() + 1);

        for (int attempt = 0; attempt < maxRetries; ++attempt) {
            const int fd = socket(AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC, 0);
            if (fd < 0)
                return -1;
            if (connect(fd, reinterpret_cast<const sockaddr*>(&addr), sizeof(addr)) == 0)
                return fd;
            close(fd);
            if (attempt + 1 < maxRetries)
                std::this_thread::sleep_for(std::chrono::milliseconds(100));
        }
        return -1;
    }

    int runCheckMode(const std::string& mainCfg, const std::vector<std::string>& extraCfgs, const std::string& abortKeysymName, bool strictWarnings,
                     bool dumpJson) {
        xkb_keysym_t abortSym = kEscapeKeysym;
        if (!parseKeysymName(abortKeysymName, abortSym)) {
            std::fprintf(stderr, "Invalid abort keysym name: %s.\n", abortKeysymName.c_str());
            return EXIT_FAILURE;
        }

        const auto  xkb = CXkbKeymapLookup::createFromRuleNames("us", "", "ctrl:nocaps");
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
            std::printf("hyprswhkdrc OK: %zu hotkeys, %zu warnings, %zu errors\n", pr.hotkeys.size(), warnings, errors);
        }

        if (pr.fileOpenError || errors > 0)
            return EXIT_FAILURE;
        if (strictWarnings && warnings > 0)
            return EXIT_FAILURE;
        return EXIT_SUCCESS;
    }

} // namespace

int main(int argc, char* argv[]) {
    bool checkOnly      = false;
    bool strictWarnings = false;
    bool dumpJson       = false;

    // Strip long utility flags (--check, --strict-warnings, --dump-json) before standard POSIX getopt("hvm:t:c:r:s:a:").
    std::vector<char*> filteredArgv;
    filteredArgv.reserve(static_cast<size_t>(argc) + 1);
    filteredArgv.push_back(argv[0]);
    for (int i = 1; i < argc; ++i) {
        const std::string_view arg = argv[i];
        if (arg == "--check") {
            checkOnly = true;
        } else if (arg == "--strict-warnings") {
            strictWarnings = true;
        } else if (arg == "--dump-json") {
            dumpJson = true;
        } else {
            filteredArgv.push_back(argv[i]);
        }
    }

    int         fArgc = static_cast<int>(filteredArgv.size());
    char**      fArgv = filteredArgv.data();
    int         opt   = 0;
    int         mappingCount    = 0;
    int         timeoutSec      = kDefaultTimeoutSec;
    std::string configPath;
    std::string redirFile;
    std::string statusFifo;
    std::string abortKeysymName = "Escape";

    while ((opt = getopt(fArgc, fArgv, "hvm:t:c:r:s:a:")) != -1) {
        switch (opt) {
            case 'v': std::printf("%s\n", HYPRSWHKD_VERSION); return EXIT_SUCCESS;
            case 'h': printUsage(); return EXIT_SUCCESS;
            case 'm':
                if (std::sscanf(optarg, "%i", &mappingCount) != 1)
                    std::fprintf(stderr, "Can't parse mapping count.\n");
                break;
            case 't': timeoutSec = std::atoi(optarg); break;
            case 'c': configPath = optarg; break;
            case 'r': redirFile = optarg; break;
            case 's': statusFifo = optarg; break;
            case 'a': {
                xkb_keysym_t sym = XKB_KEY_NoSymbol;
                if (!parseKeysymName(optarg, sym))
                    std::fprintf(stderr, "Invalid keysym name: %s.\n", optarg);
                else
                    abortKeysymName = optarg;
                break;
            }
            default: printUsage(); return EXIT_FAILURE;
        }
    }

    if (configPath.empty())
        configPath = Proto::resolveDefaultConfigPath();

    std::vector<std::string> extraConfigs;
    for (int i = optind; i < fArgc; ++i)
        extraConfigs.emplace_back(fArgv[i]);

    if (checkOnly)
        return runCheckMode(configPath, extraConfigs, abortKeysymName, strictWarnings, dumpJson);

    const char* hyprswhkdShellEnv = std::getenv("HYPRSWHKD_SHELL");
    const char* shellEnv      = std::getenv("SHELL");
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

    const int sockFd = connectWithRetry(*socketPathOpt);
    if (sockFd < 0) {
        std::fprintf(stderr, "hyprswhkd: failed to connect to hyprswhkd plugin socket '%s': %s\n", socketPathOpt->c_str(), strerror(errno));
        return EXIT_FAILURE;
    }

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

    runner.setCallbacks(
        [&](int pidfd, pid_t pid, bool isSync, uint64_t syncSeq) {
            watchedChildren.push_back(WatchedChild{.pidfd = pidfd, .pid = pid, .isSync = isSync, .syncSeq = syncSeq});
        },
        [&](uint64_t syncSeq) { (void)sendAll(sockFd, Proto::encodeSyncDone(syncSeq)); });

    // Block control signals and handle them synchronously via signalfd.
    // Note: CCommandRunner passes POSIX_SPAWN_SETSIGMASK with an empty set so child shells inherit unblocked signals.
    sigset_t sigMask;
    sigemptyset(&sigMask);
    sigaddset(&sigMask, SIGUSR1);
    sigaddset(&sigMask, SIGUSR2);
    sigaddset(&sigMask, SIGALRM);
    sigaddset(&sigMask, SIGINT);
    sigaddset(&sigMask, SIGTERM);
    sigaddset(&sigMask, SIGHUP);
    sigprocmask(SIG_BLOCK, &sigMask, nullptr);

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

    if (!sendAll(sockFd, Proto::encodeAttach(attachPayload))) {
        std::fprintf(stderr, "hyprswhkd: failed to send attach payload to plugin.\n");
        close(sigFd);
        close(sockFd);
        return EXIT_FAILURE;
    }

    std::string readBuf;
    bool        running = true;

    while (running) {
        std::vector<pollfd> pfds;
        pfds.reserve(2 + watchedChildren.size());
        pfds.push_back(pollfd{.fd = sockFd, .events = POLLIN, .revents = 0});
        pfds.push_back(pollfd{.fd = sigFd, .events = POLLIN, .revents = 0});
        for (const auto& wc : watchedChildren)
            pfds.push_back(pollfd{.fd = wc.pidfd, .events = POLLIN, .revents = 0});

        const int prc = poll(pfds.data(), static_cast<nfds_t>(pfds.size()), -1);
        if (prc < 0) {
            if (errno == EINTR)
                continue;
            break;
        }

        // 1. Handle signals (SIGUSR1 reload, SIGUSR2 toggle grab, SIGALRM abort chain, SIGINT/SIGTERM/SIGHUP exit).
        if ((pfds[1].revents & POLLIN) != 0) {
            signalfd_siginfo info{};
            while (read(sigFd, &info, sizeof(info)) == static_cast<ssize_t>(sizeof(info))) {
                switch (info.ssi_signo) {
                    case SIGUSR1:
                        if (!sendAll(sockFd, Proto::encodeSimple("reload")))
                            running = false;
                        break;
                    case SIGUSR2:
                        if (!sendAll(sockFd, Proto::encodeSimple("toggle_grab")))
                            running = false;
                        break;
                    case SIGALRM:
                        if (!sendAll(sockFd, Proto::encodeAbortChain(true)))
                            running = false;
                        break;
                    case SIGINT:
                    case SIGTERM:
                    case SIGHUP:
                        (void)sendAll(sockFd, Proto::encodeSimple("detach"));
                        running = false;
                        break;
                    default: break;
                }
            }
        }

        // 2. Reap exited child pidfds (unlocks next queued `;COMMAND` sync entry cleanly).
        if (watchedChildren.size() > 0) {
            std::vector<WatchedChild> exited;
            for (size_t i = 0; i < watchedChildren.size(); ++i) {
                if ((pfds[2 + i].revents & (POLLIN | POLLHUP | POLLERR | POLLNVAL)) != 0)
                    exited.push_back(watchedChildren[i]);
            }
            for (const auto& wc : exited) {
                for (auto it = watchedChildren.begin(); it != watchedChildren.end(); ++it) {
                    if (it->pid == wc.pid) {
                        watchedChildren.erase(it);
                        break;
                    }
                }
                runner.onChildExited(wc.pid, wc.pidfd, wc.isSync, wc.syncSeq);
            }
        }

        // 3. Process messages from Hyprland plugin (exec / ack).
        if ((pfds[0].revents & (POLLIN | POLLHUP | POLLERR)) != 0) {
            char          buf[4096];
            const ssize_t n = recv(sockFd, buf, sizeof(buf), MSG_DONTWAIT);
            if (n > 0) {
                readBuf.append(buf, static_cast<size_t>(n));
                while (true) {
                    const size_t nl = readBuf.find('\n');
                    if (nl == std::string::npos)
                        break;
                    const std::string line = readBuf.substr(0, nl);
                    readBuf.erase(0, nl + 1);
                    if (auto msg = Proto::decodeMessage(line)) {
                        if (msg->type == "exec" && msg->exec.has_value()) {
                            runner.submit(msg->exec->command, msg->exec->sync, msg->exec->seq);
                        } else if (msg->type == "ack" && msg->ack.has_value() && !msg->ack->ok && !msg->ack->error.empty()) {
                            std::fprintf(stderr, "hyprswhkd: %s\n", msg->ack->error.c_str());
                        }
                    }
                }
            } else if (n == 0 || (errno != EAGAIN && errno != EWOULDBLOCK && errno != EINTR)) {
                running = false;
            }
        }
    }

    runner.reset();
    runner.closeRedirFile();
    close(sigFd);
    close(sockFd);
    return EXIT_SUCCESS;
}
