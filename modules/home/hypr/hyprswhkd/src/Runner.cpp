#include "Runner.hpp"

#include <cctype>
#include <csignal>
#include <cstdlib>
#include <cstring>
#include <errno.h>
#include <fcntl.h>
#include <spawn.h>
#include <sys/stat.h>
#include <sys/syscall.h>
#include <sys/wait.h>
#include <unistd.h>

extern char** environ;

namespace HyprSwhkd {

    namespace {
        int openPidfd(pid_t pid) {
#ifdef SYS_pidfd_open
            return static_cast<int>(syscall(SYS_pidfd_open, pid, 0u));
#else
            (void)pid;
            return -1;
#endif
        }

        pid_t waitpidNoIntr(pid_t pid, int* status, int options) {
            pid_t w = -1;
            do {
                w = waitpid(pid, status, options);
            } while (w < 0 && errno == EINTR);
            return w;
        }

        bool isSafeUnquotedChar(unsigned char ch) {
            return std::isalnum(ch) != 0 || ch == '_' || ch == '-' || ch == '.' || ch == ':' || ch == '/' || ch == '+' || ch == '=' || ch == ',';
        }

        // Tokenizes a simple shell command accepting ONLY bare safe tokens and single-quoted
        // literal strings. Any shell operator, double quote, variable, escape, or newline fails.
        bool tokenizePureSimpleCommand(std::string_view input, std::vector<std::string>& outTokens) {
            outTokens.clear();
            size_t i = 0;
            while (i < input.size()) {
                while (i < input.size() && (input[i] == ' ' || input[i] == '\t'))
                    ++i;
                if (i >= input.size())
                    break;

                std::string tok;
                if (input[i] == '\'') {
                    ++i;
                    bool closed = false;
                    while (i < input.size()) {
                        if (input[i] == '\'') {
                            ++i;
                            closed = true;
                            break;
                        }
                        if (input[i] == '\0' || input[i] == '\n' || input[i] == '\r')
                            return false;
                        tok.push_back(input[i++]);
                    }
                    if (!closed)
                        return false;
                    // Adjacent quoting or concatenation immediately after single quote -> bail to shell.
                    if (i < input.size() && input[i] != ' ' && input[i] != '\t')
                        return false;
                } else {
                    while (i < input.size() && input[i] != ' ' && input[i] != '\t') {
                        const unsigned char ch = static_cast<unsigned char>(input[i]);
                        if (!isSafeUnquotedChar(ch))
                            return false;
                        tok.push_back(static_cast<char>(ch));
                        ++i;
                    }
                }
                outTokens.push_back(std::move(tok));
            }
            return !outTokens.empty();
        }
    } // namespace

    std::string resolveShellPath(std::string_view explicitOverride) {
        if (!explicitOverride.empty())
            return std::string(explicitOverride);
        if (const char* s = std::getenv("HYPRSWHKD_SHELL"); s && *s)
            return std::string(s);
        if (const char* s = std::getenv("SHELL"); s && *s)
            return std::string(s);
        return "/bin/sh";
    }

    std::optional<FastPathCommand> tryParsePureHyprctlFastPath(std::string_view command) {
        std::vector<std::string> tokens;
        if (!tokenizePureSimpleCommand(command, tokens))
            return std::nullopt;
        if (tokens.size() < 3 || tokens[0] != "hyprctl")
            return std::nullopt;

        if (tokens[1] == "eval" && tokens.size() == 3) {
            if (tokens[2].empty())
                return std::nullopt;
            return FastPathCommand{.kind = FastPathKind::Eval, .payload = std::move(tokens[2])};
        }

        if (tokens[1] == "hyprswhkd") {
            std::string args;
            for (size_t i = 2; i < tokens.size(); ++i) {
                if (i > 2)
                    args.push_back(' ');
                args.append(tokens[i]);
            }
            return FastPathCommand{.kind = FastPathKind::HyprswhkdInternal, .payload = std::move(args)};
        }

        if (tokens[1] == "dispatch") {
            std::string args;
            for (size_t i = 2; i < tokens.size(); ++i) {
                if (i > 2)
                    args.push_back(' ');
                args.append(tokens[i]);
            }
            return FastPathCommand{.kind = FastPathKind::Dispatch, .payload = std::move(args)};
        }

        return std::nullopt;
    }

    CCommandRunner::~CCommandRunner() {
        reset();
        closeRedirFile();
    }

    void CCommandRunner::setShell(std::string shell) {
        m_shell = std::move(shell);
    }

    void CCommandRunner::setHyprswhkdPid(pid_t pid) {
        m_hyprswhkdPid = pid;
    }

    bool CCommandRunner::setRedirFile(const std::string& path) {
        closeRedirFile();
        if (path.empty())
            return true;
        int fd = open(path.c_str(), O_WRONLY | O_CREAT | O_APPEND | O_CLOEXEC | O_NOFOLLOW, S_IRUSR | S_IWUSR);
        if (fd < 0)
            return false;
        if (fd <= STDERR_FILENO) {
            const int moved = fcntl(fd, F_DUPFD_CLOEXEC, STDERR_FILENO + 1);
            close(fd);
            if (moved < 0)
                return false;
            fd = moved;
        }
        m_redirFd = fd;
        return true;
    }

    void CCommandRunner::closeRedirFile() {
        if (m_redirFd >= 0) {
            close(m_redirFd);
            m_redirFd = -1;
        }
    }

    void CCommandRunner::setCallbacks(WatchFdFn watchFn, SyncDoneFn syncDoneFn) {
        m_watchFn    = std::move(watchFn);
        m_syncDoneFn = std::move(syncDoneFn);
    }

    bool CCommandRunner::hasUnwatchedChildren() const {
        for (const auto& c : m_liveChildren) {
            if (c.pidfd < 0)
                return true;
        }
        return false;
    }

    bool CCommandRunner::submit(const std::string& command, bool sync, uint64_t syncSeq) {
        if (command.empty()) {
            if (sync && m_syncDoneFn)
                m_syncDoneFn(syncSeq);
            return false;
        }

        if (!sync)
            return spawnNow(command, false, 0) != SpawnOutcome::Failed;

        if (m_syncActivePid > 0) {
            if (m_syncQueue.size() >= kMaxSyncQueue) {
                if (m_syncDoneFn)
                    m_syncDoneFn(syncSeq);
                return false;
            }
            m_syncQueue.push_back(PendingSync{.command = command, .seq = syncSeq});
            return true;
        }
        const SpawnOutcome outcome = spawnNow(command, true, syncSeq);
        if (outcome == SpawnOutcome::ExitedImmediately)
            pumpSyncQueue();
        return outcome != SpawnOutcome::Failed;
    }

    CCommandRunner::SpawnOutcome CCommandRunner::spawnNow(const std::string& command, bool isSync, uint64_t syncSeq) {
        const std::string shellPath = resolveShellPath(m_shell);

        // Build clean envp without mutating global environ (thread-safe).
        // Inject HYPRSWHKD_PID ONLY when an explicit companion proxy PID (> 0) is set;
        // never expose the Hyprland compositor's own PID.
        std::vector<std::string> envStorage;
        const bool               injectPid = (m_hyprswhkdPid > 0);
        const std::string        pidEntry  = injectPid ? ("HYPRSWHKD_PID=" + std::to_string(m_hyprswhkdPid)) : std::string{};
        bool                     pushedPid = false;

        constexpr std::string_view kPidPrefix = "HYPRSWHKD_PID=";
        if (environ != nullptr) {
            for (char** ep = environ; *ep != nullptr; ++ep) {
                if (std::strncmp(*ep, kPidPrefix.data(), kPidPrefix.size()) == 0) {
                    if (injectPid && !pushedPid) {
                        envStorage.push_back(pidEntry);
                        pushedPid = true;
                    }
                } else {
                    envStorage.emplace_back(*ep);
                }
            }
        }
        if (injectPid && !pushedPid)
            envStorage.push_back(pidEntry);

        std::vector<char*> envp;
        envp.reserve(envStorage.size() + 1);
        for (auto& s : envStorage)
            envp.push_back(s.data());
        envp.push_back(nullptr);

        std::string shellArg = shellPath;
        std::string dashC    = "-c";
        std::string cmdArg   = command;
        char*       argv[]   = {shellArg.data(), dashC.data(), cmdArg.data(), nullptr};

        posix_spawn_file_actions_t actions;
        posix_spawn_file_actions_init(&actions);
        if (m_redirFd >= 0) {
            posix_spawn_file_actions_adddup2(&actions, m_redirFd, STDOUT_FILENO);
            posix_spawn_file_actions_adddup2(&actions, m_redirFd, STDERR_FILENO);
        }

        posix_spawnattr_t attr;
        posix_spawnattr_init(&attr);
        sigset_t emptyMask;
        sigemptyset(&emptyMask);
        posix_spawnattr_setsigmask(&attr, &emptyMask);

        sigset_t defaultSigs;
        sigemptyset(&defaultSigs);
        sigaddset(&defaultSigs, SIGPIPE);
        posix_spawnattr_setsigdefault(&attr, &defaultSigs);

        short flags = POSIX_SPAWN_SETSIGMASK | POSIX_SPAWN_SETSIGDEF;
#ifdef POSIX_SPAWN_SETSID
        flags |= POSIX_SPAWN_SETSID;
#endif
        posix_spawnattr_setflags(&attr, flags);

        pid_t     childPid = -1;
        const int rc       = posix_spawnp(&childPid, shellArg.c_str(), &actions, &attr, argv, envp.data());

        posix_spawnattr_destroy(&attr);
        posix_spawn_file_actions_destroy(&actions);

        if (rc != 0 || childPid <= 0) {
            if (isSync && m_syncDoneFn)
                m_syncDoneFn(syncSeq);
            return SpawnOutcome::Failed;
        }

        int pidfd = openPidfd(childPid);
        if (isSync)
            m_syncActivePid = childPid;

        if (pidfd >= 0) {
            m_liveChildren.push_back(SpawnedProcess{
                .pid     = childPid,
                .pidfd   = pidfd,
                .isSync  = isSync,
                .syncSeq = syncSeq,
            });
            if (m_watchFn) {
                if (!m_watchFn(pidfd, childPid, isSync, syncSeq)) {
                    // Watcher registration failed: close pidfd and fall back to waitpid reaping.
                    close(pidfd);
                    pidfd = -1;
                    m_liveChildren.pop_back();
                } else {
                    return SpawnOutcome::Running;
                }
            } else {
                return SpawnOutcome::Running;
            }
        }

        // Child already exited before pidfd_open or pidfd/watch unavailable -> reap non-blocking.
        int         status = 0;
        const pid_t w      = waitpidNoIntr(childPid, &status, WNOHANG);
        if (w == childPid || (w < 0 && errno == ECHILD)) {
            if (isSync) {
                m_syncActivePid = -1;
                if (m_syncDoneFn)
                    m_syncDoneFn(syncSeq);
            }
            return SpawnOutcome::ExitedImmediately;
        }

        m_liveChildren.push_back(SpawnedProcess{
            .pid     = childPid,
            .pidfd   = -1,
            .isSync  = isSync,
            .syncSeq = syncSeq,
        });
        return SpawnOutcome::Running;
    }

    void CCommandRunner::onChildExited(pid_t pid, int pidfd, bool isSync, uint64_t syncSeq) {
        int status = 0;
        (void)waitpidNoIntr(pid, &status, WNOHANG);

        bool closedInList = false;
        for (auto it = m_liveChildren.begin(); it != m_liveChildren.end(); ++it) {
            if (it->pid == pid) {
                if (it->pidfd >= 0) {
                    if (it->pidfd == pidfd)
                        closedInList = true;
                    close(it->pidfd);
                }
                m_liveChildren.erase(it);
                break;
            }
        }
        if (pidfd >= 0 && !closedInList)
            close(pidfd);

        if (isSync && m_syncActivePid == pid) {
            m_syncActivePid = -1;
            if (m_syncDoneFn)
                m_syncDoneFn(syncSeq);
            pumpSyncQueue();
        }
    }

    void CCommandRunner::reapFinishedNonBlocking() {
        bool                  needPump = false;
        std::vector<uint64_t> completedSyncSeqs;

        for (auto it = m_liveChildren.begin(); it != m_liveChildren.end();) {
            int         status = 0;
            const pid_t w      = waitpidNoIntr(it->pid, &status, WNOHANG);
            if (w == it->pid || (w < 0 && errno == ECHILD)) {
                const bool     wasSync = it->isSync;
                const uint64_t seq     = it->syncSeq;
                if (it->pidfd >= 0)
                    close(it->pidfd);
                if (wasSync && m_syncActivePid == it->pid) {
                    m_syncActivePid = -1;
                    needPump        = true;
                }
                it = m_liveChildren.erase(it);
                if (wasSync)
                    completedSyncSeqs.push_back(seq);
            } else {
                ++it;
            }
        }

        for (const uint64_t seq : completedSyncSeqs) {
            if (m_syncDoneFn)
                m_syncDoneFn(seq);
        }
        if (needPump)
            pumpSyncQueue();
    }

    void CCommandRunner::reapUnwatchedNonBlocking() {
        bool                  needPump = false;
        std::vector<uint64_t> completedSyncSeqs;

        for (auto it = m_liveChildren.begin(); it != m_liveChildren.end();) {
            if (it->pidfd >= 0) {
                ++it;
                continue;
            }
            int         status = 0;
            const pid_t w      = waitpidNoIntr(it->pid, &status, WNOHANG);
            if (w == it->pid || (w < 0 && errno == ECHILD)) {
                const bool     wasSync = it->isSync;
                const uint64_t seq     = it->syncSeq;
                if (wasSync && m_syncActivePid == it->pid) {
                    m_syncActivePid = -1;
                    needPump        = true;
                }
                it = m_liveChildren.erase(it);
                if (wasSync)
                    completedSyncSeqs.push_back(seq);
            } else {
                ++it;
            }
        }

        for (const uint64_t seq : completedSyncSeqs) {
            if (m_syncDoneFn)
                m_syncDoneFn(seq);
        }
        if (needPump)
            pumpSyncQueue();
    }

    void CCommandRunner::pumpSyncQueue() {
        while (m_syncActivePid < 0 && !m_syncQueue.empty()) {
            PendingSync next = std::move(m_syncQueue.front());
            m_syncQueue.pop_front();
            const SpawnOutcome outcome = spawnNow(next.command, true, next.seq);
            if (outcome == SpawnOutcome::Running)
                break;
        }
    }

    void CCommandRunner::reset() {
        m_syncQueue.clear();
        m_syncActivePid = -1;
        for (auto& c : m_liveChildren) {
            int status = 0;
            (void)waitpidNoIntr(c.pid, &status, WNOHANG);
            if (c.pidfd >= 0)
                close(c.pidfd);
        }
        m_liveChildren.clear();
    }

} // namespace HyprSwhkd
