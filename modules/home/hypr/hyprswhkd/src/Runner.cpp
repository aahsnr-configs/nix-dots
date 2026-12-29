#include "Runner.hpp"

#include <cctype>
#include <csignal>
#include <cstdlib>
#include <cstring>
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
                        if (input[i] == '\0')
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
        m_redirFd = open(path.c_str(), O_WRONLY | O_CREAT | O_APPEND | O_CLOEXEC, S_IRUSR | S_IWUSR | S_IRGRP | S_IROTH);
        return m_redirFd >= 0;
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

    bool CCommandRunner::submit(const std::string& command, bool sync, uint64_t syncSeq) {
        if (command.empty())
            return false;

        if (!sync)
            return spawnNow(command, false, 0);

        if (m_syncActivePid > 0) {
            m_syncQueue.push_back(PendingSync{.command = command, .seq = syncSeq});
            return true;
        }
        return spawnNow(command, true, syncSeq);
    }

    bool CCommandRunner::spawnNow(const std::string& command, bool isSync, uint64_t syncSeq) {
        const std::string shellPath = resolveShellPath(m_shell);

        // Build clean envp with HYPRSWHKD_PID injected without mutating global environ (thread-safe).
        std::vector<std::string> envStorage;
        const pid_t              effectivePid = (m_hyprswhkdPid > 0) ? m_hyprswhkdPid : getpid();
        const std::string        pidEntry     = "HYPRSWHKD_PID=" + std::to_string(effectivePid);
        bool                     replacedPid  = false;

        constexpr std::string_view kPidPrefix = "HYPRSWHKD_PID=";
        if (environ != nullptr) {
            for (char** ep = environ; *ep != nullptr; ++ep) {
                if (std::strncmp(*ep, kPidPrefix.data(), kPidPrefix.size()) == 0) {
                    envStorage.push_back(pidEntry);
                    replacedPid = true;
                } else {
                    envStorage.emplace_back(*ep);
                }
            }
        }
        if (!replacedPid)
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
        short flags = POSIX_SPAWN_SETSIGMASK;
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
            return false;
        }

        const int pidfd = openPidfd(childPid);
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
                m_watchFn(pidfd, childPid, isSync, syncSeq);
            }
        } else {
            // Child already exited before pidfd_open or pidfd unavailable -> reap non-blocking.
            int status = 0;
            if (waitpid(childPid, &status, WNOHANG) == childPid) {
                if (isSync) {
                    m_syncActivePid = -1;
                    if (m_syncDoneFn)
                        m_syncDoneFn(syncSeq);
                    pumpSyncQueue();
                }
            } else {
                m_liveChildren.push_back(SpawnedProcess{
                    .pid     = childPid,
                    .pidfd   = -1,
                    .isSync  = isSync,
                    .syncSeq = syncSeq,
                });
            }
        }

        return true;
    }

    void CCommandRunner::onChildExited(pid_t pid, int pidfd, bool isSync, uint64_t syncSeq) {
        int status = 0;
        waitpid(pid, &status, WNOHANG);

        for (auto it = m_liveChildren.begin(); it != m_liveChildren.end(); ++it) {
            if (it->pid == pid) {
                if (it->pidfd >= 0)
                    close(it->pidfd);
                m_liveChildren.erase(it);
                break;
            }
        }
        if (pidfd >= 0) {
            // Ensure closed if not found in m_liveChildren.
            bool stillTracked = false;
            for (const auto& c : m_liveChildren) {
                if (c.pidfd == pidfd)
                    stillTracked = true;
            }
            if (!stillTracked)
                (void)0; // Already closed above when found.
        }

        if (isSync && m_syncActivePid == pid) {
            m_syncActivePid = -1;
            if (m_syncDoneFn)
                m_syncDoneFn(syncSeq);
            pumpSyncQueue();
        }
    }

    void CCommandRunner::reapFinishedNonBlocking() {
        bool needPump = false;
        for (auto it = m_liveChildren.begin(); it != m_liveChildren.end();) {
            int status = 0;
            if (waitpid(it->pid, &status, WNOHANG) == it->pid) {
                const bool     wasSync = it->isSync;
                const uint64_t seq     = it->syncSeq;
                if (it->pidfd >= 0)
                    close(it->pidfd);
                if (wasSync && m_syncActivePid == it->pid) {
                    m_syncActivePid = -1;
                    needPump        = true;
                }
                it = m_liveChildren.erase(it);
                if (wasSync && m_syncDoneFn)
                    m_syncDoneFn(seq);
            } else {
                ++it;
            }
        }
        if (needPump)
            pumpSyncQueue();
    }

    void CCommandRunner::pumpSyncQueue() {
        while (m_syncActivePid < 0 && !m_syncQueue.empty()) {
            PendingSync next = std::move(m_syncQueue.front());
            m_syncQueue.pop_front();
            if (!spawnNow(next.command, true, next.seq))
                continue;
        }
    }

    void CCommandRunner::reset() {
        m_syncQueue.clear();
        m_syncActivePid = -1;
        for (auto& c : m_liveChildren) {
            int status = 0;
            waitpid(c.pid, &status, WNOHANG);
            if (c.pidfd >= 0)
                close(c.pidfd);
        }
        m_liveChildren.clear();
    }

} // namespace HyprSwhkd
