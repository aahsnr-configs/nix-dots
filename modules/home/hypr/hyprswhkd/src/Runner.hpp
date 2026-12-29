#pragma once

#include <cstdint>
#include <deque>
#include <functional>
#include <optional>
#include <string>
#include <string_view>
#include <sys/types.h>
#include <vector>

namespace HyprSwhkd {

    enum class FastPathKind : uint8_t {
        Eval = 0,
        HyprswhkdInternal,
        Dispatch,
    };

    struct FastPathCommand {
        FastPathKind kind = FastPathKind::Eval;
        std::string  payload;
    };

    // Resolves shell path following baskerville/sxhkd precedence: override -> HYPRSWHKD_SHELL -> SHELL -> /bin/sh.
    std::string resolveShellPath(std::string_view explicitOverride = {});

    // Provably-safe analyzer that detects pure literal `hyprctl eval '...'`, `hyprctl hyprswhkd ...`,
    // or `hyprctl dispatch ...` commands with ZERO shell metacharacters, variable expansions,
    // subshells, pipes, or redirects. Any non-pure shell syntax returns std::nullopt.
    std::optional<FastPathCommand> tryParsePureHyprctlFastPath(std::string_view command);

    // Thread-safe, non-blocking command runner using posix_spawnp + pidfd completion tracking.
    // Guarantees:
    //  - Never calls fork() or setenv() inside multithreaded Hyprland.
    //  - Serializes `;COMMAND` (sync) entries in FIFO order without blocking the caller thread.
    //  - Reaps every spawned child cleanly without touching global SIGCHLD handlers.
    class CCommandRunner {
      public:
        struct SpawnedProcess {
            pid_t    pid     = -1;
            int      pidfd   = -1; // Owned by runner until onPidfdReadable() / cleanup()
            bool     isSync  = false;
            uint64_t syncSeq = 0;
        };

        static constexpr size_t kMaxSyncQueue = 256;

        using WatchFdFn  = std::function<bool(int pidfd, pid_t pid, bool isSync, uint64_t syncSeq)>;
        using SyncDoneFn = std::function<void(uint64_t syncSeq)>;

        CCommandRunner() = default;
        ~CCommandRunner();

        CCommandRunner(const CCommandRunner&)            = delete;
        CCommandRunner& operator=(const CCommandRunner&) = delete;

        void setShell(std::string shell);
        void setHyprswhkdPid(pid_t pid);
        bool setRedirFile(const std::string& path);
        void closeRedirFile();
        void setCallbacks(WatchFdFn watchFn, SyncDoneFn syncDoneFn);

        bool hasRedirFile() const { return m_redirFd >= 0; }
        bool isSyncBusy() const { return m_syncActivePid > 0; }
        bool hasUnwatchedChildren() const;

        // Enqueues/launches a command. Async commands spawn immediately; sync commands run strictly
        // one-at-a-time in FIFO order. Returns true on launch/enqueue.
        bool submit(const std::string& command, bool sync, uint64_t syncSeq = 0);

        // Must be called when a watched pidfd becomes readable (child exited).
        void onChildExited(pid_t pid, int pidfd, bool isSync, uint64_t syncSeq);

        // Polls any tracked children non-blockingly (for standalone callers without a pidfd watcher).
        void reapFinishedNonBlocking();

        // Polls ONLY unwatched fallback children (pidfd < 0), never closing watched pidfds owned by an event loop.
        void reapUnwatchedNonBlocking();

        // Closes all tracked pidfds and clears queued sync commands.
        void reset();

      private:
        enum class SpawnOutcome : uint8_t {
            Running = 0,
            ExitedImmediately,
            Failed,
        };

        struct PendingSync {
            std::string command;
            uint64_t    seq = 0;
        };

        SpawnOutcome spawnNow(const std::string& command, bool isSync, uint64_t syncSeq);
        void         pumpSyncQueue();

        std::string                 m_shell;
        pid_t                       m_hyprswhkdPid      = 0;
        int                         m_redirFd       = -1;
        pid_t                       m_syncActivePid = -1;
        std::deque<PendingSync>     m_syncQueue;
        std::vector<SpawnedProcess> m_liveChildren;
        WatchFdFn                   m_watchFn;
        SyncDoneFn                  m_syncDoneFn;
    };

} // namespace HyprSwhkd
