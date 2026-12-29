#include "Protocol.hpp"
#include "Runner.hpp"
#include "TestAssert.hpp"
#include "Types.hpp"

#include <chrono>
#include <cstdio>
#include <fcntl.h>
#include <fstream>
#include <iostream>
#include <poll.h>
#include <sstream>
#include <string>
#include <sys/stat.h>
#include <thread>
#include <unistd.h>

using namespace HyprSwhkd;

namespace {

    void testFastPathParserStrictness() {
        // Pure single-quoted hyprctl eval -> accepted.
        auto fp = tryParsePureHyprctlFastPath(R"(hyprctl eval 'unified_dispatch.dispatch("focus", "l")')");
        CHECK(fp.has_value() && fp->kind == FastPathKind::Eval);
        CHECK(fp->payload == R"(unified_dispatch.dispatch("focus", "l"))");

        // Pure hyprctl hyprswhkd drag -> accepted.
        fp = tryParsePureHyprctlFastPath("hyprctl hyprswhkd drag move");
        CHECK(fp.has_value() && fp->kind == FastPathKind::HyprswhkdInternal);
        CHECK(fp->payload == "drag move");

        // Pure hyprctl dispatch -> accepted.
        fp = tryParsePureHyprctlFastPath("hyprctl dispatch workspace e+1");
        CHECK(fp.has_value() && fp->kind == FastPathKind::Dispatch);
        CHECK(fp->payload == "workspace e+1");

        // Anything with shell metacharacters, pipes, redirects, variable expansions, subshells, or chaining -> REJECTED!
        CHECK(!tryParsePureHyprctlFastPath("hyprctl eval 'x' && echo hi").has_value());
        CHECK(!tryParsePureHyprctlFastPath("hyprctl eval 'x' || true").has_value());
        CHECK(!tryParsePureHyprctlFastPath("hyprctl eval 'x' ; echo hi").has_value());
        CHECK(!tryParsePureHyprctlFastPath("hyprctl eval 'x' > /tmp/out").has_value());
        CHECK(!tryParsePureHyprctlFastPath("hyprctl eval \"$VAR\"").has_value());
        CHECK(!tryParsePureHyprctlFastPath("hyprctl eval `whoami`").has_value());
        CHECK(!tryParsePureHyprctlFastPath("hyprctl eval $(whoami)").has_value());
        CHECK(!tryParsePureHyprctlFastPath("hyprctl eval 'unterminated").has_value());
        CHECK(!tryParsePureHyprctlFastPath("hyprctl eval 'a''b'").has_value());
        CHECK(!tryParsePureHyprctlFastPath("hyprctl eval ''").has_value());
        CHECK(!tryParsePureHyprctlFastPath("hyprctl eval 'a\nb'").has_value());
        CHECK(!tryParsePureHyprctlFastPath("noctalia msg panel-toggle launcher").has_value());
    }

    void testProtocolRoundTrip() {
        Proto::AttachPayload att{
            .pid             = 4242,
            .configPath      = "/home/ahsan/.config/hyprswhkd/hyprswhkdrc",
            .extraConfigs    = {"/tmp/extra 1.rc", "/tmp/quote\"2.rc"},
            .timeoutSec      = 5,
            .abortKeysymName = "Escape",
            .mappingCount    = -1,
            .statusFifo      = "/tmp/hyprswhkd.fifo",
            .redirFile       = "/tmp/hyprswhkd.log",
            .shell           = "/bin/sh",
        };
        const std::string encoded = Proto::encodeAttach(att);
        const auto        decoded = Proto::decodeMessage(encoded);
        CHECK(decoded.has_value() && decoded->type == "attach" && decoded->attach.has_value());
        CHECK(decoded->attach->pid == 4242);
        CHECK(decoded->attach->configPath == att.configPath);
        CHECK(decoded->attach->extraConfigs.size() == 2);
        CHECK(decoded->attach->extraConfigs[1] == "/tmp/quote\"2.rc");
        CHECK(decoded->attach->timeoutSec == 5);
        CHECK(decoded->attach->mappingCount == -1);

        const auto execDec = Proto::decodeMessage(Proto::encodeExec({.seq = 99, .command = "echo \"hi\nline\"", .sync = true}));
        CHECK(execDec.has_value() && execDec->exec.has_value());
        CHECK(execDec->exec->seq == 99 && execDec->exec->sync == true);
        CHECK(execDec->exec->command == "echo \"hi\nline\"");

        const auto ackDec = Proto::decodeMessage(Proto::encodeAck({.ok = true, .hotkeys = 123, .warnings = 1, .error = ""}));
        CHECK(ackDec.has_value() && ackDec->ack.has_value());
        CHECK(ackDec->ack->ok && ackDec->ack->hotkeys == 123 && ackDec->ack->warnings == 1);

        const auto abortDec = Proto::decodeMessage(Proto::encodeAbortChain(true));
        CHECK(abortDec.has_value() && abortDec->type == "abort_chain" && abortDec->emitTimeout == true);

        const auto doneDec = Proto::decodeMessage(Proto::encodeSyncDone(77));
        CHECK(doneDec.has_value() && doneDec->type == "sync_done" && doneDec->seq == 77);

        // Protocol hardening tests: deep recursion, trailing garbage, NUL, surrogates, floats, uint64_t, bounds.
        std::string deep = "{\"type\":\"ack\",\"x\":";
        for (int i = 0; i < 64; ++i)
            deep.push_back('[');
        for (int i = 0; i < 64; ++i)
            deep.push_back(']');
        deep.push_back('}');
        CHECK(!Proto::decodeMessage(deep).has_value());

        CHECK(!Proto::decodeMessage("{\"type\":\"reload\"}GARBAGE").has_value());
        CHECK(!Proto::decodeMessage("{\"type\":\"exec\",\"seq\":1,\"sync\":false}").has_value());
        CHECK(!Proto::decodeMessage("{\"type\":\"attach\",\"pid\":0}").has_value());
        CHECK(!Proto::decodeMessage("{\"type\":\"attach\",\"pid\":-5}").has_value());
        CHECK(!Proto::decodeMessage("{\"type\":\"attach\",\"pid\":10,\"timeout\":-1}").has_value());
        CHECK(!Proto::decodeMessage("{\"type\":\"exec\",\"command\":\"a\\u0000b\"}").has_value());
        CHECK(!Proto::decodeMessage("{\"type\":\"exec\",\"command\":\"\\uD800\"}").has_value());

        const auto emojiDec = Proto::decodeMessage("{\"type\":\"exec\",\"seq\":18446744073709551615,\"command\":\"\\uD83D\\uDE00\",\"sync\":false,\"extra\":1.5e2}");
        CHECK(emojiDec.has_value() && emojiDec->exec.has_value());
        CHECK(emojiDec->exec->seq == 18446744073709551615ULL);
        CHECK(emojiDec->exec->command == "\xF0\x9F\x98\x80");

        // Invalid UTF-8 sanitized cleanly by jsonEscape.
        const std::string badUtf8 = std::string("a") + char(0xFF) + "b";
        CHECK(Proto::jsonEscape(badUtf8) == "a\xEF\xBF\xBD" "b");

        // StatusEvent::formatLine strips newlines so multiline commands cannot forge FIFO events.
        StatusEvent ev{.prefix = 'C', .payload = "line1\nHforged"};
        CHECK(ev.formatLine() == "Cline1 Hforged\n");
    }

    void testRunnerDetachedPidEmptySyncAndRedirSecurity() {
        const std::string outPath = "/tmp/hyprswhkd-runner-detached-" + std::to_string(getpid()) + ".log";
        const std::string symPath = "/tmp/hyprswhkd-runner-sym-" + std::to_string(getpid()) + ".log";
        std::remove(outPath.c_str());
        std::remove(symPath.c_str());

        CCommandRunner runner;
        runner.setShell("/bin/sh");
        runner.setHyprswhkdPid(0); // Detached: MUST NOT expose current process PID!
        CHECK(runner.setRedirFile(outPath));

        // Verify redir file permissions are 0600 (no group/other read).
        struct stat st{};
        CHECK(stat(outPath.c_str(), &st) == 0 && (st.st_mode & 0777) == 0600);

        // Verify symlink rejected via O_NOFOLLOW.
        CHECK(symlink(outPath.c_str(), symPath.c_str()) == 0);
        CHECK(!runner.setRedirFile(symPath));
        CHECK(runner.setRedirFile(outPath));

        std::vector<uint64_t> doneSeqs;
        // WatchFdFn returning false must fall back cleanly to reapFinishedNonBlocking without deadlock.
        runner.setCallbacks(
            [](int, pid_t, bool, uint64_t) -> bool { return false; },
            [&](uint64_t seq) { doneSeqs.push_back(seq); });

        // Empty sync command must still fire syncDoneFn so plugin sync queue never deadlocks.
        CHECK(!runner.submit("", true, 7));
        CHECK(doneSeqs.size() == 1 && doneSeqs[0] == 7);

        CHECK(runner.submit("printf 'PID=%s\\n' \"${HYPRSWHKD_PID:-UNSET}\"", true, 8));
        const auto deadline = std::chrono::steady_clock::now() + std::chrono::seconds(5);
        while (doneSeqs.size() < 2 && std::chrono::steady_clock::now() < deadline) {
            runner.reapFinishedNonBlocking();
            std::this_thread::sleep_for(std::chrono::milliseconds(10));
        }
        CHECK(doneSeqs.size() == 2 && doneSeqs[1] == 8);

        std::ifstream      in(outPath);
        std::ostringstream ss;
        ss << in.rdbuf();
        std::remove(outPath.c_str());
        std::remove(symPath.c_str());
        CHECK(ss.str() == "PID=UNSET\n");
    }

    void testRunnerSyncSerializationRedirAndHyprswhkdPid() {
        const std::string outPath = "/tmp/hyprswhkd-runner-test-" + std::to_string(getpid()) + ".log";
        std::remove(outPath.c_str());

        CCommandRunner runner;
        runner.setShell("/bin/sh");
        runner.setHyprswhkdPid(54321);
        CHECK(runner.setRedirFile(outPath));

        std::vector<uint64_t> doneSeqs;
        runner.setCallbacks(nullptr, [&](uint64_t seq) { doneSeqs.push_back(seq); });

        // Submit two sync commands: first sleeps briefly before printing "FIRST:$HYPRSWHKD_PID",
        // second prints "SECOND" immediately. Strict FIFO serialization guarantees FIRST precedes SECOND!
        CHECK(runner.submit("sleep 0.08; echo FIRST:$HYPRSWHKD_PID", true, 1));
        CHECK(runner.isSyncBusy());
        CHECK(runner.submit("echo SECOND", true, 2));

        const auto deadline = std::chrono::steady_clock::now() + std::chrono::seconds(5);
        while (doneSeqs.size() < 2 && std::chrono::steady_clock::now() < deadline) {
            runner.reapFinishedNonBlocking();
            std::this_thread::sleep_for(std::chrono::milliseconds(10));
        }

        CHECK(doneSeqs.size() == 2 && doneSeqs[0] == 1 && doneSeqs[1] == 2);
        CHECK(!runner.isSyncBusy());

        std::ifstream      in(outPath);
        std::ostringstream ss;
        ss << in.rdbuf();
        const std::string content = ss.str();
        std::remove(outPath.c_str());

        CHECK(content == "FIRST:54321\nSECOND\n");
    }

    void testReapUnwatchedPreservesWatchedPidfds() {
        struct Watched {
            int      pidfd   = -1;
            pid_t    pid     = -1;
            bool     isSync  = false;
            uint64_t syncSeq = 0;
        };
        std::vector<Watched>  watched;
        std::vector<uint64_t> doneSeqs;

        CCommandRunner runner;
        runner.setShell("/bin/sh");
        runner.setCallbacks(
            [&](int pidfd, pid_t pid, bool isSync, uint64_t syncSeq) -> bool {
                watched.push_back(Watched{.pidfd = pidfd, .pid = pid, .isSync = isSync, .syncSeq = syncSeq});
                return true;
            },
            [&](uint64_t seq) { doneSeqs.push_back(seq); });

        // Submit two fast sync commands back-to-back so the second queues behind the first.
        CHECK(runner.submit("true", true, 10));
        CHECK(runner.submit("true", true, 11));
        CHECK(!watched.empty());

        // Wait until first watched pidfd is readable (child exited, SIGCHLD would have arrived).
        pollfd pfd{.fd = watched[0].pidfd, .events = POLLIN, .revents = 0};
        CHECK(poll(&pfd, 1, 3000) == 1);

        // reapUnwatchedNonBlocking() MUST NOT reap or close the watched pidfd!
        runner.reapUnwatchedNonBlocking();
        CHECK(fcntl(watched[0].pidfd, F_GETFD) >= 0);
        CHECK(doneSeqs.empty());

        // Now dispatch pidfd completions cleanly in order.
        while (!watched.empty()) {
            const Watched w = watched.front();
            watched.erase(watched.begin());
            pollfd wp{.fd = w.pidfd, .events = POLLIN, .revents = 0};
            CHECK(poll(&wp, 1, 3000) == 1);
            CHECK((wp.revents & POLLNVAL) == 0);
            runner.onChildExited(w.pid, w.pidfd, w.isSync, w.syncSeq);
        }

        CHECK(doneSeqs.size() == 2 && doneSeqs[0] == 10 && doneSeqs[1] == 11);
        CHECK(!runner.isSyncBusy());
    }

} // namespace

int main() {
    testFastPathParserStrictness();
    testProtocolRoundTrip();
    testRunnerSyncSerializationRedirAndHyprswhkdPid();
    testRunnerDetachedPidEmptySyncAndRedirSecurity();
    testReapUnwatchedPreservesWatchedPidfds();
    std::cout << "RunnerAndProtocolTests: ALL PASS\n";
    return 0;
}
