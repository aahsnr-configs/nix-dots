#include "Protocol.hpp"
#include "Runner.hpp"
#include "TestAssert.hpp"

#include <chrono>
#include <cstdio>
#include <fstream>
#include <iostream>
#include <sstream>
#include <string>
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

} // namespace

int main() {
    testFastPathParserStrictness();
    testProtocolRoundTrip();
    testRunnerSyncSerializationRedirAndHyprswhkdPid();
    std::cout << "RunnerAndProtocolTests: ALL PASS\n";
    return 0;
}
