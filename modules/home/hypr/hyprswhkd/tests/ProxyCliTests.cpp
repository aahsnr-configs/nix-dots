#include "Protocol.hpp"
#include "TestAssert.hpp"

#include <chrono>
#include <csignal>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <fcntl.h>
#include <filesystem>
#include <fstream>
#include <iostream>
#include <poll.h>
#include <spawn.h>
#include <string>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/un.h>
#include <sys/wait.h>
#include <thread>
#include <unistd.h>
#include <vector>

extern char** environ;

using namespace HyprSwhkd;

namespace {

    struct CmdResult {
        int         exitCode = -1;
        std::string stdoutStr;
        std::string stderrStr;
    };

    std::string readAllFd(int fd) {
        std::string out;
        char        buf[1024];
        while (true) {
            const ssize_t n = read(fd, buf, sizeof(buf));
            if (n > 0)
                out.append(buf, static_cast<size_t>(n));
            else
                break;
        }
        return out;
    }

    CmdResult runCli(const std::vector<std::string>& args, const std::vector<std::pair<std::string, std::string>>& envOverrides = {}) {
        int outPipe[2]{-1, -1};
        int errPipe[2]{-1, -1};
        CHECK(pipe(outPipe) == 0);
        CHECK(pipe(errPipe) == 0);

        std::vector<std::string> argvStorage;
        argvStorage.push_back(HYPRSWHKD_CLI_BIN);
        for (const auto& a : args)
            argvStorage.push_back(a);
        std::vector<char*> argv;
        for (auto& s : argvStorage)
            argv.push_back(s.data());
        argv.push_back(nullptr);

        std::vector<std::string> envStorage;
        if (environ != nullptr) {
            for (char** ep = environ; *ep != nullptr; ++ep) {
                std::string_view sv(*ep);
                const size_t     eq  = sv.find('=');
                const auto       key = (eq == std::string_view::npos) ? sv : sv.substr(0, eq);
                bool             overridden = false;
                for (const auto& [k, _] : envOverrides) {
                    if (key == k) {
                        overridden = true;
                        break;
                    }
                }
                if (!overridden)
                    envStorage.emplace_back(*ep);
            }
        }
        for (const auto& [k, v] : envOverrides) {
            if (!v.empty())
                envStorage.push_back(k + "=" + v);
        }
        std::vector<char*> envp;
        for (auto& s : envStorage)
            envp.push_back(s.data());
        envp.push_back(nullptr);

        posix_spawn_file_actions_t actions;
        posix_spawn_file_actions_init(&actions);
        posix_spawn_file_actions_addclose(&actions, outPipe[0]);
        posix_spawn_file_actions_addclose(&actions, errPipe[0]);
        posix_spawn_file_actions_adddup2(&actions, outPipe[1], STDOUT_FILENO);
        posix_spawn_file_actions_adddup2(&actions, errPipe[1], STDERR_FILENO);
        posix_spawn_file_actions_addclose(&actions, outPipe[1]);
        posix_spawn_file_actions_addclose(&actions, errPipe[1]);

        pid_t     pid = -1;
        const int rc  = posix_spawn(&pid, HYPRSWHKD_CLI_BIN, &actions, nullptr, argv.data(), envp.data());
        posix_spawn_file_actions_destroy(&actions);
        close(outPipe[1]);
        close(errPipe[1]);
        CHECK(rc == 0 && pid > 0);

        CmdResult res;
        res.stdoutStr = readAllFd(outPipe[0]);
        res.stderrStr = readAllFd(errPipe[0]);
        close(outPipe[0]);
        close(errPipe[0]);

        int status = 0;
        CHECK(waitpid(pid, &status, 0) == pid);
        res.exitCode = WIFEXITED(status) ? WEXITSTATUS(status) : -1;
        return res;
    }

    std::string recvLineTimeout(int fd, int timeoutMs) {
        std::string buf;
        const auto  deadline = std::chrono::steady_clock::now() + std::chrono::milliseconds(timeoutMs);
        while (std::chrono::steady_clock::now() < deadline) {
            pollfd pfd{.fd = fd, .events = POLLIN, .revents = 0};
            const int prc = poll(&pfd, 1, 50);
            if (prc > 0 && (pfd.revents & POLLIN) != 0) {
                char          ch = 0;
                const ssize_t n  = recv(fd, &ch, 1, 0);
                if (n <= 0)
                    break;
                if (ch == '\n')
                    return buf;
                buf.push_back(ch);
            }
        }
        return buf;
    }

    void testCliFlagsAndCheckMode(const std::filesystem::path& tmpDir) {
        const auto goodRc = tmpDir / "good.rc";
        const auto badRc  = tmpDir / "bad.rc";
        const auto warnRc = tmpDir / "warn.rc";

        {
            std::ofstream out(goodRc);
            out << "super + a\n    echo ok\n";
        }
        {
            std::ofstream out(badRc);
            out << "super + NotARealKeysym\n    echo bad\n";
        }
        {
            std::ofstream out(warnRc);
            out << "super + a\n    echo one\n\nsuper + a ; b\n    echo two\n";
        }

        // -v and -h
        auto r = runCli({"-v"});
        CHECK(r.exitCode == 0 && r.stdoutStr == "0.6.3\n");
        r = runCli({"-h"});
        CHECK(r.exitCode == 0 && r.stdoutStr.find("hyprswhkd [-h|-v|") != std::string::npos);

        // --check valid vs invalid output wording
        r = runCli({"--check", "-c", goodRc.string()});
        CHECK(r.exitCode == 0 && r.stdoutStr.find("hyprswhkdrc OK:") != std::string::npos);

        r = runCli({"--check", "-c", badRc.string()});
        CHECK(r.exitCode == 1 && r.stdoutStr.find("hyprswhkdrc FAILED:") != std::string::npos);

        // --check --strict-warnings rejects warnings
        r = runCli({"--check", "--strict-warnings", "-c", warnRc.string()});
        CHECK(r.exitCode == 1 && r.stdoutStr.find("hyprswhkdrc FAILED:") != std::string::npos);

        // --strict-warnings / --dump-json without --check rejected
        r = runCli({"--strict-warnings"});
        CHECK(r.exitCode == 1);
        r = runCli({"--dump-json"});
        CHECK(r.exitCode == 1);

        // Strict -t, -m, -a validation
        CHECK(runCli({"--check", "-t", "abc", "-c", goodRc.string()}).exitCode == 1);
        CHECK(runCli({"--check", "-t", "-1", "-c", goodRc.string()}).exitCode == 1);
        CHECK(runCli({"--check", "-t", "99999", "-c", goodRc.string()}).exitCode == 1);
        CHECK(runCli({"--check", "-m", "bad", "-c", goodRc.string()}).exitCode == 1);
        CHECK(runCli({"--check", "-m", "-2", "-c", goodRc.string()}).exitCode == 1);
        CHECK(runCli({"--check", "-a", "NotAKeysym", "-c", goodRc.string()}).exitCode == 1);
        CHECK(runCli({"--check", "-t", "0", "-m", "-1", "-a", "Escape", "-c", goodRc.string()}).exitCode == 0);

        // Permanent connect error (ENOTDIR) fails fast with EXIT_FAILURE (no 3s retry hang).
        const auto t0 = std::chrono::steady_clock::now();
        r             = runCli({"-c", goodRc.string()}, {{"HYPRSWHKD_SOCKET", "/dev/null/hyprswhkd.sock"}, {"SHELL", "/bin/sh"}});
        const auto ms = std::chrono::duration_cast<std::chrono::milliseconds>(std::chrono::steady_clock::now() - t0).count();
        CHECK(r.exitCode == 1 && ms < 1500);
    }

    void testProxySocketSignalsAndExitCodes(const std::filesystem::path& tmpDir) {
        const auto sockPath = tmpDir / "mock.sock";
        const auto rcPath   = tmpDir / "rc";
        {
            std::ofstream out(rcPath);
            out << "super + a\n    echo hi\n";
        }

        auto runCase = [&](const std::string& closeMode, int expectedExit) {
            unlink(sockPath.c_str());
            const int lfd = socket(AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC, 0);
            CHECK(lfd >= 0);

            sockaddr_un addr{};
            addr.sun_family = AF_UNIX;
            std::memcpy(addr.sun_path, sockPath.c_str(), sockPath.string().size() + 1);
            CHECK(bind(lfd, reinterpret_cast<const sockaddr*>(&addr), sizeof(addr)) == 0);
            CHECK(listen(lfd, 2) == 0);

            std::vector<std::string> argvStorage = {HYPRSWHKD_CLI_BIN, "-t", "2", "-m", "-1", "-c", rcPath.string()};
            std::vector<char*>       argv;
            for (auto& s : argvStorage)
                argv.push_back(s.data());
            argv.push_back(nullptr);

            std::vector<std::string> envStorage = {
                "HYPRSWHKD_SOCKET=" + sockPath.string(),
                "HYPRSWHKD_SHELL=/bin/sh",
                "SHELL=/bin/sh",
                "PATH=/bin:/usr/bin",
            };
            if (const char* curPath = std::getenv("PATH"); curPath && *curPath)
                envStorage[3] = std::string("PATH=") + curPath;
            std::vector<char*> envp;
            for (auto& s : envStorage)
                envp.push_back(s.data());
            envp.push_back(nullptr);

            pid_t pid = -1;
            CHECK(posix_spawn(&pid, HYPRSWHKD_CLI_BIN, nullptr, nullptr, argv.data(), envp.data()) == 0 && pid > 0);

            pollfd lpfd{.fd = lfd, .events = POLLIN, .revents = 0};
            CHECK(poll(&lpfd, 1, 3000) == 1);
            const int cfd = accept(lfd, nullptr, nullptr);
            CHECK(cfd >= 0);

            // 1. Expect attach frame with resolved absolute config path.
            const std::string attachLine = recvLineTimeout(cfd, 3000);
            const auto        attachMsg  = Proto::decodeMessage(attachLine);
            CHECK(attachMsg.has_value() && attachMsg->type == "attach" && attachMsg->attach.has_value());
            CHECK(attachMsg->attach->configPath == rcPath.string());
            CHECK(attachMsg->attach->timeoutSec == 2 && attachMsg->attach->mappingCount == -1);

            if (closeMode == "unexpected_eof") {
                // Verify signal forwarding + rapid back-to-back sync+async exec round-trip (regression test for
                // SIGCHLD vs pidfd fd-reuse race) before unexpected disconnect.
                for (uint64_t seq = 40; seq < 46; ++seq) {
                    const std::string asyncFrame = Proto::encodeExec({.seq = seq + 100, .command = "true", .sync = false});
                    CHECK(send(cfd, asyncFrame.data(), asyncFrame.size(), MSG_NOSIGNAL) == static_cast<ssize_t>(asyncFrame.size()));
                    const std::string execFrame = Proto::encodeExec({.seq = seq, .command = "true", .sync = true});
                    CHECK(send(cfd, execFrame.data(), execFrame.size(), MSG_NOSIGNAL) == static_cast<ssize_t>(execFrame.size()));
                }
                for (uint64_t seq = 40; seq < 46; ++seq) {
                    const auto doneMsg = Proto::decodeMessage(recvLineTimeout(cfd, 3000));
                    CHECK(doneMsg.has_value() && doneMsg->type == "sync_done" && doneMsg->seq == seq);
                }

                kill(pid, SIGUSR1);
                const auto usr1Msg = Proto::decodeMessage(recvLineTimeout(cfd, 3000));
                CHECK(usr1Msg.has_value() && usr1Msg->type == "reload");

                kill(pid, SIGUSR2);
                const auto usr2Msg = Proto::decodeMessage(recvLineTimeout(cfd, 3000));
                CHECK(usr2Msg.has_value() && usr2Msg->type == "toggle_grab");

                kill(pid, SIGALRM);
                const auto alrmMsg = Proto::decodeMessage(recvLineTimeout(cfd, 3000));
                CHECK(alrmMsg.has_value() && alrmMsg->type == "abort_chain" && alrmMsg->emitTimeout == true);

                close(cfd);
            } else {
                const std::string notice = Proto::encodeSimple(closeMode);
                CHECK(send(cfd, notice.data(), notice.size(), MSG_NOSIGNAL) == static_cast<ssize_t>(notice.size()));
                close(cfd);
            }

            close(lfd);
            int status = 0;
            CHECK(waitpid(pid, &status, 0) == pid);
            CHECK(WIFEXITED(status) && WEXITSTATUS(status) == expectedExit);
            unlink(sockPath.c_str());
        };

        runCase("unexpected_eof", EXIT_FAILURE);
        runCase("shutdown", EXIT_SUCCESS);
        runCase("replaced", EXIT_SUCCESS);
    }

    void testProxyReconnectOnPluginHotSwap(const std::filesystem::path& tmpDir) {
        const auto sockPath = tmpDir / "reconnect.sock";
        const auto rcPath   = tmpDir / "rc2";
        {
            std::ofstream out(rcPath);
            out << "super + a\n    echo hi\n";
        }

        auto bindListen = [&]() -> int {
            unlink(sockPath.c_str());
            const int lfd = socket(AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC, 0);
            CHECK(lfd >= 0);
            sockaddr_un addr{};
            addr.sun_family = AF_UNIX;
            std::memcpy(addr.sun_path, sockPath.c_str(), sockPath.string().size() + 1);
            CHECK(bind(lfd, reinterpret_cast<const sockaddr*>(&addr), sizeof(addr)) == 0);
            CHECK(listen(lfd, 2) == 0);
            return lfd;
        };

        // 1. HYPRSWHKD_RECONNECT=1 seamlessly re-attaches after "shutdown" when plugin reloads,
        //    and still exits 0 immediately on "replaced" (never fighting a manual instance).
        int lfd1 = bindListen();

        std::vector<std::string> argvStorage = {HYPRSWHKD_CLI_BIN, "-t", "2", "-m", "-1", "-c", rcPath.string()};
        std::vector<char*>       argv;
        for (auto& s : argvStorage)
            argv.push_back(s.data());
        argv.push_back(nullptr);

        std::vector<std::string> envStorage = {
            "HYPRSWHKD_SOCKET=" + sockPath.string(),
            "HYPRSWHKD_SHELL=/bin/sh",
            "HYPRSWHKD_RECONNECT=1",
            "SHELL=/bin/sh",
            "PATH=/bin:/usr/bin",
        };
        if (const char* curPath = std::getenv("PATH"); curPath && *curPath)
            envStorage[4] = std::string("PATH=") + curPath;
        std::vector<char*> envp;
        for (auto& s : envStorage)
            envp.push_back(s.data());
        envp.push_back(nullptr);

        pid_t pid = -1;
        CHECK(posix_spawn(&pid, HYPRSWHKD_CLI_BIN, nullptr, nullptr, argv.data(), envp.data()) == 0 && pid > 0);

        pollfd lpfd1{.fd = lfd1, .events = POLLIN, .revents = 0};
        CHECK(poll(&lpfd1, 1, 3000) == 1);
        const int cfd1 = accept(lfd1, nullptr, nullptr);
        CHECK(cfd1 >= 0);
        const auto att1 = Proto::decodeMessage(recvLineTimeout(cfd1, 3000));
        CHECK(att1.has_value() && att1->type == "attach");

        // Simulate plugin PLUGIN_EXIT ("shutdown") + immediate rebind of new plugin socket.
        const std::string shut = Proto::encodeSimple("shutdown");
        CHECK(send(cfd1, shut.data(), shut.size(), MSG_NOSIGNAL) == static_cast<ssize_t>(shut.size()));
        close(cfd1);
        close(lfd1);

        const int lfd2 = bindListen();
        pollfd    lpfd2{.fd = lfd2, .events = POLLIN, .revents = 0};
        CHECK(poll(&lpfd2, 1, 3000) == 1);
        const int cfd2 = accept(lfd2, nullptr, nullptr);
        CHECK(cfd2 >= 0);
        const auto att2 = Proto::decodeMessage(recvLineTimeout(cfd2, 3000));
        CHECK(att2.has_value() && att2->type == "attach" && att2->attach.has_value() && att2->attach->pid == pid);

        // Verify signals still work after reconnect.
        kill(pid, SIGUSR1);
        const auto rel = Proto::decodeMessage(recvLineTimeout(cfd2, 3000));
        CHECK(rel.has_value() && rel->type == "reload");

        // "replaced" MUST still exit 0 immediately without reconnecting.
        const std::string rep = Proto::encodeSimple("replaced");
        CHECK(send(cfd2, rep.data(), rep.size(), MSG_NOSIGNAL) == static_cast<ssize_t>(rep.size()));
        close(cfd2);
        close(lfd2);

        int status = 0;
        CHECK(waitpid(pid, &status, 0) == pid);
        CHECK(WIFEXITED(status) && WEXITSTATUS(status) == EXIT_SUCCESS);

        // 2. SIGTERM during reconnect window exits 0 promptly (< 500ms).
        int lfd3 = bindListen();
        pid      = -1;
        CHECK(posix_spawn(&pid, HYPRSWHKD_CLI_BIN, nullptr, nullptr, argv.data(), envp.data()) == 0 && pid > 0);
        pollfd lpfd3{.fd = lfd3, .events = POLLIN, .revents = 0};
        CHECK(poll(&lpfd3, 1, 3000) == 1);
        const int cfd3 = accept(lfd3, nullptr, nullptr);
        CHECK(cfd3 >= 0);
        CHECK(Proto::decodeMessage(recvLineTimeout(cfd3, 3000)).has_value());
        CHECK(send(cfd3, shut.data(), shut.size(), MSG_NOSIGNAL) == static_cast<ssize_t>(shut.size()));
        close(cfd3);
        close(lfd3);
        unlink(sockPath.c_str());

        std::this_thread::sleep_for(std::chrono::milliseconds(50));
        const auto t0 = std::chrono::steady_clock::now();
        kill(pid, SIGTERM);
        CHECK(waitpid(pid, &status, 0) == pid);
        const auto elapsedMs = std::chrono::duration_cast<std::chrono::milliseconds>(std::chrono::steady_clock::now() - t0).count();
        CHECK(WIFEXITED(status) && WEXITSTATUS(status) == EXIT_SUCCESS && elapsedMs < 500);
    }

} // namespace

int main() {
    const auto tmpDir = std::filesystem::temp_directory_path() / ("hyprswhkd-cli-t-" + std::to_string(getpid()));
    std::filesystem::remove_all(tmpDir);
    CHECK(mkdir(tmpDir.c_str(), 0700) == 0);

    testCliFlagsAndCheckMode(tmpDir);
    testProxySocketSignalsAndExitCodes(tmpDir);
    testProxyReconnectOnPluginHotSwap(tmpDir);

    std::filesystem::remove_all(tmpDir);
    std::cout << "ProxyCliTests: ALL PASS\n";
    return 0;
}
