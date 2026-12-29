#pragma once

#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

namespace HyprSwhkd::Proto {

    constexpr size_t kMaxLineBytes = 65536;
    constexpr int    kMaxJsonDepth = 32;

    struct AttachPayload {
        int                      pid = 0;
        std::string              configPath;
        std::vector<std::string> extraConfigs;
        int                      timeoutSec      = 3;
        std::string              abortKeysymName = "Escape";
        int                      mappingCount    = 0;
        std::string              statusFifo;
        std::string              redirFile;
        std::string              shell;
    };

    struct ExecPayload {
        uint64_t    seq = 0;
        std::string command;
        bool        sync = false;
    };

    struct AckPayload {
        bool        ok       = true;
        size_t      hotkeys  = 0;
        size_t      warnings = 0;
        std::string error;
    };

    struct Message {
        std::string                  type; // "attach", "reload", "toggle_grab", "abort_chain", "detach", "shutdown", "replaced", "sync_done", "exec", "ack"
        std::optional<AttachPayload> attach;
        std::optional<ExecPayload>   exec;
        std::optional<AckPayload>    ack;
        uint64_t                     seq         = 0;
        bool                         emitTimeout = true;
    };

    std::string jsonEscape(std::string_view input);

    std::string encodeAttach(const AttachPayload& p);
    std::string encodeExec(const ExecPayload& p);
    std::string encodeAck(const AckPayload& p);
    std::string encodeSimple(std::string_view type);
    std::string encodeAbortChain(bool emitTimeout);
    std::string encodeSyncDone(uint64_t seq);

    inline bool isValidEncodedLine(std::string_view line) {
        return !line.empty() && line.size() <= kMaxLineBytes + 1;
    }

    std::optional<Message> decodeMessage(std::string_view line);

    // Resolves `$HYPRSWHKD_SOCKET` or `$XDG_RUNTIME_DIR/hypr/$HYPRLAND_INSTANCE_SIGNATURE/.hyprswhkd.sock`.
    std::optional<std::string> resolveSocketPath();

    // Resolves `$XDG_CONFIG_HOME/hyprswhkd/hyprswhkdrc` or `$HOME/.config/hyprswhkd/hyprswhkdrc`.
    std::string resolveDefaultConfigPath();

} // namespace HyprSwhkd::Proto
