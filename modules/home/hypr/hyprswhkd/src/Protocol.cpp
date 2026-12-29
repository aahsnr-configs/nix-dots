#include "Protocol.hpp"

#include <charconv>
#include <cstdlib>
#include <format>
#include <limits>

namespace HyprSwhkd::Proto {

    namespace {
        void appendUtf8(std::string& out, uint32_t cp) {
            if (cp < 0x80u) {
                out.push_back(static_cast<char>(cp));
            } else if (cp < 0x800u) {
                out.push_back(static_cast<char>(0xC0u | (cp >> 6)));
                out.push_back(static_cast<char>(0x80u | (cp & 0x3Fu)));
            } else if (cp < 0x10000u) {
                out.push_back(static_cast<char>(0xE0u | (cp >> 12)));
                out.push_back(static_cast<char>(0x80u | ((cp >> 6) & 0x3Fu)));
                out.push_back(static_cast<char>(0x80u | (cp & 0x3Fu)));
            } else if (cp <= 0x10FFFFu) {
                out.push_back(static_cast<char>(0xF0u | (cp >> 18)));
                out.push_back(static_cast<char>(0x80u | ((cp >> 12) & 0x3Fu)));
                out.push_back(static_cast<char>(0x80u | ((cp >> 6) & 0x3Fu)));
                out.push_back(static_cast<char>(0x80u | (cp & 0x3Fu)));
            }
        }

        struct JsonCursor {
            std::string_view s;
            size_t           pos = 0;

            void skipWs() {
                while (pos < s.size() && (s[pos] == ' ' || s[pos] == '\t' || s[pos] == '\r' || s[pos] == '\n'))
                    ++pos;
            }

            bool consume(char ch) {
                skipWs();
                if (pos < s.size() && s[pos] == ch) {
                    ++pos;
                    return true;
                }
                return false;
            }

            bool parseHex4(uint32_t& out) {
                if (pos + 4 > s.size())
                    return false;
                unsigned int val = 0;
                const auto [ptr, ec] = std::from_chars(s.data() + pos, s.data() + pos + 4, val, 16);
                if (ec != std::errc{} || ptr != s.data() + pos + 4)
                    return false;
                pos += 4;
                out = val;
                return true;
            }

            std::optional<std::string> parseString() {
                skipWs();
                if (pos >= s.size() || s[pos] != '"')
                    return std::nullopt;
                ++pos;
                std::string out;
                while (pos < s.size()) {
                    const unsigned char uch = static_cast<unsigned char>(s[pos++]);
                    if (uch == '"')
                        return out;
                    if (uch < 0x20u)
                        return std::nullopt; // RFC 8259 forbids unescaped control bytes (including NUL).
                    if (uch == '\\') {
                        if (pos >= s.size())
                            return std::nullopt;
                        const char esc = s[pos++];
                        switch (esc) {
                            case '"': out.push_back('"'); break;
                            case '\\': out.push_back('\\'); break;
                            case '/': out.push_back('/'); break;
                            case 'b': out.push_back('\b'); break;
                            case 'f': out.push_back('\f'); break;
                            case 'n': out.push_back('\n'); break;
                            case 'r': out.push_back('\r'); break;
                            case 't': out.push_back('\t'); break;
                            case 'u': {
                                uint32_t cp = 0;
                                if (!parseHex4(cp))
                                    return std::nullopt;
                                if (cp == 0)
                                    return std::nullopt; // Disallow embedded NUL injection into paths/commands.
                                if (cp >= 0xDC00u && cp <= 0xDFFFu)
                                    return std::nullopt; // Unpaired low surrogate.
                                if (cp >= 0xD800u && cp <= 0xDBFFu) {
                                    if (pos + 2 > s.size() || s[pos] != '\\' || s[pos + 1] != 'u')
                                        return std::nullopt;
                                    pos += 2;
                                    uint32_t low = 0;
                                    if (!parseHex4(low) || low < 0xDC00u || low > 0xDFFFu)
                                        return std::nullopt;
                                    cp = 0x10000u + (((cp - 0xD800u) << 10) | (low - 0xDC00u));
                                }
                                appendUtf8(out, cp);
                                break;
                            }
                            default: return std::nullopt;
                        }
                    } else {
                        out.push_back(static_cast<char>(uch));
                    }
                }
                return std::nullopt;
            }

            std::optional<int64_t> parseInt() {
                skipWs();
                const size_t start = pos;
                if (pos < s.size() && s[pos] == '-')
                    ++pos;
                while (pos < s.size() && s[pos] >= '0' && s[pos] <= '9')
                    ++pos;
                if (pos == start || (pos == start + 1 && s[start] == '-'))
                    return std::nullopt;
                int64_t val = 0;
                const auto [ptr, ec] = std::from_chars(s.data() + start, s.data() + pos, val);
                if (ec != std::errc{} || ptr != s.data() + pos)
                    return std::nullopt;
                return val;
            }

            std::optional<uint64_t> parseUint64() {
                skipWs();
                const size_t start = pos;
                while (pos < s.size() && s[pos] >= '0' && s[pos] <= '9')
                    ++pos;
                if (pos == start)
                    return std::nullopt;
                uint64_t val = 0;
                const auto [ptr, ec] = std::from_chars(s.data() + start, s.data() + pos, val);
                if (ec != std::errc{} || ptr != s.data() + pos)
                    return std::nullopt;
                return val;
            }

            bool skipNumber() {
                skipWs();
                if (pos < s.size() && s[pos] == '-')
                    ++pos;
                if (pos >= s.size() || s[pos] < '0' || s[pos] > '9')
                    return false;
                if (s[pos] == '0') {
                    ++pos;
                } else {
                    while (pos < s.size() && s[pos] >= '0' && s[pos] <= '9')
                        ++pos;
                }
                if (pos < s.size() && s[pos] == '.') {
                    ++pos;
                    if (pos >= s.size() || s[pos] < '0' || s[pos] > '9')
                        return false;
                    while (pos < s.size() && s[pos] >= '0' && s[pos] <= '9')
                        ++pos;
                }
                if (pos < s.size() && (s[pos] == 'e' || s[pos] == 'E')) {
                    ++pos;
                    if (pos < s.size() && (s[pos] == '+' || s[pos] == '-'))
                        ++pos;
                    if (pos >= s.size() || s[pos] < '0' || s[pos] > '9')
                        return false;
                    while (pos < s.size() && s[pos] >= '0' && s[pos] <= '9')
                        ++pos;
                }
                return true;
            }

            std::optional<bool> parseBool() {
                skipWs();
                if (s.substr(pos).starts_with("true")) {
                    pos += 4;
                    return true;
                }
                if (s.substr(pos).starts_with("false")) {
                    pos += 5;
                    return false;
                }
                return std::nullopt;
            }

            std::optional<std::vector<std::string>> parseStringArray() {
                if (!consume('['))
                    return std::nullopt;
                std::vector<std::string> out;
                skipWs();
                if (consume(']'))
                    return out;
                while (true) {
                    auto item = parseString();
                    if (!item)
                        return std::nullopt;
                    out.push_back(std::move(*item));
                    if (consume(']'))
                        return out;
                    if (!consume(','))
                        return std::nullopt;
                }
            }

            bool skipValue(int depth = 0) {
                if (depth > kMaxJsonDepth)
                    return false;
                skipWs();
                if (pos >= s.size())
                    return false;
                const char ch = s[pos];
                if (ch == '"')
                    return parseString().has_value();
                if (ch == 't' || ch == 'f')
                    return parseBool().has_value();
                if (ch == 'n' && s.substr(pos).starts_with("null")) {
                    pos += 4;
                    return true;
                }
                if (ch == '-' || (ch >= '0' && ch <= '9'))
                    return skipNumber();
                if (ch == '[') {
                    ++pos;
                    if (consume(']'))
                        return true;
                    while (true) {
                        if (!skipValue(depth + 1))
                            return false;
                        if (consume(']'))
                            return true;
                        if (!consume(','))
                            return false;
                    }
                }
                if (ch == '{') {
                    ++pos;
                    if (consume('}'))
                        return true;
                    while (true) {
                        if (!parseString() || !consume(':') || !skipValue(depth + 1))
                            return false;
                        if (consume('}'))
                            return true;
                        if (!consume(','))
                            return false;
                    }
                }
                return false;
            }
        };

        bool isSafeInstanceSignature(std::string_view his) {
            if (his.empty() || his == "." || his == "..")
                return false;
            if (his.find('/') != std::string_view::npos || his.find('\0') != std::string_view::npos || his.find("..") != std::string_view::npos)
                return false;
            return true;
        }
    } // namespace

    std::string jsonEscape(std::string_view input) {
        std::string out;
        out.reserve(input.size() + 8);
        for (size_t i = 0; i < input.size();) {
            const unsigned char ch = static_cast<unsigned char>(input[i]);
            switch (ch) {
                case '"': out.append("\\\""); ++i; break;
                case '\\': out.append("\\\\"); ++i; break;
                case '\b': out.append("\\b"); ++i; break;
                case '\f': out.append("\\f"); ++i; break;
                case '\n': out.append("\\n"); ++i; break;
                case '\r': out.append("\\r"); ++i; break;
                case '\t': out.append("\\t"); ++i; break;
                default:
                    if (ch < 0x20u) {
                        out.append(std::format("\\u{:04x}", ch));
                        ++i;
                    } else if (ch < 0x80u) {
                        out.push_back(static_cast<char>(ch));
                        ++i;
                    } else {
                        // Validate UTF-8 multibyte sequence; replace malformed bytes with U+FFFD.
                        auto isCont = [&](size_t idx) -> bool {
                            return idx < input.size() && (static_cast<unsigned char>(input[idx]) & 0xC0u) == 0x80u;
                        };
                        size_t   len = 0;
                        uint32_t cp  = 0;
                        if ((ch & 0xE0u) == 0xC0u && isCont(i + 1)) {
                            cp  = ((ch & 0x1Fu) << 6) | (static_cast<unsigned char>(input[i + 1]) & 0x3Fu);
                            len = (cp >= 0x80u) ? 2 : 0;
                        } else if ((ch & 0xF0u) == 0xE0u && isCont(i + 1) && isCont(i + 2)) {
                            cp  = ((ch & 0x0Fu) << 12) | ((static_cast<unsigned char>(input[i + 1]) & 0x3Fu) << 6) |
                                  (static_cast<unsigned char>(input[i + 2]) & 0x3Fu);
                            len = (cp >= 0x800u && !(cp >= 0xD800u && cp <= 0xDFFFu)) ? 3 : 0;
                        } else if ((ch & 0xF8u) == 0xF0u && isCont(i + 1) && isCont(i + 2) && isCont(i + 3)) {
                            cp  = ((ch & 0x07u) << 18) | ((static_cast<unsigned char>(input[i + 1]) & 0x3Fu) << 12) |
                                  ((static_cast<unsigned char>(input[i + 2]) & 0x3Fu) << 6) | (static_cast<unsigned char>(input[i + 3]) & 0x3Fu);
                            len = (cp >= 0x10000u && cp <= 0x10FFFFu) ? 4 : 0;
                        }
                        if (len > 0) {
                            out.append(input.data() + i, len);
                            i += len;
                        } else {
                            out.append("\xEF\xBF\xBD");
                            ++i;
                        }
                    }
                    break;
            }
        }
        return out;
    }

    std::string encodeAttach(const AttachPayload& p) {
        std::string extras = "[";
        for (size_t i = 0; i < p.extraConfigs.size(); ++i) {
            if (i > 0)
                extras.push_back(',');
            extras.push_back('"');
            extras.append(jsonEscape(p.extraConfigs[i]));
            extras.push_back('"');
        }
        extras.push_back(']');

        return std::format(
            "{{\"type\":\"attach\",\"pid\":{},\"config_path\":\"{}\",\"extra_configs\":{},\"timeout\":{},\"abort_keysym\":\"{}\",\"mapping_count\":{},\"status_fifo\":\"{}\",\"redir_file\":\"{}\",\"shell\":\"{}\"}}\n",
            p.pid, jsonEscape(p.configPath), extras, p.timeoutSec, jsonEscape(p.abortKeysymName), p.mappingCount, jsonEscape(p.statusFifo), jsonEscape(p.redirFile),
            jsonEscape(p.shell));
    }

    std::string encodeExec(const ExecPayload& p) {
        return std::format("{{\"type\":\"exec\",\"seq\":{},\"command\":\"{}\",\"sync\":{}}}\n", p.seq, jsonEscape(p.command), p.sync ? "true" : "false");
    }

    std::string encodeAck(const AckPayload& p) {
        return std::format("{{\"type\":\"ack\",\"ok\":{},\"hotkeys\":{},\"warnings\":{},\"error\":\"{}\"}}\n", p.ok ? "true" : "false", p.hotkeys, p.warnings,
                           jsonEscape(p.error));
    }

    std::string encodeSimple(std::string_view type) {
        return std::format("{{\"type\":\"{}\"}}\n", jsonEscape(type));
    }

    std::string encodeAbortChain(bool emitTimeout) {
        return std::format("{{\"type\":\"abort_chain\",\"emit_timeout\":{}}}\n", emitTimeout ? "true" : "false");
    }

    std::string encodeSyncDone(uint64_t seq) {
        return std::format("{{\"type\":\"sync_done\",\"seq\":{}}}\n", seq);
    }

    std::optional<Message> decodeMessage(std::string_view line) {
        while (!line.empty() && (line.back() == '\n' || line.back() == '\r'))
            line.remove_suffix(1);
        if (line.empty() || line.size() > kMaxLineBytes)
            return std::nullopt;

        JsonCursor cur{line, 0};
        if (!cur.consume('{'))
            return std::nullopt;

        Message       msg;
        AttachPayload attach;
        ExecPayload   exec;
        AckPayload    ack;
        bool          hasCommand = false;

        if (!cur.consume('}')) {
            while (true) {
                auto key = cur.parseString();
                if (!key || !cur.consume(':'))
                    return std::nullopt;

                if (*key == "type") {
                    auto v = cur.parseString();
                    if (!v)
                        return std::nullopt;
                    msg.type = std::move(*v);
                } else if (*key == "pid") {
                    auto v = cur.parseInt();
                    if (!v || *v <= 0 || *v > std::numeric_limits<int>::max())
                        return std::nullopt;
                    attach.pid = static_cast<int>(*v);
                } else if (*key == "config_path") {
                    auto v = cur.parseString();
                    if (!v)
                        return std::nullopt;
                    attach.configPath = std::move(*v);
                } else if (*key == "extra_configs") {
                    auto v = cur.parseStringArray();
                    if (!v)
                        return std::nullopt;
                    attach.extraConfigs = std::move(*v);
                } else if (*key == "timeout") {
                    auto v = cur.parseInt();
                    if (!v || *v < 0 || *v > 3600)
                        return std::nullopt;
                    attach.timeoutSec = static_cast<int>(*v);
                } else if (*key == "abort_keysym") {
                    auto v = cur.parseString();
                    if (!v)
                        return std::nullopt;
                    attach.abortKeysymName = std::move(*v);
                } else if (*key == "mapping_count") {
                    auto v = cur.parseInt();
                    if (!v || *v < -1 || *v > 100000)
                        return std::nullopt;
                    attach.mappingCount = static_cast<int>(*v);
                } else if (*key == "status_fifo") {
                    auto v = cur.parseString();
                    if (!v)
                        return std::nullopt;
                    attach.statusFifo = std::move(*v);
                } else if (*key == "redir_file") {
                    auto v = cur.parseString();
                    if (!v)
                        return std::nullopt;
                    attach.redirFile = std::move(*v);
                } else if (*key == "shell") {
                    auto v = cur.parseString();
                    if (!v)
                        return std::nullopt;
                    attach.shell = std::move(*v);
                } else if (*key == "seq") {
                    auto v = cur.parseUint64();
                    if (!v)
                        return std::nullopt;
                    msg.seq  = *v;
                    exec.seq = msg.seq;
                } else if (*key == "command") {
                    auto v = cur.parseString();
                    if (!v)
                        return std::nullopt;
                    exec.command = std::move(*v);
                    hasCommand   = true;
                } else if (*key == "sync") {
                    auto v = cur.parseBool();
                    if (!v)
                        return std::nullopt;
                    exec.sync = *v;
                } else if (*key == "ok") {
                    auto v = cur.parseBool();
                    if (!v)
                        return std::nullopt;
                    ack.ok = *v;
                } else if (*key == "hotkeys") {
                    auto v = cur.parseUint64();
                    if (!v || *v > std::numeric_limits<size_t>::max())
                        return std::nullopt;
                    ack.hotkeys = static_cast<size_t>(*v);
                } else if (*key == "warnings") {
                    auto v = cur.parseUint64();
                    if (!v || *v > std::numeric_limits<size_t>::max())
                        return std::nullopt;
                    ack.warnings = static_cast<size_t>(*v);
                } else if (*key == "error") {
                    auto v = cur.parseString();
                    if (!v)
                        return std::nullopt;
                    ack.error = std::move(*v);
                } else if (*key == "emit_timeout") {
                    auto v = cur.parseBool();
                    if (!v)
                        return std::nullopt;
                    msg.emitTimeout = *v;
                } else {
                    if (!cur.skipValue(0))
                        return std::nullopt;
                }

                if (cur.consume('}'))
                    break;
                if (!cur.consume(','))
                    return std::nullopt;
            }
        }

        cur.skipWs();
        if (cur.pos != cur.s.size())
            return std::nullopt;

        if (msg.type.empty())
            return std::nullopt;
        if (msg.type == "attach")
            msg.attach = std::move(attach);
        else if (msg.type == "exec") {
            if (!hasCommand)
                return std::nullopt;
            msg.exec = std::move(exec);
        } else if (msg.type == "ack")
            msg.ack = std::move(ack);

        return msg;
    }

    std::optional<std::string> resolveSocketPath() {
        if (const char* custom = std::getenv("HYPRSWHKD_SOCKET"); custom && *custom) {
            const std::string_view sv(custom);
            if (sv[0] != '/' || sv.find('\0') != std::string_view::npos)
                return std::nullopt;
            return std::string(sv);
        }

        const char* runtimeDir = std::getenv("XDG_RUNTIME_DIR");
        const char* his        = std::getenv("HYPRLAND_INSTANCE_SIGNATURE");
        if (!runtimeDir || !*runtimeDir || runtimeDir[0] != '/' || !his || !isSafeInstanceSignature(his))
            return std::nullopt;

        return std::string(runtimeDir) + "/hypr/" + his + "/.hyprswhkd.sock";
    }

    std::string resolveDefaultConfigPath() {
        if (const char* xdgCfg = std::getenv("XDG_CONFIG_HOME"); xdgCfg && *xdgCfg)
            return std::string(xdgCfg) + "/hyprswhkd/hyprswhkdrc";
        if (const char* home = std::getenv("HOME"); home && *home)
            return std::string(home) + "/.config/hyprswhkd/hyprswhkdrc";
        return "hyprswhkd/hyprswhkdrc";
    }

} // namespace HyprSwhkd::Proto
