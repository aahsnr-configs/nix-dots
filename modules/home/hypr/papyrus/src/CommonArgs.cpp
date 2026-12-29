#include "CommonArgs.hpp"

#include <charconv>
#include <cmath>
#include <sstream>

namespace __attribute__((visibility("hidden"))) Papyrus {

    std::string trim(std::string_view s) {
        const auto first = s.find_first_not_of(" \t\r\n");
        if (first == std::string_view::npos)
            return {};
        const auto last = s.find_last_not_of(" \t\r\n");
        return std::string(s.substr(first, last - first + 1));
    }

    std::pair<std::string, std::string> splitCmd(std::string_view sv) {
        const std::string s   = trim(sv);
        const auto        sep = s.find_first_of(" \t");
        if (sep == std::string::npos)
            return {s, ""};
        return {s.substr(0, sep), trim(std::string_view(s).substr(sep + 1))};
    }

    std::vector<std::string> splitTokensCsv(std::string_view raw) {
        std::vector<std::string> out;
        std::string              cleaned(raw);
        for (char& ch : cleaned) {
            if (ch == ',')
                ch = ' ';
        }
        std::istringstream iss(cleaned);
        std::string        tok;
        while (iss >> tok)
            out.push_back(std::move(tok));
        return out;
    }

    std::string normalizeDir(std::string_view raw) {
        const std::string d = trim(raw);
        if (d == "l" || d == "left")
            return "l";
        if (d == "r" || d == "right")
            return "r";
        if (d == "u" || d == "up")
            return "u";
        if (d == "d" || d == "down")
            return "d";
        return d;
    }

    namespace {
        template <typename FloatT>
        std::optional<FloatT> parseStrictFloatImpl(std::string_view raw) {
            const std::string s = trim(raw);
            if (s.empty())
                return std::nullopt;

            const char* begin = s.data();
            const char* end   = s.data() + s.size();
            if (*begin == '+') {
                ++begin;
                if (begin == end || *begin == '+' || *begin == '-' || *begin == ' ' || *begin == '\t')
                    return std::nullopt;
            }

            FloatT     val{};
            const auto [ptr, ec] = std::from_chars(begin, end, val);
            if (ec != std::errc{} || ptr != end || !std::isfinite(val))
                return std::nullopt;
            return val;
        }
    } // namespace

    std::optional<double> parseStrictDouble(std::string_view raw) {
        return parseStrictFloatImpl<double>(raw);
    }

    std::optional<float> parseStrictFloat(std::string_view raw) {
        return parseStrictFloatImpl<float>(raw);
    }

    std::optional<int64_t> parseStrictInt64(std::string_view raw) {
        const std::string s = trim(raw);
        if (s.empty())
            return std::nullopt;

        const char* begin = s.data();
        const char* end   = s.data() + s.size();
        if (*begin == '+') {
            ++begin;
            if (begin == end || *begin == '+' || *begin == '-' || *begin == ' ' || *begin == '\t')
                return std::nullopt;
        }

        int64_t    val = 0;
        const auto [ptr, ec] = std::from_chars(begin, end, val, 10);
        if (ec != std::errc{} || ptr != end)
            return std::nullopt;
        return val;
    }

    std::vector<double> parsePresetList(std::string_view csv, const std::vector<double>& fallback, double minVal, double maxVal) {
        std::vector<double> out;
        size_t              pos = 0;
        while (pos <= csv.size()) {
            const size_t           comma = csv.find(',', pos);
            const std::string_view part  = (comma == std::string_view::npos) ? csv.substr(pos) : csv.substr(pos, comma - pos);
            if (auto v = parseStrictDouble(part); v && *v >= minVal && *v <= maxVal)
                out.push_back(*v);
            if (comma == std::string_view::npos)
                break;
            pos = comma + 1;
        }
        return out.empty() ? fallback : out;
    }

    bool isAutotileWorkspaceAllowed(std::string_view spec, std::optional<int64_t> numberedId, std::string_view displayName, std::string_view addressableName) {
        const std::string s = trim(spec);
        if (s.empty() || s == "all")
            return true;

        bool        negate = false;
        std::string body   = s;
        if (body.starts_with("not:")) {
            negate = true;
            body   = trim(std::string_view(body).substr(4));
        }

        bool matched = false;
        for (const auto& tok : splitTokensCsv(body)) {
            if ((!displayName.empty() && tok == displayName) || (!addressableName.empty() && tok == addressableName)) {
                matched = true;
                break;
            }
            if (numberedId.has_value()) {
                if (auto parsed = parseStrictInt64(tok); parsed && *parsed == *numberedId) {
                    matched = true;
                    break;
                }
            }
        }
        return negate ? !matched : matched;
    }

} // namespace Papyrus
