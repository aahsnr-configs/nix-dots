#pragma once

#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

namespace __attribute__((visibility("hidden"))) Papyrus {

    std::string                         trim(std::string_view s);
    std::pair<std::string, std::string> splitCmd(std::string_view sv);
    std::vector<std::string>            splitTokensCsv(std::string_view raw);
    std::string                         normalizeDir(std::string_view raw);

    std::optional<double>               parseStrictDouble(std::string_view raw);
    std::optional<float>                parseStrictFloat(std::string_view raw);
    std::optional<int64_t>              parseStrictInt64(std::string_view raw);

    std::vector<double>                 parsePresetList(std::string_view csv, const std::vector<double>& fallback, double minVal = 0.05, double maxVal = 1.0);

    bool                                isAutotileWorkspaceAllowed(std::string_view spec, std::optional<int64_t> numberedId, std::string_view displayName,
                                                                   std::string_view addressableName);

} // namespace Papyrus
