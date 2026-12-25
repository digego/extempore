#pragma once

#include <cstdio>
#include <optional>
#include <string>

namespace extemp::file_util {

// The whole of a file's bytes, or nothing if it can't be read.
inline std::optional<std::string> readFile(const std::string& path) {
    std::FILE* fp = std::fopen(path.c_str(), "rb");
    if (!fp) {
        return std::nullopt;
    }
    std::string contents;
    char chunk[65536];
    std::size_t got = 0;
    while ((got = std::fread(chunk, 1, sizeof(chunk), fp)) > 0) {
        contents.append(chunk, got);
    }
    const bool failed = std::ferror(fp) != 0;
    std::fclose(fp);
    return failed ? std::nullopt : std::optional(std::move(contents));
}

}  // namespace extemp::file_util
