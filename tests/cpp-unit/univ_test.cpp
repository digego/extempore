#include <gtest/gtest.h>

#include <cstdio>
#include <filesystem>
#include <fstream>
#include <string>

#include "ext/FileUtil.h"

namespace {

// ctest runs each test in its own process, in parallel, so the name must be
// unique across processes: a per-process counter is not.
std::string write_temp(const std::string& contents) {
    const auto* info = ::testing::UnitTest::GetInstance()->current_test_info();
    auto p =
        std::filesystem::temp_directory_path() /
        (std::string("extempore_test_") + info->test_suite_name() + "_" + info->name() + ".bin");
    std::ofstream f(p, std::ios::binary);
    f.write(contents.data(), static_cast<std::streamsize>(contents.size()));
    f.close();
    return p.string();
}

}  // namespace

TEST(ReadFile, ReadsEveryByte) {
    const std::string contents("ab\0cd", 5);
    auto path = write_temp(contents);
    EXPECT_EQ(extemp::file_util::readFile(path), contents);
    std::filesystem::remove(path);
}

TEST(ReadFile, HandlesEmpty) {
    auto path = write_temp("");
    EXPECT_EQ(extemp::file_util::readFile(path), std::string());
    std::filesystem::remove(path);
}

TEST(ReadFile, MissingFileOrDirectoryIsNothing) {
    EXPECT_FALSE(extemp::file_util::readFile("/nonexistent/path/that/does/not/exist"));
    EXPECT_FALSE(extemp::file_util::readFile(std::filesystem::temp_directory_path().string()));
}
