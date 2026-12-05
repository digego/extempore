// Tests for the audio tap (include/ext/AudioTap.h): the ring the audio
// callback copies its output into, and what a reader gets back out of it.

#include <gtest/gtest.h>

#include "ext/AudioTap.h"

#include <algorithm>
#include <cstddef>
#include <memory>
#include <vector>

using extemp::AudioTap;

namespace {

// 64 kB of atomics is more than a test should put on the stack
std::unique_ptr<AudioTap> makeTap() {
    auto tap = std::make_unique<AudioTap>();
    tap->enable();
    return tap;
}

// mono frames counting up from First
std::vector<float> ramp(std::size_t Count, float First) {
    std::vector<float> frames(Count);
    for (std::size_t i = 0; i < Count; ++i) {
        frames[i] = First + float(i);
    }
    return frames;
}

TEST(AudioTap, IgnoresWritesUntilEnabled) {
    auto tap = std::make_unique<AudioTap>();
    const auto frames = ramp(8, 1.0f);
    tap->write(frames.data(), frames.size(), 1);
    EXPECT_EQ(tap->written(), 0u);
    tap->enable();
    tap->write(frames.data(), frames.size(), 1);
    EXPECT_EQ(tap->written(), 8u);
}

TEST(AudioTap, ReadsTheNewestFramesOldestFirst) {
    auto tap = makeTap();
    const auto frames = ramp(8, 1.0f);
    tap->write(frames.data(), frames.size(), 1);
    std::vector<float> out(3, -1.0f);
    EXPECT_EQ(tap->read(out.data(), out.size()), 8u);
    EXPECT_EQ(out, (std::vector<float>{6.0f, 7.0f, 8.0f}));
}

TEST(AudioTap, StoresTheMeanOfEachFramesChannels) {
    auto tap = makeTap();
    const std::vector<float> stereo{1.0f, 0.0f, 0.5f, 0.5f, -1.0f, 1.0f};
    tap->write(stereo.data(), 3, 2);
    std::vector<float> out(3);
    EXPECT_EQ(tap->read(out.data(), out.size()), 3u);
    EXPECT_EQ(out, (std::vector<float>{0.5f, 0.5f, 0.0f}));
}

TEST(AudioTap, FramesFromBeforeTheFirstWriteAreSilent) {
    auto tap = makeTap();
    const auto frames = ramp(2, 1.0f);
    tap->write(frames.data(), frames.size(), 1);
    std::vector<float> out(4, -1.0f);
    tap->read(out.data(), out.size());
    EXPECT_EQ(out, (std::vector<float>{0.0f, 0.0f, 1.0f, 2.0f}));
}

TEST(AudioTap, KeepsTheNewestFramesOnceTheRingWraps) {
    auto tap = makeTap();
    const std::size_t total = AudioTap::FRAMES + 100;
    const auto frames = ramp(total, 0.0f);
    // in blocks, as the audio callback writes them
    for (std::size_t start = 0; start < total; start += 256) {
        tap->write(frames.data() + start, std::min<std::size_t>(256, total - start), 1);
    }
    std::vector<float> out(4);
    EXPECT_EQ(tap->read(out.data(), out.size()), total);
    EXPECT_EQ(out.back(), float(total - 1));
    EXPECT_EQ(out.front(), float(total - 4));
}

TEST(AudioTap, FramesOlderThanTheRingAreSilent) {
    auto tap = makeTap();
    const std::size_t total = AudioTap::FRAMES + 100;
    const auto frames = ramp(total, 1.0f);
    tap->write(frames.data(), frames.size(), 1);
    std::vector<float> out(AudioTap::FRAMES + 2);
    tap->read(out.data(), out.size());
    EXPECT_EQ(out[0], 0.0f);
    EXPECT_EQ(out[1], 0.0f);
    EXPECT_EQ(out[2], frames[100]);
    EXPECT_EQ(out.back(), frames.back());
}

}  // namespace
