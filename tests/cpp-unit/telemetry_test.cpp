// Tests for the telemetry's clock (include/Telemetry.h): extempore's time
// between one block of audio and the next, and the even clock a display is
// sent.

#include <gtest/gtest.h>

#include "Telemetry.h"

#include <cstdint>

using extemp::telemetry::SmoothClock;
using extemp::telemetry::timeWithinBlock;

namespace {

constexpr double SAMPLE_RATE = 48000.0;
constexpr std::uint32_t BLOCK = 1024;

TEST(TelemetryClock, IsTheBlocksTimeAsTheBlockBegins) {
    EXPECT_EQ(timeWithinBlock(96000, 10.0, 10.0, SAMPLE_RATE, BLOCK), 96000u);
}

TEST(TelemetryClock, MovesOnWithTheWallClock) {
    // a sixty-fourth of a second on
    EXPECT_EQ(timeWithinBlock(96000, 10.0, 10.015625, SAMPLE_RATE, BLOCK), 96750u);
}

TEST(TelemetryClock, StopsAtItsLimit) {
    // the device has stalled: no new block for a second
    EXPECT_EQ(timeWithinBlock(96000, 10.0, 11.0, SAMPLE_RATE, BLOCK), 96000u + BLOCK);
}

TEST(TelemetryClock, DoesNotGoBackWhenTheWallClockDoes) {
    EXPECT_EQ(timeWithinBlock(96000, 10.0, 9.5, SAMPLE_RATE, BLOCK), 96000u);
}

constexpr double FRAME = 1.0 / 30.0;  // seconds between readings
constexpr double PER_FRAME = SAMPLE_RATE * FRAME;
constexpr std::uint64_t STEP = 1600;  // PER_FRAME, in whole frames

TEST(SmoothClock, StartsAtTheFirstReading) {
    SmoothClock clock;
    EXPECT_EQ(clock.next(96000, FRAME, SAMPLE_RATE), 96000u);
}

TEST(SmoothClock, RunsAtTheSampleRateWhenTheReadingsDo) {
    SmoothClock clock;
    for (std::uint64_t i = 0; i < 600; ++i) {
        EXPECT_EQ(clock.next(96000 + i * STEP, FRAME, SAMPLE_RATE), 96000 + i * STEP);
    }
}

TEST(SmoothClock, EvensOutReadingsWhichComeInSteps) {
    // readings which only move every third time, three frames' worth at once
    SmoothClock clock;
    std::uint64_t last = clock.next(0, FRAME, SAMPLE_RATE);
    for (std::uint64_t i = 1; i < 600; ++i) {
        const std::uint64_t now = clock.next((i / 3) * 3 * STEP, FRAME, SAMPLE_RATE);
        if (i > 300) {
            EXPECT_NEAR(double(now - last), PER_FRAME, 0.1 * PER_FRAME) << "at reading " << i;
        }
        last = now;
    }
    // and it stays with them: within the step they come in
    EXPECT_NEAR(double(last), 599.0 * PER_FRAME, 3.0 * PER_FRAME);
}

TEST(SmoothClock, WaitsForADeviceWhichHasStalled) {
    SmoothClock clock;
    clock.next(96000, FRAME, SAMPLE_RATE);
    std::uint64_t last = 0;
    for (int i = 0; i < 600; ++i) {
        const std::uint64_t now = clock.next(96000, FRAME, SAMPLE_RATE);
        EXPECT_GE(now, last);
        last = now;
    }
    // it ran on by less than the jump it allows for, and stopped
    EXPECT_LT(last, 96000 + std::uint64_t(SmoothClock::JUMP_SECONDS * SAMPLE_RATE) + STEP);
    EXPECT_EQ(clock.next(96000, FRAME, SAMPLE_RATE), last);
}

TEST(SmoothClock, JumpsToAReadingFarAhead) {
    SmoothClock clock;
    clock.next(96000, FRAME, SAMPLE_RATE);
    EXPECT_EQ(clock.next(960000, FRAME, SAMPLE_RATE), 960000u);
}

}  // namespace
