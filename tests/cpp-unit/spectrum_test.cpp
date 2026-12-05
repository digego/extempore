// Tests for the display spectrum (include/ext/Spectrum.h): the magnitudes of
// a block of audio, and their reduction to bands.

#include <gtest/gtest.h>

#include "ext/Spectrum.h"

#include <algorithm>
#include <cmath>
#include <cstddef>
#include <numbers>
#include <vector>

using namespace extemp::spectrum;

namespace {

constexpr double SAMPLE_RATE = 48000.0;
constexpr std::size_t SIZE = 2048;
constexpr std::size_t BANDS = 64;
constexpr double LOW_HZ = 30.0;
constexpr double HIGH_HZ = 16000.0;

std::vector<float> sine(double Hz, double Amplitude) {
    std::vector<float> frames(SIZE);
    for (std::size_t i = 0; i < SIZE; ++i) {
        frames[i] =
            float(Amplitude * std::sin(2.0 * std::numbers::pi * Hz * double(i) / SAMPLE_RATE));
    }
    return frames;
}

std::vector<float> magnitudesOf(const std::vector<float>& Frames) {
    Analyser analyser(SIZE);
    std::vector<float> magnitudes(SIZE / 2);
    analyser.magnitudes(Frames, magnitudes);
    return magnitudes;
}

std::vector<float> bandsOf(const std::vector<float>& Frames, double SampleRate = SAMPLE_RATE) {
    std::vector<float> levels(BANDS);
    bands(magnitudesOf(Frames), SampleRate, LOW_HZ, HIGH_HZ, levels);
    return levels;
}

// which band a frequency falls in
std::size_t bandOf(double Hz) {
    return std::size_t(double(BANDS) * std::log(Hz / LOW_HZ) / std::log(HIGH_HZ / LOW_HZ));
}

std::size_t loudest(const std::vector<float>& Levels) {
    return std::size_t(std::ranges::max_element(Levels) - Levels.begin());
}

TEST(Spectrum, FftOfAnImpulseIsFlat) {
    std::vector<float> re(8, 0.0f);
    std::vector<float> im(8, 0.0f);
    re[0] = 1.0f;
    fft(re, im);
    for (std::size_t k = 0; k < 8; ++k) {
        EXPECT_NEAR(re[k], 1.0f, 1e-6f);
        EXPECT_NEAR(im[k], 0.0f, 1e-6f);
    }
}

TEST(Spectrum, FftPutsACosineInItsBinAndTheMirrorOfIt) {
    std::vector<float> re(16);
    std::vector<float> im(16, 0.0f);
    for (std::size_t i = 0; i < 16; ++i) {
        re[i] = float(std::cos(2.0 * std::numbers::pi * 3.0 * double(i) / 16.0));
    }
    fft(re, im);
    for (std::size_t k = 0; k < 16; ++k) {
        EXPECT_NEAR(std::hypot(re[k], im[k]), (k == 3 || k == 13) ? 8.0f : 0.0f, 1e-4f) << k;
    }
}

TEST(Spectrum, AFullScaleSineReadsOneInItsBin) {
    const double binHz = SAMPLE_RATE / double(SIZE);
    const auto magnitudes = magnitudesOf(sine(100.0 * binHz, 1.0));
    EXPECT_NEAR(magnitudes[100], 1.0f, 0.001f);
    EXPECT_LT(magnitudes[110], 0.001f);
    EXPECT_LT(magnitudes[90], 0.001f);
}

TEST(Spectrum, SilenceReadsTheFloorInEveryBand) {
    for (const float level : bandsOf(std::vector<float>(SIZE, 0.0f))) {
        EXPECT_EQ(level, FLOOR_DB);
    }
}

TEST(Spectrum, ASineIsLoudestInItsOwnBand) {
    for (const double hz : {440.0, 1000.0, 5000.0, 12000.0}) {
        const auto levels = bandsOf(sine(hz, 1.0));
        EXPECT_EQ(loudest(levels), bandOf(hz)) << hz;
        // within the 1.5 dB a Hann window loses between two bins
        EXPECT_NEAR(levels[bandOf(hz)], 0.0f, 1.5f) << hz;
    }
}

TEST(Spectrum, ALowSineIsLoudestNearItsBand) {
    // down here a band is a quarter of a bin wide, so the peak lands on the
    // nearest bin's band
    const auto levels = bandsOf(sine(60.0, 1.0));
    const auto peak = std::ptrdiff_t(loudest(levels));
    EXPECT_LE(std::abs(peak - std::ptrdiff_t(bandOf(60.0))), 2);
    EXPECT_NEAR(levels[std::size_t(peak)], 0.0f, 1.5f);
}

TEST(Spectrum, HalfTheAmplitudeIsSixDecibelsDown) {
    const double hz = 100.0 * SAMPLE_RATE / double(SIZE);
    const float full = bandsOf(sine(hz, 1.0))[bandOf(hz)];
    const float half = bandsOf(sine(hz, 0.5))[bandOf(hz)];
    EXPECT_NEAR(full - half, 6.02f, 0.01f);
}

TEST(Spectrum, BandsFarFromASineAreQuiet) {
    const auto levels = bandsOf(sine(1000.0, 1.0));
    EXPECT_LT(levels[bandOf(100.0)], -80.0f);
    EXPECT_LT(levels[bandOf(10000.0)], -80.0f);
}

TEST(Spectrum, BandsAboveHalfTheSampleRateAreSilent) {
    // the same frames, read as audio at 16 kHz: the top band (up to 16 kHz)
    // is beyond what that can hold
    const auto levels = bandsOf(sine(1000.0, 1.0), 16000.0);
    EXPECT_EQ(levels.back(), FLOOR_DB);
    EXPECT_GT(*std::ranges::max_element(levels), -3.0f);
}

TEST(Spectrum, BandEdgesRunFromLowToHigh) {
    EXPECT_DOUBLE_EQ(bandEdge(0, BANDS, LOW_HZ, HIGH_HZ), LOW_HZ);
    EXPECT_NEAR(bandEdge(BANDS, BANDS, LOW_HZ, HIGH_HZ), HIGH_HZ, 1e-6);
    EXPECT_LT(bandEdge(1, BANDS, LOW_HZ, HIGH_HZ), bandEdge(2, BANDS, LOW_HZ, HIGH_HZ));
}

}  // namespace
