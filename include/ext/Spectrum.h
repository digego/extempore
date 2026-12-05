#pragma once

// A spectrum for a display: the magnitudes of a block of audio, reduced to
// bands which are spaced evenly in pitch and measured in decibels.

#include <algorithm>
#include <cmath>
#include <cstddef>
#include <numbers>
#include <span>
#include <utility>
#include <vector>

namespace extemp {
namespace spectrum {

// what silence reads as, in dB
inline constexpr float FLOOR_DB = -100.0f;

// dB relative to full scale: 1.0 is 0 dB
inline float decibels(float Linear) {
    return Linear > 0.00001f ? 20.0f * std::log10(Linear) : FLOOR_DB;
}

// An in-place radix-2 FFT of complex points held as real and imaginary parts.
// The size must be a power of two.
inline void fft(std::span<float> Re, std::span<float> Im) {
    const std::size_t n = Re.size();
    // the bit-reversal shuffle
    for (std::size_t i = 1, j = 0; i < n; ++i) {
        std::size_t bit = n >> 1;
        for (; j & bit; bit >>= 1) {
            j ^= bit;
        }
        j ^= bit;
        if (i < j) {
            std::swap(Re[i], Re[j]);
            std::swap(Im[i], Im[j]);
        }
    }
    // the butterflies, in passes of transforms of length len
    for (std::size_t len = 2; len <= n; len <<= 1) {
        const double angle = -2.0 * std::numbers::pi / double(len);
        const double stepRe = std::cos(angle);
        const double stepIm = std::sin(angle);
        for (std::size_t start = 0; start < n; start += len) {
            double wRe = 1.0;
            double wIm = 0.0;
            for (std::size_t k = 0; k < len / 2; ++k) {
                const std::size_t a = start + k;
                const std::size_t b = a + len / 2;
                const float tRe = float(wRe * Re[b] - wIm * Im[b]);
                const float tIm = float(wRe * Im[b] + wIm * Re[b]);
                Re[b] = Re[a] - tRe;
                Im[b] = Im[a] - tIm;
                Re[a] += tRe;
                Im[a] += tIm;
                const double nextRe = wRe * stepRe - wIm * stepIm;
                wIm = wRe * stepIm + wIm * stepRe;
                wRe = nextRe;
            }
        }
    }
}

// The magnitude of each frequency up to half the sample rate, for blocks of
// one size. A sine wave at full scale reads 1.0 in the bin it falls in.
class Analyser {
  public:
    // Size is a power of two
    explicit Analyser(std::size_t Size) : m_window(Size), m_re(Size), m_im(Size) {
        double sum = 0.0;
        for (std::size_t i = 0; i < Size; ++i) {
            // a Hann window, which keeps a tone from smearing across the
            // whole spectrum when the block doesn't hold a whole number of
            // its cycles
            m_window[i] =
                float(0.5 - 0.5 * std::cos(2.0 * std::numbers::pi * double(i) / double(Size)));
            sum += m_window[i];
        }
        m_scale = float(2.0 / sum);
    }

    std::size_t size() const {
        return m_window.size();
    }

    // Frames has size() frames, and Magnitudes size() / 2 bins: bin k is the
    // frequency k * SampleRate / size().
    void magnitudes(std::span<const float> Frames, std::span<float> Magnitudes) {
        for (std::size_t i = 0; i < m_window.size(); ++i) {
            m_re[i] = Frames[i] * m_window[i];
            m_im[i] = 0.0f;
        }
        fft(m_re, m_im);
        for (std::size_t k = 0; k < m_window.size() / 2; ++k) {
            Magnitudes[k] = m_scale * std::hypot(m_re[k], m_im[k]);
        }
    }

  private:
    std::vector<float> m_window;
    std::vector<float> m_re;
    std::vector<float> m_im;
    float m_scale = 0.0f;
};

// The frequency at the bottom of band Index, when Bands of them divide LowHz
// to HighHz evenly in pitch. Index may be Bands, for the top of the last one.
inline double bandEdge(std::size_t Index, std::size_t Bands, double LowHz, double HighHz) {
    return LowHz * std::pow(HighHz / LowHz, double(Index) / double(Bands));
}

// Reduce Magnitudes (from an Analyser, so twice as many frames went in) to
// the level in dB of each of Bands.size() bands between LowHz and HighHz. A
// band reads the loudest bin inside it. At the bottom of the spectrum the
// bands are narrower than the bins, and there a band reads between the two
// bins either side of its centre. Bands above half the sample rate are silent.
inline void bands(std::span<const float> Magnitudes, double SampleRate, double LowHz, double HighHz,
                  std::span<float> Bands) {
    const double binsPerHz = double(Magnitudes.size() * 2) / SampleRate;
    const double top = double(Magnitudes.size() - 1);
    for (std::size_t i = 0; i < Bands.size(); ++i) {
        const double low = bandEdge(i, Bands.size(), LowHz, HighHz) * binsPerHz;
        const double high = bandEdge(i + 1, Bands.size(), LowHz, HighHz) * binsPerHz;
        const double centre = std::sqrt(low * high);
        if (centre > top) {
            Bands[i] = FLOOR_DB;
            continue;
        }
        const std::size_t below = std::size_t(centre);
        const std::size_t above = std::min(below + 1, Magnitudes.size() - 1);
        const float mix = float(centre - double(below));
        float level = Magnitudes[below] * (1.0f - mix) + Magnitudes[above] * mix;
        for (std::size_t k = std::size_t(std::ceil(low)); double(k) < high && double(k) <= top;
             ++k) {
            level = std::max(level, Magnitudes[k]);
        }
        Bands[i] = decibels(level);
    }
}

}  // namespace spectrum
}  // namespace extemp
