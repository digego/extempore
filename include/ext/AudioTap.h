#pragma once

// A mono copy of the most recent audio output, for code which watches the
// sound: a level meter, a spectrum display, an analysis written in xtlang.
//
// The audio thread writes each block into a ring, and any other thread reads
// the newest frames back out. Neither waits for the other. A reader which
// copies while a block is being written gets a few frames from the new block
// among the old, which a display never shows and an analysis should allow for.

#include <array>
#include <atomic>
#include <cstddef>
#include <cstdint>

namespace extemp {

class AudioTap {
  public:
    // How many frames the ring holds: a power of two, and about a third of a
    // second at 48 kHz.
    static constexpr std::size_t FRAMES = 16384;

    // Nothing is copied until something asks for the tap, and then it stays
    // on: the copy costs far less than any DSP it follows.
    void enable() {
        m_enabled.store(true, std::memory_order_relaxed);
    }
    bool enabled() const {
        return m_enabled.load(std::memory_order_relaxed);
    }

    // The audio thread's side: store the mean of each frame's channels. No
    // locks, allocation or system calls.
    void write(const float* Interleaved, std::size_t Frames, std::size_t Channels) noexcept {
        if (!enabled() || Channels == 0) {
            return;
        }
        const float scale = 1.0f / float(Channels);
        std::uint64_t position = m_written.load(std::memory_order_relaxed);
        for (std::size_t i = 0; i < Frames; ++i) {
            float sum = 0.0f;
            for (std::size_t k = 0; k < Channels; ++k) {
                sum += *Interleaved++;
            }
            m_ring[position++ & (FRAMES - 1)].store(sum * scale, std::memory_order_relaxed);
        }
        m_written.store(position, std::memory_order_release);
    }

    // How many frames have been written since the tap was enabled.
    std::uint64_t written() const {
        return m_written.load(std::memory_order_acquire);
    }

    // Copy the newest Count frames into Out, oldest first, and return
    // written() as it was for that copy: the difference between two reads'
    // results is how many new frames the second one has. Frames from before
    // the tap had any, or older than the ring holds, read as silence.
    std::uint64_t read(float* Out, std::size_t Count) const noexcept {
        const std::uint64_t end = written();
        for (std::size_t i = 0; i < Count; ++i) {
            const std::uint64_t age = Count - i;  // frames back from the end
            Out[i] = (age <= end && age <= FRAMES)
                         ? m_ring[(end - age) & (FRAMES - 1)].load(std::memory_order_relaxed)
                         : 0.0f;
        }
        return end;
    }

  private:
    std::array<std::atomic<float>, FRAMES> m_ring{};
    std::atomic<std::uint64_t> m_written{0};
    std::atomic<bool> m_enabled{false};
};

}  // namespace extemp
