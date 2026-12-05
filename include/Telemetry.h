#pragma once

// What a performance is doing, sent as OSC over UDP for a display to draw.
//
// A session started with --telemetry sends it, and so does any extempore
// after (sys:telemetry-start). A thread of its own watches the audio output
// (ext/AudioTap.h) and sends its level and spectrum sixty times a second,
// and then the time:
//
//   /extempore/audio/level     ff     RMS and peak, in dB below full scale
//   /extempore/audio/spectrum  f...   the level in dB of each of BANDS bands,
//                                     evenly spaced in pitch from LOW_HZ to
//                                     HIGH_HZ
//   /extempore/time            hi     extempore's clock, in frames, and the
//                                     sample rate
//
// The time is the last message of each sixtieth of a second, so a display
// can draw when it arrives and needs no timer or clock of its own.
//
// Anything else goes out through send(), which Scheme reaches as
// sys:telemetry-send: the runtime decides what else is worth showing.

#include "ext/OscWire.h"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <string>

namespace extemp::telemetry {

// where it goes unless told otherwise, which is where extras/telemetry/display.py
// listens
inline constexpr const char* DEFAULT_HOST = "127.0.0.1";
inline constexpr int DEFAULT_PORT = 7770;

inline constexpr std::size_t BANDS = 64;
inline constexpr double LOW_HZ = 30.0;
inline constexpr double HIGH_HZ = 16000.0;

// A string argument longer than this is cut short, to keep a message inside
// one datagram.
inline constexpr std::size_t MAX_STRING = 2048;

// Extempore's clock (UNIV::TIME, which Scheme reads as (now)) moves on a block
// of audio at a time, which is too coarse to animate against. This is the
// time between blocks: Time, plus the frames which have gone by since the
// wall clock read AnchorSeconds, as the block began, and no more than Limit
// of them, so a device which has stalled holds the clock.
inline std::uint64_t timeWithinBlock(std::uint64_t Time, double AnchorSeconds, double NowSeconds,
                                     double SampleRate, std::uint32_t Limit) {
    const double elapsed = (NowSeconds - AnchorSeconds) * SampleRate;
    if (!(elapsed > 0.0)) {
        return Time;
    }
    return Time + std::uint64_t(std::min(elapsed, double(Limit)));
}

// The clock a display is sent. Blocks of audio don't begin evenly (a sound
// server which resamples asks for most a little early and now and then skips
// one), so timeWithinBlock is right on average and tens of milliseconds out
// from one reading to the next. This runs at the sample rate and is pulled
// towards each reading, a little at a time. It never goes backwards.
class SmoothClock {
  public:
    // how much of the way to a reading each one pulls it
    static constexpr double PULL = 0.02;
    // further out than this is no jitter: the device stalled, or this did
    static constexpr double JUMP_SECONDS = 0.1;

    // Reading is timeWithinBlock's, and Seconds how long it is since the
    // last one.
    std::uint64_t next(std::uint64_t Reading, double Seconds, double SampleRate) {
        const double ahead = m_time + Seconds * SampleRate;
        const double error = double(Reading) - ahead;
        if (!m_started || error > JUMP_SECONDS * SampleRate) {
            m_time = double(Reading);
            m_started = true;
        } else if (error > -JUMP_SECONDS * SampleRate) {
            m_time = std::max(m_time, ahead + PULL * error);
        }  // or it waits where it is for the device
        return std::uint64_t(m_time);
    }

  private:
    double m_time = 0.0;
    bool m_started = false;
};

// Start sending to Host:Port, in place of any earlier destination. Returns
// false, with the reason in Reason, if it can't.
bool start(const std::string& Host, int Port, std::string& Reason);
void stop();
bool running();

// Send one OSC message if telemetry is running, and drop it if not. Not for
// the audio thread.
void send(const osc::Writer& Message);

}  // namespace extemp::telemetry
