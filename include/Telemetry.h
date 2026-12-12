#pragma once

// What a performance is doing, sent as OSC over UDP for a display to draw.
//
// A session started with --telemetry sends it, and so does any extempore
// after (sys:telemetry-start). A thread of its own watches the audio output
// (ext/AudioTap.h) and sends a frame thirty times a second:
//
//   /extempore/frame  hiff f...  extempore's clock, in frames; the sample
//                                rate; the output's RMS and peak level, in dB
//                                below full scale; and the level in dB of
//                                each of BANDS bands, evenly spaced in pitch
//                                from LOW_HZ to HIGH_HZ
//
// Anything else goes through send(), which Scheme reaches as
// sys:telemetry-send and sys:telemetry-event: the runtime decides what else
// is worth showing. It waits for the next frame and goes out ahead of it in
// the same datagram, an OSC bundle. So a display has one datagram to read for
// each frame, draws when it has read one, and needs no timer or clock of its
// own.
//
// An editor can hear of the events too, with or without a display: those go to
// it straight away, through the nREPL server (NreplServer.h).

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
// When a frame and the messages which go with it come to more than this, they
// go as several datagrams, the frame in the last. It is under the largest
// datagram macOS sends by default (9216 bytes).
inline constexpr std::size_t MAX_DATAGRAM = 8192;
// Messages past this many bytes waiting for one frame are dropped.
inline constexpr std::size_t MAX_PENDING = std::size_t(1) << 20;

// Extempore's clock (univ::TIME, which Scheme reads as (now)) moves on a block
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

// How long it is until Time, by the clock a frame carries before it is
// smoothed. Negative once it has passed.
double secondsUntil(std::int64_t Time);

// Send one OSC message with the next frame if telemetry is running, and drop
// it if not. Not for the audio thread.
void send(osc::Writer Message);

}  // namespace extemp::telemetry
