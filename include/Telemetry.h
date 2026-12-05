#pragma once

// What a performance is doing, sent as OSC over UDP for a display to draw.
//
// A session started with --telemetry sends it, and so does any extempore
// after (sys:telemetry-start). A thread of its own watches the audio output
// (ext/AudioTap.h) and sends its level and spectrum sixty times a second:
//
//   /extempore/audio/level     ff     RMS and peak, in dB below full scale
//   /extempore/audio/spectrum  f...   the level in dB of each of BANDS bands,
//                                     evenly spaced in pitch from LOW_HZ to
//                                     HIGH_HZ
//
// Anything else goes out through send(), which Scheme reaches as
// sys:telemetry-send: the runtime decides what else is worth showing.

#include "ext/OscWire.h"

#include <cstddef>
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

// Start sending to Host:Port, in place of any earlier destination. Returns
// false, with the reason in Reason, if it can't.
bool start(const std::string& Host, int Port, std::string& Reason);
void stop();
bool running();

// Send one OSC message if telemetry is running, and drop it if not. Not for
// the audio thread.
void send(const osc::Writer& Message);

}  // namespace extemp::telemetry
