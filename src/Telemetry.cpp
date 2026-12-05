#include "Telemetry.h"

#include "AudioDevice.h"
#include "Log.h"
#include "SchemeFFIRegistry.h"
#include "UNIV.h"
#include "ext/AudioTap.h"
#include "ext/NetUtil.h"
#include "ext/OscText.h"
#include "ext/Spectrum.h"
#include "ext/UdpSocket.h"

#include <algorithm>
#include <array>
#include <atomic>
#include <chrono>
#include <cmath>
#include <condition_variable>
#include <cstdint>
#include <limits>
#include <mutex>
#include <span>
#include <stdexcept>
#include <string>
#include <string_view>
#include <thread>
#include <vector>

namespace extemp::telemetry {

namespace {

constexpr auto PERIOD = std::chrono::microseconds(1000000 / 60);
// with no new audio for this long, the display is sent silence, not the last
// thing the device played
constexpr auto STALE = std::chrono::milliseconds(250);

struct Sender {
    std::mutex control;  // one start or stop at a time
    std::mutex mutex;    // guards the rest
    UdpSocket socket;
    sockaddr_in destination{};
    bool stopping = false;
    std::condition_variable wake;
    std::thread audioThread;
};

// Never destroyed: (quit) ends the process without stopping the thread, and
// destroying a std::thread which is still running terminates.
Sender& sender() {
    static Sender* instance = new Sender;
    return *instance;
}

std::atomic<bool> s_running{false};

osc::Writer levelMessage(std::span<const float> Frames) {
    float peak = 0.0f;
    double power = 0.0;
    for (const float frame : Frames) {
        peak = std::max(peak, std::fabs(frame));
        power += double(frame) * double(frame);
    }
    osc::Writer message;
    message.string("/extempore/audio/level");
    message.string(",ff");
    message.float32(spectrum::decibels(float(std::sqrt(power / double(Frames.size())))));
    message.float32(spectrum::decibels(peak));
    return message;
}

osc::Writer spectrumMessage(std::span<const float> Bands) {
    osc::Writer message;
    message.string("/extempore/audio/spectrum");
    message.string("," + std::string(Bands.size(), 'f'));
    for (const float band : Bands) {
        message.float32(band);
    }
    return message;
}

// A reading of extempore's clock, to the frame. The audio callback (or, with
// no audio device, the scheduler) moves UNIV::TIME on and then notes the wall
// clock; a reading taken between the two is up to a block out, which is
// jitter like the rest (see SmoothClock). The limit of two blocks lets the
// time run on through one which came late.
std::uint64_t readTime() {
    std::uint64_t time = UNIV::TIME.load();
    double anchor = UNIV::AUDIO_CLOCK_NOW.load();
    for (int tries = 0; tries < 4 && time != UNIV::TIME.load(); ++tries) {
        time = UNIV::TIME.load();
        anchor = UNIV::AUDIO_CLOCK_NOW.load();
    }
    return timeWithinBlock(time, anchor, getRealTime(), double(UNIV::SAMPLE_RATE),
                           2 * UNIV::NUM_FRAMES);
}

osc::Writer timeMessage(std::uint64_t Time) {
    osc::Writer message;
    message.string("/extempore/time");
    message.string(",hi");
    message.int64(std::int64_t(Time));
    message.int32(std::int32_t(UNIV::SAMPLE_RATE));
    return message;
}

void watchAudio(Sender& S) {
    AudioTap& tap = AudioDevice::I()->tap();
    tap.enable();
    const double sampleRate = double(UNIV::SAMPLE_RATE);
    // about a twentieth of a second, whatever the sample rate
    spectrum::Analyser analyser(sampleRate > 50000.0 ? 4096 : 2048);
    std::vector<float> frames(analyser.size());
    std::vector<float> magnitudes(analyser.size() / 2);
    std::array<float, BANDS> bands{};

    std::uint64_t seen = tap.written();
    SmoothClock clock;
    auto last = std::chrono::steady_clock::now();
    auto fresh = std::chrono::steady_clock::now();
    auto next = fresh;
    for (;;) {
        next += PERIOD;
        {
            std::unique_lock<std::mutex> lock(S.mutex);
            if (S.wake.wait_until(lock, next, [&S] { return S.stopping; })) {
                return;
            }
        }
        const auto now = std::chrono::steady_clock::now();
        if (now - next > PERIOD) {
            next = now;  // the machine slept, or stalled: don't race to catch up
        }
        const std::uint64_t end = tap.read(frames.data(), frames.size());
        if (end != seen) {
            fresh = now;
        } else if (now - fresh > STALE) {
            std::ranges::fill(frames, 0.0f);
        }
        // the level of the frames since the last message, or near enough
        const std::size_t recent = std::clamp<std::uint64_t>(end - seen, 256, frames.size());
        seen = end;
        send(levelMessage(std::span<const float>(frames).last(recent)));
        analyser.magnitudes(frames, magnitudes);
        spectrum::bands(magnitudes, sampleRate, LOW_HZ, HIGH_HZ, bands);
        send(spectrumMessage(bands));
        const double seconds = std::chrono::duration<double>(now - last).count();
        last = now;
        send(timeMessage(clock.next(readTime(), seconds, sampleRate)));
    }
}

void stopLocked(Sender& S) {
    if (!s_running.exchange(false)) {
        return;
    }
    {
        const std::lock_guard<std::mutex> lock(S.mutex);
        S.stopping = true;
    }
    S.wake.notify_all();
    S.audioThread.join();
    const std::lock_guard<std::mutex> lock(S.mutex);
    S.socket.close();
}

// Str, or as much of it as fits in Limit bytes without splitting a UTF-8
// character.
std::string_view clipped(std::string_view Str, std::size_t Limit) {
    if (Str.size() <= Limit) {
        return Str;
    }
    std::size_t end = Limit;
    while (end > 0 && (static_cast<unsigned char>(Str[end]) & 0xC0) == 0x80) {
        --end;
    }
    return Str.substr(0, end);
}

}  // namespace

bool start(const std::string& Host, int Port, std::string& Reason) {
    Sender& S = sender();
    const std::lock_guard<std::mutex> control(S.control);
    if (Port < 1 || Port > 65535) {
        Reason = "port " + std::to_string(Port) + " is outside 1..65535";
        return false;
    }
    const std::uint32_t address = net_util::resolve_ipv4(Host.c_str());
    if (!address) {
        Reason = "could not resolve host name " + Host;
        return false;
    }
    stopLocked(S);
    {
        const std::lock_guard<std::mutex> lock(S.mutex);
        if (!S.socket.open()) {
            Reason = "could not open a UDP socket: " + UdpSocket::errorText(UdpSocket::lastError());
            return false;
        }
        S.destination = {};
        S.destination.sin_family = AF_INET;
        S.destination.sin_port = htons(static_cast<std::uint16_t>(Port));
        S.destination.sin_addr.s_addr = address;
        S.stopping = false;
    }
    s_running.store(true);
    S.audioThread = std::thread(watchAudio, std::ref(S));
    log::info(log::osc, "Telemetry: sending to {}:{}", Host, Port);
    return true;
}

void stop() {
    Sender& S = sender();
    const std::lock_guard<std::mutex> control(S.control);
    stopLocked(S);
}

bool running() {
    return s_running.load(std::memory_order_relaxed);
}

void send(const osc::Writer& Message) {
    if (!running()) {
        return;
    }
    Sender& S = sender();
    const std::lock_guard<std::mutex> lock(S.mutex);
    if (S.socket.isOpen()) {
        // Nothing is listening most of the time a display is being set up, and
        // a datagram which can't be delivered is not worth a log line sixty
        // times a second.
        S.socket.sendTo(Message.data(), Message.size(), S.destination);
    }
}

}  // namespace extemp::telemetry

namespace extemp::SchemeFFI {

// (sys:telemetry-start), (sys:telemetry-start port) or (sys:telemetry-start
// host port): what isn't given is telemetry::DEFAULT_HOST or DEFAULT_PORT.
static pointer telemetryStart(scheme* Scheme, pointer Args) {
    std::string host = telemetry::DEFAULT_HOST;
    int port = telemetry::DEFAULT_PORT;
    if (is_pair(Args) && is_pair(pair_cdr(Args))) {
        host = argString(Scheme, Args, 1);
        port = int(argInt(Scheme, Args, 2));
    } else if (is_pair(Args)) {
        port = int(argInt(Scheme, Args, 1));
    }
    std::string reason;
    if (!telemetry::start(host, port, reason)) {
        throw std::runtime_error("sys:telemetry-start: " + reason);
    }
    return Scheme->T;
}

static pointer telemetryStop(scheme* Scheme, pointer /*Args*/) {
    telemetry::stop();
    return Scheme->T;
}

static pointer telemetryRunning(scheme* Scheme, pointer /*Args*/) {
    return telemetry::running() ? Scheme->T : Scheme->F;
}

// (sys:telemetry-send address arg ...): strings and symbols go as OSC
// strings, integers as int32 (int64 if they need it), other numbers as
// float32 and booleans as T or F. Returns #f, having sent nothing, when
// telemetry isn't running: callers needn't check first.
static pointer telemetrySend(scheme* Scheme, pointer Args) {
    const std::string_view address = argString(Scheme, Args, 1);
    if (!osc_text::address_is_valid(address)) {
        ffiWrongType(pair_car(Args), 1, "an OSC address");
    }
    if (!telemetry::running()) {
        return Scheme->F;
    }
    std::string typetags(",");
    osc::Writer values;
    int position = 2;
    for (pointer rest = pair_cdr(Args); is_pair(rest); rest = pair_cdr(rest), ++position) {
        pointer arg = pair_car(rest);
        if (is_string(arg)) {
            values.string(telemetry::clipped(string_value(arg), telemetry::MAX_STRING));
            typetags += 's';
        } else if (is_symbol(arg)) {
            values.string(telemetry::clipped(symname(arg), telemetry::MAX_STRING));
            typetags += 's';
        } else if (is_integer(arg)) {
            const int64_t value = ivalue(arg);
            if (value >= std::numeric_limits<int32_t>::min() &&
                value <= std::numeric_limits<int32_t>::max()) {
                values.int32(int32_t(value));
                typetags += 'i';
            } else {
                values.int64(value);
                typetags += 'h';
            }
        } else if (is_number(arg)) {
            values.float32(float(rvalue(arg)));
            typetags += 'f';
        } else if (arg == Scheme->T || arg == Scheme->F) {
            typetags += arg == Scheme->T ? 'T' : 'F';
        } else {
            ffiWrongType(arg, position, "a string, symbol, number or boolean");
        }
    }
    osc::Writer message;
    message.string(address);
    message.string(typetags);
    message.append(values);
    telemetry::send(message);
    return Scheme->T;
}

std::span<const FFIEntry> telemetryDefs() {
    static const FFIEntry defs[] = {
        FFI_DEF("sys:telemetry-start", telemetryStart, 0, 2, false),
        FFI_DEF("sys:telemetry-stop", telemetryStop, 0, 0, false),
        FFI_DEF("sys:telemetry-running?", telemetryRunning, 0, 0, false),
        FFI_DEF("sys:telemetry-send", telemetrySend, 1, 0, true),
    };
    return defs;
}

}  // namespace extemp::SchemeFFI
