#include "Telemetry.h"

#include "AudioDevice.h"
#include "Log.h"
#include "NreplServer.h"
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

// between frames: thirty a second is as smooth as a terminal's cells can show
constexpr auto PERIOD = std::chrono::microseconds(1000000 / 30);
// with no new audio for this long, the display is sent silence, not the last
// thing the device played
constexpr auto STALE = std::chrono::milliseconds(250);

struct Sender {
    std::mutex control;  // one start or stop at a time
    // the thread's alone while it runs: start sets them before it and stop
    // closes the socket after it
    UdpSocket socket;
    sockaddr_in destination{};
    std::mutex mutex;  // guards the rest
    bool stopping = false;
    std::vector<osc::Writer> pending;  // what send() was given, for the next datagram
    std::size_t pendingBytes = 0;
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

// /extempore/frame: Time, and the level of Recent and the spectrum in Bands.
osc::Writer frameMessage(std::uint64_t Time, std::span<const float> Recent,
                         std::span<const float> Bands) {
    float peak = 0.0f;
    double power = 0.0;
    for (const float frame : Recent) {
        peak = std::max(peak, std::fabs(frame));
        power += double(frame) * double(frame);
    }
    osc::Writer message;
    message.string("/extempore/frame");
    message.string(",hiff" + std::string(Bands.size(), 'f'));
    message.int64(std::int64_t(Time));
    message.int32(std::int32_t(univ::SAMPLE_RATE));
    message.float32(spectrum::decibels(float(std::sqrt(power / double(Recent.size())))));
    message.float32(spectrum::decibels(peak));
    for (const float band : Bands) {
        message.float32(band);
    }
    return message;
}

// Messages as OSC bundles (to be acted on at once) of no more than
// MAX_DATAGRAM bytes each, in order. A message too long to share one has one
// to itself.
std::vector<osc::Writer> bundles(std::span<const osc::Writer> Messages) {
    constexpr std::size_t header = 16;
    std::vector<osc::Writer> packets;
    for (const osc::Writer& message : Messages) {
        if (packets.empty() || (packets.back().size() > header &&
                                packets.back().size() + 4 + message.size() > MAX_DATAGRAM)) {
            packets.emplace_back();
            packets.back().string("#bundle");
            packets.back().int64(1);
        }
        packets.back().int32(std::int32_t(message.size()));
        packets.back().append(message);
    }
    return packets;
}

// Send what send() has been given since the last time and then Frame, if
// there is one.
void sendPending(Sender& S, const osc::Writer* Frame) {
    std::vector<osc::Writer> messages;
    {
        const std::lock_guard<std::mutex> lock(S.mutex);
        messages.swap(S.pending);
        S.pendingBytes = 0;
    }
    if (Frame) {
        messages.push_back(*Frame);
    }
    for (const osc::Writer& packet : bundles(messages)) {
        // Nothing is listening most of the time a display is being set up, and
        // a datagram which can't be delivered is not worth a log line thirty
        // times a second.
        S.socket.sendTo(packet.data(), packet.size(), S.destination);
    }
}

// A reading of extempore's clock, to the frame. The audio callback (or, with
// no audio device, the scheduler) moves univ::TIME on and then notes the wall
// clock; a reading taken between the two is up to a block out, which is
// jitter like the rest (see SmoothClock). The limit of two blocks lets the
// time run on through one which came late.
std::uint64_t readTime() {
    return timeWithinBlock(univ::TIME.load(), univ::AUDIO_CLOCK_NOW.load(), getRealTime(),
                           double(univ::SAMPLE_RATE), 2 * univ::NUM_FRAMES);
}

void watchAudio(Sender& S) {
    AudioTap& tap = AudioDevice::I()->tap();
    tap.enable();
    const double sampleRate = double(univ::SAMPLE_RATE);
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
                break;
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
        analyser.magnitudes(frames, magnitudes);
        spectrum::bands(magnitudes, sampleRate, LOW_HZ, HIGH_HZ, bands);
        const double seconds = std::chrono::duration<double>(now - last).count();
        last = now;
        const osc::Writer frame = frameMessage(clock.next(readTime(), seconds, sampleRate),
                                               std::span<const float>(frames).last(recent), bands);
        sendPending(S, &frame);
    }
    sendPending(S, nullptr);  // what was sent before the stop still goes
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
    if (!S.socket.open()) {
        Reason = "could not open a UDP socket: " + UdpSocket::errorText(UdpSocket::lastError());
        return false;
    }
    S.destination = {};
    S.destination.sin_family = AF_INET;
    S.destination.sin_port = htons(static_cast<std::uint16_t>(Port));
    S.destination.sin_addr.s_addr = address;
    {
        const std::lock_guard<std::mutex> lock(S.mutex);
        S.stopping = false;
        // a send() which raced the last stop
        S.pending.clear();
        S.pendingBytes = 0;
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

double secondsUntil(std::int64_t Time) {
    return (double(Time) - double(readTime())) / double(univ::SAMPLE_RATE);
}

void send(osc::Writer Message) {
    if (!running()) {
        return;
    }
    Sender& S = sender();
    const std::lock_guard<std::mutex> lock(S.mutex);
    if (S.pendingBytes + Message.size() <= MAX_PENDING) {
        S.pendingBytes += Message.size();
        S.pending.push_back(std::move(Message));
    }
}

}  // namespace extemp::telemetry

namespace extemp::ffi {

namespace {

// (sys:telemetry-start), (sys:telemetry-start port) or (sys:telemetry-start
// host port): what isn't given is telemetry::DEFAULT_HOST or DEFAULT_PORT.
pointer telemetryStart(scheme* Scheme, pointer Args) {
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

pointer telemetryStop(scheme* Scheme, pointer /*Args*/) {
    telemetry::stop();
    return Scheme->T;
}

pointer telemetryRunning(scheme* Scheme, pointer /*Args*/) {
    return telemetry::running() ? Scheme->T : Scheme->F;
}

// (sys:telemetry-wanted?): whether anyone is to hear of events, a display or
// an editor.
pointer telemetryWanted(scheme* Scheme, pointer /*Args*/) {
    return telemetry::running() || nrepl::editorsWantEvents() ? Scheme->T : Scheme->F;
}

// Arg as an OSC argument, its type on the end of Typetags and its value on
// the end of Values: a string or symbol as a string, an integer as int32
// (int64 if it needs it), another number as float32 and a boolean as T or F.
// False, having added nothing, for anything else.
bool appendArgument(scheme* Scheme, pointer Arg, std::string& Typetags, osc::Writer& Values) {
    if (is_string(Arg)) {
        Values.string(telemetry::clipped(string_value(Arg), telemetry::MAX_STRING));
        Typetags += 's';
    } else if (is_symbol(Arg)) {
        Values.string(telemetry::clipped(symname(Arg), telemetry::MAX_STRING));
        Typetags += 's';
    } else if (is_integer(Arg)) {
        const int64_t value = ivalue(Arg);
        if (value >= std::numeric_limits<int32_t>::min() &&
            value <= std::numeric_limits<int32_t>::max()) {
            Values.int32(int32_t(value));
            Typetags += 'i';
        } else {
            Values.int64(value);
            Typetags += 'h';
        }
    } else if (is_number(Arg)) {
        Values.float32(float(rvalue(Arg)));
        Typetags += 'f';
    } else if (Arg == Scheme->T || Arg == Scheme->F) {
        Typetags += Arg == Scheme->T ? 'T' : 'F';
    } else {
        return false;
    }
    return true;
}

// The message to Address with the arguments from Rest on, the first of which
// is the caller's argument number Position, after the ones already in
// Typetags and Values.
osc::Writer messageWithArguments(scheme* Scheme, std::string_view Address, std::string Typetags,
                                 const osc::Writer& Values, pointer Rest, int Position) {
    osc::Writer values = Values;
    for (; is_pair(Rest); Rest = pair_cdr(Rest), ++Position) {
        if (!appendArgument(Scheme, pair_car(Rest), Typetags, values)) {
            ffiWrongType(pair_car(Rest), Position, "a string, symbol, number or boolean");
        }
    }
    osc::Writer message;
    message.string(Address);
    message.string(Typetags);
    message.append(values);
    return message;
}

// (sys:telemetry-send address arg ...): each argument as appendArgument
// encodes it. Returns #f, having sent nothing, when telemetry isn't running:
// callers needn't check first.
pointer telemetrySend(scheme* Scheme, pointer Args) {
    const std::string_view address = argString(Scheme, Args, 1);
    if (!osc_text::address_is_valid(address)) {
        ffiWrongType(pair_car(Args), 1, "an OSC address");
    }
    if (!telemetry::running()) {
        return Scheme->F;
    }
    telemetry::send(messageWithArguments(Scheme, address, ",", {}, pair_cdr(Args), 2));
    return Scheme->T;
}

std::string_view eventName(pointer Name) {
    if (!is_string(Name) && !is_symbol(Name)) {
        ffiWrongType(Name, 1, "a string or symbol");
    }
    return telemetry::clipped(is_string(Name) ? string_value(Name) : symname(Name),
                              telemetry::MAX_STRING);
}

// A time or a duration in whole frames.
int64_t argFrames(scheme* Scheme, pointer Args, int ArgN) {
    const double frames = argReal(Scheme, Args, ArgN);
    if (!(std::fabs(frames) < 9.0e18)) {
        ffiWrongType(argAt(Scheme, Args, ArgN), ArgN, "a number of frames");
    }
    return std::llround(frames);
}

// (sys:telemetry-event name time duration steps arg ...): /extempore/event. The
// time and the duration are int64 whatever their size, so a display reads the
// same types from the first event to the last; the arguments are as
// sys:telemetry-send's. An editor which wants events hears of it too, with its
// steps: a list of (sequence . n), as nrepl::Event has them, which are for
// finding in code and so aren't sent to a display. Returns #f when there is
// nobody to tell.
pointer telemetryEvent(scheme* Scheme, pointer Args) {
    const std::string_view name = eventName(pair_car(Args));
    const int64_t time = argFrames(Scheme, Args, 2);
    const int64_t duration = argFrames(Scheme, Args, 3);
    const bool editors = nrepl::editorsWantEvents();
    if (editors) {
        nrepl::Event event{
            name, telemetry::secondsUntil(time), double(duration) / double(univ::SAMPLE_RATE), {}};
        for (pointer steps = argAt(Scheme, Args, 4); is_pair(steps); steps = pair_cdr(steps)) {
            pointer step = pair_car(steps);
            if (!is_pair(step) || !is_string(pair_car(step)) || !is_integer(pair_cdr(step))) {
                ffiWrongType(step, 4, "a list of steps, each (string . integer)");
            }
            event.steps.emplace_back(string_value(pair_car(step)), ivalue(pair_cdr(step)));
        }
        nrepl::tellEditors(event);
    }
    if (!telemetry::running()) {
        return editors ? Scheme->T : Scheme->F;
    }
    osc::Writer values;
    values.string(name);
    values.int64(time);
    values.int64(duration);
    telemetry::send(messageWithArguments(Scheme, "/extempore/event", ",shh", values,
                                         pair_cdr(pair_cdddr(Args)), 5));
    return Scheme->T;
}

// (sys:telemetry-note call time duration): tells the editors which want events
// that a note played by a call is to sound. The call is its atoms, with a space
// between them.
pointer telemetryNote(scheme* Scheme, pointer Args) {
    const int64_t time = argFrames(Scheme, Args, 2);
    const int64_t duration = argFrames(Scheme, Args, 3);
    if (nrepl::editorsWantEvents()) {
        nrepl::tellEditors({{},
                            telemetry::secondsUntil(time),
                            double(duration) / double(univ::SAMPLE_RATE),
                            {{argString(Scheme, Args, 1), 0}}});
    }
    return Scheme->T;
}

}  // namespace

std::span<const FFIEntry> telemetryDefs() {
    static const FFIEntry defs[] = {
        FFI_DEF("sys:telemetry-start", telemetryStart, 0, 2, false),
        FFI_DEF("sys:telemetry-stop", telemetryStop, 0, 0, false),
        FFI_DEF("sys:telemetry-running?", telemetryRunning, 0, 0, false),
        FFI_DEF("sys:telemetry-wanted?", telemetryWanted, 0, 0, false),
        FFI_DEF("sys:telemetry-send", telemetrySend, 1, 0, true),
        FFI_DEF("sys:telemetry-event", telemetryEvent, 4, 0, true),
        FFI_DEF("sys:telemetry-note", telemetryNote, 3, 0, false),
    };
    return defs;
}

}  // namespace extemp::ffi
