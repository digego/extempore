#pragma once

// The nREPL server (backlog/docs/doc-002): bencode over TCP on loopback, one
// per extempore process. A server thread owns the sockets and the session
// table and answers the ops that need no Scheme (describe, clone, close,
// ls-sessions, interrupt). The rest become SchemeTask::Type::NREPL tasks on
// the session's process, where runRequest hands them to nrepl:handle
// (runtime/nrepl.xtm) and sends the request's final done.

#include "Log.h"

#include <cstdint>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

struct Interpreter;

namespace extemp::nrepl {

struct Request;

inline constexpr std::uint16_t DEFAULT_PORT = 7888;

// Bind Host:Port and start serving. Port 0 picks a free port and writes it to
// .nrepl-port in the working directory. Prints the banner line clients parse,
// or the reason it couldn't bind, and returns whether it is serving.
bool start(const std::string& Host, std::uint16_t Port);

// The port the server is listening on, or 0 if it isn't.
std::uint16_t boundPort();

// Delete .nrepl-port if start wrote one. Async-signal-safe, for the signal
// handlers and (quit), which end the process without running destructors.
void removePortFile();

// Something a piece is about to do, for the editors which asked to hear of it
// (extempore/editor with events) to show as it happens. A callback or a
// pattern's note is known before its time, so an editor hears of it with the
// time to go and can be on time itself.
struct Event {
    std::string_view name;  // empty for a note, which has only the call that plays it
    double in = 0.0;        // seconds from now
    double lasts = 0.0;     // seconds, or 0 for one which just happens
    // the steps of a pattern it came from: a quoted sequence, as its atoms
    // with a space between them, and which of them this is, from 0. For a note,
    // the atoms of the call, and 0.
    std::vector<std::pair<std::string_view, std::int64_t>> steps;
};

// Whether an editor wants them: cheap enough to ask for every callback.
bool editorsWantEvents();

// Never waits: an editor which isn't keeping up misses some.
void tellEditors(const Event& Of);

// Run Request on the calling task thread (the process Scheme belongs to), then
// delete it. Every request gets exactly one done, sent from here.
void runRequest(Interpreter* Scheme, Request* Req, std::uint64_t MaxDuration);

// While one is alive, the calling task thread isn't working on a request: what
// a callback in the middle of one prints or logs goes to the console, and not
// to the request's client.
class RequestSetAside {
  public:
    RequestSetAside();
    ~RequestSetAside();
    RequestSetAside(const RequestSetAside&) = delete;
    RequestSetAside& operator=(const RequestSetAside&) = delete;

  private:
    Request* m_request;
    log::ScopedForward m_forward{nullptr, nullptr};
};

}  // namespace extemp::nrepl
