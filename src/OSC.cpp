/*
 * Copyright (c) 2011, Andrew Sorensen
 *
 * All rights reserved.
 *
 *
 * Redistribution and use in source and binary forms, with or without
 * modification, are permitted provided that the following conditions are met:
 *
 * 1. Redistributions of source code must retain the above copyright notice,
 *    this list of conditions and the following disclaimer.
 *
 * 2. Redistributions in binary form must reproduce the above copyright notice,
 *    this list of conditions and the following disclaimer in the documentation
 *    and/or other materials provided with the distribution.
 *
 * Neither the name of the authors nor other contributors may be used to endorse
 * or promote products derived from this software without specific prior written
 * permission.
 *
 *
 * THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
 * AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
 * IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
 * ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT OWNER OR CONTRIBUTORS BE
 * LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR
 * CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF
 * SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS
 * INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN
 * CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE)
 * ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
 * POSSIBILITY OF SUCH DAMAGE.
 *
 */

#include "Log.h"
#include "OSC.h"
#include "SchemeProcess.h"
#include "ext/NetUtil.h"
#include "ext/OscText.h"
#include "ext/OscWire.h"
#include <stdexcept>
#include <string>
#include <string_view>
#include <sstream>
#include <cmath>
#include <algorithm>
#include <array>
#include <bit>
#include <cstddef>
#include <cstring>
#include <memory>

#include <oscpp/server.hpp>

#include <chrono>
#include <thread>

#ifndef _WIN32
#include <unistd.h>
#endif
#include <cstdlib>

///////////////////////////////////////////////
//
// Byte-order conversion for xtlang: these eight functions keep their extern "C"
// signatures because they are registered into the JIT by name.
//

uint64_t swap64f(double d) {
    return std::byteswap(std::bit_cast<uint64_t>(d));
}

double unswap64f(uint64_t a) {
    return std::bit_cast<double>(std::byteswap(a));
}

uint32_t swap32f(float f) {
    return std::byteswap(std::bit_cast<uint32_t>(f));
}

float unswap32f(uint32_t a) {
    return std::bit_cast<float>(std::byteswap(a));
}

uint64_t swap64i(uint64_t d) {
    return std::byteswap(d);
}

uint64_t unswap64i(uint64_t a) {
    return std::byteswap(a);
}

uint32_t swap32i(uint32_t f) {
    return std::byteswap(f);
}

uint32_t unswap32i(uint32_t a) {
    return std::byteswap(a);
}

///////////////////////////////////////////////////////////////

namespace extemp {

std::map<scheme*, OSC*> OSC::SCHEME_MAP;
std::mutex OSC::SCHEME_MAP_MUTEX;

OSC* OSC::I(scheme* _sc) {
    const std::lock_guard<std::mutex> lock(SCHEME_MAP_MUTEX);
    const auto entry = SCHEME_MAP.find(_sc);
    return entry == SCHEME_MAP.end() ? nullptr : entry->second;
}

namespace {

// Foreign functions go through this: the FFI trampoline turns the exception
// into a Scheme error the user can catch, rather than unwinding out of s7.
OSC* osc_for_scheme(scheme* _sc) {
    OSC* osc = OSC::I(_sc);
    if (!osc) {
        throw std::runtime_error("no OSC server for this interpreter "
                                 "-- call (io:osc:start-server ...) first");
    }
    return osc;
}

// ---------------------------------------------------------------------------
// OSC receive path (oscpp).
//
// Incoming packets are untrusted network data, so parsing goes through oscpp's
// bounds-checked reader: every read validates the remaining length, and a
// malformed packet throws OSCPP::UnderrunError / ParseError, which
// osc_dispatch_packet() catches and drops. This replaces the hand-rolled
// getOSC* parser, which over-read on malformed input.
// ---------------------------------------------------------------------------

// Convert a 64-bit NTP timetag to seconds; (0, 1) is the OSC "immediately" tag.
double osc_ntp_to_seconds(uint64_t timetag) {
    int64_t seconds = static_cast<int64_t>(timetag >> 32);
    const uint32_t fractional = static_cast<uint32_t>(timetag & 0xFFFFFFFFu);
    if (seconds == 0 && fractional == 1)
        return 0.0;
    seconds -= 3187296000ul;
    return static_cast<double>(seconds) + static_cast<double>(fractional) / 4294967296.0;
}

// Build the Scheme call string for one parsed message and queue it.
//
// Everything appended here becomes source text that the interpreter will
// evaluate, so no packet-derived byte may reach it unescaped: the address is
// checked against the OSC charset (and dropped if it fails), strings go out as
// escaped Scheme string literals, and numbers are formatted from their binary
// values. Argument reads go through oscpp's bounds-checked stream, so a
// truncated argument throws and the message is dropped by the caller.
void osc_emit_scheme_message(const OscReceiver& to, double t, const char* address,
                             const OSCPP::Server::ArgStream& argv, const std::string& netaddy,
                             int netport) {
    if (!osc_text::address_is_valid(address)) {
        return;
    }
    std::string form("(");
    form += to.function;
    form += ' ';
    form += osc_text::scheme_real_literal(t);
    form += ' ';
    form += osc_text::scheme_string_literal(address);
    if (to.includeNetaddr) {
        form += ' ';
        form += osc_text::scheme_string_literal(netaddy);
        form += ' ';
        form += std::to_string(netport);
    }
    auto streams = argv.state();
    auto tags = std::get<0>(streams);
    auto args = std::get<1>(streams);
    int depth = 0;  // nesting of OSC array type tags, emitted as Scheme lists
    while (!tags.atEnd()) {
        switch (tags.getChar()) {
        case 'i':
            form += " " + std::to_string(args.getInt32());
            break;
        case 'f':
            form += " " + osc_text::scheme_real_literal(args.getFloat32());
            break;
        case 'd':
            form += " " + osc_text::scheme_real_literal(args.getFloat64());
            break;
        case 'h':
            form += " " + std::to_string(static_cast<int64_t>(args.getUInt64()));
            break;
        case 't':
            form += " " + osc_text::scheme_real_literal(osc_ntp_to_seconds(args.getUInt64()));
            break;
        case 's':
            form += " " + osc_text::scheme_string_literal(std::string_view(args.getString()));
            break;
        case '[':
            form += " (list ";
            ++depth;
            break;
        case ']':
            if (--depth < 0) {
                return;  // unbalanced array tags: drop the message
            }
            form += ')';
            break;
        default:
            return;  // unsupported type tag: drop the message
        }
    }
    if (depth != 0) {
        return;  // unterminated array: drop rather than emit a broken form
    }
    form += ')';
    if (to.process != nullptr) {
        to.process->createSchemeTask(new std::string(std::move(form)), "osc",
                                     SchemeTask::Type::OSC);
    }
}

// Dispatch one parsed message to the native callback or the Scheme interpreter.
void osc_handle_message(const OscReceiver& to, double t, const OSCPP::Server::Message& msg,
                        const std::string& netaddy, int netport) {
    if (to.nativeOSC != nullptr) {
        // oscpp has validated the address and type-tag string lie within the
        // packet; hand the native callback the address, the reconstructed
        // ",..." tag string and the (bounded) raw argument bytes.
        auto streams = msg.args().state();
        auto tags = std::get<0>(streams);
        auto args = std::get<1>(streams);
        std::string typetags(",");
        typetags.append(tags.begin(), tags.capacity());
        to.nativeOSC(const_cast<char*>(msg.address()), const_cast<char*>(typetags.c_str()),
                     const_cast<char*>(args.pos()), static_cast<int>(args.consumable()));
    } else {
        osc_emit_scheme_message(to, t, msg.address(), msg.args(), netaddy, netport);
    }
}

// Parse an incoming OSC packet (message or bundle) and dispatch each message.
// All reads are bounds-checked by oscpp, so a malformed/hostile packet throws
// and is dropped here rather than over-reading the receive buffer.
void osc_dispatch_packet(const OscReceiver& to, char* buf, int len, const std::string& netaddy,
                         int netport) {
    try {
        const OSCPP::Server::Packet packet(buf, static_cast<size_t>(len));
        if (packet.isBundle()) {
            const auto bundle = static_cast<OSCPP::Server::Bundle>(packet);
            const double t = osc_ntp_to_seconds(bundle.time());
            auto stream = bundle.packets();
            while (!stream.atEnd()) {
                const auto element = stream.next();  // bundle element size is bounds-checked
                if (element.isMessage())
                    osc_handle_message(to, t, static_cast<OSCPP::Server::Message>(element), netaddy,
                                       netport);
                // nested bundles are unsupported, as in the previous parser
            }
        } else {
            osc_handle_message(to, 0.0, static_cast<OSCPP::Server::Message>(packet), netaddy,
                               netport);
        }
    } catch (const std::exception&) {  // NOLINT(bugprone-empty-catch)
        // malformed or hostile packet -- drop it (no over-read, no crash)
    }
}

void* osc_mesg_callback(void* obj_p) {
    OSC* osc = (OSC*)obj_p;
    // The receive buffer is this thread's alone; 70000 bytes covers the
    // largest datagram the socket will hand us.
    std::vector<char> buffer(70000);
    sockaddr_in sender;
    while (true) {
        const long bytes_read = osc->getSocket().recvFrom(buffer.data(), buffer.size(), sender);
        if (bytes_read < 0) {
            // Nothing waiting on the non-blocking socket, or a receive error
            // (e.g. Windows' spurious WSAECONNRESET after a send to a closed
            // port). Neither is worth tearing down a live performance over.
            std::this_thread::sleep_for(std::chrono::microseconds(1000));
            continue;
        }
        const OscReceiver receiver = osc->getReceiver();
        if (receiver.nativeUDP != nullptr) {
            receiver.nativeUDP(buffer.data(), static_cast<int>(bytes_read));
            continue;
        }
        osc_dispatch_packet(receiver, buffer.data(), static_cast<int>(bytes_read),
                            UdpSocket::addressText(sender), int(ntohs(sender.sin_port)));
    }
    return nullptr;
}

}  // namespace

OSC::OSC() : scheme_real_type('f'), threadOSC(&osc_mesg_callback, this, "OSC"), started(false) {}

void OSC::schemeInit(SchemeProcess* scm) {
    // scm->addForeignFunc("osc-send-msg", &OSC::sendOSC);
    // scm->addGlobalCptr((char*)"*io:osc-send-msg*",mk_cb(this,OSC,sendOSC));
    scm->addForeignFunc("io:osc:start-server", &OSC::registerScheme);
    scm->addForeignFunc("io:osc:set-real-64bit?", &OSC::set_real_type);
    scm->addForeignFunc("io:osc:netaddress?", &OSC::set_msg_include_netaddr);

    // scm->addGlobal("*samplerate*",mk_integer(scm->getSchemeEnv(),AUHost::SAMPLERATE));
}

// Encode one Scheme argument list into `out`, appending a type tag per value.
// The writer grows as it goes, so the size of the arguments is bounded by what
// the datagram can carry, not by a fixed scratch buffer.
void OSC::processArgs(pointer arg, osc::Writer& out, std::string& typetags, scheme* _sc,
                      char realType) {
    const int items = list_length(_sc, arg);
    for (int i = 0; i < items; ++i) {
        if (is_string(pair_car(arg))) {
            out.string(string_value(pair_car(arg)));
            typetags += 's';
        } else if (is_pair(pair_car(arg))) {
            typetags += '[';
            processArgs(pair_car(arg), out, typetags, _sc, realType);
            typetags += ']';
        } else if (is_vector(pair_car(arg)) || is_symbol(pair_car(arg))) {
            arg = pair_cdr(arg);
            continue;
        } else if (is_integer(pair_car(arg))) {
            out.int32(static_cast<int32_t>(ivalue(pair_car(arg))));
            typetags += 'i';
        } else if (is_real(pair_car(arg))) {
            if (realType == 'f') {
                out.float32(static_cast<float>(rvalue(pair_car(arg))));
                typetags += 'f';
            } else {
                out.float64(rvalue(pair_car(arg)));
                typetags += 'd';
            }
        }
        arg = pair_cdr(arg);
    }
}

void OSC::sendOSC(TaskI* task) {
    // This runs on the scheduler thread, so the message goes back to the
    // interpreter's thread to be freed.
    const auto release = [](SchemeObj* Message) {
        Message->getScheme()->m_process->release(Message);
    };
    const std::unique_ptr<SchemeObj, decltype(release)> held(
        static_cast<Task<SchemeObj*>*>(task)->getArg(), release);
    pointer args = held->getValue();
    scheme* _sc = held->getScheme();

    // Nor is it under the FFI trampoline, so a missing server has to be
    // reported rather than thrown.
    OSC* osc = OSC::I(_sc);
    if (!osc) {
        log::error(log::osc, "no OSC server for this interpreter");
        return;
    }

    const char* host = string_value(pair_car(args));
    const int port = ivalue(pair_cadr(args));
    log::trace(log::osc, "sending a message to {}:{}", host, port);

    std::string typetags(",");
    osc::Writer argbytes;
    processArgs(pair_cadddr(args), argbytes, typetags, _sc, osc->scheme_real_type);

    osc::Writer message;
    message.string(string_value(pair_caddr(args)));
    message.string(typetags);
    message.append(argbytes);

    log::trace(log::osc, "message is {} bytes", message.size());

    const uint32_t resolved = extemp::net_util::resolve_ipv4(host);
    if (!resolved) {
        log::error(log::osc, "could not resolve host name {}", host);
        return;
    }
    sockaddr_in destination;
    std::memset(&destination, 0, sizeof(destination));
    destination.sin_family = AF_INET;
    destination.sin_port = htons(static_cast<uint16_t>(port));
    destination.sin_addr.s_addr = resolved;

    // Normally we send from the server socket, so replies come back to the
    // port the user started the server on. A TCP-OSC server has no UDP socket,
    // so fall back to a throwaway one.
    UdpSocket fallback;
    UdpSocket* sendSocket = &osc->getSocket();
    if (!sendSocket->isOpen()) {
        if (!fallback.open()) {
            log::error(log::osc, "could not open a socket to send from");
            return;
        }
        sendSocket = &fallback;
    }

    // sendto reports the byte count, never an errno -- the reason for a
    // failure is in errno / WSAGetLastError.
    if (sendSocket->sendTo(message.data(), message.size(), destination) < 0) {
        const int error = UdpSocket::lastError();
        if (UdpSocket::messageTooBig(error)) {
            log::error(log::osc, "message of {} bytes is too large for one UDP datagram",
                       message.size());
        } else {
            log::error(log::osc, "could not send message: {}", UdpSocket::errorText(error));
        }
    }
}

pointer OSC::set_real_type(scheme* _sc, pointer args) {
    OSC* osc = osc_for_scheme(_sc);

    if (pair_car(args) == _sc->T) {
        osc->scheme_real_type = 'd';
    } else {
        osc->scheme_real_type = 'f';
    }
    return _sc->T;
}

pointer OSC::set_msg_include_netaddr(scheme* _sc, pointer args) {
    OSC* osc = osc_for_scheme(_sc);
    OscReceiver receiver = osc->getReceiver();
    receiver.includeNetaddr = pair_car(args) == _sc->T;
    osc->setReceiver(std::move(receiver));
    return _sc->T;
}

namespace {

// Every OSC server started for an interpreter, keyed by port. Servers live for
// the life of the process -- their receive threads run an unconditional loop
// with no shutdown path, so destroying one while its thread runs would be a
// use-after-free -- but keeping them in a registry means re-running
// io:osc:start-server on a port reuses that server instead of stacking up
// another socket and thread on every call.
std::map<scheme*, std::map<int, OSC*>>& oscServers() {
    static auto* servers = new std::map<scheme*, std::map<int, OSC*>>();
    return *servers;
}

}  // namespace

pointer OSC::registerScheme(scheme* _sc, pointer args) {
    const int port = ivalue(pair_car(args));
    const char* name = string_value(pair_cadr(args));
    if (is_pair(pair_cddr(args)) && is_string(pair_caddr(args))) {
        log::error(log::osc, "OSC servers are UDP only: \"{}\" isn't a transport",
                   string_value(pair_caddr(args)));
        return _sc->F;
    }

    OSC* osc = nullptr;
    {
        const std::lock_guard<std::mutex> lock(SCHEME_MAP_MUTEX);
        auto& servers = oscServers()[_sc];
        auto entry = servers.find(port);
        if (entry == servers.end()) {
            entry = servers.emplace(port, new OSC()).first;
        }
        osc = entry->second;
        // I() answers with the most recently started server, which is the one
        // io:osc:send and the type-flag foreign functions act on.
        SCHEME_MAP[_sc] = osc;
    }
    OscReceiver receiver;
    receiver.process = _sc->m_process;
    receiver.function = name;
    receiver.includeNetaddr = osc->getReceiver().includeNetaddr;
    // should we use native callback?
    if (pair_cddr(args) != _sc->NIL && is_cptr(pair_caddr(args))) {
        if (pair_cdddr(args) != _sc->NIL && pair_cadddr(args) == _sc->T) {
            receiver.nativeUDP = (int (*)(char*, int))cptr_value(pair_caddr(args));
        } else {
            receiver.nativeOSC = (int (*)(char*, char*, char*, int))cptr_value(pair_caddr(args));
        }
    }
    osc->setReceiver(std::move(receiver));

    SchemeProcess* scm = _sc->m_process;
    scm->addGlobalCptr("*io:osc:send-msg*", mk_cb(osc, OSC, sendOSC));

    if (!osc->getSocket().isOpen()) {
        if (!osc->getSocket().bindAny(port)) {
            log::error(log::osc, "could not open OSC socket on port {}: {}", port,
                       UdpSocket::errorText(UdpSocket::lastError()));
            return _sc->F;
        }
        log::info(log::osc, "Starting OSC server on port {}, calling back to {}", port, name);
    } else {
        log::info(log::osc, "OSC server on port {} now calls back to {}", port, name);
    }

    if (!osc->getStarted()) {
        osc->getThread().start();
        osc->setStarted(true);
    }
    return _sc->NIL;
}
}  // namespace extemp
