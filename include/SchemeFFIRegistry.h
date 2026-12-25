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

#pragma once

#include "SchemeS7.h"
#include "SchemeS7Private.h"
#include "UNIV.h"

#include <cstdio>
#include <ranges>
#include <span>
#include <string_view>

namespace extemp::ffi {

// One Scheme primitive: the name it binds to, the function s7 calls and the
// arguments it takes. s7 checks how many it is given, so Rest is only for a
// primitive which takes any number.
struct FFIEntry {
    const char* name;
    s7_function function;
    int required;
    int optional;
    bool rest;
};

// Call Body, and raise what it throws as a Scheme error which names it.
pointer callPrimitive(s7_scheme* sc, pointer Args, s7_function Body, const char* Name);

// An FFIEntry for FN, with a function of its own for s7 to call.
#define FFI_DEF(NAME, FN, REQUIRED, OPTIONAL, REST)                                                \
    {NAME, [](s7_scheme* sc, pointer Args) { return callPrimitive(sc, Args, FN, NAME); },          \
     REQUIRED, OPTIONAL, REST}

// The primitives each src/ffi/*.cpp defines, and those of the nREPL server,
// OSC and the telemetry.
std::span<const FFIEntry> clockDefs();
std::span<const FFIEntry> ipcDefs();
std::span<const FFIEntry> llvmDefs();
std::span<const FFIEntry> miscDefs();
std::span<const FFIEntry> nreplDefs();
std::span<const FFIEntry> numberDefs();
std::span<const FFIEntry> oscDefs();
std::span<const FFIEntry> regexDefs();
std::span<const FFIEntry> sysDefs();
std::span<const FFIEntry> sysDspDefs();
std::span<const FFIEntry> sysZoneDefs();
std::span<const FFIEntry> telemetryDefs();
std::span<const FFIEntry> utilityDefs();

// A list of what Make makes of each of Items, in order. Nothing in it needs
// protecting: s7 never frees the last few cells it allocated (gc_temps_size in
// src/s7.c), and what is only held here, the head of the list and a new value,
// is always among those. That is so while Make evaluates nothing, and because
// the list is built from its end: s7_reverse reads a whole list while it
// allocates another, and leaves its caller to protect the one it reads.
template <std::ranges::bidirectional_range Range, class Fn>
pointer makeList(s7_scheme* Scheme, const Range& Items, Fn Make) {
    pointer list = s7_nil(Scheme);
    for (const auto& item : std::views::reverse(Items)) {
        list = cons(Scheme, Make(item), list);
    }
    return list;
}

// Write Text to s7's current output port: stdout by default, a string port
// inside with-output-to-string, and during an nREPL eval a port that copies it
// to the client as well as the console.
inline void schemeWrite(s7_scheme* Scheme, std::string_view Text) {
    s7_display(Scheme, s7_make_string_with_length(Scheme, Text.data(), s7_int(Text.size())),
               s7_current_output_port(Scheme));
    std::fflush(stdout);
}

// Switch the text colour of what is written to the current output port: what
// the user's code prints, which is coloured when stdout is.
inline void schemeWriteColor(s7_scheme* Scheme, bool Bold, unsigned Foreground,
                             unsigned Background) {
    const std::string code = log::colour_code(stdout, Bold, Foreground, Background);
    if (!code.empty()) {
        schemeWrite(Scheme, code);
    }
}

// A complaint from a primitive which reports a bad argument by returning #f
// rather than raising.
inline void ffiPrintError(std::string_view Message) {
    log::emit(log::Level::Error, "scheme", Message);
}

}  // namespace extemp::ffi
