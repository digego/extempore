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

#include "SchemeFFIRegistry.h"

// for string_hash
#include "EXTRuntime.h"
#include "SchemeProcess.h"
// for extemp::CM
#include "Task.h"
#include "TaskScheduler.h"
#include "UNIV.h"

#include <algorithm>
#include <array>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <iostream>
#include <mutex>
#include <sstream>
#include <string>
#include <unordered_map>
#include <utility>

namespace extemp::ffi {

namespace {

template <typename T> T* getPtr(s7_scheme* Scheme, pointer Args) {
    return reinterpret_cast<T*>(reinterpret_cast<uintptr_t>(argCptr(Scheme, Args, 1)) +
                                argInt(Scheme, Args, 2));
}

pointer dataGETi64(s7_scheme* Scheme, pointer Args) {
    return mk_integer(Scheme, *getPtr<int64_t>(Scheme, Args));
}

pointer dataGETdouble(s7_scheme* Scheme, pointer Args) {
    return mk_real(Scheme, *getPtr<double>(Scheme, Args));
}

pointer dataGETfloat(s7_scheme* Scheme, pointer Args) {
    return mk_real(Scheme, *getPtr<float>(Scheme, Args));
}

pointer dataSETi64(s7_scheme* Scheme, pointer Args) {
    *getPtr<int64_t>(Scheme, Args) = argInt(Scheme, Args, 3);
    return s7_t(Scheme);
}

pointer dataSETdouble(s7_scheme* Scheme, pointer Args) {
    *getPtr<double>(Scheme, Args) = argReal(Scheme, Args, 3);
    return s7_t(Scheme);
}

pointer dataSETfloat(s7_scheme* Scheme, pointer Args) {
    *getPtr<float>(Scheme, Args) = float(argReal(Scheme, Args, 3));
    return s7_t(Scheme);
}

pointer cptrToString(s7_scheme* Scheme, pointer Args) {
    auto cstr(reinterpret_cast<const char*>(argCptr(Scheme, Args, 1)));
    if (!cstr) {
        return s7_f(Scheme);
    }
    return mk_string(Scheme, cstr);
}

pointer stringToCptr(s7_scheme* Scheme, pointer Args) {
    auto cstr(reinterpret_cast<const char*>(argCptr(Scheme, Args, 1)));
    if (!cstr) {
        return s7_f(Scheme);
    }
    // The copy is deliberately unowned: string->cptr hands the caller a raw
    // pointer that outlives the Scheme string, and freeing it is the caller's
    // job (usually never --- these are compiler-lifetime strings).
    return mk_cptr(Scheme, strdup(cstr));
}

pointer stringStrip(s7_scheme* Scheme, pointer Args) {
    pointer arg = argAt(Scheme, Args, 1);
    const char* str;
    if (s7_is_output_port(Scheme, arg)) {
        str = s7_get_output_string(Scheme, arg);
    } else {
        str = string_value(arg);
    }
    if (!str || !*str)
        return mk_string(Scheme, "");
    while (*str == ' ')
        ++str;
    const char* end = str + strlen(str) - 1;
    while (end >= str && *end == ' ')
        --end;
    const size_t len = (end >= str) ? static_cast<size_t>(end - str + 1) : 0;
    return mk_counted_string(Scheme, str, static_cast<int>(len));
}

pointer stringHash(s7_scheme* Scheme, pointer Args) {
    return mk_integer(Scheme, string_hash(argString(Scheme, Args, 1)));
}

pointer Base64Encode(s7_scheme* Scheme, pointer Args) {
    auto dat(reinterpret_cast<unsigned char*>(argCptr(Scheme, Args, 1)));
    const size_t datlength = argInt(Scheme, Args, 2);
    size_t lth = 0;
    char* encoded = base64_encode(dat, datlength, &lth);
    if (!encoded) {
        return s7_f(Scheme);
    }
    pointer result = mk_string(Scheme, encoded);
    free(encoded);
    return result;
}

pointer Base64Decode(s7_scheme* Scheme, pointer Args) {
    char* str = argString(Scheme, Args, 1);
    size_t lth = 0;
    char* decoded = reinterpret_cast<char*>(base64_decode(str, strlen(str), &lth));
    if (!decoded) {
        return s7_f(Scheme);
    }
    // decoded data is arbitrary bytes: take the returned length rather than
    // stopping at the first NUL
    pointer result = mk_counted_string(Scheme, decoded, int(lth));
    free(decoded);
    return result;
}

pointer CNameEncode(s7_scheme* Scheme, pointer Args) {
    char* str = argString(Scheme, Args, 1);
    size_t lth = 0;
    char* encoded = cname_encode(str, strlen(str), &lth);
    if (!encoded) {
        return s7_f(Scheme);
    }
    // cname_encode NUL-fills its trailing padding, and the encoding relies on
    // mk_string stopping there, so this one must not use the returned length
    pointer result = mk_string(Scheme, encoded);
    free(encoded);
    return result;
}

pointer CNameDecode(s7_scheme* Scheme, pointer Args) {
    char* str = argString(Scheme, Args, 1);
    size_t lth = 0;
    char* decoded = cname_decode(str, strlen(str), &lth);
    if (!decoded) {
        return s7_f(Scheme);
    }
    pointer result = mk_counted_string(Scheme, decoded, int(lth));
    free(decoded);
    return result;
}

pointer stringJoin(s7_scheme* Scheme, pointer Args) {
    pointer array = argAt(Scheme, Args, 1);
    if (!is_pair(array)) [[unlikely]] {
        return mk_string(Scheme, "");
    }
    const char* joinstr = argString(Scheme, Args, 2);
    const size_t joinlen = strlen(joinstr);
    size_t len = 0;
    size_t count = 0;
    for (pointer p = array; is_pair(p); p = pair_cdr(p), ++count) {
        len += strlen(string_value(pair_car(p)));
    }
    std::string result;
    result.reserve(len + (count - 1) * joinlen);
    for (pointer p = array; is_pair(p); p = pair_cdr(p)) {
        result += string_value(pair_car(p));
        if (is_pair(pair_cdr(p))) {
            result += joinstr;
        }
    }
    return mk_counted_string(Scheme, result.data(), int(result.size()));
}

pointer callCPPAtTime(s7_scheme* Scheme, pointer Args) {
    if (!is_cptr(argAt(Scheme, Args, 3))) [[unlikely]] {
        log::error("task needs a valid CM pointer");
        return s7_f(Scheme);
    }
    const auto task_type = argInt(Scheme, Args, 2);
    // is_render_thread_type are for tasks that must be called in the render thread
    // primarily for midi calls to an AU that must occur on the audio thread
    if (task_type == 1) {
        log::error("no render thread available for callbacks");
    } else {
        auto obj(new SchemeObj(SchemeProcess::I(), argAt(Scheme, Args, 4)));
        auto cm(reinterpret_cast<extemp::CM*>(argCptr(Scheme, Args, 3)));
        pointer when = argAt(Scheme, Args, 1);
        if (is_pair(when)) {
            extemp::TaskScheduler::I()->addTask(ivalue(pair_car(when)), ivalue(pair_cdr(when)), cm,
                                                obj, 0);
        } else {
            extemp::TaskScheduler::I()->addTask(ivalue(when), DEFAULT_CALL_TIME, cm, obj, 0);
        }
    }
    return s7_t(Scheme);
}

pointer getTime(s7_scheme* Scheme, pointer Args) {
    return mk_integer(Scheme, extemp::univ::TIME);
}

std::string extractCell(s7_scheme* Scheme, pointer Args, bool Full = false,
                        bool StringQuotes = true) {
    std::stringstream ss;
    univ::printSchemeCell(Scheme, ss, Args, Full, StringQuotes);
    const auto s(ss.str());
    return s.substr(1, s.length() - 2);
}

pointer sexprToString(s7_scheme* Scheme, pointer Args) {
    return mk_string(Scheme, extractCell(Scheme, Args, true).c_str());
}

// The print family writes through s7's current output port (see schemeWrite),
// so with-output-to-string and nREPL evals capture what it prints.
pointer print(s7_scheme* Scheme, pointer Args) {
    if (Args == s7_nil(Scheme)) {
        schemeWrite(Scheme, "\n");
        return s7_t(Scheme);
    }
    schemeWrite(Scheme, extractCell(Scheme, Args) + "\n");
    return s7_t(Scheme);
}

pointer print_no_new_line(s7_scheme* Scheme, pointer Args) {
    if (Args == s7_nil(Scheme)) {
        schemeWrite(Scheme, "\n");
        return s7_t(Scheme);
    }
    schemeWrite(Scheme, extractCell(Scheme, Args, false, false));
    return s7_t(Scheme);
}

pointer printFull(s7_scheme* Scheme, pointer Args) {
    schemeWrite(Scheme, extractCell(Scheme, Args, true) + "\n");
    return s7_t(Scheme);
}

pointer printFullNoQuotes(s7_scheme* Scheme, pointer Args) {
    schemeWrite(Scheme, extractCell(Scheme, Args, true, false) + "\n");
    return s7_t(Scheme);
}

// The log family (log:emit and the rest): Scheme's side of src/Log.cpp.

// A message's text: its arguments displayed, separated by spaces.
std::string messageText(s7_scheme* Scheme, pointer Args) {
    if (Args == s7_nil(Scheme)) {
        return {};
    }
    return extractCell(Scheme, Args, true, false);
}

std::string_view nameOf(pointer P) {
    if (s7_is_symbol(P)) {
        return s7_symbol_name(P);
    }
    if (s7_is_string(P)) {
        return s7_string(P);
    }
    return {};
}

log::Level levelOf(s7_scheme* Scheme, pointer P) {
    const auto level = log::parse_level(nameOf(P));
    if (!level) {
        s7_error(Scheme, s7_make_symbol(Scheme, "wrong-type-arg"),
                 s7_list(Scheme, 2,
                         s7_make_string(Scheme,
                                        "a log level is error, warning, info, debug, trace or off, "
                                        "not ~S"),
                         P));
    }
    return level.value_or(log::Level::Info);
}

// (log:emit level component arg ...): component is a symbol, or #f for none.
pointer logEmit(s7_scheme* Scheme, pointer Args) {
    const log::Level level = levelOf(Scheme, pair_car(Args));
    const std::string_view component = nameOf(pair_cadr(Args));
    if (log::enabled(level, component)) {
        log::emit(level, component, messageText(Scheme, pair_cddr(Args)));
    } else {
        log::detail::filtered(level);
    }
    return s7_t(Scheme);
}

// (log:enabled? level [component])
pointer logEnabled(s7_scheme* Scheme, pointer Args) {
    const log::Level level = levelOf(Scheme, pair_car(Args));
    const std::string_view component =
        pair_cdr(Args) == s7_nil(Scheme) ? std::string_view() : nameOf(pair_cadr(Args));
    return log::enabled(level, component) ? s7_t(Scheme) : s7_f(Scheme);
}

// (log:set-level! level) or (log:set-level! component level)
pointer logSetLevel(s7_scheme* Scheme, pointer Args) {
    if (pair_cdr(Args) == s7_nil(Scheme)) {
        log::set_level(levelOf(Scheme, pair_car(Args)));
    } else {
        log::set_level(nameOf(pair_car(Args)), levelOf(Scheme, pair_cadr(Args)));
    }
    return s7_t(Scheme);
}

// (log:level [component]): the threshold, as a symbol.
pointer logLevel(s7_scheme* Scheme, pointer Args) {
    const std::string_view component =
        Args == s7_nil(Scheme) ? std::string_view() : nameOf(pair_car(Args));
    return mk_symbol(Scheme, std::string(log::level_name(log::level(component))).c_str());
}

// (log:styled colour bold? obj): obj displayed, in colour when messages are.
pointer logStyled(s7_scheme* Scheme, pointer Args) {
    static constexpr std::array<std::string_view, 8> names{"black", "red",     "green", "yellow",
                                                           "blue",  "magenta", "cyan",  "white"};
    const std::string_view colour = nameOf(pair_car(Args));
    const bool bold = pair_cadr(Args) != s7_f(Scheme);
    pointer obj = pair_caddr(Args);
    std::string text = s7_is_string(obj)
                           ? std::string(s7_string(obj))
                           : extractCell(Scheme, s7_list(Scheme, 1, obj), true, false);
    const auto found = std::ranges::find(names, colour);
    if (log::colour() && (found != names.end() || bold)) {
        const unsigned fg = found == names.end() ? 9 : unsigned(found - names.begin());
        text = log::colour_code(stderr, bold, fg, 9) + text + "\x1b[0m";
    }
    return mk_string(Scheme, text.c_str());
}

pointer printError(s7_scheme* Scheme, pointer Args) {
    log::emit(log::Level::Error, {}, messageText(Scheme, Args));
    return s7_t(Scheme);
}

pointer printInfo(s7_scheme* Scheme, pointer Args) {
    log::emit(log::Level::Info, {}, messageText(Scheme, Args));
    return s7_t(Scheme);
}

pointer printWarn(s7_scheme* Scheme, pointer Args) {
    log::emit(log::Level::Warning, {}, messageText(Scheme, Args));
    return s7_t(Scheme);
}

pointer scmAddForeignFunc(s7_scheme* sc, pointer Args) {
    // s7 keeps the address of the name, and a symbol's name stays where it is
    const char* name = s7_symbol_name(mk_symbol(sc, argString(sc, Args, 1)));
    const auto function = s7_function(argCptr(sc, Args, 2));
    // any number of arguments, since the compiled code checks them itself
    s7_define_function(sc, name, function, 0, 0, true, nullptr);
    return s7_name_to_value(sc, name);
}

using entry_type = std::pair<std::string, std::string>;

// The codegen dictionary is written from whichever scheme process thread is
// compiling, so every access takes the lock and copies out --- handing back a
// pointer into the map would outlive the lock.
std::mutex sImpCirDictMutex;
entry_type sDictHistory[2];
std::unordered_map<std::string, entry_type> sImpCirDict;

entry_type getEntry(const char* Key) {
    const std::lock_guard<std::mutex> lock(sImpCirDictMutex);
    if (!strcmp(Key, "current")) {
        return sDictHistory[0];
    }
    if (!strcmp(Key, "previous")) {
        return sDictHistory[1];
    }
    return sImpCirDict[Key];
}

pointer impcirGetName(s7_scheme* Scheme, pointer Args) {
    return mk_string(Scheme, getEntry(argString(Scheme, Args, 1)).first.c_str());
}

pointer impcirGetType(s7_scheme* Scheme, pointer Args) {
    return mk_string(Scheme, getEntry(argString(Scheme, Args, 1)).second.c_str());
}

pointer impcirAdd(s7_scheme* Scheme, pointer Args) {
    const std::string key(argString(Scheme, Args, 1));
    entry_type entry(argString(Scheme, Args, 2), argString(Scheme, Args, 3));

    const std::lock_guard<std::mutex> lock(sImpCirDictMutex);
    entry_type& slot = sImpCirDict[key];
    slot = std::move(entry);
    sDictHistory[1] = std::move(sDictHistory[0]);
    sDictHistory[0] = slot;
    return s7_t(Scheme);
}

}  // namespace

std::span<const FFIEntry> miscDefs() {
    static const FFIEntry defs[] = {
        FFI_DEF("cptr:get-i64", dataGETi64, 2, 0, false),
        FFI_DEF("cptr:get-double", dataGETdouble, 2, 0, false),
        FFI_DEF("cptr:get-float", dataGETfloat, 2, 0, false),
        FFI_DEF("cptr:set-i64", dataSETi64, 3, 0, false),
        FFI_DEF("cptr:set-double", dataSETdouble, 3, 0, false),
        FFI_DEF("cptr:set-float", dataSETfloat, 3, 0, false),
        FFI_DEF("cptr->string", cptrToString, 1, 0, false),
        FFI_DEF("cptr:get-string", cptrToString, 1, 0, false),
        FFI_DEF("string->cptr", stringToCptr, 1, 0, false),
        FFI_DEF("string-strip", stringStrip, 1, 0, false),
        FFI_DEF("string-hash", stringHash, 1, 0, false),
        FFI_DEF("base64-encode", Base64Encode, 2, 0, false),
        FFI_DEF("base64-decode", Base64Decode, 1, 0, false),
        FFI_DEF("cname-encode", CNameEncode, 1, 0, false),
        FFI_DEF("cname-decode", CNameDecode, 1, 0, false),
        FFI_DEF("string-join", stringJoin, 2, 0, false),
        FFI_DEF("call-cpp-at-time", callCPPAtTime, 4, 0, false),
        FFI_DEF("now", getTime, 0, 0, false),
        FFI_DEF("sexpr->string", sexprToString, 1, 0, true),
        FFI_DEF("println", print, 0, 0, true),
        FFI_DEF("print", print_no_new_line, 0, 0, true),
        FFI_DEF("print-full", printFull, 0, 0, true),
        FFI_DEF("print-full-nq", printFullNoQuotes, 0, 0, true),
        FFI_DEF("print-error", printError, 0, 0, true),
        FFI_DEF("print-info", printInfo, 0, 0, true),
        FFI_DEF("print-warn", printWarn, 0, 0, true),
        FFI_DEF("log:emit", logEmit, 2, 0, true),
        FFI_DEF("log:enabled?", logEnabled, 1, 1, false),
        FFI_DEF("log:set-level!", logSetLevel, 1, 1, false),
        FFI_DEF("log:level", logLevel, 0, 1, false),
        FFI_DEF("log:styled", logStyled, 3, 0, false),
        FFI_DEF("mk-ff", scmAddForeignFunc, 2, 0, false),
        FFI_DEF("xtc:codegen:getname", impcirGetName, 1, 0, false),
        FFI_DEF("xtc:codegen:gettype", impcirGetType, 1, 0, false),
        FFI_DEF("xtc:codegen:addtodict", impcirAdd, 3, 0, false),
    };
    return defs;
}

}  // namespace extemp::ffi
