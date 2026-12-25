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

#include "UNIV.h"
#include <algorithm>
#include <cmath>
#include <cstdlib>
#include <cstdio>
#include <cstring>
#include <filesystem>
#include <string>
#include <string_view>
#include <sstream>
#include <iosfwd>
#include <iomanip>
#include <vector>
#include "SchemeFFI.h"
#include "SchemeS7Private.h"
#include "ext/FileUtil.h"
#include "ext/ShareDir.h"
#include "ExtemporeVersion.h"

#include "llvm/ADT/ArrayRef.h"
#include "llvm/Support/Base64.h"

#ifdef __APPLE__
#include <CoreFoundation/CoreFoundation.h>
#include <AppKit/AppKit.h>
#include <mach-o/dyld.h>
#endif

#ifdef _WIN32
#include <malloc.h>
#include <Windows.h>

#endif

namespace {

// Bytes, NUL-terminated and malloc'd: what these C functions return, for the
// caller to free.
char* malloc_copy(std::string_view Bytes, size_t* Length) {
    auto* copy = static_cast<char*>(malloc(Bytes.size() + 1));
    if (copy) {
        std::memcpy(copy, Bytes.data(), Bytes.size());
        copy[Bytes.size()] = '\0';
        *Length = Bytes.size();
    }
    return copy;
}

}  // namespace

// The spelling of a type as part of an xtlang name: base64, but with the two
// characters LLVM and xtlang allow in a name for + and /, and NULs for the
// padding.
EXPORT char* cname_encode(char* data, size_t input_length, size_t* output_length) {
    std::string name = llvm::encodeBase64(llvm::StringRef(data, input_length));
    std::ranges::replace(name, '+', '_');
    std::ranges::replace(name, '/', '-');
    std::ranges::replace(name, '=', '\0');
    return malloc_copy(name, output_length);
}

EXPORT char* cname_decode(char* data, size_t input_length, size_t* output_length) {
    std::string name(data, input_length);
    std::ranges::replace(name, '_', '+');
    std::ranges::replace(name, '-', '/');
    std::ranges::replace(name, '$', '=');
    name.append((4 - name.size() % 4) % 4, '=');
    std::vector<char> decoded;
    if (auto error = llvm::decodeBase64(name, decoded)) {
        llvm::consumeError(std::move(error));
        return nullptr;
    }
    return malloc_copy({decoded.data(), decoded.size()}, output_length);
}

EXPORT char* base64_encode(const unsigned char* data, size_t input_length, size_t* output_length) {
    return malloc_copy(llvm::encodeBase64(llvm::ArrayRef(data, input_length)), output_length);
}

EXPORT unsigned char* base64_decode(const char* data, size_t input_length, size_t* output_length) {
    std::vector<char> decoded;
    if (auto error = llvm::decodeBase64(llvm::StringRef(data, input_length), decoded)) {
        llvm::consumeError(std::move(error));
        return nullptr;
    }
    return reinterpret_cast<unsigned char*>(
        malloc_copy({decoded.data(), decoded.size()}, output_length));
}

EXPORT const char* sys_sharedir() {
    return extemp::univ::SHARE_DIR.c_str();
}

EXPORT char* sys_slurp_file(const char* fname) {
    return extemp::file_util::slurp_file(extemp::univ::find_file(fname).c_str());
}

EXPORT int register_for_window_events() {
#ifdef __APPLE__
    // to give Extempore it's own dock icon, etc
    return (int)[NSApp setActivationPolicy:NSApplicationActivationPolicyRegular];
#else
    // implement the required "receive events" functionality for Linux
    // or Windows if necessary
    return 1;
#endif
}

namespace {

// The absolute path of the running executable, or an empty path if the platform
// call fails.  Symlinks are resolved, so a link on $PATH (a mise shim, a
// /usr/local/bin symlink) still names the real install.
std::filesystem::path executable_path() {
    std::filesystem::path raw;
#ifdef _WIN32
    std::wstring buf(MAX_PATH, L'\0');
    for (;;) {
        DWORD len = GetModuleFileNameW(nullptr, buf.data(), static_cast<DWORD>(buf.size()));
        if (len == 0) {
            return {};
        }
        if (len < buf.size()) {
            buf.resize(len);
            raw = std::filesystem::path(buf);
            break;
        }
        buf.resize(buf.size() * 2);
    }
#elif defined(__APPLE__)
    uint32_t size = 0;
    _NSGetExecutablePath(nullptr, &size);  // sets size, always "fails"
    std::string buf(size, '\0');
    if (_NSGetExecutablePath(buf.data(), &size) != 0) {
        return {};
    }
    buf.resize(std::strlen(buf.c_str()));
    raw = std::filesystem::path(buf);
#else
    {
        std::error_code ec;
        raw = std::filesystem::read_symlink("/proc/self/exe", ec);
        if (ec) {
            return {};
        }
    }
#endif
    std::error_code ec;
    const auto resolved = std::filesystem::canonical(raw, ec);
    return ec ? raw : resolved;
}

}  // namespace

namespace extemp::univ {

std::string executable_file() {
    return executable_path().string();
}

void resolve_dirs(std::string_view explicit_share_dir) {
    const auto exe = executable_path();
    const auto getenv = [](const char* name) {
        const char* value = std::getenv(name);
        return std::string(value ? value : "");
    };
    const auto dirs = share_dir::pick(explicit_share_dir, exe.empty() ? exe : exe.parent_path(),
                                      EXT_SHARE_DIR, EXTEMPORE_VERSION, getenv);
    SHARE_DIR = dirs.share;
    LIB_DIR = dirs.lib;
    CACHE_DIR = dirs.cache;
}

std::string find_file(const std::string& path) {
    const std::filesystem::path p(path);
    std::error_code ec;
    if (p.is_absolute() || std::filesystem::exists(p, ec)) {
        return path;
    }
    const auto candidate = std::filesystem::path(SHARE_DIR) / p;
    if (std::filesystem::exists(candidate, ec)) {
        return candidate.string();
    }
    return path;
}

std::string SHARE_DIR = std::string(EXT_SHARE_DIR);
std::string LIB_DIR = std::string(EXT_SHARE_DIR) + "/libs";
std::string CACHE_DIR = LIB_DIR;
uint32_t NUM_FRAMES = 1024;
uint32_t CHANNELS = 2;
uint32_t IN_CHANNELS = 0;
uint32_t SAMPLE_RATE = 44100;
std::atomic<uint64_t> TIME{0};
std::atomic<uint64_t> DEVICE_TIME{0};
static_assert(std::atomic<uint64_t>::is_always_lock_free,
              "std::atomic<uint64_t> must be lock-free so the xtlang JIT's "
              "plain i64 loads of @TIME remain compatible");
static_assert(std::atomic<double>::is_always_lock_free,
              "std::atomic<double> must be lock-free so the realtime audio "
              "callback can publish the clock without blocking");
std::atomic<double> AUDIO_CLOCK_NOW = 0.0;
std::atomic<double> AUDIO_CLOCK_BASE = 0.0;
bool AUDIO_NONE = false;
Mode MODE = Mode::Session;
uint32_t AUDIO_DEVICE = -1;
uint32_t AUDIO_IN_DEVICE = -1;
std::string AUDIO_DEVICE_NAME;
std::string AUDIO_IN_DEVICE_NAME;
double AUDIO_OUTPUT_LATENCY = 0.0;
std::string AUDIO_OUTFILE_PATH;
double AUDIO_OUTFILE_DURATION = 0.0;
bool LEGACY_SERVER = true;
std::atomic<bool> FAILED{false};
bool SEEDED = false;
uint64_t SEED = 0;
double CLOCK_OFFSET = 0.0;
std::unordered_map<std::string, std::string> CMDPARAMS;
std::string ARCH;
std::string CPU;
std::vector<std::string> ATTRS;

bool EXT_LOADBASE = true;

void printSchemeCell(s7_scheme* _sc, std::stringstream& ss, pointer val, bool full,
                     bool stringquotes) {
    if (val == nullptr) {
        ss << "-ERROR BAD POINTER-";
        return;
    }

    // Use s7's object->string for a general fallback, but handle common types
    // explicitly for formatting compatibility with the previous TinyScheme output.

    if (val == s7_nil(_sc)) {
        ss << (full ? "()" : "NIL");
    } else if (val == s7_t(_sc)) {
        ss << "#t";
    } else if (val == s7_f(_sc)) {
        ss << "#f";
    } else if (val == s7_eof_object(_sc)) {
        ss << "#<EOF>";
    } else if (is_string(val)) {
        if (stringquotes) {
            ss << "\"" << string_value(val) << "\"";
        } else {
            ss << string_value(val);
        }
    } else if (is_symbol(val)) {
        ss << symname(val);
    } else if (is_character(val)) {
        ss << charvalue(val);
    } else if (is_integer(val)) {
        ss << ivalue(val);
    } else if (is_rational(val)) {
        ss << s7_numerator(val) << "/" << s7_denominator(val);
    } else if (is_number(val)) {
        if (full) {
            ss << std::fixed << std::showpoint << std::setprecision(23) << rvalue(val);
        } else {
            ss << std::fixed << std::showpoint << rvalue(val);
        }
    } else if (is_cptr(val)) {
        void* p = cptr_value(val);
        ss << "#<CPTR: " << p << ">";
    } else if (s7_is_byte_vector(val) || s7_is_int_vector(val) || s7_is_float_vector(val)) {
        // these hold raw numbers, not cells, so the walk below would read
        // them as pointers
        char* repr = s7_object_to_c_string(_sc, val);
        ss << (repr ? repr : "#<VECTOR>");
        free(repr);
    } else if (is_vector(val)) {
        ss << "#(";
        const long long num = vector_length(val);
        if (num > 1000 && !full) {
            ss << " -- " << num << " elements -- )";
            return;
        }
        for (long long i = 0; i < num; i++) {
            printSchemeCell(_sc, ss, vector_elem(val, i), full, stringquotes);
            if (i + 1 < num)
                ss << " ";
        }
        ss << ")";
    } else if (is_pair(val)) {
        const int lgth = list_length(_sc, val);
        if (lgth < 0) {
            ss << "(";
            printSchemeCell(_sc, ss, pair_car(val), full, stringquotes);
            ss << " . ";
            printSchemeCell(_sc, ss, pair_cdr(val), full, stringquotes);
            ss << ")";
        } else if (lgth > 1000 && !full) {
            ss << "( -- " << lgth << " elements -- )";
        } else {
            ss << "(";
            for (pointer p = val; is_pair(p); p = pair_cdr(p)) {
                printSchemeCell(_sc, ss, pair_car(p), full, stringquotes);
                if (is_pair(pair_cdr(p)))
                    ss << " ";
            }
            ss << ")";
        }
    } else if (is_environment(val)) {
        ss << "#<ENVIRONMENT " << val << ">";
    } else if (is_closure(val)) {
        ss << "#<CLOSURE " << val << ">";
        if (full) {
            char* repr = s7_object_to_c_string(_sc, val);
            if (repr) {
                ss << " " << repr;
                free(repr);
            }
        }
    } else if (is_proc(val) || is_foreign(val)) {
        char* repr = s7_object_to_c_string(_sc, val);
        ss << (repr ? repr : "#<PROCEDURE>");
        free(repr);
    } else {
        // Fallback: use s7's object->string
        char* repr = s7_object_to_c_string(_sc, val);
        if (repr) {
            ss << repr;
            free(repr);
        } else {
            ss << "#<UNKNOWN " << val << ">";
        }
    }
}

}  // namespace extemp::univ
