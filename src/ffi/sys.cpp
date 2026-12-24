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

#include "ExtemporeVersion.h"
#include "FormFinder.h"
#include "SchemeFFIRegistry.h"

#include "SchemeProcess.h"
#include "UNIV.h"

#include <cstdio>
#include <cstdlib>
#include <filesystem>
#include <fstream>
#include <ios>
#include <iostream>
#include <string>
#include <system_error>

// UNIV.h supplies <Windows.h> (behind WIN32_LEAN_AND_MEAN) for the DLL
// helpers; the POSIX build needs dlfcn itself.
#ifndef _WIN32
#include <dlfcn.h>
#endif

namespace extemp::ffi {

namespace {

pointer pointerSize(scheme* Scheme, pointer Args) {
    return mk_integer(Scheme, 8 * sizeof(uintptr_t));
}

pointer platform(scheme* Scheme, pointer Args) {
#ifdef __APPLE__
    return mk_string(Scheme, "OSX");
#elif __linux__
    return mk_string(Scheme, "Linux");
#elif _WIN32
    return mk_string(Scheme, "Windows");
#else
    return mk_string(Scheme, "unknown");
#endif
}

pointer getShareDir(scheme* Scheme, pointer Args) {
    return mk_string(Scheme, univ::SHARE_DIR.c_str());
}

pointer getLibDir(scheme* Scheme, pointer Args) {
    return mk_string(Scheme, univ::LIB_DIR.c_str());
}

pointer getCacheDir(scheme* Scheme, pointer Args) {
    return mk_string(Scheme, univ::CACHE_DIR.c_str());
}

// (sys:extempore-version): the version `extempore version` prints, such as
// "v0.12.1" (a release's tag) or "v0.12.1-3-gabc1234" (a build past it)
pointer extemporeVersion(scheme* Scheme, pointer Args) {
    return mk_string(Scheme, EXTEMPORE_VERSION);
}

// (sys:note-failure): the run didn't do what it was asked, so extempore exec
// and extempore render exit with status 1 when they finish.
pointer runFailed(scheme* Scheme, pointer) {
    return univ::failed() ? Scheme->T : Scheme->F;
}

// Whether the calling code is a callback which is running in the middle of
// something else (see SchemeProcess::yield), and a function to call once it
// isn't. sys:wait-turn (runtime/scheme.xtm) is for using them.
pointer interruptingTask(scheme* Scheme, pointer) {
    return Scheme->m_process->inTask() ? Scheme->T : Scheme->F;
}

pointer callInTurn(scheme* Scheme, pointer Args) {
    Scheme->m_process->callInTurn(argAt(Scheme, Args, 1));
    return Scheme->T;
}

// (sys:swap-bindings leave): see s7_swap_let_temporarily. For sys:suspend.
pointer swapBindings(scheme* Scheme, pointer Args) {
    s7_swap_let_temporarily(Scheme->sc, argAt(Scheme, Args, 1) != Scheme->F);
    return Scheme->T;
}

pointer noteFailure(scheme* Scheme, pointer Args) {
    univ::FAILED.store(true);
    return Scheme->T;
}

// (sys:log-uncaught-error report): an error nothing caught, logged now rather
// than when the eval returns (which a (quit) later in it would prevent), and
// the eval marked as failed.
pointer logUncaughtError(scheme* Scheme, pointer Args) {
    log::emit(log::Level::Error, {}, argString(Scheme, Args, 1));
    Scheme->retcode = 1;
    return Scheme->T;
}

pointer cmdarg(scheme* Scheme, pointer Args) {
    const auto iter(univ::CMDPARAMS.find(argString(Scheme, Args, 1)));
    if (iter == univ::CMDPARAMS.end()) {
        return Scheme->F;
    }
    return mk_string(Scheme, iter->second.c_str());
}

pointer openDynamicLib(scheme* Scheme, pointer Args) {
    const char* libname = argString(Scheme, Args, 1);
#ifdef _WIN32
    // set up the DLL load path
    SetDllDirectory("");  // Plug "binary planting" security hole.
    void* lib_handle = LoadLibraryA(libname);
#else
    void* lib_handle = dlopen(libname, RTLD_LAZY | RTLD_GLOBAL);  // TODO: RTLD_NOW
#endif
    if (!lib_handle) {
        // if an optional second argument is non-nil, log the error
        if (pair_cdr(Args) != Scheme->NIL && pair_cadr(Args) != Scheme->F) {
#ifdef _WIN32
            log::warn("LoadLibraryA() failed for {}: error {}", libname, GetLastError());
#else
            log::warn("dlopen() failed for {}: {}", libname, dlerror());
#endif
        }
        return Scheme->F;
    }
    return mk_cptr(Scheme, lib_handle);
}

pointer closeDynamicLib(scheme* Scheme, pointer Args) {
#ifdef _WIN32
    FreeLibrary((HMODULE)argCptr(Scheme, Args, 1));
#else
    dlclose(argCptr(Scheme, Args, 1));
#endif
    return Scheme->T;
}

pointer symbol_pointer(scheme* Scheme, pointer Args) {
    void* library = argCptr(Scheme, Args, 1);
    char* symname = argString(Scheme, Args, 2);
#ifdef _WIN32
    void* ptr = (void*)GetProcAddress(HMODULE(library), symname);
#else
    void* ptr = dlsym(library, symname);
#endif
    if (!ptr) {
        return Scheme->F;
    }
    return mk_cptr(Scheme, ptr);
}

pointer makeCptr(scheme* Scheme, pointer Args) {
    const auto num_bytes(argInt(Scheme, Args, 1));
    if (num_bytes <= 0) {
        return Scheme->F;
    }
    void* ptr = calloc(1, size_t(num_bytes));
    if (!ptr) {
        return Scheme->F;
    }
    return mk_cptr(Scheme, ptr);
}

pointer slurpFile(scheme* Scheme, pointer Args) {
    const std::string filename(argString(Scheme, Args, 1));

    std::ifstream in(univ::find_file(filename), std::ios::binary);
    if (!in) {
        return Scheme->F;
    }
    in.seekg(0, std::ios::end);
    const std::streamoff length = in.tellg();
    if (length < 0) {
        return Scheme->F;
    }
    std::string contents(static_cast<size_t>(length), '\0');
    in.seekg(0, std::ios::beg);
    in.read(&contents[0], length);
    if (in.bad()) {
        return Scheme->F;
    }
    contents.resize(static_cast<size_t>(in.gcount()));
    return mk_counted_string(Scheme, contents.data(), int(contents.size()));
}

pointer dumpStringToFile(scheme* Scheme, pointer Args) {
    const std::string filename(argString(Scheme, Args, 1));
    pointer str = argAt(Scheme, Args, 2);
    if (!is_string(str)) {
        ffiWrongType(str, 2, "a string");
    }

    std::ofstream out(filename, std::ios::binary);
    if (!out) {
        return Scheme->F;
    }
    out.write(s7_string(str), s7_string_length(str));
    out.close();
    return out ? Scheme->T : Scheme->F;
}

pointer dirlist(scheme* Scheme, pointer Args) {
    // Bare filenames, and no "." or ".." (directory_iterator skips those):
    // callers such as libs/core/instruments_ext-scm.xtm match the entries
    // against a filename pattern, not a path.
    std::error_code ec;
    const std::filesystem::path dir(argString(Scheme, Args, 1));
    pointer list = Scheme->NIL;
    for (std::filesystem::directory_iterator it(dir, ec), end; !ec && it != end; it.increment(ec)) {
        const EnvInjector injector(Scheme, list);
        pointer s = mk_string(Scheme, it->path().filename().string().c_str());
        const EnvInjector injector2(Scheme, s);
        list = cons(Scheme, s, list);
    }
    if (ec) {
        return Scheme->NIL;
    }
    return reverse(Scheme, list);
}

// (sys:find-file path) -> the absolute path of the file sys:slurp-file reads
// for PATH: PATH itself, or the share directory's file of that name.
pointer findFile(scheme* Scheme, pointer Args) {
    const std::string found = univ::find_file(argString(Scheme, Args, 1));
    std::error_code ec;
    const std::filesystem::path whole(std::filesystem::weakly_canonical(found, ec));
    return mk_string(Scheme, ec ? found.c_str() : whole.string().c_str());
}

// (sys:definitions text) -> ((name . line) ...): what the top-level forms of
// TEXT define (forms::definitions), each with the line its form starts on.
pointer definitions(scheme* Scheme, pointer Args) {
    const std::string text(argString(Scheme, Args, 1));
    pointer list = Scheme->NIL;
    for (const auto& definition : forms::definitions(text)) {
        const EnvInjector keepList(Scheme, list);
        pointer name = mk_string(Scheme, std::string(definition.name).c_str());
        const EnvInjector keepName(Scheme, name);
        pointer line = mk_integer(Scheme, long(definition.form.line));
        const EnvInjector keepLine(Scheme, line);
        pointer entry = cons(Scheme, name, line);
        const EnvInjector keepEntry(Scheme, entry);
        list = cons(Scheme, entry, list);
    }
    return reverse(Scheme, list);
}

pointer pathExpansion(scheme* Scheme, pointer Args) {
    std::string path(argString(Scheme, Args, 1));
    if (!path.empty() && path[0] == '~') {
        const char* home = std::getenv("HOME");
#ifdef _WIN32
        if (!home) {
            home = std::getenv("USERPROFILE");
        }
#endif
        // no home to expand against: leave the path as the caller wrote it
        if (home) {
            path = std::string(home) + path.substr(1);
        }
    }
    std::error_code ec;
    const std::filesystem::path expanded(std::filesystem::weakly_canonical(path, ec));
    if (ec) {
        return mk_string(Scheme, path.c_str());
    }
    return mk_string(Scheme, expanded.string().c_str());
}

pointer command(scheme* Scheme, pointer Args) {
    // NOTE: doesn't work for Windows yet
    // NOLINTNEXTLINE(bugprone-command-processor): running a shell command is sys:command's job
    return mk_integer(Scheme, system(argString(Scheme, Args, 1)));
}

pointer commandOutput(scheme* Scheme, pointer Args) {
    const char* cmd = argString(Scheme, Args, 1);
#ifdef _WIN32
    FILE* stream = _popen(cmd, "r");
#else
    // NOLINTNEXTLINE(bugprone-command-processor): running a shell command is the point
    FILE* stream = popen(cmd, "r");
#endif
    if (!stream) {
        return Scheme->F;
    }
    std::string out;
    char buf[4096];
    size_t n;
    while ((n = fread(buf, 1, sizeof(buf), stream)) > 0) {
        out.append(buf, n);
    }
#ifdef _WIN32
    _pclose(stream);
#else
    pclose(stream);
#endif
    // #f means the command wrote nothing at all --- a command whose output is
    // just a newline still yields "" (callers such as the LD_LIBRARY_PATH
    // lookup in runtime/xtc-bind.xtm split the result, and can't split #f)
    if (out.empty()) {
        return Scheme->F;
    }
    // get rid of the trailing newline
    while (!out.empty() && (out.back() == '\n' || out.back() == '\r')) {
        out.pop_back();
    }
    return mk_counted_string(Scheme, out.data(), int(out.size()));
}

pointer getEnv(scheme* Scheme, pointer Args) {
    const char* var = argString(Scheme, Args, 1);
    const char* val = std::getenv(var);

    if (val != nullptr) {
        return mk_string(Scheme, val);
    } else {
        return Scheme->F;
    }
}

pointer setEnv(scheme* Scheme, pointer Args) {
    char* var = argString(Scheme, Args, 1);
    char* val = argString(Scheme, Args, 2);

    int res;
#ifdef _WIN32
    res = _putenv_s(var, val);
#else
    res = setenv(var, val, 1);  // overwrite = TRUE
#endif
    return mk_integer(Scheme, res);
}

pointer setDefaultTimeout(scheme* Scheme, pointer Args) {
    Scheme->m_process->setMaxDuration(argInt(Scheme, Args, 1));
    return Scheme->T;
}

pointer getDefaultTimeout(scheme* Scheme, pointer Args) {
    return mk_integer(Scheme, Scheme->m_process->getMaxDuration());
}

}  // namespace

std::span<const FFIEntry> sysDefs() {
    static const FFIEntry defs[] = {
        FFI_DEF("sys:pointer-size", pointerSize, 0, 0, false),
        FFI_DEF("sys:platform", platform, 0, 0, false),
        FFI_DEF("sys:share-dir", getShareDir, 0, 0, false),
        FFI_DEF("sys:lib-dir", getLibDir, 0, 0, false),
        FFI_DEF("sys:cache-dir", getCacheDir, 0, 0, false),
        FFI_DEF("sys:extempore-version", extemporeVersion, 0, 0, false),
        FFI_DEF("sys:cmdarg", cmdarg, 1, 0, false),
        FFI_DEF("sys:interrupting-task?", interruptingTask, 0, 0, false),
        FFI_DEF("sys:call-in-turn", callInTurn, 1, 0, false),
        FFI_DEF("sys:swap-bindings", swapBindings, 1, 0, false),
        FFI_DEF("sys:note-failure", noteFailure, 0, 0, false),
        FFI_DEF("sys:failed?", runFailed, 0, 0, false),
        FFI_DEF("sys:log-uncaught-error", logUncaughtError, 1, 0, false),
        FFI_DEF("sys:open-dylib", openDynamicLib, 1, 1, false),
        FFI_DEF("sys:close-dylib", closeDynamicLib, 1, 0, false),
        FFI_DEF("sys:symbol-cptr", symbol_pointer, 2, 0, false),
        FFI_DEF("sys:make-cptr", makeCptr, 1, 0, false),
        FFI_DEF("sys:slurp-file", slurpFile, 1, 0, false),
        FFI_DEF("sys:dump-string-to-file", dumpStringToFile, 2, 0, false),
        FFI_DEF("sys:directory-list", dirlist, 1, 0, false),
        FFI_DEF("sys:expand-path", pathExpansion, 1, 0, false),
        FFI_DEF("sys:definitions", definitions, 1, 0, false),
        FFI_DEF("sys:find-file", findFile, 1, 0, false),
        FFI_DEF("sys:command", command, 1, 0, false),
        FFI_DEF("sys:command-output", commandOutput, 1, 0, false),
        FFI_DEF("sys:get-env", getEnv, 1, 0, false),
        FFI_DEF("sys:set-env", setEnv, 2, 0, false),
        FFI_DEF("sys:set-default-timeout", setDefaultTimeout, 1, 0, false),
        FFI_DEF("sys:get-default-timeout", getDefaultTimeout, 0, 0, false),
    };
    return defs;
}

}  // namespace extemp::ffi
