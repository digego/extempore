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

#include "SchemeProcess.h"
#include "SchemeREPL.h"
#include "UNIV.h"

#include <iostream>
#include <string>

namespace extemp::ffi {

// ipc stuff

namespace {

// A process in this extempore gets IPC expressions straight onto its task
// queue; one in another extempore (from ipc:connect) through its TCP server.
// Tasks queued before a new process has loaded the runtime wait for it.
bool sendExpr(const std::string& Name, std::string&& Expr) {
    if (auto* process = SchemeProcess::find(Name)) {
        process->createSchemeTask(new std::string(std::move(Expr)), "ipc",
                                  SchemeTask::Type::LOCAL_PROCESS_STRING);
        return true;
    }
    if (auto* repl = SchemeREPL::I(Name)) {
        repl->writeString(std::move(Expr));
        return true;
    }
    log::error("unknown scheme process '{}'", Name);
    return false;
}

pointer newSchemeProcess(s7_scheme* Scheme, pointer Args) {
    const std::string proc_name(argString(Scheme, Args, 1));
    const int port = int(argInt(Scheme, Args, 2));
    SchemeProcess* sp = new SchemeProcess(univ::SHARE_DIR, proc_name, port);
    // A failed start means another process holds the port.
    if (!sp->start()) {
        delete sp;
        return s7_f(Scheme);
    }
    return pair_car(Args);
}

pointer connectToProcess(s7_scheme* Scheme, pointer Args) {
    const std::string host_name(argString(Scheme, Args, 1));
    const std::string proc_name(argString(Scheme, Args, 2));
    const int port = int(argInt(Scheme, Args, 3));
    SchemeREPL* repl = new SchemeREPL(proc_name);
    if (repl->connectToProcessAtHostname(host_name, port)) {
        return s7_t(Scheme);
    }
    delete repl;
    return s7_f(Scheme);
}

pointer allowRemote(s7_scheme* Scheme, pointer Args) {
    SchemeProcess::allowRemote();
    return s7_t(Scheme);
}

// Adds an argument to Expr: an expression which gives the other process a copy
// of Value. An address would mean nothing on another machine, so a pointer by
// itself isn't sent.
bool appendArg(s7_scheme* Scheme, std::string& Expr, pointer Value) {
    if (is_cptr(Value)) {
        ffiPrintError("extempore's IPC mechanism cannot serialise this type (this may also be "
                      "the return type, not just the arguments)");
        return false;
    }
    pointer text = s7_call(Scheme, s7_name_to_value(Scheme, "object->string"),
                           s7_list(Scheme, 2, Value, s7_make_keyword(Scheme, "readable")));
    Expr += ' ';
    Expr.append(s7_string(text), size_t(s7_string_length(text)));
    return true;
}

pointer ipcCall(s7_scheme* Scheme, pointer Args) {
    const std::string name(argString(Scheme, Args, 1));
    std::string expr = std::string("(") + symname(pair_cadr(Args));
    for (Args = pair_cddr(Args); is_pair(Args); Args = pair_cdr(Args)) {
        if (!appendArg(Scheme, expr, pair_car(Args))) {
            return s7_f(Scheme);
        }
    }
    return sendExpr(name, expr + ')') ? s7_t(Scheme) : s7_f(Scheme);
}

pointer ipcDefine(s7_scheme* Scheme, pointer Args) {
    const std::string name(argString(Scheme, Args, 1));
    std::string expr = std::string("(define ") + symname(pair_cadr(Args));
    if (!appendArg(Scheme, expr, pair_caddr(Args))) {
        return s7_f(Scheme);
    }
    return sendExpr(name, expr + ')') ? s7_t(Scheme) : s7_f(Scheme);
}

pointer ipcEval(s7_scheme* Scheme, pointer Args) {
    return sendExpr(argString(Scheme, Args, 1), argString(Scheme, Args, 2)) ? s7_t(Scheme)
                                                                            : s7_f(Scheme);
}

// Priority is a property of a process in this extempore.
SchemeProcess* findLocalProcess(const std::string& Name) {
    auto* process = SchemeProcess::find(Name);
    if (!process) [[unlikely]] {
        log::error("no scheme process '{}' in this extempore", Name);
    }
    return process;
}

pointer ipcSetPriority(s7_scheme* Scheme, pointer Args) {
    auto* process = findLocalProcess(argString(Scheme, Args, 1));
    if (!process) {
        return s7_f(Scheme);
    }
    process->setPriority(argInt(Scheme, Args, 2));
    return s7_t(Scheme);
}

pointer ipcGetPriority(s7_scheme* Scheme, pointer Args) {
    auto* process = findLocalProcess(argString(Scheme, Args, 1));
    if (!process) {
        return s7_f(Scheme);
    }
    return mk_integer(Scheme, process->getPriority());
}

pointer getNameOfCurrentProcess(s7_scheme* Scheme, pointer Args) {
    return mk_string(Scheme, SchemeProcess::I()->getName().c_str());
}

}  // namespace

std::span<const FFIEntry> ipcDefs() {
    static const FFIEntry defs[] = {
        FFI_DEF("ipc:new", newSchemeProcess, 2, 0, false),
        FFI_DEF("ipc:connect", connectToProcess, 3, 0, false),
        FFI_DEF("ipc:allow-remote", allowRemote, 0, 0, false),
        FFI_DEF("ipc:call-async", ipcCall, 2, 0, true),
        FFI_DEF("ipc:define", ipcDefine, 3, 0, false),
        FFI_DEF("ipc:eval-string", ipcEval, 2, 0, false),
        FFI_DEF("ipc:set-priority", ipcSetPriority, 2, 0, false),
        FFI_DEF("ipc:get-priority", ipcGetPriority, 1, 0, false),
        FFI_DEF("ipc:get-process-name", getNameOfCurrentProcess, 0, 0, false),
    };
    return defs;
}

}  // namespace extemp::ffi
