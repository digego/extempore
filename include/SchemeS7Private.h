#pragma once

#include "SchemeS7.h"
#include "s7.h"

#include <atomic>
#include <format>
#include <string>

// An s7 interpreter, and what the runtime keeps about the evaluation which is
// running in it. Each SchemeProcess has one, and its own thread is the only one
// which evaluates in it.
struct Interpreter {
    s7_scheme* sc;

    int retcode = 0;   // 1 when the last evaluation had an error nothing caught
    s7_pointer value;  // what it returned
    uint64_t call_start_time = 0;
    uint64_t call_end_time = 0;
    // steady_clock nanoseconds when the call began, for the time limit in an
    // offline render (see scheme_should_stop)
    int64_t call_wall_start = 0;

    // What a callback in the middle of a task has as its current ports: an
    // empty input port, and the output port there was when the task began.
    s7_pointer no_input;
    s7_pointer task_output;
    s7_int task_output_loc;  // where s7 protects it

    // Stopping an nREPL eval. The task thread numbers the request it runs in
    // running_serial (0 when none); another thread asks for a stop by storing
    // that number in interrupt_serial, which scheme_should_stop checks, so a
    // stop that arrives as one request ends can't land on the next. It records
    // in stop_reason why it abandoned an evaluation.
    std::atomic<uint64_t> interrupt_serial{0};
    uint64_t running_serial = 0;
    enum class StopReason : uint8_t { None, Interrupted, TimeLimit };
    StopReason stop_reason = StopReason::None;

    // The port an nREPL eval binds as the current output port (NreplServer).
    s7_pointer nrepl_port = nullptr;
};

// The time limit of a call which wasn't given one, in samples.
inline constexpr uint64_t DEFAULT_CALL_TIME = uint64_t{44100} * 60;

inline int list_length(s7_scheme* sc, pointer a) {
    return static_cast<int>(s7_list_length(sc, a));
}

// clang-format off
inline pointer pair_cadr(pointer p) { return pair_car(pair_cdr(p)); }
inline pointer pair_cddr(pointer p) { return pair_cdr(pair_cdr(p)); }
inline pointer pair_caddr(pointer p) { return pair_car(pair_cddr(p)); }
inline pointer pair_cdddr(pointer p) { return pair_cdr(pair_cddr(p)); }
inline pointer pair_cadddr(pointer p) { return pair_car(pair_cdddr(p)); }
// clang-format on

// Argument accessors for FFI primitive bodies.  s7 has already checked the
// arity by the time a body runs, so these only check types; a bad type raises
// a Scheme error naming the primitive and the (1-based) argument position
// rather than reading through whatever the cell happens to hold.

[[noreturn]] inline void ffiWrongType(int ArgN, const char* Expected) {
    throw ScmRuntimeError(std::format("argument {} must be {}", ArgN, Expected));
}

inline pointer argAt(s7_scheme* Scheme, pointer Args, int ArgN) {
    pointer p = Args;
    for (int i = 1; i < ArgN && is_pair(p); ++i) {
        p = pair_cdr(p);
    }
    if (!is_pair(p)) {
        throw ScmRuntimeError(std::format("missing argument {}", ArgN));
    }
    return pair_car(p);
}

inline int64_t argInt(s7_scheme* Scheme, pointer Args, int ArgN) {
    pointer p = argAt(Scheme, Args, ArgN);
    if (!is_number(p)) {
        ffiWrongType(ArgN, "a number");
    }
    return ivalue(p);
}

inline double argReal(s7_scheme* Scheme, pointer Args, int ArgN) {
    pointer p = argAt(Scheme, Args, ArgN);
    if (!is_number(p)) {
        ffiWrongType(ArgN, "a number");
    }
    return rvalue(p);
}

// char*, not const char*, to match string_value: s7 strings are mutable and a
// few callers (regex:replace) walk the buffer with strtol.
inline char* argString(s7_scheme* Scheme, pointer Args, int ArgN) {
    pointer p = argAt(Scheme, Args, ArgN);
    if (!is_string(p)) {
        ffiWrongType(ArgN, "a string");
    }
    return string_value(p);
}

// Strings are accepted wherever a cptr is: cptr_value hands back the character
// data, which xtlang relies on for passing strings to native code.
inline void* argCptr(s7_scheme* Scheme, pointer Args, int ArgN) {
    pointer p = argAt(Scheme, Args, ArgN);
    if (!is_cptr_or_str(p)) {
        ffiWrongType(ArgN, "a cptr or string");
    }
    return cptr_value(p);
}
