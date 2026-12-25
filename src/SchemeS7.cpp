#include "SchemeFFIRegistry.h"
#include "SchemeS7Private.h"
#include <atomic>
#include <chrono>
#include <format>
#include <string>

namespace {

s7_pointer lenient_string_ref(s7_scheme* sc, s7_pointer args) {
    s7_pointer s = s7_car(args);
    if (!s7_is_string(s)) {
        return s7_wrong_type_arg_error(sc, "string-ref", 1, s, "a string");
    }
    s7_pointer idx_p = s7_cadr(args);
    if (!s7_is_integer(idx_p)) {
        return s7_wrong_type_arg_error(sc, "string-ref", 2, idx_p, "an integer");
    }
    const s7_int idx = s7_integer(idx_p);
    const s7_int len = s7_string_length(s);
    if (idx < 0 || idx >= len) {
        return s7_make_character(sc, 0);
    }
    return s7_make_character(sc, static_cast<uint8_t>(s7_string(s)[idx]));
}

int64_t steady_nanoseconds() {
    return std::chrono::duration_cast<std::chrono::nanoseconds>(
               std::chrono::steady_clock::now().time_since_epoch())
        .count();
}

// Every evaluation's time limit starts here.
void set_call_times(Interpreter* sc, uint64_t start_time, uint64_t end_time) {
    sc->call_start_time = start_time;
    sc->call_end_time = end_time;
    if (extemp::univ::MODE == extemp::univ::Mode::Render) [[unlikely]] {
        sc->call_wall_start = steady_nanoseconds();
    }
}

// An error nothing caught: logged, which also gives a run that has an exit
// status (extempore exec, extempore render) status 1.
void report_uncaught_error(const char* message) {
    extemp::log::emit(extemp::log::Level::Error, {}, message);
}

}  // namespace

bool scheme_should_stop(Interpreter* sc) {
    if (sc->running_serial != 0 &&
        sc->interrupt_serial.load(std::memory_order_relaxed) == sc->running_serial) {
        sc->stop_reason = Interpreter::StopReason::Interrupted;
        return true;
    }
    uint64_t now = extemp::univ::TIME;
    if (extemp::univ::MODE == extemp::univ::Mode::Render) [[unlikely]] {
        // An offline render holds audio time still while a task runs, so the
        // limit is counted in wall time from the start of the call.
        const double elapsed = double(steady_nanoseconds() - sc->call_wall_start) / 1e9;
        now = sc->call_start_time + uint64_t(elapsed * extemp::univ::SAMPLE_RATE);
    }
    if (sc->call_end_time > 0 && now > sc->call_end_time) {
        // s7 abandons the evaluation without raising an error, so say so here.
        extemp::log::error("evaluation stopped at its time limit ({} ms over)",
                           (now - sc->call_end_time) * 1000 / extemp::univ::SAMPLE_RATE);
        sc->stop_reason = Interpreter::StopReason::TimeLimit;
        return true;
    }
    return false;
}

Interpreter* scheme_init_new() {
    auto* sc = new Interpreter{};
    sc->sc = s7_init();
    sc->value = s7_nil(sc->sc);

    // The current input port is an empty one, not stdin. Nothing in Extempore
    // reads code from stdin, but *sys:toplevel-continuation* (which sys:sleep
    // and the IPC calls escape through) was captured while runtime/scheme.xtm
    // was loading, so invoking it has s7 read that load's next form from the
    // current input port. From stdin that returns at once when stdin is at its
    // end and blocks for ever when it is a terminal or an idle pipe.
    // (*stdin* itself is still there for code which asks for it by name.)
    sc->no_input = s7_open_input_string(sc->sc, "");
    s7_gc_protect(sc->sc, sc->no_input);
    s7_set_current_input_port(sc->sc, sc->no_input);
    sc->task_output = s7_current_output_port(sc->sc);
    sc->task_output_loc = s7_gc_protect(sc->sc, sc->task_output);

    if (extemp::univ::SEEDED) {
        // s7's own generator (Scheme's random is xtlang's, see EXTLLVM.cpp),
        // a different stream for each interpreter
        static std::atomic<uint64_t> made{0};
        s7_set_default_random_state(sc->sc, s7_int(extemp::univ::SEED + made.fetch_add(1)),
                                    1675393560);
    }

    // every evaluation sets a port of its own (eval_with_error_trap)
    s7_pointer no_errors = s7_open_output_string(sc->sc);
    s7_gc_protect(sc->sc, no_errors);
    s7_set_current_error_port(sc->sc, no_errors);

    // TinyScheme compatibility shims

    // string-ref: return #\nul for out-of-bounds (TinyScheme was lenient)
    s7_define_function(sc->sc, "string-ref", lenient_string_ref, 2, 0, false,
                       "(string-ref str i) returns str[i], #\\nul if out of bounds");

    // string->atom and atom->string
    s7_eval_c_string(sc->sc, "(define (string->atom s) (with-input-from-string s read))");
    s7_eval_c_string(sc->sc, "(define (atom->string x) (object->string x))");

    // current-environment -> curlet, interaction-environment -> rootlet
    s7_eval_c_string(sc->sc, "(define current-environment curlet)");
    s7_eval_c_string(sc->sc, "(define interaction-environment rootlet)");

    // get-closure-code -> procedure-source, get-closure-env -> funclet
    s7_eval_c_string(sc->sc, "(define get-closure-code procedure-source)");
    s7_eval_c_string(sc->sc, "(define get-closure-env funclet)");

    // closure? -> procedure?
    s7_eval_c_string(sc->sc, "(define closure? procedure?)");

    // cptr? -> c-pointer? (TinyScheme predicate)
    s7_eval_c_string(sc->sc, "(define cptr? c-pointer?)");

    // make-closure (best-effort: create a new lambda with given body and env)
    s7_eval_c_string(sc->sc, "(define (make-closure code env) code)");

    // set-input-port and set-output-port
    s7_eval_c_string(sc->sc, "(define set-input-port set-current-input-port)");
    s7_eval_c_string(sc->sc, "(define set-output-port set-current-output-port)");

    // list* (like cons* - creates list with last arg as tail)
    s7_eval_c_string(sc->sc, "(define (list* . args)"
                             "  (if (null? (cdr args)) (car args)"
                             "      (cons (car args) (apply list* (cdr args)))))");

    // Override list? to match R5RS (s7's list? returns #t for dotted pairs)
    s7_eval_c_string(sc->sc, "(define (list? x)"
                             "  (or (null? x)"
                             "      (and (pair? x)"
                             "           (let loop ((slow x) (fast (cdr x)))"
                             "             (cond ((null? fast) #t)"
                             "                   ((not (pair? fast)) #f)"
                             "                   ((null? (cdr fast)) #t)"
                             "                   ((not (pair? (cdr fast))) #f)"
                             "                   ((eq? slow fast) #f)"
                             "                   (else (loop (cdr slow) (cddr fast))))))))");

    // println (if not already defined)
    s7_eval_c_string(sc->sc, "(unless (defined? 'println)"
                             "  (define (println . args)"
                             "    (for-each display args)"
                             "    (newline)))");

    // gensym: s7's gensym returns {gensym}-N with curly braces, which are
    // invalid in LLVM IR identifiers. Override with clean alphanumeric names.
    s7_eval_c_string(
        sc->sc,
        "(let ((counter 0))"
        "  (set! gensym"
        "    (lambda args"
        "      (let ((prefix (if (pair? args) (car args) \"gensym\")))"
        "        (set! counter (+ counter 1))"
        "        (string->symbol (string-append prefix \"_\" (number->string counter)))))))");

    // open-input-file: s7 throws an error when the file doesn't exist,
    // but TinyScheme returned #f. Extempore code relies on the #f behavior.
    s7_eval_c_string(sc->sc, "(let ((s7-open-input-file open-input-file))"
                             "  (set! open-input-file"
                             "    (lambda (path . mode)"
                             "      (catch #t"
                             "        (lambda () (apply s7-open-input-file path mode))"
                             "        (lambda (type info) #f)))))");

    // print-length: s7's writer elides list/vector elements past
    // (*s7* 'print-length) --- 40 by default --- replacing the tail with a
    // literal "...". TinyScheme never truncated, and extempore uses `write`
    // to serialise data it later reads back (instrument presets, the AOT
    // cache), where an elided tail is silent corruption. Raise the limit to
    // s7's own no-truncation value; console truncation of error forms is
    // handled explicitly in runtime/init.xtm.
    s7_eval_c_string(sc->sc, "(set! (*s7* 'print-length) 1048576)");

    // file-exists?: not built into s7, was defined in TinyScheme
    s7_eval_c_string(sc->sc, "(define (file-exists? path)"
                             "  (let ((port (open-input-file path)))"
                             "    (if port (begin (close-input-port port) #t) #f)))");

    return sc;
}

void scheme_deinit(Interpreter* sc) {
    s7_free(sc->sc);
    delete sc;
}

void scheme_note_ports(Interpreter* sc) {
    s7_pointer output = s7_current_output_port(sc->sc);
    if (output != sc->task_output) {
        sc->task_output = output;
        s7_gc_protect_via_location(sc->sc, output, sc->task_output_loc);
    }
}

void scheme_use_noted_ports(Interpreter* sc) {
    s7_set_current_input_port(sc->sc, sc->no_input);
    s7_set_current_output_port(sc->sc, sc->task_output);
}

namespace {

// Evaluate a string of top-level forms sent for interactive evaluation.
//
// Prefer the Scheme-side sys:eval-string (runtime/init.xtm), which reads and
// evaluates each form inside a catch so an uncaught error unwinds the s7 stack
// cleanly. s7_load_c_string does NOT: on an error long-jump it skips
// OP_ERROR_QUIT, so the stack is left un-unwound and leaks frames. Those frames
// then accumulate in every later error's stacktrace across an editor session.
//
// Fall back to s7_load_c_string during early boot, before init.xtm has defined
// sys:eval-string.
s7_pointer eval_source(s7_scheme* s7, const char* str, s7_int len) {
    s7_pointer eval_string = s7_name_to_value(s7, "sys:eval-string");
    if (s7_is_procedure(eval_string)) {
        return s7_call(s7, eval_string, s7_list(s7, 1, s7_make_string_with_length(s7, str, len)));
    }
    return s7_load_c_string(s7, str, len);
}

// Apply a scheduled callback (temporal recursion, OSC handlers, ...).
//
// Prefer the Scheme-side sys:apply-top-level (runtime/init.xtm), which applies
// the closure inside a catch. A bare s7_call leaks the s7 stack after an
// uncaught error for the same reason s7_load_c_string does (the error long-jump
// skips OP_ERROR_QUIT) --- and a callback that errors every firing is a common
// case, so the leak (and its accumulating stacktrace) grows fast. Fall back to
// s7_call during early boot, before init.xtm has defined the wrapper.
s7_pointer apply_source(s7_scheme* s7, s7_pointer func, s7_pointer args) {
    s7_pointer apply_fn = s7_name_to_value(s7, "sys:apply-top-level");
    if (s7_is_procedure(apply_fn)) {
        return s7_call(s7, apply_fn, s7_list(s7, 2, func, args));
    }
    return s7_call(s7, func, args);
}

// Call Eval, which evaluates something and returns its value, and log an error
// it reports. s7 writes one to the current error port. The input port is put
// back too: s7 leaves stdin in its place when it stops an evaluation (at the
// time limit, or for an interrupt), and the next sys:sleep would read from it
// (see scheme_init_new).
template <class Fn> void eval_with_error_trap(Interpreter* sc, Fn Eval) {
    sc->retcode = 0;

    s7_pointer input_port = s7_current_input_port(sc->sc);
    s7_pointer old_port = s7_current_error_port(sc->sc);
    s7_pointer err_port = s7_open_output_string(sc->sc);
    const s7_int gc_loc = s7_gc_protect(sc->sc, err_port);
    s7_set_current_error_port(sc->sc, err_port);

    s7_pointer result = Eval();

    const char* errmsg = s7_get_output_string(sc->sc, err_port);
    if (errmsg && errmsg[0] != '\0') {
        sc->retcode = 1;
        report_uncaught_error(errmsg);
    }

    s7_set_current_error_port(sc->sc, old_port);
    s7_set_current_input_port(sc->sc, input_port);
    s7_gc_unprotect_at(sc->sc, gc_loc);

    sc->value = result ? result : s7_nil(sc->sc);
}

void eval_with_error_trap(Interpreter* sc, const char* str) {
    eval_with_error_trap(sc, [&] { return eval_source(sc->sc, str, s7_int(strlen(str))); });
}

}  // namespace

void scheme_load_file(Interpreter* sc, FILE* fin) {
    if (!fin)
        return;

    std::string content;
    char buf[4096];
    size_t n;
    while ((n = fread(buf, 1, sizeof(buf), fin)) > 0) {
        content.append(buf, n);
    }
    fclose(fin);

    const uint64_t now = extemp::univ::TIME;
    set_call_times(sc, now, now + DEFAULT_CALL_TIME * 10);

    // File loads stay on s7_load_c_string: it interleaves read and eval with
    // the file as the current input port, so error reports carry the line
    // number within the file, and a load aborts at the first error. (The
    // stacktrace-accumulation bug that eval_source avoids is invisible here
    // anyway --- sys:report-error, used for editor evals, prints no stacktrace.)
    eval_with_error_trap(
        sc, [&] { return s7_load_c_string(sc->sc, content.c_str(), s7_int(content.size())); });
}

void scheme_load_string(Interpreter* sc, const char* cmd, uint64_t start_time, uint64_t end_time) {
    set_call_times(sc, start_time, end_time);

    eval_with_error_trap(sc, cmd);
}

void scheme_call(Interpreter* sc, pointer func, pointer args, uint64_t start_time,
                 uint64_t call_duration) {
    set_call_times(sc, start_time, start_time + call_duration);
    eval_with_error_trap(sc, [&] { return apply_source(sc->sc, func, args); });
}

pointer cons(s7_scheme* sc, pointer a, pointer b) {
    return s7_cons(sc, a, b);
}

pointer mk_integer(s7_scheme* sc, long long num) {
    return s7_make_integer(sc, num);
}
pointer mk_i64(s7_scheme* sc, long long num) {
    return s7_make_integer(sc, num);
}
pointer mk_i32(s7_scheme* sc, int num) {
    return s7_make_integer(sc, num);
}
pointer mk_i16(s7_scheme* sc, short num) {
    return s7_make_integer(sc, num);
}
pointer mk_i8(s7_scheme* sc, char num) {
    return s7_make_integer(sc, num);
}
pointer mk_i1(s7_scheme* sc, bool num) {
    return s7_make_integer(sc, num ? 1 : 0);
}
pointer mk_real(s7_scheme* sc, double num) {
    return s7_make_real(sc, num);
}
pointer mk_double(s7_scheme* sc, double num) {
    return s7_make_real(sc, num);
}
pointer mk_float(s7_scheme* sc, float num) {
    return s7_make_real(sc, static_cast<double>(num));
}

pointer mk_rational(s7_scheme* sc, long long n, long long d) {
    return s7_make_ratio(sc, n, d);
}

pointer mk_symbol(s7_scheme* sc, const char* name) {
    return s7_make_symbol(sc, name);
}

pointer mk_string(s7_scheme* sc, const char* str) {
    return s7_make_string(sc, str);
}

pointer mk_counted_string(s7_scheme* sc, const char* str, int len) {
    return s7_make_string_with_length(sc, str, len);
}

pointer extemp::ffi::callPrimitive(s7_scheme* sc, pointer Args, s7_function Body,
                                   const char* Name) {
    s7_pointer type = nullptr;
    s7_pointer info = nullptr;
    const auto describe = [&](const char* Type, const char* What) {
        type = s7_make_symbol(sc, Type);
        info = s7_list(sc, 1, s7_make_string(sc, std::format("{}: {}", Name, What).c_str()));
    };
    try {
        return Body(sc, Args);
    } catch (const ScmRuntimeError& e) {
        describe("wrong-type-arg", e.what());
    } catch (const std::exception& e) {
        describe("c-error", e.what());
    } catch (...) {
        describe("c-error", "unknown C++ exception");
    }
    // s7_error long-jumps, so it has to run outside the handler: jumping out of
    // a catch block skips __cxa_end_catch and leaks the in-flight exception.
    return s7_error(sc, type, info);
}

pointer mk_cptr(s7_scheme* sc, void* p) {
    return s7_make_c_pointer(sc, p);
}

pointer vector_elem(pointer vec, int ielem) {
    return s7_vector_elements(vec)[ielem];
}

long long vector_length(pointer vec) {
    return s7_vector_length(vec);
}

int is_string(pointer p) {
    return s7_is_string(p);
}
int is_number(pointer p) {
    return s7_is_number(p);
}
int is_symbol(pointer p) {
    return s7_is_symbol(p);
}
int is_pair(pointer p) {
    return s7_is_pair(p);
}
int is_vector(pointer p) {
    return s7_is_vector(p);
}
int is_character(pointer p) {
    return s7_is_character(p);
}
int is_cptr(pointer p) {
    return s7_is_c_pointer(p);
}
int is_cptr_or_str(pointer p) {
    return s7_is_c_pointer(p) || s7_is_string(p);
}
int is_environment(pointer p) {
    return s7_is_let(p);
}
int is_integer(pointer p) {
    return s7_is_integer(p);
}
int is_real(pointer p) {
    return s7_is_number(p);
}
int is_rational(pointer p) {
    return s7_is_ratio(p);
}

int is_proc(pointer p) {
    return s7_is_procedure(p) && !s7_is_c_pointer(p);
}
int is_foreign(pointer p) {
    return s7_is_function(p);
}

int is_closure(pointer p) {
    return s7_is_procedure(p) && !s7_is_function(p) && !s7_is_c_pointer(p);
}

pointer pair_car(pointer p) {
    return s7_car(p);
}
pointer pair_cdr(pointer p) {
    return s7_cdr(p);
}

int64_t ivalue(pointer p) {
    if (s7_is_integer(p))
        return s7_integer(p);
    if (s7_is_real(p))
        return static_cast<int64_t>(s7_real(p));
    if (s7_is_ratio(p))
        return s7_numerator(p) / s7_denominator(p);
    return 0;
}

double rvalue(pointer p) {
    if (s7_is_real(p) && !s7_is_ratio(p) && !s7_is_integer(p))
        return s7_real(p);
    if (s7_is_integer(p))
        return static_cast<double>(s7_integer(p));
    if (s7_is_ratio(p))
        return static_cast<double>(s7_numerator(p)) / s7_denominator(p);
    if (s7_is_number(p))
        return s7_real(p);
    return 0.0;
}

int64_t i64value(pointer p) {
    return ivalue(p);
}
int32_t i32value(pointer p) {
    return static_cast<int32_t>(ivalue(p));
}
int16_t i16value(pointer p) {
    return static_cast<int16_t>(ivalue(p));
}
int8_t i8value(pointer p) {
    return static_cast<int8_t>(ivalue(p));
}
bool i1value(s7_scheme* sc, pointer p) {
    return p == s7_t(sc);
}
double r64value(pointer p) {
    return rvalue(p);
}
float r32value(pointer p) {
    return static_cast<float>(rvalue(p));
}
long long charvalue(pointer p) {
    return s7_character(p);
}

char* string_value(pointer p) {
    if (!s7_is_string(p)) [[unlikely]] {
        throw ScmRuntimeError("Attempting to return a string from a non-string obj");
    }
    return const_cast<char*>(s7_string(p));
}

char* symname(pointer p) {
    return const_cast<char*>(s7_symbol_name(p));
}

void* cptr_value(pointer p) {
    if (s7_is_string(p))
        return const_cast<char*>(s7_string(p));
    return s7_c_pointer(p);
}

pointer list_ref(s7_scheme* sc, int pos, pointer a) {
    return s7_list_ref(sc, a, pos);
}
