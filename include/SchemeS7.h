#pragma once

#include <cstdio>
#include <cstring>
#include <cstdint>
#include <exception>
#include <string>
#include <utility>

#include "UNIV.h"
#include "s7.h"

extern "C" {

// pointer is already typedef'd in UNIV.h as s7_cell* which matches s7_pointer
typedef pointer (*foreign_func)(struct scheme*, pointer);

struct scheme;

scheme* scheme_init_new();
void scheme_enable_stops(scheme* sc);
void scheme_deinit(scheme* sc);
void scheme_note_ports(scheme* sc);       // as a task begins
void scheme_use_noted_ports(scheme* sc);  // for a callback in the middle of it
void scheme_load_file(scheme* sc, FILE* fin);
void scheme_load_string(scheme* sc, const char* cmd, uint64_t start_time, uint64_t end_time);
void scheme_call(scheme* sc, pointer func, pointer args, uint64_t start_time,
                 uint64_t call_duration);
void scheme_define(scheme* sc, pointer env, pointer symbol, pointer value);

pointer reverse(scheme* sc, pointer a);
pointer reverse_in_place(scheme* sc, pointer term, pointer list);

EXPORT char* string_value(pointer p);
EXPORT pointer list_ref(scheme* sc, int pos, pointer a);

EXPORT pointer mk_integer(scheme* sc, long long num);
EXPORT pointer mk_i64(scheme* sc, long long num);
EXPORT pointer mk_i32(scheme* sc, int num);
EXPORT pointer mk_i16(scheme* sc, short num);
EXPORT pointer mk_i8(scheme* sc, char num);
EXPORT pointer mk_i1(scheme* sc, bool num);
EXPORT pointer mk_real(scheme* sc, double num);
EXPORT pointer mk_double(scheme* sc, double num);
EXPORT pointer mk_float(scheme* sc, float num);

EXPORT pointer mk_rational(scheme* sc, long long n, long long d);
EXPORT pointer mk_symbol(scheme* sc, const char* name);
EXPORT pointer mk_string(scheme* sc, const char* str);
EXPORT pointer mk_counted_string(scheme* sc, const char* str, int len);
EXPORT pointer mk_foreign_func(scheme* sc, foreign_func f);
// As mk_foreign_func, but for a function bound at runtime under a known name
// (mk-ff).  Re-registering the same name reuses its dispatch slot, so a long
// session of bind-func redefinitions does not exhaust the table.
EXPORT pointer mk_foreign_func_named(scheme* sc, foreign_func f, const char* name);
// Record the name and arity of an FFI primitive and return f unchanged, so
// the FFI_DEF entries in src/ffi/*.inc declare both in one place.  Registering
// the same function twice is harmless.
EXPORT foreign_func ffi_def(const char* name, foreign_func f, int required, int optional,
                            bool rest);
// Name of the FFI primitive running on this thread, for error messages raised
// from a primitive body ("#<foreign>" outside one).
EXPORT const char* ffi_current_name();
EXPORT pointer mk_cptr(scheme* sc, void* p);

pointer cons(scheme* sc, pointer a, pointer b);

EXPORT int is_number(pointer p);
EXPORT double r64value(pointer p);
EXPORT float r32value(pointer p);
EXPORT int is_rational(pointer p);
EXPORT int is_character(pointer p);
EXPORT long long charvalue(pointer p);
EXPORT int is_vector(pointer p);
long long vector_length(pointer vec);
pointer vector_elem(pointer vec, int ielem);

pointer pair_car(pointer p);
pointer pair_cdr(pointer p);

EXPORT int is_symbol(pointer p);
EXPORT char* symname(pointer p);

EXPORT int is_string(pointer p);
EXPORT int is_proc(pointer p);
EXPORT int is_foreign(pointer p);
EXPORT void* cptr_value(pointer p);
EXPORT int is_closure(pointer p);

EXPORT int is_environment(pointer p);

EXPORT int is_pair(pointer p);
EXPORT int is_integer(pointer p);
EXPORT int is_real(pointer p);
EXPORT int is_cptr(pointer p);
EXPORT int is_cptr_or_str(pointer p);

int64_t ivalue(pointer p);
double rvalue(pointer p);

EXPORT int64_t i64value(pointer p);
EXPORT int32_t i32value(pointer p);
EXPORT int16_t i16value(pointer p);
EXPORT int8_t i8value(pointer p);
EXPORT bool i1value(scheme* sc, pointer p);

}  // extern "C"

// Thrown from an FFI primitive body; the trampoline in SchemeS7.cpp turns it
// into a Scheme error.  The message is owned so it can be built at the throw
// site (e.g. by the argument accessors, which name the primitive).
class ScmRuntimeError : public std::exception {
  public:
    ScmRuntimeError(std::string _msg, pointer _p) : msg(std::move(_msg)), p(_p) {}
    const char* what() const noexcept override {
        return msg.c_str();
    }
    std::string msg;
    pointer p;
};
