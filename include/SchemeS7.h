#pragma once

#include <cstdio>
#include <cstring>
#include <cstdint>
#include <stdexcept>

#include "UNIV.h"
#include "s7.h"

extern "C" {

struct Interpreter;  // SchemeS7Private.h

Interpreter* scheme_init_new();
void scheme_deinit(Interpreter* sc);
// Whether to abandon the running evaluation: it was interrupted, or its time
// is up.
bool scheme_should_stop(Interpreter* sc);
void scheme_note_ports(Interpreter* sc);       // as a task begins
void scheme_use_noted_ports(Interpreter* sc);  // for a callback in the middle of it
void scheme_load_file(Interpreter* sc, FILE* fin);
void scheme_load_string(Interpreter* sc, const char* cmd, uint64_t start_time, uint64_t end_time);
void scheme_call(Interpreter* sc, pointer func, pointer args, uint64_t start_time,
                 uint64_t call_duration);

EXPORT char* string_value(pointer p);
EXPORT pointer list_ref(s7_scheme* sc, int pos, pointer a);

EXPORT pointer mk_integer(s7_scheme* sc, long long num);
EXPORT pointer mk_i64(s7_scheme* sc, long long num);
EXPORT pointer mk_i32(s7_scheme* sc, int num);
EXPORT pointer mk_i16(s7_scheme* sc, short num);
EXPORT pointer mk_i8(s7_scheme* sc, char num);
EXPORT pointer mk_i1(s7_scheme* sc, bool num);
EXPORT pointer mk_real(s7_scheme* sc, double num);
EXPORT pointer mk_double(s7_scheme* sc, double num);
EXPORT pointer mk_float(s7_scheme* sc, float num);

EXPORT pointer mk_rational(s7_scheme* sc, long long n, long long d);
EXPORT pointer mk_symbol(s7_scheme* sc, const char* name);
EXPORT pointer mk_string(s7_scheme* sc, const char* str);
EXPORT pointer mk_counted_string(s7_scheme* sc, const char* str, int len);
EXPORT pointer mk_cptr(s7_scheme* sc, void* p);

pointer cons(s7_scheme* sc, pointer a, pointer b);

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
EXPORT bool i1value(s7_scheme* sc, pointer p);

}  // extern "C"

// Thrown by a primitive which was given something it can't use. callPrimitive
// (SchemeFFIRegistry.h) makes a wrong-type-arg error of it, and puts the
// primitive's name in front of the message.
struct ScmRuntimeError : std::runtime_error {
    using std::runtime_error::runtime_error;
};
