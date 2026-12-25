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

///////////////////
// LLVM includes //
///////////////////

// must be included before anything which pulls in <Windows.h>
#include "llvm/ADT/StringExtras.h"
#include "llvm/AsmParser/Parser.h"
#include "llvm/Bitcode/BitcodeWriter.h"

#include "llvm/ExecutionEngine/Orc/LLJIT.h"

#include "llvm/Passes/PassBuilder.h"
#include "llvm/Passes/OptimizationLevel.h"

#include "llvm/IR/CallingConv.h"
#include "llvm/IR/DataLayout.h"
#include "llvm/IR/DerivedTypes.h"
#include "llvm/IR/LLVMContext.h"
#include "llvm/IR/Module.h"
#include "llvm/IR/Verifier.h"
#include "llvm/Support/Error.h"
#include "llvm/Support/FileSystem.h"
#include "llvm/Support/SourceMgr.h"
#include "llvm/Support/raw_ostream.h"
#include "llvm/Support/xxhash.h"
#include "llvm/TargetParser/Triple.h"
#include "llvm/Transforms/IPO/StripDeadPrototypes.h"
#include "llvm/Transforms/Utils/Cloning.h"
#ifdef EXTEMPORE_ASAN
#include "llvm/Support/CommandLine.h"
#include "llvm/Transforms/Instrumentation/AddressSanitizer.h"
#endif

#include "SchemeFFIRegistry.h"

#include "CompileThread.h"
#include "EXTLLVM.h"
#include "IRPreamble.h"
#include "EXTRegex.h"
#include "SchemeProcess.h"
#include "UNIV.h"
#include "ext/FileUtil.h"

#include <algorithm>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <filesystem>
#include <format>
#include <fstream>
#include <iostream>
#include <memory>
#include <mutex>
#include <optional>
#include <string>
#include <system_error>
#include <unordered_map>
#include <vector>

// UNIV.h supplies <Windows.h> (behind WIN32_LEAN_AND_MEAN) for GetProcAddress;
// the POSIX build needs dlfcn itself.
#ifndef _WIN32
#include <dlfcn.h>
#endif

namespace extemp::ffi {

namespace {

struct CompileOptions {
    bool optimize = jit::OPTIMIZE_COMPILES;
    bool verify = jit::VERIFY_COMPILES;
    int level = jit::OPTIMIZATION_LEVEL;
    std::string codeFile;  // where the AOT cache keeps the machine code
};

llvm::Module* jitCompile(const std::string& String, const CompileOptions& Options);
void optimise(llvm::Module& M, const CompileOptions& Options);
std::unique_ptr<llvm::Module> optimised(const llvm::Module& M, const CompileOptions& Options);

// The compiled modules and their types all belong to one LLVM context, which
// the compile thread could be using. A primitive which reads them is registered
// as locked<primitive>, unless it has to wait for that thread: then it takes
// the lock itself, for less than all of its work.
template <s7_function Primitive> pointer locked(s7_scheme* Scheme, pointer Args) {
    return jit::getThreadSafeContext().withContextDo(
        [&](llvm::LLVMContext*) { return Primitive(Scheme, Args); });
}

// The address of a compiled function. The first time one of a module's is
// wanted is when LLVM links its machine code.
uint64_t functionAddress(s7_scheme* Scheme, const std::string& Name) {
    uint64_t address = 0;
    jit::offThread(*SchemeProcess::I(), [&] { address = jit::getFunctionAddress(Name); });
    return address;
}

std::string formatLLVMType(llvm::Type* Type) {
    if (auto* ST = llvm::dyn_cast<llvm::StructType>(Type)) {
        if (ST->hasName()) {
            const llvm::StringRef name = ST->getName();
            const auto dotPos = name.rfind('.');
            if (dotPos != llvm::StringRef::npos) {
                const llvm::StringRef suffix = name.substr(dotPos + 1);
                const bool isNumericSuffix =
                    !suffix.empty() && std::ranges::all_of(suffix, ::isdigit);
                if (isNumericSuffix) {
                    return "%" + name.substr(0, dotPos).str();
                }
            }
            return "%" + name.str();
        }
    }
    std::string result;
    llvm::raw_string_ostream ss(result);
    Type->print(ss);
    return ss.str();
}

// The IR preamble (see IRPreamble.h): what each compile may need to reference
// from earlier compiles and from runtime/bitcode.ll. A compile is prepended
// with just the entries its IR transitively references, so parsing cost
// scales with the IR being compiled rather than with everything compiled
// before it.
ir_preamble::Entries sPreamble;
std::mutex sPreambleMutex;
bool sRuntimeHelpersLoaded = false;

pointer optimizeCompiles(s7_scheme* Scheme, pointer Args) {
    jit::OPTIMIZE_COMPILES = (argAt(Scheme, Args, 1) == s7_t(Scheme));
    return s7_t(Scheme);
}

pointer optimizationLevel(s7_scheme* Scheme, pointer Args) {
    if (Args == s7_nil(Scheme)) {
        return mk_integer(Scheme, jit::OPTIMIZATION_LEVEL);
    }
    // Set optimization level (0-3)
    int level = int(argInt(Scheme, Args, 1));
    if (level < 0)
        level = 0;
    if (level > 3)
        level = 3;
    jit::OPTIMIZATION_LEVEL = level;
    return mk_integer(Scheme, level);
}

#ifdef EXTEMPORE_ASAN
// In an ASan build the JIT-compiled xtlang is instrumented as well, so its
// loads and stores are checked against the same shadow memory as the C++
// runtime. No module constructor runs, so globals can't be registered with
// the runtime: leave them uninstrumented.
void instrumentForASan(llvm::Module& M) {
    static const bool globalsOff = [] {
        auto& opts = llvm::cl::getRegisteredOptions();
        static_cast<llvm::cl::opt<bool>*>(opts["asan-globals"])->setValue(false);
        return true;
    }();
    (void)globalsOff;

    for (auto& F : M) {
        if (!F.isDeclaration()) {
            F.addFnAttr(llvm::Attribute::SanitizeAddress);
        }
    }

    llvm::LoopAnalysisManager LAM;
    llvm::FunctionAnalysisManager FAM;
    llvm::CGSCCAnalysisManager CGAM;
    llvm::ModuleAnalysisManager MAM;
    llvm::PassBuilder PB;
    PB.registerModuleAnalyses(MAM);
    PB.registerCGSCCAnalyses(CGAM);
    PB.registerFunctionAnalyses(FAM);
    PB.registerLoopAnalyses(LAM);
    PB.crossRegisterProxies(LAM, FAM, CGAM, MAM);

    llvm::ModulePassManager MPM;
    MPM.addPass(llvm::AddressSanitizerPass(llvm::AddressSanitizerOptions{},
                                           /*UseGlobalGC=*/false, /*UseOdrIndicator=*/false,
                                           llvm::AsanDtorKind::None, llvm::AsanCtorKind::None));
    MPM.run(M, MAM);
}
#endif

// (llvm:jit-compile-ir-string IR [CODE-FILE])
pointer jitCompileIRString(s7_scheme* Scheme, pointer Args) {
    const std::string ir(argString(Scheme, Args, 1));
    CompileOptions options;
    if (list_length(Scheme, Args) > 1) {
        options.codeFile = argString(Scheme, Args, 2);
    }
    llvm::Module* modulePtr = nullptr;
    jit::offThread(*SchemeProcess::I(), [&] { modulePtr = jitCompile(ir, options); });
    if (!modulePtr) {
        return s7_f(Scheme);
    }
    return mk_cptr(Scheme, modulePtr);
}

pointer ff_set_name(s7_scheme* Scheme, pointer Args) {
    pointer x = argAt(Scheme, Args, 1);
    // In the s7 adapter, foreign functions don't expose their raw function pointer.
    // This is a no-op for now — ff_set_name/ff_get_name are used for debugging only.
    (void)x;
    return s7_t(Scheme);
}

pointer ff_get_name(s7_scheme* Scheme, pointer Args) {
    pointer x = argAt(Scheme, Args, 1);
    // Return the s7 function name if available
    if (s7_is_function(x)) {
        char* name = s7_object_to_c_string(Scheme, x);
        pointer result = mk_string(Scheme, name ? name : "#<unknown>");
        free(name);
        return result;
    }
    return mk_string(Scheme, "#<unknown>");
}

pointer get_function(s7_scheme* Scheme, pointer Args) {
    auto func(extemp::jit::getFunction(argString(Scheme, Args, 1)));
    if (!func) {
        return s7_f(Scheme);
    }
    return mk_cptr(Scheme, const_cast<llvm::Function*>(func));
}

pointer get_globalvar(s7_scheme* Scheme, pointer Args) {
    auto var(extemp::jit::getGlobalVariable(argString(Scheme, Args, 1)));
    if (!var) {
        return s7_f(Scheme);
    }
    return mk_cptr(Scheme, const_cast<llvm::GlobalVariable*>(var));
}

// The alloc size (the array stride, tail padding included) of an LLVM type
// string, measured with the JIT's DataLayout: the layout every compiled module
// gets.  The string must be self-contained: a %named type would parse as a
// fresh opaque struct, so the caller expands named types first.
pointer get_type_size(s7_scheme* Scheme, pointer Args) {
    const char* type_str = argString(Scheme, Args, 1);
    long size = -1;
    jit::getThreadSafeContext().withContextDo([&](llvm::LLVMContext* ctx) {
        const llvm::Module scratch("xtm_type_size", *ctx);
        llvm::SMDiagnostic err;
        auto type(llvm::parseType(type_str, err, scratch));
        if (!type || !type->isSized()) {
            return;
        }
        size = jit::JIT->getDataLayout().getTypeAllocSize(type).getFixedValue();
    });
    if (size < 0) {
        return s7_f(Scheme);
    }
    return mk_integer(Scheme, size);
}

llvm::StructType* getNamedType(const char* name) {
    llvm::StructType* result = nullptr;
    jit::getThreadSafeContext().withContextDo(
        [&](llvm::LLVMContext* ctx) { result = llvm::StructType::getTypeByName(*ctx, name); });
    return result;
}

pointer get_named_struct_size(s7_scheme* Scheme, pointer Args) {
    auto type(getNamedType(argString(Scheme, Args, 1)));
    if (!type) {
        return s7_f(Scheme);
    }
    auto& DL = jit::JIT->getDataLayout();
    const long size = DL.getStructLayout(type)->getSizeInBytes();
    return mk_integer(Scheme, size);
}

pointer get_function_args(s7_scheme* Scheme, pointer Args) {
    auto func(extemp::jit::getFunction(argString(Scheme, Args, 1)));
    if (!func) {
        return s7_f(Scheme);
    }
    std::vector<llvm::Type*> types{func->getReturnType()};
    const auto params = func->getFunctionType()->params();
    types.insert(types.end(), params.begin(), params.end());
    return makeList(Scheme, types, [&](llvm::Type* type) {
        return mk_string(Scheme, formatLLVMType(type).c_str());
    });
}

pointer get_function_varargs(s7_scheme* Scheme, pointer Args) {
    auto func(extemp::jit::getFunction(argString(Scheme, Args, 1)));
    return (func && func->isVarArg()) ? s7_t(Scheme) : s7_f(Scheme);
}

pointer get_function_type(s7_scheme* Scheme, pointer Args) {
    auto func(extemp::jit::getFunction(argString(Scheme, Args, 1)));
    if (!func) {
        return s7_f(Scheme);
    }
    std::string typestr;
    llvm::raw_string_ostream ss(typestr);
    func->getFunctionType()->print(ss);
    return mk_string(Scheme, ss.str().c_str());
}

pointer get_function_calling_conv(s7_scheme* Scheme, pointer Args) {
    auto func(extemp::jit::getFunction(argString(Scheme, Args, 1)));
    if (!func) {
        return s7_f(Scheme);
    }
    return mk_integer(Scheme, func->getCallingConv());
}

pointer get_global_variable_type(s7_scheme* Scheme, pointer Args) {
    auto var(extemp::jit::getGlobalVariable(argString(Scheme, Args, 1)));
    if (!var) {
        return s7_f(Scheme);
    }
    std::string typestr;
    llvm::raw_string_ostream ss(typestr);
    var->getType()->print(ss);
    return mk_string(Scheme, ss.str().c_str());
}

pointer get_function_pointer(s7_scheme* Scheme, pointer Args) {
    const std::string name(argString(Scheme, Args, 1));
    const auto addr = functionAddress(Scheme, name);
    if (!addr) {
        return s7_f(Scheme);
    }
    return mk_cptr(Scheme, reinterpret_cast<void*>(addr));
}

// llvm:remove-function, llvm:remove-globalvar and llvm:erase-function are all
// the same operation --- remove a JIT symbol and drop its global-map entry ---
// so one body is registered under all three names.
pointer remove_symbol_and_global(s7_scheme* Scheme, pointer Args) {
    const char* name = argString(Scheme, Args, 1);
    if (jit::removeSymbol(name)) {
        jit::removeFromGlobalMap(name);
        const std::lock_guard<std::mutex> lock(sPreambleMutex);
        sPreamble.globals.erase(name);  // the next one may have another type
        return s7_t(Scheme);
    }
    return s7_f(Scheme);
}

// Call a compiled function which takes no arguments and returns nothing.
pointer llvm_call_void_native(s7_scheme* Scheme, pointer Args) {
    const std::string name(argString(Scheme, Args, 1));

    auto addr = functionAddress(Scheme, name + "_native");
    if (!addr) {
        // Try without _native suffix.
        addr = functionAddress(Scheme, name);
        if (!addr) {
            return s7_f(Scheme);
        }
    }
    auto p = reinterpret_cast<void (*)()>(addr);
    p();
    return s7_t(Scheme);
}

// Call a compiled function which takes no arguments and returns a pointer.
pointer llvm_call_ptr_native(s7_scheme* Scheme, pointer Args) {
    const auto addr = functionAddress(Scheme, std::string(argString(Scheme, Args, 1)));
    if (!addr) {
        return s7_f(Scheme);
    }
    return mk_cptr(Scheme, reinterpret_cast<void* (*)()>(addr)());
}

// A floating-point constant as a C99 hex literal (0x1.8p+1), which is exact and
// which IR takes at float and at double: the compiler can spell a literal
// before it knows which of the two it will be used as. `In` is a decimal
// number or one of these literals, and is rounded to `Semantics` first. IR has
// no hex literal for infinity or NaN, which Scheme writes as +inf.0 and +nan.0.
std::string floatConstant(const char* In, const llvm::fltSemantics& Semantics) {
    const llvm::StringRef in(In);
    if (in.contains("nan")) {
        return "+qnan";
    }
    if (in.contains("inf")) {
        return in.starts_with("-") ? "-inf" : "+inf";
    }
    llvm::APFloat value(Semantics, in);
    bool losesInfo = false;
    value.convert(llvm::APFloat::IEEEdouble(), llvm::APFloat::rmNearestTiesToEven, &losesInfo);
    const uint64_t bits = value.bitcastToAPInt().getZExtValue();
    const char* sign = (bits >> 63) ? "-" : "";
    const auto exponent = int((bits >> 52) & 0x7ff);
    const uint64_t mantissa = bits & ((uint64_t(1) << 52) - 1);
    if (exponent == 0x7ff) {  // too large for Semantics
        return *sign ? "-inf" : "+inf";
    }
    if (exponent == 0) {  // zero or subnormal
        return std::format("{}0x0.{:013x}p{:+d}", sign, mantissa, mantissa ? -1022 : 0);
    }
    return std::format("{}0x1.{:013x}p{:+d}", sign, mantissa, exponent - 1023);
}

pointer llvm_convert_float_constant(s7_scheme* Scheme, pointer Args) {
    return mk_string(
        Scheme, floatConstant(argString(Scheme, Args, 1), llvm::APFloat::IEEEsingle()).c_str());
}

pointer llvm_convert_double_constant(s7_scheme* Scheme, pointer Args) {
    return mk_string(
        Scheme, floatConstant(argString(Scheme, Args, 1), llvm::APFloat::IEEEdouble()).c_str());
}

pointer llvm_count(s7_scheme* Scheme, pointer Args) {
    return mk_integer(Scheme, jit::LLVM_COUNT);
}

pointer llvm_count_set(s7_scheme* Scheme, pointer Args) {
    jit::LLVM_COUNT = argInt(Scheme, Args, 1);
    return llvm_count(Scheme, Args);
}

pointer llvm_count_inc(s7_scheme* Scheme, pointer Args) {
    ++jit::LLVM_COUNT;
    return llvm_count(Scheme, Args);
}

pointer callClosure(s7_scheme* Scheme, pointer Args) {
    uint32_t* const* closure = reinterpret_cast<uint32_t**>(argCptr(Scheme, Args, 1));
    if (!closure) {
        throw ScmRuntimeError("null closure pointer");
    }
    auto fptr(reinterpret_cast<int64_t (*)(void*, int64_t)>(closure[0]));
    return mk_integer(Scheme, (*fptr)(closure[0], argInt(Scheme, Args, 2)));
}

pointer printLLVMFunction(s7_scheme* Scheme, pointer Args) {
    const char* name = argString(Scheme, Args, 1);
    auto func(extemp::jit::getFunction(name));
    if (!func) {
        throw ScmRuntimeError(std::string("no such function: ") + name);
    }
    std::string str;
    llvm::raw_string_ostream ss(str);
    ss << *func;
    puts(ss.str().c_str());
    return s7_t(Scheme);
}

pointer llvm_print_all_closures(s7_scheme* Scheme, pointer Args)  // TODO
{
    std::string rgx(argString(Scheme, Args, 1));
    rgx += "_.*";
    for (auto module : jit::getModules()) {
        for (const auto& func : module->getFunctionList()) {
            if (func.hasName() && rmatch(rgx.data(), func.getName().str().c_str())) {
                std::string str;
                llvm::raw_string_ostream ss(str);
                ss << func;
                printf("\n---------------------------------------------------\n%s",
                       ss.str().c_str());
            }
        }
    }
    return s7_t(Scheme);
}

pointer llvm_print_all_modules(s7_scheme* Scheme, pointer Args)  // TODO
{
    for (auto module : jit::getModules()) {
        std::string str;
        llvm::raw_string_ostream ss(str);
        ss << *module;
        printf("\n---------------------------------------------------\n%s", ss.str().c_str());
    }
    return s7_t(Scheme);
}

// Print a compiled function's IR as LLVM makes its machine code from it. A
// library can take a second or two to optimise, so callbacks run meanwhile.
pointer llvm_print_closure(s7_scheme* Scheme, pointer Args) {
    const std::string name(argString(Scheme, Args, 1));
    const CompileOptions options;
    std::string ir;
    jit::offThread(*SchemeProcess::I(), [&] {
        jit::getThreadSafeContext().withContextDo([&](llvm::LLVMContext*) {
            llvm::raw_string_ostream out(ir);
            for (const auto* module : jit::getModules()) {
                const auto* written = module->getFunction(name);
                if (!written || written->isDeclaration()) {
                    continue;
                }
                const auto made = optimised(*module, options);
                if (const auto* func = made->getFunction(name)) {  // or it was inlined away
                    out << *func << "\n";
                }
            }
        });
    });
    schemeWrite(Scheme, ir);
    return s7_t(Scheme);
}

// The function the last compile of the closure Name gave it, or "".
std::string closureLastName(const char* Name) {
    const std::string rgx = jit::resolveAdhocAlias(Name) + "__[0-9]*";
    std::string last_name;
    for (auto module : jit::getModules()) {
        for (const auto& func : module->getFunctionList()) {
            if (func.hasName() && rmatch(rgx.data(), func.getName().str().c_str())) {
                last_name = func.getName().str();
            }
        }
    }
    return last_name;
}

pointer llvm_closure_last_name(s7_scheme* Scheme, pointer Args) {
    const std::string name = closureLastName(argString(Scheme, Args, 1));
    return name.empty() ? s7_f(Scheme) : mk_string(Scheme, name.c_str());
}

pointer llvm_disasm(s7_scheme* Scheme, pointer Args) {
    const int lgth = list_length(Scheme, Args);
    int syntax = (lgth > 1) ? int(argInt(Scheme, Args, 2)) : 1;
    if (syntax > 1) {
        log::warn(log::jit, "disassembly syntax must be 0 (at&t) or 1 (intel); using 1 (intel)");
        syntax = 1;
    }
    const char* closure = argString(Scheme, Args, 1);
    const std::string name = jit::getThreadSafeContext().withContextDo(
        [&](llvm::LLVMContext*) { return closureLastName(closure); });
    if (name.empty()) {
        throw ScmRuntimeError(std::string("no compiled closure named ") + closure);
    }
    // Callbacks can run in here, so no Scheme value is held across it.
    const auto address = functionAddress(Scheme, name);
    if (!address) {
        throw ScmRuntimeError("no function pointer for " + name);
    }
    return mk_string(
        Scheme,
        extemp::jit::llvm_disassemble(reinterpret_cast<unsigned char*>(address), syntax).c_str());
}

// Map a symbol name to a process address for future compiles, replacing any
// earlier mapping. Reports failure to the console and returns false.
bool defineJITSymbol(const char* name, void* addr) {
    if (auto err = jit::defineAbsoluteSymbol(name, addr)) {
        log::error(log::jit, "could not bind symbol {}: {}", name, llvm::toString(std::move(err)));
        return false;
    }
    return true;
}

pointer bind_symbol(s7_scheme* Scheme, pointer Args) {
    auto library(argCptr(Scheme, Args, 1));
    auto sym(argString(Scheme, Args, 2));

#ifdef _WIN32
    auto ptr(reinterpret_cast<void*>(GetProcAddress(reinterpret_cast<HMODULE>(library), sym)));
#else
    auto ptr(dlsym(library, sym));
#endif
    if (ptr && defineJITSymbol(sym, ptr)) [[likely]] {
        return s7_t(Scheme);
    }
    return s7_f(Scheme);
}

pointer update_mapping(s7_scheme* Scheme, pointer Args) {
    auto sym(argString(Scheme, Args, 1));
    auto ptr(argCptr(Scheme, Args, 2));

    // The previous address is not tracked under ORC; "old" is always 0.
    defineJITSymbol(sym, ptr);
    return mk_cptr(Scheme, nullptr);
}

// Written from whichever scheme process thread is compiling, so both ends take
// the lock and the reader copies out.
std::mutex LLVM_ALIAS_TABLE_MUTEX;
std::unordered_map<std::string, std::string> LLVM_ALIAS_TABLE;

pointer add_llvm_alias(s7_scheme* Scheme, pointer Args) {
    std::string alias(argString(Scheme, Args, 1));
    std::string target(argString(Scheme, Args, 2));
    const std::lock_guard<std::mutex> lock(LLVM_ALIAS_TABLE_MUTEX);
    LLVM_ALIAS_TABLE[std::move(alias)] = std::move(target);
    return s7_t(Scheme);
}

pointer get_llvm_alias(s7_scheme* Scheme, pointer Args) {
    const std::string alias(argString(Scheme, Args, 1));
    std::string target;
    {
        const std::lock_guard<std::mutex> lock(LLVM_ALIAS_TABLE_MUTEX);
        const auto iter(LLVM_ALIAS_TABLE.find(alias));
        if (iter == LLVM_ALIAS_TABLE.end()) {
            return s7_f(Scheme);
        }
        target = iter->second;
    }
    return mk_string(Scheme, target.c_str());
}

pointer get_named_type(s7_scheme* Scheme, pointer Args) {
    const char* name = argString(Scheme, Args, 1);
    if (name[0] == '%') {
        ++name;
    }
    int ptrDepth = 0;
    int len = strlen(name) - 1;
    while (len >= 0 && name[len] == '*') {
        ++ptrDepth;
        --len;
    }
    auto st = getNamedType(std::string(name, len + 1).c_str());
    if (st) {
        std::string body;
        llvm::raw_string_ostream ss(body);
        ss << "{ ";
        bool first = true;
        for (auto* elem : st->elements()) {
            if (!first)
                ss << ", ";
            first = false;
            elem->print(ss);
        }
        ss << " }";
        return mk_string(Scheme, (ss.str() + std::string(ptrDepth, '*')).c_str());
    }
    return s7_nil(Scheme);
}

pointer list_modules(s7_scheme* Scheme, pointer Args) {
    // ORC keeps multiple modules. Expose the stored metadata modules.
    return makeList(Scheme, jit::getModules(),
                    [&](llvm::Module* module) { return mk_cptr(Scheme, module); });
}

pointer export_llvmmodule_bitcode(s7_scheme* Scheme, pointer Args) {
    const auto* compiled = reinterpret_cast<llvm::Module*>(argCptr(Scheme, Args, 1));
    if (!compiled) {
        return s7_f(Scheme);
    }
    const auto m = optimised(*compiled, CompileOptions());
    auto filename(argString(Scheme, Args, 2));
#ifdef _WIN32
    std::string str;
    std::ofstream fout(filename);
    llvm::raw_string_ostream ss(str);
    ss << *m;
    std::string irStr = ss.str();
    // add dllimport (otherwise global variables won't work)
    std::string oldStr(" external global ");
    std::string newStr(" external dllimport global ");
    size_t pos = 0;
    while ((pos = irStr.find(oldStr, pos)) != std::string::npos) {
        irStr.replace(pos, oldStr.length(), newStr);
        pos += newStr.length();
    }
    // LLVM can't handle guaranteed tail call under win64 yet
    oldStr = std::string(" tail call ");
    newStr = std::string(" call ");
    pos = 0;
    while ((pos = irStr.find(oldStr, pos)) != std::string::npos) {
        irStr.replace(pos, oldStr.length(), newStr);
        pos += newStr.length();
    }
    fout << irStr;  // ss.str();
    fout.close();
#else
    std::error_code errcode;
    llvm::raw_fd_ostream ss(filename, errcode, llvm::sys::fs::OF_None);
    if (errcode) {
        log::error(log::jit, "could not write bitcode to {}: {}", filename, errcode.message());
        return s7_f(Scheme);
    }
    llvm::WriteBitcodeToFile(*m, ss);
#endif
    return s7_t(Scheme);
}

long long llvm_emitcounter = 0;  // guarded by the context's lock

// The "declare ..." line that lets a later module reference `func`.
std::string functionDeclaration(const llvm::Function& func) {
    std::string declStr;
    llvm::raw_string_ostream ss(declStr);
    ss << "declare ";
    if (func.getCallingConv() == llvm::CallingConv::Fast) {
        ss << "fastcc ";
    } else if (func.getCallingConv() == llvm::CallingConv::C) {
        ss << "ccc ";
    }
    // zeroext and signext are part of the ABI: a caller which doesn't see
    // them leaves the bits above a narrow integer undefined.
    const auto attrs = func.getAttributes();
    if (attrs.hasRetAttr(llvm::Attribute::ZExt)) {
        ss << "zeroext ";
    } else if (attrs.hasRetAttr(llvm::Attribute::SExt)) {
        ss << "signext ";
    }
    auto* funcType = func.getFunctionType();
    funcType->getReturnType()->print(ss, false, true);
    ss << " @" << func.getName() << "(";
    bool first = true;
    for (unsigned i = 0; i < funcType->getNumParams(); ++i) {
        if (!first)
            ss << ", ";
        first = false;
        funcType->getParamType(i)->print(ss, false, true);
        if (attrs.hasParamAttr(i, llvm::Attribute::ZExt)) {
            ss << " zeroext";
        } else if (attrs.hasParamAttr(i, llvm::Attribute::SExt)) {
            ss << " signext";
        }
    }
    if (funcType->isVarArg()) {
        if (!first)
            ss << ", ";
        ss << "...";
    }
    ss << ")";
    if (func.hasFnAttribute(llvm::Attribute::NoUnwind)) {
        ss << " nounwind";
    }
    ss << "\n";
    return ss.str();
}

// Load runtime/bitcode.ll into the preamble maps, once. The file is parsed
// with LLVM first so a mistake in it is reported here rather than by whichever
// later compile happens to reference the broken helper. Caller must hold
// sPreambleMutex.
bool loadRuntimeHelpersLockless(llvm::LLVMContext& ctx) {
    if (sRuntimeHelpersLoaded) {
        return true;
    }
    const std::string text =
        file_util::readFile(univ::SHARE_DIR + "/runtime/bitcode.ll").value_or("");

    llvm::SMDiagnostic diag;
    if (!llvm::parseAssemblyString(text, diag, ctx)) {
        log::error(log::jit, "failed to parse bitcode.ll: {}", diag.getMessage().str());
        return false;
    }

    ir_preamble::captureTypeDefs(sPreamble, text);
    ir_preamble::captureExternalGlobals(sPreamble, text);
    ir_preamble::captureDeclaresAndDefines(sPreamble, text);
    sRuntimeHelpersLoaded = true;
    return true;
}

// LLVM's diagnostic text ends in a newline, which a log message doesn't carry.
std::string trimTrailingNewlines(std::string Text) {
    while (!Text.empty() && (Text.back() == '\n' || Text.back() == '\r')) {
        Text.pop_back();
    }
    return Text;
}

// Run LLVM's passes over a module, as Options say.
void optimise(llvm::Module& M, const CompileOptions& Options) {
    if (!Options.optimize) {
        return;
    }
    llvm::LoopAnalysisManager LAM;
    llvm::FunctionAnalysisManager FAM;
    llvm::CGSCCAnalysisManager CGAM;
    llvm::ModuleAnalysisManager MAM;

    // With the target machine the passes know the host's vector registers and
    // costs; without it the loop vectoriser does nothing.
    llvm::PassBuilder PB(jit::TM.get());
    PB.registerModuleAnalyses(MAM);
    PB.registerCGSCCAnalyses(CGAM);
    PB.registerFunctionAnalyses(FAM);
    PB.registerLoopAnalyses(LAM);
    PB.crossRegisterProxies(LAM, FAM, CGAM, MAM);

    llvm::OptimizationLevel optLevel;
    switch (Options.level) {
    case 0:
        optLevel = llvm::OptimizationLevel::O0;
        break;
    case 1:
        optLevel = llvm::OptimizationLevel::O1;
        break;
    case 3:
        optLevel = llvm::OptimizationLevel::O3;
        break;
    case 2:
    default:
        optLevel = llvm::OptimizationLevel::O2;
        break;
    }
    PB.buildPerModuleDefaultPipeline(optLevel).run(M, MAM);
}

// A module's IR as LLVM makes its machine code from it: what jit::getModules()
// has is the IR which the xtlang compiler wrote.
std::unique_ptr<llvm::Module> optimised(const llvm::Module& M, const CompileOptions& Options) {
    auto copy = llvm::CloneModule(M);
    optimise(*copy, Options);
    return copy;
}

// LLVM can take seconds to make a library's machine code, and it makes the same
// code every time, so the AOT cache keeps it. Source is all that the code is
// made from. The file is the code followed by a hash of both, so one which is
// out of date, damaged or still being written doesn't match.
std::string codeSeal(std::string_view Source, std::string_view Code) {
    const std::string all = std::format("{}{}", Source, Code);
    const auto hash = llvm::xxh3_128bits(llvm::arrayRefFromStringRef(all));
    return std::format("{:016x}{:016x}", hash.high64, hash.low64);
}

std::unique_ptr<llvm::MemoryBuffer> readCode(const std::string& File, std::string_view Source) {
    constexpr std::size_t kSealSize = 32;
    const auto contents = file_util::readFile(File);
    if (!contents || contents->size() <= kSealSize) {
        return nullptr;
    }
    const auto code = std::string_view(*contents).substr(0, contents->size() - kSealSize);
    if (!contents->ends_with(codeSeal(Source, code))) {
        return nullptr;
    }
    return llvm::MemoryBuffer::getMemBufferCopy(code, File);
}

void writeCode(const std::string& File, std::string_view Source, std::string_view Code) {
    std::error_code ec;
    std::filesystem::create_directories(std::filesystem::path(File).parent_path(), ec);
    std::ofstream out(File, std::ios::binary);
    out << Code << codeSeal(Source, Code);
    out.close();
    if (!out) {
        log::debug(log::jit, "could not write {}", File);
    }
}

llvm::Module* jitCompile(const std::string& irString, const CompileOptions& Options) {
    llvm::Module* modulePtr = nullptr;

    jit::getThreadSafeContext().withContextDo([&](llvm::LLVMContext* ctx) {
        const std::string modname = std::format("xtmmodule_{}", ++llvm_emitcounter);
        auto mod = std::make_unique<llvm::Module>(modname, *ctx);
        if (!extemp::univ::ARCH.empty()) {
            mod->setTargetTriple(llvm::Triple(extemp::univ::ARCH));
        }
        if (jit::JIT) {
            mod->setDataLayout(jit::JIT->getDataLayout());
        }

        // Parse the IR with the preamble it needs prepended.
        std::string fullIR;
        {
            const std::lock_guard<std::mutex> lock(sPreambleMutex);
            if (!loadRuntimeHelpersLockless(*ctx)) {
                return;
            }
            fullIR = ir_preamble::select(sPreamble, irString);
        }
        fullIR += irString;
        llvm::SMDiagnostic diag;
        if (llvm::parseAssemblyInto(llvm::MemoryBufferRef(fullIR, "<user>"), mod.get(), nullptr,
                                    diag)) {
            std::string errstr;
            llvm::raw_string_ostream ss(errstr);
            diag.print("LLVM IR", ss);
            log::error(log::jit, "invalid LLVM IR: {}", trimTrailingNewlines(ss.str()));
            return;
        }
        // Verify now, so malformed IR is a diagnostic rather than something the
        // optimiser trips over.
        if (Options.verify) {
            std::string verifyErrors;
            llvm::raw_string_ostream verifyStream(verifyErrors);
            if (llvm::verifyModule(*mod, &verifyStream)) {
                log::error(log::jit, "invalid LLVM IR for {}:\n{}", modname,
                           trimTrailingNewlines(verifyErrors));
                return;
            }
        }

        // Capture new declarations into the preamble so subsequent
        // compilations can reference them. This handles both individual bind-lib
        // declarations (small IR) and AOT-cached .ll files (large IR).
        // We capture before optimization because LLVM may drop unused declarations.
        {
            const std::lock_guard<std::mutex> lock(sPreambleMutex);
            for (const auto& func : mod->functions()) {
                if (!func.isDeclaration() || func.isIntrinsic())
                    continue;

                const std::string name = func.getName().str();
                if (sPreamble.funcDecls.contains(name))
                    continue;

                ir_preamble::add(sPreamble.funcDecls, name, functionDeclaration(func));
            }
        }

        // The machine code the AOT cache has, if it was made from this IR.
        std::string source;
        std::unique_ptr<llvm::MemoryBuffer> code;
        if (!Options.codeFile.empty()) {
            source = std::format("{} {} {}\n{}", jit::CODE_VERSION, Options.optimize, Options.level,
                                 fullIR);
            code = readCode(Options.codeFile, source);
        }

        // Others read the module's IR. The functions it declares and doesn't use
        // are no part of that: bind-lib takes one which is there for one which is
        // bound.
        llvm::ModuleAnalysisManager unused;
        llvm::StripDeadPrototypesPass().run(*mod, unused);
        llvm::Module* metadata = mod.get();
        auto symbols = jit::collectModuleSymbols(*metadata);
        const auto exportedNames = symbols.exports;

        if (!code && !symbols.exports.empty()) {
            const auto copy = optimised(*mod, Options);
#ifdef EXTEMPORE_ASAN
            instrumentForASan(*copy);
#endif
            auto made = jit::generateCode(*copy);
            if (!made) {
                log::error(log::jit, "could not generate code for {}: {}", modname,
                           llvm::toString(made.takeError()));
                return;
            }
            code = std::move(*made);
            if (!Options.codeFile.empty()) {
                writeCode(Options.codeFile, source, code->getBuffer());
            }
        }

        auto err = jit::addTrackedModule(std::move(code), std::move(symbols), std::move(mod));
        if (err) {
            log::error(log::jit, "failed to add module {} to JIT: {}", modname,
                       llvm::toString(std::move(err)));
            modulePtr = nullptr;
        } else {
            modulePtr = metadata;

            for (const auto& name : exportedNames) {
                jit::registerAdhocAlias(name);
            }

            // Add declarations for newly defined symbols to the IR preamble.
            // This allows subsequent compilations to reference these symbols.
            // We also need to add any new type definitions from the module.
            // Local (private/internal) symbols are skipped: no other module can
            // reference them, and the bitcode.ll helpers among them already
            // have their definitions in the preamble.
            {
                const std::lock_guard<std::mutex> lock(sPreambleMutex);

                // First, add any identified struct types from the module.
                for (auto* structType : metadata->getIdentifiedStructTypes()) {
                    if (structType->hasName() && !structType->isOpaque()) {
                        const std::string name = structType->getName().str();
                        if (sPreamble.types.contains(name)) {
                            continue;
                        }

                        std::string typeStr;
                        llvm::raw_string_ostream ts(typeStr);
                        ts << "%" << name << " = type ";

                        if (structType->isPacked()) {
                            ts << "<{ ";
                        } else {
                            ts << "{ ";
                        }
                        for (unsigned i = 0; i < structType->getNumElements(); ++i) {
                            if (i > 0)
                                ts << ", ";
                            structType->getElementType(i)->print(ts, false, true);
                        }
                        if (structType->isPacked()) {
                            ts << " }>";
                        } else {
                            ts << " }";
                        }
                        ts << "\n";
                        ir_preamble::add(sPreamble.types, name, ts.str());
                    }
                }

                // Now add function declarations for newly defined functions.
                for (const auto& func : metadata->functions()) {
                    if (func.isDeclaration() || func.hasLocalLinkage())
                        continue;

                    const std::string name = func.getName().str();
                    if (sPreamble.funcDecls.contains(name)) {
                        continue;
                    }

                    ir_preamble::add(sPreamble.funcDecls, name, functionDeclaration(func));
                }

                for (const auto& glob : metadata->globals()) {
                    if (glob.hasLocalLinkage()) {
                        continue;
                    }
                    const std::string name = glob.getName().str();
                    if (sPreamble.globals.contains(name)) {
                        continue;
                    }

                    std::string declStr;
                    llvm::raw_string_ostream ss(declStr);

                    ss << "@" << name << " = external ";
                    if (glob.isConstant()) {
                        ss << "constant ";
                    } else {
                        ss << "global ";
                    }
                    glob.getValueType()->print(ss, false, true);
                    ss << "\n";

                    ir_preamble::add(sPreamble.globals, name, ss.str());
                }

                // Also extract external global declarations from the original IR string.
                // LLVM drops unused external declarations during parsing, so we need to
                // capture them from the source IR to make them available to subsequent modules.
                ir_preamble::captureExternalGlobals(sPreamble, irString);
                ir_preamble::captureTypeDefs(sPreamble, irString);
            }
        }
    });

    return modulePtr;
}

}  // namespace

std::span<const FFIEntry> llvmDefs() {
    static const FFIEntry defs[] = {
        FFI_DEF("llvm:optimize", optimizeCompiles, 1, 0, false),
        FFI_DEF("llvm:optimization-level", optimizationLevel, 0, 1, false),
        FFI_DEF("llvm:jit-compile-ir-string", jitCompileIRString, 1, 1, false),
        FFI_DEF("llvm:ffi-set-name", ff_set_name, 1, 1, false),
        FFI_DEF("llvm:ffi-get-name", ff_get_name, 1, 0, false),
        FFI_DEF("llvm:get-function", locked<get_function>, 1, 0, false),
        FFI_DEF("llvm:get-globalvar", locked<get_globalvar>, 1, 0, false),
        FFI_DEF("llvm:get-type-size", locked<get_type_size>, 1, 0, false),
        FFI_DEF("llvm:get-named-struct-size", locked<get_named_struct_size>, 1, 0, false),
        FFI_DEF("llvm:get-function-args", locked<get_function_args>, 1, 0, false),
        FFI_DEF("llvm:get-function-varargs", locked<get_function_varargs>, 1, 0, false),
        FFI_DEF("llvm:get-function-type", locked<get_function_type>, 1, 0, false),
        FFI_DEF("llvm:get-function-calling-conv", locked<get_function_calling_conv>, 1, 0, false),
        FFI_DEF("llvm:get-global-variable-type", locked<get_global_variable_type>, 1, 0, false),
        FFI_DEF("llvm:get-function-pointer", get_function_pointer, 1, 0, false),
        FFI_DEF("llvm:remove-function", locked<remove_symbol_and_global>, 1, 0, false),
        FFI_DEF("llvm:remove-globalvar", locked<remove_symbol_and_global>, 1, 0, false),
        FFI_DEF("llvm:erase-function", locked<remove_symbol_and_global>, 1, 0, false),
        FFI_DEF("llvm:call-void-func", llvm_call_void_native, 1, 0, false),
        FFI_DEF("llvm:call-ptr-func", llvm_call_ptr_native, 1, 0, false),
        FFI_DEF("llvm:convert-float", llvm_convert_float_constant, 1, 0, false),
        FFI_DEF("llvm:convert-double", llvm_convert_double_constant, 1, 0, false),
        FFI_DEF("llvm:list-modules", locked<list_modules>, 0, 0, false),
        FFI_DEF("llvm:count", llvm_count, 0, 0, false),
        FFI_DEF("llvm:count-set", llvm_count_set, 1, 0, false),
        FFI_DEF("llvm:count++", llvm_count_inc, 0, 0, false),
        FFI_DEF("llvm:call-closure", callClosure, 2, 0, false),
        FFI_DEF("llvm:print", locked<llvm_print_all_modules>, 0, 0, false),
        FFI_DEF("llvm:print-function", locked<printLLVMFunction>, 1, 0, false),
        FFI_DEF("llvm:print-all-closures", locked<llvm_print_all_closures>, 1, 0, false),
        FFI_DEF("llvm:print-closure", llvm_print_closure, 1, 0, false),
        FFI_DEF("llvm:get-closure-work-name", locked<llvm_closure_last_name>, 1, 0, false),
        FFI_DEF("llvm:disassemble", llvm_disasm, 1, 1, false),
        FFI_DEF("llvm:bind-symbol", bind_symbol, 2, 0, false),
        FFI_DEF("llvm:update-mapping", update_mapping, 2, 0, false),
        FFI_DEF("llvm:add-llvm-alias", add_llvm_alias, 2, 0, false),
        FFI_DEF("llvm:get-llvm-alias", get_llvm_alias, 1, 0, false),
        FFI_DEF("llvm:get-named-type", locked<get_named_type>, 1, 0, false),
        FFI_DEF("llvm:export-module", locked<export_llvmmodule_bitcode>, 2, 0, false),
    };
    return defs;
}

}  // namespace extemp::ffi
