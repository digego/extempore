---
name: extempore-debugging
description:
  Debugging and development guide for Extempore. Use when debugging JIT
  compilation issues, understanding symbol tracking, testing compilation in
  different modes (batch, eval, interactive), or writing a libs/studio
  instrument.
---

# Extempore debugging skill

## Compilation paths

### Normal (interactive) compilation

```
llvm:compile-ir
  -> llvm:jit-compile-ir-string (Scheme FFI)
    -> jitCompile() in src/ffi/llvm.cpp
      -> ir_preamble::select() picks the declarations the IR references
      -> parseAssemblyInto() of (preamble + user IR)
      -> optimise(), then jit::generateCode() makes an object file
      -> jit::addTrackedModule() (ORC JIT, and the symbol map)
```

### AOT compilation

When `*xtc:aot:current-output-port*` is set:

```
llvm:compile-ir
  -> xtc:codegen:queue-ir-for-compilation
    -> appends to *xtc:codegen:queued-llvm-ir-string*

xtc:codegen:flush-jit-compilation-queue
  -> llvm:jit-compile-ir-string with accumulated IR
```

## Startup sequence

1. C++ `main()` in Extempore.cpp
2. SchemeProcess ctor loads `runtime/init.xtm`
3. SchemeProcess task loads `runtime/index.xtm`, `runtime/scheme.xtm`, the
   compiler (`runtime/xtc-*.xtm`) and `runtime/nrepl.xtm`, in the order
   `SchemeProcess.cpp` lists them
4. Primary process compiles `runtime/init.ll` via `sys:compile-init-ll`
5. If `EXT_LOADBASE` is true (default), loads `libs/base/base.xtm`
6. `base.xtm` loads its AOT cache with `xtc:aot:load-cache`; the
   `sys:load-preload-check` which follows then leaves the source file
7. AOT cache files (e.g. `build/libs/aot-cache/base.xtm`) call
   `xtc:aot:load-ir`, which compiles the library's `.ll` file. The machine code
   is kept beside it (`xtmbase.o`) and used again until the library, the binary
   or the optimisation level changes; delete the `.o` to time a first load

## Key flags

- `--no-base`: Skip loading base library (useful for debugging JIT in isolation)
- `--no-audio`: Disable audio in a live session
- `extempore exec FILE | -e EXPR`: run code with no audio and no servers (single
  process). Exits when the code has finished and nothing is scheduled, with
  status 1 on an uncaught error; `--wait` keeps it running until `(quit)`.
  `AGENTS.md` covers `timeout`. stdout carries only what the code prints;
  messages and error reports go to stderr.
- `extempore -e EXPR`: a live session that evaluates the expression at startup
  and keeps the servers up (utility + primary processes, legacy eval server on
  port 7099).
- `extempore render FILE -o OUT.wav --duration SECONDS [--seed N]`: render DSP
  output to a float32 WAV file, offline and repeatably (see below).
- `extempore test FILE...`: run `.xtm` test files, each in its own process.

### exec vs a session

`exec` creates a single SchemeProcess with no TCP server. A session starts the
full two-process setup (utility + primary) with the legacy eval server. It also
runs `jitCompile()` on a thread of its own (`include/CompileThread.h`) and due
callbacks in the middle of an eval (`SchemeProcess::yield`), and `exec` does
neither.

**Bugs may reproduce in one but not the other.** The xtlang compiler's type
inference state can differ because a session has a utility process that also
loads the base library into shared C++ statics (`sPreamble`, `sGlobalMap`).
Always try both when investigating user-reported bugs, since users typically
work interactively (equivalent to `-e` / TCP eval).

## Symbol tracking

`jit::addTrackedModule()` (`src/EXTLLVM.cpp`) fills `sGlobalMap` with function
and global pointers:

- Key: symbol name (string)
- Value: pointer to `llvm::GlobalValue` in the metadata module clone

`jit::getFunction()` / `jit::getGlobalValue()` look up symbols in this map.

## The IR preamble

`jitCompile()` keeps the declarations of every successful compile (struct types,
function declarations, external globals) and the helpers of `runtime/bitcode.ll`
in `sPreamble`, and prepends to each compile the ones its IR references.
`include/IRPreamble.h` describes it. When the parse fails, the Scheme layer sees
`#f` from `llvm:jit-compile-ir-string` and the log has "invalid LLVM IR".

## Adhoc polymorphism names

The xtlang compiler generates specialised function names for ad-hoc polymorphism
using the pattern:

```
<basename>_adhoc_<counter>_<base64-encoded-type-signature>
```

For example: `xtm_play_adhoc_492_W05vdGVEYXRhKi...`. The base64 portion
(`cname-encode`/`cname-decode`) encodes the full type signature. These names can
be extremely long (hundreds of characters).

## Common issues

### Type definitions

AOT-compiled `.ll` files reference types like `%mzone`, `%clsvar` defined in
`runtime/bitcode.ll`. These must be available when parsing user IR.

### Windows CRLF

Regex-based IR parsing fails on Windows due to CRLF line endings. Use
line-by-line parsing with explicit CR stripping.

### Symbol not found after compilation

Check that:

1. Module was added to ORC JIT successfully
2. The module's symbols reached `sGlobalMap` (`jit::addTrackedModule()`)
3. Symbol name matches exactly (including mangling like `_adhoc_`, `_poly_`)

### Bug doesn't reproduce under exec

Compiler bugs can appear in one mode but not the other (see "exec vs a session"
above). For a bug reported from interactive use, try `exec -e`, then a session
`-e` with the same expression, then a normal start with the expression sent via
TCP (`printf '(expr)\r\n' | nc -w 10 localhost 7099`). For redefinition or
accumulated-state bugs, send several expressions sequentially over TCP.

## Scheme ↔ xtlang interop gotchas

### Calling xtlang functions from Scheme

A top-level `bind-func` makes the function name callable from the Scheme
interaction environment. `(bind-func foo ...)` → `(foo arg1 arg2)` works. Return
values flow back (i64 → Scheme integer, double → real, etc.).

### `(quit rc)` and stdio flushing

`exitExtempore` in `src/ffi/utility.cpp` calls `std::_Exit(rc)`, which bypasses
destructors **and discards stdio buffers**. It explicitly `fflush(stdout)`
before `_Exit` so xtlang `printf` output isn't lost. If you add another pre-exit
cleanup step there, keep it short — `_Exit` runs right after.

### xtlang `set!` returns the assigned value

Unlike Scheme where `set!` is effectively void, xtlang `set!` returns the new
value. This breaks the common pattern `(if cond (set! x v))` with no else branch
— the type inferencer sees `then: (type of v)` vs. implicit `else: void` and
errors. Fixes: add explicit `void` branches, or wrap in `begin`:

```scheme
;; WRONG: type error "float vs void"
(if (> v peak) (set! peak v))

;; RIGHT
(if (> v peak) (begin (set! peak v) void) void)
```

## Debugging commands

```scheme
;; List all modules
(llvm:list-modules)

;; Print all modules, with the IR the xtlang compiler wrote
(llvm:print)

;; Print a function's IR after LLVM has optimised it, or its machine code
(llvm:ir function_name)
(llvm:asm function_name)

;; Check if function exists
(llvm:get-function "function_name")

;; Print specific function
(llvm:print-function "prefix")
```

## Sending expressions via TCP

Extempore's TCP protocol requires `\r\n` (CRLF) termination. Expressions are
read until `\r\n` is found (`SchemeProcess::serverImpl`). Without CRLF, the
expression is buffered but never evaluated.

```bash
# Start extempore with a specific port
./build/extempore --no-audio --legacy-port 17099 > /tmp/xtm_output.log 2>&1 &
sleep 8  # wait for base library to load

# Send an expression (printf for CRLF, nc for TCP)
printf '(println 42)\r\n' | nc -w 5 localhost 17099 > /dev/null

# Check output
tail /tmp/xtm_output.log
```

Compilation output goes to extempore's stdout, not back through the TCP socket.
The socket only returns `"Welcome to extempore!"` on connect and (optionally)
the result of `ipc:` calls.

TCP eval dispatches expressions as `SchemeTask::Type::REPL` tasks, which is the
closest to how editors (VS Code, Emacs) send code interactively. This can
produce different results from `exec` because the evaluation context and process
topology differ.

## Monkey-patching Scheme compiler functions

To debug the xtlang compiler (type inference, callback handling, etc.), you can
redefine Scheme functions at runtime via TCP to inject logging. This avoids
rebuilding and lets you inspect internal state.

```bash
# Redefine a compiler function to add debug output
# (use define, not set! --- set! gets mangled by some code paths)
printf '(define xtc:desugar:first-transform
  (let ((old xtc:desugar:first-transform))
    (lambda (ast inbody?)
      (println (quote DEBUG) (quote ast:) ast)
      (old ast inbody?))))\r\n' | nc -w 10 localhost 17099 > /dev/null

# Now trigger the code path you want to debug
printf '(bind-func my_test (lambda (x:i64) x))\r\n' | nc -w 10 localhost 17099 > /dev/null

# Check the debug output
tail /tmp/xtm_output.log
```

Key runtime functions to instrument:

- `xtc:desugar:first-transform` (`xtc-transforms.xtm`): AST transformation
  (macro expand)
- `xtc:desugar:callback` (`xtc-transforms.xtm`): what a `callback` form becomes
- `xtc:codegen:compiler:callback` (`xtc-codegen.xtm`): callback IR generation
- `xtc:cache:get-closure-arg-types` (`xtc-caches.xtm`): closure type lookup

## Testing in isolation

```bash
# Skip base library to test JIT directly
./extempore exec --no-base -e "(begin (llvm:jit-compile-ir-string \"define i64 @test() { ret i64 42 }\") (println (llvm:get-function \"test\")))"

# Test AOT cache loading
./extempore exec --no-base -e "(xtc:aot:load-ir \"xtmbase\")"
```

## C++ debug output

Print debug output to stderr (`fprintf(stderr, ...)`, `std::cerr`). Under `exec`
and `render`, stdout is the code's own output and stderr carries extempore's
messages, so a debug line on stderr sits beside them in order.

## Building and testing

The build and the core test labels are in `AGENTS.md`.

```bash
# run audio example tests (need audio libs built, each test has 300s timeout)
cd build && ctest -L examples-audio --output-on-failure

# quick smoke test of a specific file
timeout 120 ./build/extempore exec -e \
  '(sys:load-then-quit "examples/core/fmsynth.xtm" 10)'
```

Test labels: `libs-core`, `libs-studio`, `examples-audio`, `examples-core`,
`examples-graphics`, `audio-offline`. Defined in `extras/cmake/tests.cmake`.

The `audio-offline` label covers two-phase tests that render a DSP file to a WAV
via `extempore render` and then assert on it with `libs/core/audiotest.xtm`.
Register via
`extempore_add_audio_offline_test(name render_xtm duration freq label)`.

### Examples as tests

Examples are registered as tests via the `extempore_add_example_as_test` macro
in `extras/cmake/tests.cmake`. They run under `exec` using `sys:load-then-quit`.

`exec` starts no audio, so example tests verify that the code **compiles** but
do not exercise the audio callback path. An example can pass as a test but fail
interactively if the issue is audio-specific (e.g. `dsp:set!` registration,
hot-swap). To test with audio enabled, use a session `-e` instead of `exec`.

## Writing a studio instrument

`libs/studio/README.md` has the instrument interface, the xtlang traps and the
offline render tools. Read it first. Use `studio:poly` for ordinary voices
and the `sampler` clause for sample playback. Mark controls on the summed
voices `shared`.

To check a note override, play a second note without it and compare with
the track setting. `params` shows the track's value. In a
`--no-audio` session, step the DSP as in `tests/studio/api.xtm` to apply events.

- `cond` used as an expression which returns literals fails to type. `set!` a
  typed variable inside `if`s instead.
- Any macro which returns a float (`noise_white`, say), and not only
  `clamp`/`min`/`max`, can fail with "conflicting double with float" inside a
  comparison or arithmetic with literals. Assign it to a typed variable first.
- Add a demo at `examples/studio/demos/NAME.xtm`. For synths that need no
  assets, add the name to `_studio_demos` in `extras/cmake/tests.cmake`. The
  offline test checks for sound in the first 3 seconds.
- `extras/studio/levels.py` gives each preset 3 seconds, so a preset with a slow
  attack reads quieter than it plays.

## Capturing audio output to a file (headless/SSH/CI)

### Offline rendering with `extempore render` (preferred)

`render` writes DSP output directly to a float32 WAV without any OS audio
subsystem, so it is suitable for CI:

```bash
./build/extempore render examples/core/hello-sine.xtm -o /tmp/out.wav --duration 1.0
```

Key semantics:

- The audio clock is kept in lockstep with the work: scheduled callbacks land at
  their exact time, and anything can be scheduled on the fly.
- Output starts at time 0 and ends exactly at `--duration`. The same file and
  `--seed` give the same samples.
- On user `(quit rc)`, `exit_extempore` calls `stopFileDriver()` before `_Exit`,
  so the WAV is finalized.
- Anything that uses wall-clock (`clock:clock`, MIDI I/O, network) is not
  deterministic.

### Asserting on offline output

`libs/core/audiotest.xtm` provides `audiotest_assert_sine`, `audiotest_rms`,
`audiotest_peak`, `audiotest_goertzel`. Call from Scheme with the xtlang
function name directly; pipe the return through `(quit ...)` so the process exit
code matches the assertion outcome:

```bash
./build/extempore exec -e '(begin (sys:load "libs/core/audiotest.xtm")
                                  (quit (audiotest_assert_sine "/tmp/out.wav" 440.0)))'
```

Returns 0 on PASS, 1 on FAIL, with a diagnostic line printed to stdout.

`CMake` registration: see `extempore_add_audio_offline_test` in
`extras/cmake/tests.cmake`. The macro chains render + verify via `cmake -P`
running `extras/cmake/run_audio_offline_test.cmake`, so it works on all
platforms CTest supports.

To verify the _realtime_ path rather than the offline one, capture a real audio
output with PipeWire's `pw-record`: see `references/pipewire-capture.md`.
