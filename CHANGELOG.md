# Extempore changelog

First, a confession: the Extempore maintainers (i.e. Andrew & Ben) have been
really bad at keeping a changelog. But hopefully we'll be better in the future.

## Unreleased

Extempore starts, and loads its libraries, several times faster after the first
time. Starting takes a tenth of a second where it took half of one,
`libs/core/instruments.xtm` a third where it took nearly four, and the studio
under half where it took over three. The machine code which LLVM makes for a
library is now kept, in the AOT cache of a source build, and otherwise in
`~/.cache/extempore` on Linux, `~/Library/Caches/extempore` on macOS or
`%LOCALAPPDATA%\extempore` on Windows. It is made again when the library,
Extempore or the CPU changes.

The eval server on port 7099 (and the utility process's on 7098, and those of
`ipc:new`) turns other machines away until you call `(ipc:allow-remote)`. It
runs whatever code it is sent, and used to take connections from any machine
which could reach it. A set which another machine connects to, with
`ipc:connect` or from an editor, needs the call in its prelude.

A process which another machine calls no longer freezes. It answered most calls,
and once the answers nobody read had filled the connection (30,000 calls was
enough, if each returned a long value) it stopped for good.

`println` shows a value as Scheme reads it: `0.5` where it showed `0.500000`,
`1e-7` for `0.000000`, `()` for `NIL` and `#\a` for `97`, and a string's quotes
and newlines are escaped. It shows a function's name, or `#<lambda (a b)>`, and
an environment's variables, where it showed their addresses. The server on port
7099 sends values back in the same form. `print` and the log change too, but
show a string or a character as plain text. All but the log cut a list short
after its first thousand elements.

`ipc:bind-func` works again, and anything but a pointer can be sent to another
process: a string with quotes in it, a character or a hash table, say. A
function takes with it the numbers, strings and symbols which it closes over,
but not the lists, vectors, hash tables or other functions.

`io:osc:start-server` no longer takes `"TCP-OSC"`: OSC servers are UDP only.

Arithmetic between a plain number and a complex or rational one gives the right
answer. `(* z 2.0)`, `(/ z 2.0)` and `(Complex_conj z)` were wrong for a complex
`z`, and `(/ r 2)` doubled a rational `r`. The plain number can now come first,
as in `(- 2.0 z)`, which didn't compile.

An xtlang string can hold any character: one with a `"` in it, or two
backslashes in a row, didn't compile. A backslash and two digits are no longer
the byte with that number in hex, which is written `\x41;`. In a function which
a second process (`ipc:new`, or the utility one) compiled, a string could be one
from the first process's code.

Dividing an integer by zero gives `0`, and the remainder `(% x 0)` is `x`, on
every platform. On x86 it ended the process, as did the remainder of a rational
by zero.

A number too big for its type is an error: `(let ((x:i8 300)) x)` was 44. So is
a complex number for a `bind-val` of a `float` or a `double`, which was 0. And a
literal can come first in a comparison or a bitwise operation of any type:
`(= 4 x)` and `(<< 1 x)` only compiled for an `i64`, and `(< 0.3 x)` for a
`double`.

When a pattern, a change which was waiting for its cycle or a MIDI listener
fails, the log has the error's message. It had s7's internal form of it, such as
`(wrong-type-arg ("~A argument, ~S, is ~A but should be ~A" car 5 ...))`.

Binding a type again with other fields is an error, unless it is a generic one.
The new fields were ignored, and nothing said so. An error in a function which
`bind-type` makes, or in any code inside `sys:with-quiet-compiler`, is reported
too.

`println` in xtlang shows a pointer to a pointer to a tuple, an array or a
vector as `_`, where it didn't compile, and all of a tuple of six elements,
where it showed the fifth twice.

On Windows, `println` in xtlang writes everything in order when the output is a
file or a pipe. Compiled code could get `printf` from one C library and
`putchar` from another, each with its own stdout. `strdup`, `fileno` and
`hypotf` work there too, where code which called one didn't compile.

xtlang can call `rename`, `getc`, `tmpfile`, `rint`, `lround` and 21 more
functions of the C library, which didn't compile in 0.9. `rint` and `logb`
return a floating-point number, `ilogb` an `i32`, and so does `lrint`, since a C
`long` is 32 bits on Windows (`llrint` returns an `i64`). `gets`, `setjmp`,
`longjmp` and `nexttoward` are gone from the compiler's table, and so are 17
functions which Windows doesn't have, such as `popen` and `strtok_r`. On Linux
and macOS, `bind-lib` can bind those from the C library. A `bind-val` with the
name of a C function says that the name is taken.

Generic functions can call each other, which hung the compiler.

Defining a generic function again replaces it for every type it is used with.
Only the first of them compiled afterwards got the new version, a call with its
type, such as `(f:[i64,i64]* x)`, kept the old one, and so did every call of a
function with a type variable inside an argument's type, such as the `[!b,!a]*`
of a `map`.

Overloads of a generic function can differ only in a generic type's parameters
or in whether an argument is a pointer, where the second replaced the first, and
a number is never taken for a pointer: `(f 3)` didn't compile if `f` had
overloads for `!a` and `!a*`. And `constrain-genericfunc` works: it ended in an
error, and changed nothing.

A `tref`, `aref` or `vref` of something which isn't a tuple, an array or a
vector, and a `tset!` whose index is a variable, say what is wrong, where they
showed an error from inside the compiler.

A `bind-func`'s zone size is used: `(bind-func f 1000000 ...)` allocates that
much for `f` when it is compiled, where only a library compiled ahead of time
did. `not`, `free`, `pdref` and `quote` with two arguments are an error, where
the second was ignored.

`pdref` works, where it hung the compiler. `(llvm:ir f)` and `(llvm:asm f)` print
what a function compiled to, where they always failed.

A pattern stopped with `:|` and started again within a second plays on, where it
went silent. One which was changed while it waited for its first beat could be
started twice, with every note doubled from then on.

Starting with no audio output device ends with an error message, not a crash.

`(quit)` gives an `exec`, `test` or `render` status 1 if an error has been
logged or an assertion has failed, and `(quit 0)` still gives 0.
`sys:load-then-quit` gives 1 for an error in a callback, where it saw only those
raised while the file loaded.

`sys:load` returns `#t` for a library which is loaded already, or which it loads
from the AOT cache. It returned `#f`, so `extempore exec libs/core/math.xtm`
ended with status 1.

A library or an instrument whose load was interrupted can be loaded again. It
counted as loaded, with some of its functions missing, until Extempore was
restarted. A library of your own which is compiled ahead of time can start with
`(xtc:aot:load-cache "name")`, and then needs neither its `*xtmlib-name-loaded*`
nor an `xtc:aot:insert-footer`. One which still has them loads as it did.

A second Extempore starts when the first one has the default ports, though
without its servers. It also starts when only the utility process's port is
taken, so `--legacy-port 7100` works beside an Extempore on 7099. A
`--legacy-port` which is taken ends it with an error, where it could crash.

Interrupting an evaluation no longer spoils the function it was defining. The
name could stay unusable for the rest of the session, another function could get
the wrong string, and Extempore could crash, sometimes seconds later. After an
`at-cycle` form was interrupted, the studio made no more changes to the music.

`bind-val` and `$` report an error in the code they are given. `(bind-val x i64
(typo 5))` bound `x` to zero and said nothing, and `x` couldn't be bound again.
Nor could it after `(bind-val x i64 1.5)`, which is now an error as well.

`(bind-val p <i64,double>* 1000)` allocates room for a thousand tuples. Each
element had eight bytes, whatever its type, so filling the memory wrote past its
end. With a size of 0, the pointer is null. `examples/core/midi_synth.xtm` could
crash without its keyboard, because it expected that.

Infinities and NaN can be written in xtlang code: they were compiled as zero, as
was the fraction in `(bind-val x float 1/3)`.

An `i1` argument which Scheme passes to an xtlang function arrives as it was
sent: `1` used to arrive as false. `get-closure-env` returns the closure's
environment, where it always returned `()`. `(io:osc:start-server)` and
`(sys:set-dsp-closure 5)` raise an error, where they crashed, and `regex:split`
no longer damages a list of thousands of pieces.

The music plays on while xtlang compiles. In a session LLVM compiles on a thread
of its own, and the rest of the compiler lets callbacks run as it goes: temporal
recursions, the studio's patterns and OSC messages. Loading an instrument used
to hold them all up for anything from a fifth of a second to two seconds, and
now they rarely wait more than twenty milliseconds. Evals still run one at a
time and in order, and each waits for what it compiles. Two things to know: a
callback can now run partway through an eval, so define what it uses before you
schedule it; and a callback which itself compiles something, or loads a file,
waits until the eval in progress has finished. `exec`, `test`, `render` and
`compile` work as before.

The music also plays on while an instrument reads its samples or works out its
tables. `(track 'keys 'piano)` held it up for a quarter of a second, and some of
the sampled instruments for two.

`(sys:yield)`, or `(sys_yield)` in xtlang, lets the callbacks which are due run
in the middle of slow code of your own.

`track` no longer queues three seconds of the patterns before it loads an
instrument, so a change to a pattern is heard straight away. An instrument whose
load was interrupted loads again the next time you ask for it.

`play` and `play-note` no longer compile a piece of code for every note, which
took about half a millisecond each. `llvm:run`, which did that, is gone:
`llvm:call-ptr-func` calls a compiled function which takes no arguments.

An error after a `(sys:sleep ...)` in the same eval no longer crashes Extempore,
and nor does a session hang when something sleeps after an eval has been
interrupted. A form which sleeps in a file loaded with `load` holds up the rest
of the file, as it already did with `sys:load`, and a `let-temporarily` keeps
its bindings while the code inside it sleeps. An OSC server no longer drops a
message which arrives as it starts.

The assets download now has the samples of all the studio's sampled instruments,
so every example in `examples/studio` plays with it. There are seventeen new
instruments: `cellos`, `clarinet`, `oboe`, `bassoon`, `horn`, `trombone`,
`balafon`, `xylophone`, `steel-drum`, `hang-d-minor`, `conga`, `darbuka`,
`frame-drum`, `tabla`, `world-percussion`, `glitches` and `blips`, each with a
demo. The fourteen which needed `assets/studio` (`flute`, `harp`, `marimba` and
so on) now play thinned recordings, so they sound a little different. The
download is skipped when there is an `assets` folder already: move an old one
away first.

The studio takes packs: `(studio-pack "~/samples/my-pack")` adds a folder of
instruments from outside Extempore, with the samples they play. Its
`instruments` folder holds instrument files like those in
`libs/studio/instruments`, and `sampler:setup-sfz` finds an SFZ file relative to
the pack's folder. The pack's instruments are then listed by `(instruments)`,
completed in an editor and loaded by name.

Patterns can change on a cycle: `(at-next 4 (d1 ...))` waits for the next cycle
which is a multiple of 4, and `(at-cycle 32 ...)` for the one it names. The code
inside is evaluated at once, so a mistake is reported at once, and what it does
to the music (patterns, parameters, notes, the tempo) waits for the cycle.
`(current-cycle)` says where the patterns are, and `(forget-changes)` drops what
is waiting.

`bpm` and `cps` set Extempore's beat clock (`*metro*`) as well as the patterns'
tempo, and line its beats up with the cycles, so temporal recursions and patterns
keep time with each other. Code which gave `*metro*` a tempo of its own has to
set it after the studio's.

`(studio:help)` lists the studio's functions with what each does,
`(studio:help "reverb")` the ones which mention a word, and `(studio:help 'at-next)`
prints the whole of one's docstring.

`extempore buffer` replaces only the text which differs, so a cursor in the rest
of it stays where it is. Before, text appended while someone typed at the end of
the buffer moved their cursor into it.

On Windows, `extempore` reads its command line, file names and environment as
UTF-8, so `extempore send`, `extempore buffer` and the rest take characters such
as `é`. This needs Windows 10 version 1903 or later.

`(find-instruments "bell")` returns the studio's instruments which match, with a
category and a description for each, and `(instrument-info 'harp)` the presets,
sounds, key range and whether the samples are installed. Neither loads anything,
and nor do `presets` and `sounds` now. `def-instrument` takes `category` and
`keys` clauses for them. `track` no longer prints a line for everything the
instrument's file defines.

The language server knows what the code around the cursor is. It completes the
values an argument takes where a library has said what they are, and the studio
has: its tracks after `(ctl '`, a track's parameters after `(ctl 'bass '` (each
with its default and what it does), instruments and their presets in `track`
(before the instrument is loaded), and tracks and drum sounds inside
`(sound '(...))`. It also completes the names a buffer defines and binds, shows
arguments and docstrings in the completion menu, gives signature help as a call
is typed, and goes to the definition of any name a loaded file or an evaluated
form defined, the libraries' and the runtime's included. Hover works for Scheme
functions too: a string at the start of a function's body is its docstring, and
the studio's functions now have them, as do the ones a temporal recursion uses:
`play`, `cosr` and its relatives, the metronome, the `pc:` library and the
pattern language's helpers. Outside the studio, `play` completes the instruments
`make-instrument` has made, and `pc:scale`, `pc:chord` and `pc:diatonic` the
names they take. A library declares its own with `index:publish`,
`index:arguments` and `index:describe` (`runtime/index.xtm`, and the editor
support guide). The nREPL ops `completions` and `lookup` take the cursor's call
in `extempore/head`, `extempore/arg`, `extempore/before` and `extempore/quoted`,
and `lookup` answers with `file` and `line`.

Extempore can send what it is doing to a display, as OSC over UDP: the level and
spectrum of the audio output, each piece of code as it is evaluated through
nREPL, and events (a callback, a note of a pattern, anything with a name and a
time). Start a session with `--telemetry`, or evaluate `(sys:telemetry-start)`
in one which is running, and it goes to port 7770 on the same machine;
`--telemetry-port` and `--telemetry-host` send it elsewhere.
`extras/telemetry/display.py` draws it in a terminal pane: the spectrum, a level
meter, a lane of marks for each name which has events, and the latest evals with
whether each one worked, the newest as it was written and highlighted with the
tree-sitter grammar. `--colours` draws it in others. Each eval has a bar in a
colour for the client which sent it: `extempore send`, `repl` and `lsp` send
theirs under a name (`send`, `repl`, the editor's own), which `--as NAME` or
`EXTEMPORE_CLIENT` changes. The telemetry guide in the docs has the messages,
for anyone writing another display.

`(telemetry:event name time duration . args)` sends an event. A `callback` which
names its function with a symbol sends one, and so do the studio's patterns and
the pattern language (`:>`) for each note, under the pattern's name.
`callback-unreported` is `callback` without the event, which the libraries use
for their clocks, polls and note-offs. `(sys:telemetry-send address arg ...)`
sends any other OSC message to the same place.

xtlang can read the audio output: `audio_tap_read` copies the newest frames of
the device's output, as the mean of its channels, into a buffer.

`rmap_helper` (in `libs/core/pattern-language.xtm`) takes the pattern's name as
a new first argument.

`extempore buffer FILE` prints a file as an editor has it open, and with `--old`
and `--new`, or `--append`, edits it there: in the buffer, beside whatever is
being typed, through the editor's language server (which asks the editor with
`workspace/applyEdit`). `--send` evaluates the forms it changed, and
`extempore send --file FILE --buffer` evaluates from the buffer. This is for a
second performer, or a coding agent, working in the file someone has open.
`extempore status` lists the editors which are connected.

The language server shows what is in the extempore: a `✓` (an inlay hint) after
each form which has been evaluated as it is written, with the sender's name if
that was another client, and an error on its form whoever sent it. For that, the
nREPL server tells each connected editor of every eval as it ends. The language
server also finds an extempore which starts after the editor or is restarted,
links a definition's name to the places the definition names itself (so a
temporal recursion is renamed in one edit, where the editor has linked editing),
and `extempore.eval` takes `lines` in place of a `range`.

An editor with semantic highlighting shows code as it runs: the name of each
temporal recursion and pattern which is going, a flash on the beat of each
callback, the `play`, `play-on` or `mplay` of each note as it sounds, the steps
of a studio pattern as they do (the `c3` in `(note '(c2 ~ c2 c3))`), and each
form as it is evaluated, by this editor or by anyone else. It needs no
`--telemetry` and nothing added to the code. An editor which is slow to ask for
its tokens again when it is told to can ask for the names alone, with
`"running": "names"` in its `initializationOptions`. A pattern's events, from
`query`, now say which steps they came from. A callback which passes its beat as
its first argument is drawn on that beat by the telemetry display too, with no
need to redefine `telemetry:callback-due`.

Some of the older Scheme tools in `libs/core` work again. `close-note-gate`
releases a note (it scheduled a function which didn't exist), `set_lfo1` to
`set_lfo4` set an LFO's amplitude and frequency when given two numbers,
`fixed-chord` takes its optional list of indexes, `pc:from-steps` returns pitch
classes from 0 to 11 (it wrapped at 7), and `pc:make-chord` returns a smaller
chord where its range hasn't room for the pitches asked for (it raised an
error). `set-chord` sets `*root*`, `*chord*` and `*scale*`, which the pattern
language reads; it used to set `root`, `chord` and `scale`, and so replaced the
pattern language's `scale` function.

Libraries no longer take each other's names. `libs/core/instruments.xtm` doesn't
define `scale`, `root`, `key` and `chord` (nothing read them, and loading it
replaced the pattern languages' `scale` and `chord` functions). Loading
`libs/core/pc_ivl.xtm` after the studio leaves `d1` to `d8` as the pattern
slots; without the studio they are still the notes. `*root*`, `*chord*` and
`*scale*` are defined once, in `pc_ivl.xtm`, with the values the pattern
language gave them. `pattern-language.xtm` no longer defines `bd2`, `bd3`,
`bd4`, `mt2`, `ht2`, `rc2`, `rc3` and `ma2`: `pc_ivl.xtm`'s drum numbers of
those names always replaced them. A test (`tests/core/names.xtm`) fails when two
library files define the same Scheme name. The xtlang helpers of the analogue
synth's MIDI map (`osc1_cc`, `filter_cc`, `get_waveform`, `print_cc_offsets` and
the rest of `analogue_midi.xtm`) are now `analogue_osc1_cc` and so on, and
dlogue's `default_drum`, `default_snare` and `default_cym` are `dl_default_drum`
and so on.

The `xtmdoc` build target and its JSON export are gone. Nothing read the file,
and the target failed on a build without the graphics libraries. Editors get
docstrings and argument lists from the language server.

`extempore compile --exe`, `--dll` and `--link` are gone, with the `native_app`,
`native_app_with_xtm` and `native_dll` examples. Building an executable from
xtlang had stopped working: it linked against a `libextempore` which the build
no longer makes. So had `--dll`, which wrote a library's ahead-of-time cache as
a shared library: the cache it wrote failed to load. A cache is LLVM IR, as the
build's own always were. The old `--compile` option says it is gone too.

An eval which only logs a warning has worked: `extempore send` exits 0 for it
(it used to exit 1), and an editor on the language server shows the warning
beside the value. One which logs an error has failed, as before, and nREPL now
says so itself, with `eval-error` (`ex` is `logged-error`).

With `--no-audio`, the clock keeps to the wall clock. It used to run slow
wherever the scheduler's sleeps ran long: at well under half speed on Windows,
whose timer ticks every 15.6 ms.

Building from source takes a few minutes, where it used to take up to half an
hour: CMake downloads the LLVM libraries prebuilt on Linux, Apple silicon and
Windows, and compiles them only where the prebuilt ones don't fit.

`extempore compile` fails, and writes no cache, when the library loads a file
which can't be found. It used to report the file and exit 0.

## v0.13.0

Extempore installs with one command, into a conventional layout. On macOS or
Linux:

```sh
curl -fsSL https://extemporelang.github.io/install.sh | sh
```

On Windows, in PowerShell:

```powershell
irm https://extemporelang.github.io/install.ps1 | iex
```

These install the latest release in `~/.local/share/extempore` (macOS, Linux) or
`%LOCALAPPDATA%\Programs\Extempore` (Windows), and put `extempore` on your
`PATH`. Neither needs administrator rights, both check the download against the
release's new `SHA256SUMS`, and running either again upgrades. The VS Code
extension's _Extempore: Install Extempore_ command (extension v0.4.0) installs
to the same place. macOS doesn't quarantine what these three download; a zip
downloaded in a browser still needs the `xattr` command in the README.

The release archives, and `cmake --install`, lay out `bin/extempore`,
`share/extempore/` (`runtime/`, `libs/`, `examples/`, `assets/`) and
`lib/extempore/` (the AOT cache and platform shared libraries), so
`cmake --install build --prefix ~/.local` (or `/usr/local`) works as it does for
other software. The tree can still be moved anywhere.

An installed tree needn't be writable: AOT compilation writes to a per-user
cache, `~/.cache/extempore/<version>` on Linux,
`~/Library/Caches/extempore/<version>` on macOS,
`%LOCALAPPDATA%\extempore\<version>` on Windows, or `$EXTEMPORE_CACHE_DIR` if
it's set. A library compiled there is loaded in place of the installed copy.

The Windows archive carries the Visual C++ runtime DLLs beside `extempore.exe`,
so it no longer needs the Visual C++ Redistributable installed.

`(sys:extempore-version)` gives the version as a string, such as `"v0.13.0"`,
and `extempore --version` prints it as `extempore version` does.

### Upgrading

- An unzipped release runs `bin/extempore`, where it used to run `./extempore`
  at the top of the folder. Update any script or shortcut which runs it.
- A VS Code `extempore.executable` setting which points into an old unzipped
  folder keeps running that old version. Clear it to run the installed
  Extempore; _Extempore: Install Extempore_ offers to.
- `sys:build-dir` and `sys:build-path` are gone, with no alias, so code which
  calls them fails with an unbound variable. Use `(sys:lib-dir)` or
  `(sys:cache-dir)`, and `(sys:lib-path path)`. To find an AOT-compiled file,
  `(sys:aot-cache-path name)` looks in the per-user cache, then the installed
  one.
- Libraries you AOT-compiled into an old release's `libs/aot-cache` don't carry
  over: compile them again, and they go to the per-user cache. That cache is per
  version, so the same goes for each upgrade.

## v0.12.1

An interrupt (nREPL's `interrupt`, an editor's interrupt command, <kbd>C-c</kbd>
in `extempore repl`) and the time limit now stop any Scheme evaluation. Before,
s7 looked for them only between the forms of a body, so a loop such as
`(let loop ((i 0)) (loop (+ i 1)))` couldn't be stopped, and nor could most
loops in a function: they ran until Extempore was killed. The price is speed in
Scheme loops and recursion defined after startup, which s7 no longer compiles to
the fast paths that loop in C: a tight `do` loop is many times slower, and a
recursive function such as `fib` about six times. The xtlang compiler keeps
those fast paths, so compiling is no slower, and code which needs the speed
belongs in xtlang. Compiled xtlang code still runs to completion once called.

## v0.12.0

The studio is new: a second audio path in `libs/studio`, with fifteen
synthesised instruments (among them a 303-style acid bass and ports of Mutable
Instruments' Rings and Plaits), a sampler that reads SFZ files, a sixteen-track
mixer with send effects and a master limiter, and a Tidal-style pattern
language. Start with `examples/studio` or the studio guide in the docs. Fourteen
of the sampled instruments need `assets/studio`, which isn't in the assets
download yet; without it they are silent.

`libs/core/midi.xtm` is a new MIDI library which talks to the operating system
directly (the ALSA sequencer, CoreMIDI, the Windows multimedia API): ports
opened by name, virtual ports, sysex, input delivered to a function on the
Scheme thread (or read by the audio callback itself), and timed output, sent
when its frame is heard. `mplay`, `mcc` and `play-midi-note` are in it with the
arguments they always had, and on one of its ports they land within a
millisecond or two of the beat, where a callback could be a whole audio block
out. MIDI input on Windows is written but has never been run, for want of a
Windows machine with a MIDI device: reports are welcome.

PortMidi is no longer built or bundled. `libs/external/portmidi.xtm` keeps its
whole API (`Pm_*` and `pm_*`), written over the new library, with the same
devices in the same order, so code which uses it needn't change. The
`EXTERNAL_SHLIBS_AUDIO` build option and the `aot_external_audio` target are
gone, there being no external audio library left.

The old `libs/external/midi.xtm` is now `libs/external/midi-legacy.xtm`, so code
which loads it needs the new path, and its `*xtmlib-midi-loaded*` flag is now
`*xtmlib-midi-legacy-loaded*`. The `MIDI_NOTE_ON`-style constants have moved
from `portmidi.xtm` to the new library, which `portmidi.xtm` loads.

The studio plays MIDI: `(midi-track 'lead "mini" 1)` makes a track which plays
an external synth with the same `note-on`, `ctl` and patterns as any other, and
`(midi-route "keystep" 'keys)` has a MIDI keyboard play a track. See
`libs/studio/midi.xtm`.

The xtlang compiler is much faster on big functions: type solving was cubic in a
function's size, and closures with many captured variables and deeply nested
`let`s were quadratic. The generated IR is unchanged except for closure
environments, which are now addressed as arrays of pointers and take much less
IR.

Extempore starts three seconds sooner: each Scheme process slept for 3 s before
evaluating anything. IPC between processes in the same extempore (`ipc:call`,
`ipc:define`, `ipc:eval`) now goes straight onto the other process's task queue
in place of a TCP connection to itself, so a call made just after startup is no
longer lost. `ipc:connect` to another extempore still uses TCP.

Struct sizes now come from the JIT's data layout. The compiler's own rules
aligned an i64 to 4 bytes, so a struct with padding around an i64 was allocated
short. `llvm:get-struct-size` is now `llvm:get-type-size`, with no alias. A
`cond` of 550 or more clauses no longer compiles to nothing, tuple types of more
than about 100 fields and `vref` with an i64 index compile, and the comb filters
in `audio_dsp.xtm` no longer read and write one sample past their delay lines.

Building needs CMake 4 and a C++23 compiler, and `mise install` fetches the
pinned CMake, Ninja and Python. Generated files (the AOT cache and the platform
shared libraries) now go in `build/libs/` beside the binary instead of the
source tree, and `(sys:build-dir)` names that directory. When upgrading a source
checkout, delete its `libs/aot-cache/` and `libs/platform-shlibs/`. On Windows,
`extempore.exe` is built into `build\` too.

LLVM goes to 23.1.6 and PCRE2 to 10.49, and rtmidi is no longer built, since
nothing used it. Release archives are packaged with CPack and carry
build-provenance attestations, and clang-tidy runs on every push.

xtlang's optimiser now knows the host CPU, so it vectorises loops: one which
scales and adds two `float` buffers runs about six times faster on an AVX-512
machine. A sum carried from one iteration to the next (a dot product) is still
scalar, since vectorising it would change the rounding. A true `i1` handed to a
C function is now always 1, where it could arrive as any non-zero byte.

The IR the compiler emits spells every pointer `ptr`, as LLVM itself has since
17, where it wrote the typed pointers (`i8*`, `%String**`) that LLVM's parser
still reads for old IR's sake.

The FFTs are now written in xtlang, so kissfft is no longer a dependency. Load
`libs/core/fft.xtm` instead of `libs/external/fft.xtm`: `fft_config`,
`fftr_config`, `ifft_config`, `ifftr_config`, `fft` and `ifft` keep their
signatures and give kissfft's results to float precision, as fast or faster, but
only for power-of-two lengths. The raw `kiss_fft*` and `kfc_*` bindings and the
`kiss_fft_cpx`/`kiss_fft_scalar` aliases are gone; use `Complexf` and `float`.

WAV and AIFF files are now read and written by `libs/core/audiofile.xtm`, in
xtlang, so libsndfile is no longer a dependency (ours was built without its
compressed formats anyway). It reads 8 to 32-bit integer and 32 and 64-bit float
samples from WAV (including WAVE_FORMAT_EXTENSIBLE), AIFF and AIFF-C files,
reads only the frames asked for, and writes WAV. `libs/external/sndfile.xtm` is
gone: use `audiofile_frames`, `audiofile_channels`, `audiofile_samplerate`,
`audiofile_read` and `audiofile_write_wav`. Integer samples are scaled so that
full scale is 1.0, as libsndfile did, but `AudioBuffer` used to read them at
half that, so an `AudioBuffer` read from a PCM file is now 6 dB louder.
`AudioBuffer_from_wave`, `AudioBuffer_from_aiff` and `audiofile_read_samples`
are gone, since `AudioBuffer` reads either format. The sampler's offset into a
file (`set_sample_data_`) is now in frames, as documented; it was multiplied by
the square of the channel count. With no C library left to bind, the sampler
(`instruments_ext.xtm`) and the convolution reverb and spectral DSP
(`audio_dsp_ext.xtm`) move to `libs/core`; their old paths in `libs/external`
still load them.

PNG images are now read and written by `libs/core/png.xtm`, in xtlang, so
stb_image is no longer a dependency, and only PNG is read: convert other images
first (`magick mogrify -format png *.jpg`, say). Load `libs/core/png.xtm`
instead of `libs/external/stb_image.xtm`. It keeps stb_image's names and
signatures (`stbi_load`, `stbi_load_from_memory`, `stbi_load_16`, `stbi_info`,
`stbi_image_free`, `stbi_failure_reason`, `stbi_set_flip_vertically_on_load`,
the `stbi_zlib_decode_*` functions and `stbi_write_png`), decodes every PngSuite
image exactly as stb_image does, and runs about as fast. The HDR and float
loaders and the BMP, TGA and HDR writers are gone.

The command line has subcommands. `extempore [FILE]` is the live session, as
before, and beside it are:

- `extempore exec FILE` (or `-e EXPR`): run a script with no audio and no
  servers. It exits when the code has finished and nothing is left scheduled,
  with status 1 if anything raised an error; `--wait` keeps it running until
  `(quit)`
- `extempore test FILE...`: run test files, each in its own process
- `extempore render FILE -o OUT.wav --duration SECONDS`: render offline (below)
- `extempore compile FILE`: compile a library ahead of time, or `--exe` an
  executable
- `extempore send CODE`, `extempore repl` and `extempore status`: clients of a
  running extempore's nREPL server (below)
- `extempore lsp`: a language server (below)
- `extempore devices` and `extempore version`

Outside a session there is no banner, and under `exec` and `render` messages and
error reports go to stderr, which leaves stdout to what the code prints. Options
are spelt with hyphens (`--sample-rate`, `--no-audio`, `--share-dir`),
`--device` and `--in-device` take an index or a name, colour is
`--color auto|always|never` (off through a pipe, and `NO_COLOR` is honoured), an
unknown option is an error, and a script's own arguments go after `--`, where
`sys:cmdarg` reads them. `extempore --help` and `extempore SUBCOMMAND --help`
list it all.

The old spellings still work and say what replaces them. A command line with
`--run`, `--eval`, `--batch`, `--compile`, `--audio-outfile` or
`--print-devices` runs as the subcommand which replaces it (`--batch EXPR` as
`extempore exec --wait -e EXPR`, `--run FILE --audio-outfile OUT.wav` as
`extempore render`), with that subcommand's output and rules: an unknown option
is an error there too, and a render takes a file and a `--duration`. These
options are deprecated, as are the unhyphenated option names and `--term`; they
will be removed two releases from now. `--timediv` and `--runtime` are gone.

Extempore runs an [nREPL](https://nrepl.org) server, on `127.0.0.1:7888`, beside
the eval server on 7099: clients get each form's value, the output it printed,
errors with their kind and line, completions and a symbol's documentation, and
can interrupt an evaluation. The binary is its own client:
`extempore send '(+ 1 2)'` (or `--file F`, or `--file F --line L` for the form
at a position), `extempore repl` (which `extempore --repl` now runs, so Ctrl-C
stops a runaway evaluation) and `extempore status`. `--no-legacy-server` starts
a session without the 7099 server. The nREPL guide in the docs has the details.

`extempore lsp` is a language server, so any editor with a language client works
with Extempore from configuration alone: evaluate the form at the cursor, a
selection or the whole buffer (as it stands, saved or not), with values in the
status line and errors marked on their forms; interrupt an evaluation; complete
names and show a function's arguments, type and docstring on hover; and, with
nothing running, unbalanced parentheses, an outline and folding. A client can
ask for each evaluation's result as the answer to its request, to show beside
the code. The editor support guide has the Helix setup.

Offline rendering is now deterministic. The render keeps the audio clock in step
with the work: scheduled callbacks run before the block they fall in, however
long they take, and the clock doesn't move while a file loads. Output starts at
time 0 and ends exactly at `--duration`. Under `extempore render` the random
number generators are seeded (`--seed`, 0 by default), so rendering the same
file twice gives the same samples. A render in which no DSP was ever set
(`dsp:set!`) warns that the file is silent.

Callbacks scheduled for the same instant now run in the order they were
scheduled; the order used to vary from run to run.

`sys:sleep` and the synchronous IPC calls (`ipc:call` and friends) no longer
leave a process waiting on stdin. They return through a continuation which had
the interpreter read from stdin on the way: harmless when stdin was closed, and
a hang when it was open with nothing to read.

`extempore fmt` formats `.xtm` files, changing only whitespace: indentation, and
whitespace at the ends of lines. The language server formats too
(`textDocument/formatting`), so an editor with a language client can format on
save, and extempore-mode has `extempore-format-buffer`. The source tree has been
formatted with it, and CI checks it stays formatted; the commit which
reformatted it is in `.git-blame-ignore-revs`.

`sys:mcjit-enabled` is gone. It has returned `#t` for as long as MCJIT, and then
ORC, was the only JIT.

The xtlang regex functions (`regex_match`, `regex_split`, `regex_replace`,
`regex_replace_all` and `regex_matches`) and the `--device` and `--in-device`
options now take PCRE patterns, as the Scheme `regex:` functions always have;
they took `std::regex`'s ECMAScript ones. Ordinary patterns mean the same in
both. In a replacement string `$1` is still the first group, but `$&` and `$$`
are no longer special. A pattern which doesn't compile still matches nothing,
and now a warning says why. `rsplit` and `rreplace`, which those functions call,
take the size of their buffers as a last argument.

`regex_split` splits as `regex:split` does. A pattern with a group in it used
not to split at all, and a separator at the start of the string gave the whole
string as the first piece, where it now gives an empty one. A pattern which can
match nothing (`x*`) splits between every character.

## v0.11.2

A one-bug patch release, for a bug that made v0.11.0 and v0.11.1 close to
unusable without anyone noticing. `play-note` has not played a note since
v0.11.0 unless you gave it extra arguments, which almost nobody does and the
pattern language never does.

`play-note` passes its extra arguments to xtlang through a buffer it allocates
as `(sys:make-cptr (* 8 nargs))`. With no extra arguments that asks for zero
bytes, and the bounds check added to `sys:make-cptr` in v0.11.0 answers `#f` to
that. The generated xtlang wrapper takes a c-pointer in that position and will
not accept `#f`, so it refused the call, printed `check the arg arity and types`
and returned 0. It does not raise, so no error reached the scheduler or the
editor. A pattern would start and keep running, in silence.

The allocation was pointless in that case to begin with, since `nargs` is 0 and
the buffer is never read. It was also a leak, because the Scheme FFI has no way
to free what `sys:make-cptr` returns, so every note played since 0.9 dropped one
of these on the floor. `play-note` now reuses a single buffer for the
no-argument case and allocates only when there is something to put in one.

`tests/core/instruments.xtm` is new, and plays a note. No test did that before,
which is why a release went out with this in it.

Also restores `LFO_OPT_NULL`, `LFO_OPT_FRQ_TO_FRQ`, `LFO_OPT_FRQ_TO_AMP` and
`LFO_OPT_NOTEDUR` to the Scheme parameter table. They were bound only in the
copy that v0.11.1 deleted from `examples/sharedsystem/audiosetup.xtm`.

Reported on the mailing list by George.

## v0.11.1

A patch release for instrument presets, which have not survived a save-and-load
round trip since the move to s7. Both synths failed the same way, for a reason
that belongs to the interpreter.

s7 elides list and vector elements past `(*s7* 'print-length)`, which defaults
to 40, writing a literal `...` in their place. TinyScheme, the interpreter
Extempore used before 0.9, never truncated anything. `analogue-save-preset`
serialises its whole parameter alist with `write`, so every preset saved since
the move to s7 was cut off after the fortieth entry. Loading one read the file
back as a list whose last element was the symbol `...`, then died in `(car x)`.
Nothing went wrong at save time: the file looked fine until you tried to load
it. The limit is now raised at interpreter startup, alongside the other
TinyScheme compatibility shims. The same truncation had been corrupting the AOT
cache, where stored source for anything longer than forty forms was written with
its tail elided. `analogue_reset` and `cerberus_reset` were both stored that
way.

The cerberus synth had three problems of its own, none of them visible until the
truncation was fixed. `PARAM_LFO7` and `PARAM_LFO8` were copies of `PARAM_LFO5`
and `PARAM_LFO6`. The last two note-kernel LFOs were therefore unreachable, and
the synth's reset set the first two twice. The Scheme mirror of those enums
stopped at `PARAM_LFO4`, so saving a cerberus preset failed outright on an
unbound `PARAM_LFO5`. Cerberus also has eight modulation sources where analogue
has four, but its preset code sized the matrix for four. Saving overran the
vector; loading restored half the matrix.

Presets with a wavetable on any oscillator but the first failed to load too.
Only `osc1` built its entry as a pair. The others used `list`, so the loader
evaluated `(set_osc2_wt inst ((AudioBuffer_cstring ...)))` --- calling the
constructor, then applying the AudioBuffer it returned.

`PARAM_WT` meant two different things, which is the one change here you may have
to act on. An oscillator picks its waveform from one scale, where 4 is the
wavetable and 5 falls through to silence. An LFO indexes its own function table,
where 4 is the AD envelope and 5 is the wavetable slot. A single set of names
covered both, and the two Scheme copies of the parameter table disagreed about
which reading to use. The copy in `examples/sharedsystem/audiosetup.xtm`
overrode the library's, so under the sharedsystem preset saving compared an
oscillator's stored 4 against 5 and left wavetables out of the file entirely,
and selecting a wavetable over MIDI set the oscillator to a silent 5.

The two scales now have separate names. `PARAM_SINE`, `PARAM_SAW`, `PARAM_PULSE`
and `PARAM_TRI` still serve both, because both agree on 0 to 3. Above that,
oscillators have `PARAM_WT`, which is 4 as its name has always implied, and the
LFO slots are `PARAM_LFO_AD`, `PARAM_LFO_WT`, `PARAM_LFO_CONST` and
`PARAM_LFO_RANDOM`. `PARAM_AD`, `PARAM_CONST` and `PARAM_RANDOM` are gone. If
you set an LFO type by name, rename it. If you set an oscillator to a wavetable,
`PARAM_WT` keeps working, and now works under the sharedsystem too.

`libs/core/instruments-scm.xtm` is now the only Scheme copy of that table. It
had been carrying a dead two-oscillator block above the current one. It was also
missing the flanger destinations, which is why `audiosetup.xtm` defined its own.

Reported on the mailing list by George.

## v0.11.0

A large robustness and modernisation pass over the whole tree, driven by a
full-codebase review. Nothing here changes the language, but a lot changes
underneath it.

One item is worth singling out. A running Extempore turned each incoming OSC
message into Scheme source text with its address interpolated unescaped, so any
host that could reach the OSC server could evaluate arbitrary code in the
session. Addresses are now validated and strings escaped by construction. If you
have ever run Extempore where untrusted hosts can reach it, that is the reason
to upgrade.

Errors no longer disappear. `sys:load` used to swallow every error in a loaded
file: the form failed silently and loading carried on, which meant a broken
library could be AOT-compiled "successfully" and the example-based tests could
only ever catch a crash. It now prints the s7-style report for each failing form
and returns `#f`, an AOT compile of a broken file aborts without writing a
cache, and `sys:load-then-quit` exits non-zero. That change surfaced five
examples that had quietly stopped working (two used pattern-language functions
removed long ago, three hit real bugs in generic type inference for recursive
types and free-return generics); all five are fixed and now run as ordinary
tests, and the type solver explains a conflict instead of falling back to
"couldn't resolve type". A failed `bind-type` no longer leaves compiler flags
flipped for the rest of the session, invalid regular expressions raise instead
of silently matching nothing, and the compiler rejects closure names LLVM cannot
spell rather than producing invalid IR.

Memory safety in the C++ runtime. Every Scheme FFI primitive is now registered
with its real name and arity, so a call with the wrong number or type of
arguments is a Scheme error rather than a segfault. The zone allocator checked
capacity before rounding and could write past the arena; it rounds first now.
The OSC send path, the multi-threaded DSP closure table, the IFF chunk scanner
in `audiobuffer.xtm`, and half a dozen fixed C string buffers all had unbounded
writes, and all are bounded. Redefining a function under the ORC JIT now
releases the old machine code (it leaked every time before), and the compile
path emits only the runtime helpers a module actually references instead of
cloning and re-optimising all of `bitcode.ll` per compile, which roughly halves
the latency of a `bind-func` redefinition.

Threading and audio. The scheduler is paced by a semaphore instead of a
condition variable with a lost-wakeup bug, the task thread waits on its queue
instead of polling every millisecond, and the audio callback no longer takes a
lock or calls `printf` (under and overflow counts are exposed as
`(sys:audio-xruns)`). A second multi-threaded `dsp:set!` used to terminate the
process; it is now a no-op for the same shape and a clear error for a different
one. Each MT worker has its own wake semaphore, fixing a race where a fast
worker could take two blocks and leave another worker's voice stale. The TCP
server uses `poll()` and per-client buffers, and `--attr foo` no longer aborts.

Less vendored code. The 2019 Networking TS snapshot (69,000 lines, Windows-only,
every use duplicated a POSIX branch) and PCRE 8.38 (2015, end of life) are gone;
sockets go through one small shim on every platform and regular expressions use
PCRE2 10.48, fetched and built statically at configure time. `SimpleOpt.h` is
replaced by a table-driven parser that also generates `--help`. The Scheme FFI
is ten real translation units instead of `.inc` files textually included into
one file, so an edit to a non-LLVM primitive rebuilds in about a second.

Build and CI. The AOT cache now depends on the compiler sources and the binary,
so editing either rebuilds it. Every fetched dependency is pinned by SHA-256,
external projects inherit the compiler and ccache launcher, `cmake --install`
produces a runnable tree, and `CMakePresets.json` replaces the configure lines
that were repeated across six files. CI derives the LLVM version from
`CMakeLists.txt` (so a bump cannot silently make the cache key stale forever),
throttles only the AOT step through a Ninja job pool, runs tests in parallel,
and cancels superseded runs. Every xtlang test has a timeout.

Extempore finds its own runtime files. The binary now looks for `runtime/`,
`libs/` and `examples/` in the directory it lives in --- resolving symlinks
first --- before falling back to the path baked in at build time. An unzipped
binary release or a `cmake --install` tree can therefore be moved anywhere, run
from any working directory, and linked onto your `PATH`. `--sharedir` still
overrides it, and an in-tree build (whose binary sits in `build/` with no
`runtime/` beside it) still uses the source tree it was built from.

One compiler landmine is closed along the way: an unresolved generic type name
reaching code generation used to spin forever between two lookup functions, so a
compile could hang instead of failing. It now raises a compile error. That loop
was reachable through an attempt to memoise the type-string parser, which turned
out to depend on registration happening inline; the parse result is memoised,
the registration stays where it was.

Library changes with visible behaviour: `pcg32_boundedrand` now matches
reference PCG32 (it previously rejected about half its draws and used the wrong
threshold, so seeded streams differ); `sys:directory-list` returns bare names on
every platform; `sys:expand-path` canonicalises on Windows too;
`io:osc:set-integer-64bit?` and `io:osc:send-from-server-socket?` are removed;
`topclock` no longer starts its network loop at load when `*topclock-autostart*`
is `#f`. Around 300 lines of commented-out library code, 119 dead compiler
definitions, and the orphaned `libs/base/prelude.xtm` and `libs/base/adt.xtm`
are deleted.

## v0.10.3

A one-bug patch release. On ARM64 machines (which for most users means Apple
Silicon Macs), `real->integer` returned 0 for any negative input, and
`real->rational` mangled negative values the same way. The C implementation cast
the double through an _unsigned_ 64-bit integer, which is undefined behaviour
for negative values: x86-64 happens to wrap around to the correct negative
answer, but ARM's convert instruction saturates to zero. The cast has been in
the codebase since 0.8.3 --- what changed is that Extempore gained native Apple
Silicon builds in the 0.9 series, which took those users off the
accidentally-correct x86 path. The most audible casualty was `pc:relative`,
which truncates its step argument through `real->integer`: a negative step
became 0 (i.e. "stay put"), so a melodic random walk could climb but never come
back down. Both conversions now cast through a signed 64-bit integer, with
regression tests pinning the negative cases. Reported on the mailing list by
George and Minoru.

## v0.10.2

A one-bug patch release. Error messages piled up across a working session: each
new error redisplayed fragments of the earlier ones, so a session with a few
mistakes in it grew into a wall of text --- and the s7 stack quietly grew with
it. The cause was that neither the interpreter's top-level loader
(`s7_load_c_string`, which runs editor evals) nor `s7_call` (which runs a
scheduled callback) unwinds the s7 stack after an uncaught error: the error
long-jump skips the stack-reset step, so every erroring eval or callback left a
handful of frames behind. s7 builds the stacktrace it appends to an error report
by walking that stack, so each new error dragged along the leftovers from all
the earlier ones. On the callback path --- a temporal-recursion loop with a bug
in it, firing every beat --- it grew fastest of all.

Both paths now go through a small Scheme wrapper (`sys:eval-string` for editor
input, `sys:apply-top-level` for callbacks) that runs each form or callback
inside s7's own catch. The catch unwinds the stack cleanly and reports the error
itself --- the same terse s7-style "message, offending form, location" report,
minus the accumulating stacktrace. Loading a file is unchanged: it keeps the C
loader, so an error there still carries the line number within the file.
Reported on the mailing list by George.

## v0.10.1

A one-fix patch release. The editor's documentation popup --- the `xtmdoc`
machinery that answers a hover or doc lookup --- crashed whenever the cursor
landed on a Scheme macro whose template was wrapped in a `let`, which covers
`cosr`, `dotill` and most user-defined macros of that shape. The handler still
pulled the macro's argument list out the way TinyScheme laid out a macro's
source; under the s7 reader (in since 0.9.4) `procedure-source` returns
`(macro <arglist> body...)`, so the old walk dived into the body and errored. It
now reads the parameter list directly. Macros with a bare quasiquote body never
hit the crash but were silently handed the wrong argument list; those are
correct now too. Reported on the mailing list by Minoru.

## v0.10.0

Two large strands of work land together: the xtlang compiler now drives every
compilation through a single constraint-based type-inference engine, and the C++
runtime gets a broad modernisation. None of it changes what Extempore does ---
every test suite stays green on Linux (x64 and arm64), macOS (arm64) and
Windows --- but the runtime now needs a C++20 compiler (GCC 13+, a recent Clang,
or MSVC from Visual Studio 2022), and a good deal of dead code, platform
`#ifdef`s and latent bugs went out with the tide. There are also two
xtlang-visible renames (see below); one keeps backwards-compatible aliases for
this release, the other only affects code that reached into compiler internals.

### Compiler and type system

- **Unified type inference**: xtlang had two type unifiers --- the old
  candidate-list traversal with its enumeration retry loop, and the newer
  canonical type-term core --- and they could disagree. Inference now runs
  entirely through the canonical core (`xtc:typecheck:` over the `xtc:solve:`
  constraint solver): it produces every function's types, and the old
  candidate-list checker and its retry machinery have been deleted. The change
  is behaviour-preserving --- the whole test suite stays green across all four
  platforms --- but it is the largest internal change in the release, so it is
  worth knowing where new type errors would be coming from if you hit one.
  Overload resolution is now near-linear rather than re-enumerating candidates,
  which removes a compile-time blow-up on heavily overloaded call sites, and
  conflicting constraints now report a clearer diagnostic.

- **Generic type variables (#315)**: binding a generic type variable to a tuple
  field lost its pointer depth, so a `i8**` field could be reified as `i8*` and
  miscompile. Pointer depth is now carried structurally through type-variable
  reification, both for function type variables and for data-constructor return
  types.

- **Void-return codegen**: a `void`-returning function whose body ended in a
  value-yielding tail expression emitted invalid LLVM IR; it now correctly emits
  `ret void`.

### xtlang API changes

- **`imp_rand*` RNG builtins renamed to `xtc_rand*`**: the random-number
  builtins (`imp_randf`/`imp_randd`, `imp_rand1_*`/`imp_rand2_*` over
  `f`/`d`/`i32`/`i64`) lose their Impromptu-era prefix. They cross the C++/ABI
  boundary and are a public xtlang API, so the old `imp_rand*` spellings keep
  working as **deprecated aliases** for this release (resolved at desugar time)
  and will be removed in the next one --- existing code that calls them directly
  still compiles, but should be updated.

- **Compiler internals re-namespaced `impc:*` to `xtc:*`**: the compiler's own
  symbols moved from the Impromptu-era `impc:` prefix to `xtc:` (extempore
  compiler), regrouped by compilation phase (`xtc:codegen:`, `xtc:desugar:`,
  `xtc:typecheck:`, `xtc:bind:`, `xtc:driver:`, `xtc:type:`, `xtc:aot:`,
  `xtc:diagnostics:`, `xtc:cache:`, `xtc:globals:`). This is
  behaviour-preserving and affects only code that referenced compiler internals
  directly --- ordinary xtlang and Scheme user code is unchanged.

### Networking

- **OSC parser replaced with oscpp**: the hand-rolled OSC receive parser was
  memory-unsafe on malformed input --- fuzzing found single-packet remote
  crashes (a wild bundle size-jump, an out-of-range abort on a malformed string)
  and a family of over-reads, all reachable from one UDP datagram. Incoming
  packets are now parsed with the vendored, bounds-checked `oscpp` reader (Boost
  licence) inside a single try/catch; a malformed or hostile packet is dropped
  rather than crashing. The xtlang `io:osc` API is unchanged --- addresses, the
  `i/f/d/s/h/t` arg types, `[`/`]` lists, the native-handler path and the NTP
  timetag conversion are all preserved. A libFuzzer harness finds zero crashes
  across the 1713 inputs that crashed the old parser.

### Toolchain and build

- **LLVM 22.1.6**: bumped from 22.1.1, verified green on all CI platforms.
- **PortAudio** updated to a current master snapshot.
- **ccache** is auto-detected and used as the compiler launcher when present,
  making repeat builds much faster.
- **Versioning**: the git tag is now the single source of truth for the version.
  CMake derives it via `git describe` at configure time (CI passes it explicitly
  for its shallow checkout; git-less source builds fall back to `unknown`). A
  running Extempore can finally report itself --- a new `--version` flag and the
  version in the startup banner.
- **`release.sh`**: a new script to cut a release --- it validates the branch,
  working tree and CHANGELOG section, then creates the annotated tag (it
  deliberately does not push; pushing the tag is what publishes the release).

### Testing

- **One test framework**: the harness was duplicated in `runtime/scheme.xtm` and
  `libs/core/test.xtm` and the copies had drifted; `test.xtm` is now the single
  source of truth, rewritten around a flat, append-only result list with a clear
  outcome vocabulary (pass / fail / runtime-error / compile-error / compile-ok /
  fixture-error). The retired `xtmtest` idiom is gone and the suite uses
  single-idiom assertion macros.
- **Auto-discovered tests**: CMake now globs `tests/core` and `tests/compiler`
  rather than carrying a hand-maintained list, so new tests are picked up
  automatically; each run emits a JUnit XML report for per-assertion failures in
  ctest and CI, and the known-broken quarantine (`failing.xtm`) runs as an
  expected failure so it stays green until a fix flips it.

### C++ runtime

A broad modernisation of the C++ runtime; none of it changes what Extempore
does.

- **C++20**: the required standard moves from C++17 to C++20, which lets a few
  hand-rolled stand-ins retire to the standard library. `MtSemaphore` --- whose
  own comment admitted it was a placeholder for `std::counting_semaphore` ---
  becomes the real thing; the eight OSC byte-swap helpers shed ~130 lines of
  `unsigned char*` aliasing for `std::endian` and `std::bit_cast`, and are now
  correct on a big-endian host rather than merely lucky on a little-endian one;
  and an 80-bit-float-to-`double` union pun becomes a `std::bit_cast`. The bump
  also smoked out a genuine latent bug --- `llvm_destroy_zone_after_delay` was
  declared and defined with inconsistent dll-linkage, which MSVC waved through
  under C++17 and rejects under C++20.

- **Correctness**: `getRealTime` on Windows had been reading a boot-relative
  clock (`high_resolution_clock`) and handing it to the cross-machine clock-sync
  code as though it were wall-clock time; it now comes from
  `std::chrono::system_clock` on every platform. Memory zones on Windows were
  quietly under-aligned --- plain `malloc` rather than the promised 32 bytes,
  because an earlier `_aligned_malloc` had been paired with a plain `free` ---
  and are now aligned and released correctly. Several fields shared across
  threads with no synchronisation at all (the scheduler's clock, the run-state
  flags) became `std::atomic`, and a clutch of quieter bugs --- an inverted
  `strcmp`, a `do/while` that dereferenced before its null check, a zone size
  truncated to `int`, a GC-unprotected temporary --- are fixed.

- **Cleanup**: out went a pile of dead weight --- unreachable
  conditional-compilation branches, orphaned helpers, leftover TinyScheme-era
  shims, and the whole vestigial "run a scheduler on thread 0" mechanism
  (`SUBSUME_PRIMARY`, `XTMMainCallback`, the `sched_main` macro), none of it
  reachable since the primary process moved onto thread 0. `thread_kill`'s
  `pthread_cancel` --- undefined behaviour against C++ RAII, and a silent no-op
  on Windows --- gives way to a cooperative stop flag.

## v0.9.4

Patch release restoring the `put`/`get` symbol property-list functions, broken
since the s7 swap in v0.9.0.

- **Scheme `put`/`get`**: `(put 'a 'b 10)` and `(get 'a 'b)` --- TinyScheme's
  symbol property lists --- raised `Unbound variable put`/`get` since v0.9.0.
  They were TinyScheme builtins (its optional `USE_PLIST` feature, a
  MacLisp/Common-Lisp-heritage extension that no RnRS defines, enabled in our
  vendored copy) with no s7 equivalent, so the interpreter swap dropped them.
  Restored in `runtime/init.xtm` --- the file that already re-provides dropped
  TinyScheme builtins --- backed by a hash table keyed by `(sym . key)`: a
  re-`put` overwrites in place, and `get` returns `#f` when a property is
  absent. New `tests/core/scheme-compat.xtm` guards them. Reported on the
  mailing list by Minoru.

- **Build**: removed the long-broken `EXT_DYLIB` ("build as a dynamic library")
  CMake option. A rename from `DYLIB` to `EXT_DYLIB` left seven of its eight
  source guards as dead `#ifdef DYLIB` blocks, so the embedded-resource loading
  it promised never compiled. The option and its dead code are gone, with no
  change to the normal executable build.

## v0.9.3

Patch release fixing the pattern language, broken since the s7 swap in v0.9.0.

- **Pattern language**: the `:>` (start/modify) and `:|` (stop) pattern
  operators stopped working in v0.9.0 --- evaluating e.g.
  `(:> A 4 0 (play syn1 @1 80 dur) (list 60 63 67 72))` raised
  `Unbound variable A`, as did every `examples/sharedsystem/pattern_basics.xtm`
  line. s7 (unlike the old TinyScheme reader) treats any symbol that begins or
  ends with a colon as a self-evaluating keyword constant, and a keyword can't
  be bound with `define-macro`, so the operator definitions silently failed and
  `(:> ...)` was read as an ordinary application. Fixed by narrowing s7's
  keyword rule (in our vendored `src/s7.c`) so a colon only marks a keyword when
  the character adjacent to it is a letter: genuine keywords (`:readable`,
  `foo:`, `define*` keyword args --- all alphabetic) are unaffected, while
  operator-style names like `:>` and `:|` stay ordinary, macro-bindable symbols.
  This is a deliberate extempore-local divergence from stock s7 --- we can't
  rename the operators without breaking pattern-language code already out in the
  wild, so we adapt the reader instead. New `tests/core/pattern-language.xtm`
  guards it. Reported on the mailing list by George.

## v0.9.2

Patch release fixing a multi-form REPL eval regression introduced with the s7
swap in v0.9.0.

- **Multi-form eval**: selecting and evaluating multiple top-level s-expressions
  in one go (over the eval socket or via `--batch`/`--eval`) previously ran only
  the first form and silently discarded the rest. The s7-backed
  `eval_with_error_trap` was using `s7_eval_c_string` (single-form
  read-and-eval) instead of `s7_load_c_string` (the `load` equivalent that
  iterates every top-level form). Reported on the mailing list by George.

## v0.9.1

Patch release fixing a critical packaging bug in the v0.9.0 binary release.

- **Release packaging**: the v0.9.0 binary release had `EXT_SHARE_DIR` hardcoded
  to the GitHub Actions runner's ephemeral source path, so downloaded binaries
  aborted with `could not locate file init.xtm` on every user's machine. The
  release workflow now passes `-DEXT_SHARE_DIR=.` so the binary locates
  `runtime/`, `libs/` etc. relative to the current working directory ---
  matching what the README already tells users to do (run `./extempore` from
  inside the unzipped folder).

  Workaround for anyone stuck on a v0.9.0 download: run
  `./extempore --sharedir .` from inside the extempore folder.

## v0.9.0

A major release --- the long-running `aarch64` branch (~185 commits) merged back
into master.

### Platforms

- Linux aarch64 and macOS arm64 (Apple Silicon) are now first-class targets in
  the CI matrix alongside Linux x86_64 and Windows x86_64.

### Toolchain

- LLVM upgraded from 17 to **22.1.1**. JIT migrated from the legacy JIT to **ORC
  JIT**.
- LLVM is now fetched and built in-tree via CMake's `FetchContent` (replacing
  `ExternalProject`); only the components Extempore uses are built.
- Minimum CMake 3.28. Builds use the Ninja generator.

### Scheme interpreter

- **TinyScheme replaced with s7**. All Scheme/xtlang code now runs through
  `src/SchemeS7.cpp` with compatibility shims for TinyScheme APIs.

### Graphics

- OpenGL graphics stack replaced with **WebGPU via wgpu-native**. New
  `libs/external/webgpu.xtm`, Shadertoy-style live-coding lib
  (`libs/external/shadertoy.xtm`), and two WebGPU examples
  (`webgpu-triangle.xtm`, `shadertoy.xtm`).
- Legacy OpenGL examples, shader tutorials, and graphics libraries removed.

### Compiler

- Major refactor of `runtime/llvmti.xtm` into separate modules.
- Converted caches to hashtables, replaced regex with string ops, added
  structured error handling. `sTypeDefinitions` string accumulator replaced with
  structured maps.
- New compiler unit test suite (`tests/compiler/`).

### Runtime

- New `--repl` flag: interactive linenoise-based REPL (Linux/macOS).
- DSP hot-swap fixed after the ORC JIT migration.
- Many C++ modernisations (`nullptr`, `std::vector`, `std::string_view`, C++17
  stdlib replacing platform ifdefs).

### Docs

- New VitePress documentation site under `docs/`.
- `extras/tree-sitter-extempore/` added as a submodule for editor tooling.

### Assets

- The assets tarball (`ASSETS=ON`) now comes from a GitHub release asset on
  `extemporelang/extempore-assets` (tag `v0.9.0`), ~250 MB of audio samples and
  impulse responses. Unused fonts, images, 3D models and the duplicate Christmas
  Carol sample have been trimmed out.

### Examples

- `examples/contrib/` removed (legacy graphics, unmaintained externals).
- Core/external example set slimmed to only those that load cleanly in CI.
- Full working set registered in `extras/cmake/tests.cmake` and tested on every
  push.

### Stability

Post-beta hardening before cutting the stable release:

- **Concurrency**: atomic `UNIV::TIME`/`DEVICE_TIME` and `m_libsLoaded`; race
  fixes in the s7 FFI table; `gethostbyname` replaced with thread-safe
  `getaddrinfo`; MT dispatcher spin-sleep swapped for a counting semaphore;
  audio threads converted to RAII with per-thread PRNG; legacy
  `EXTMutex`/`EXTMonitor`/`EXTCondition` wrappers removed.
- **Buffer/UB fixes**: `sys_slurp_file` off-by-one and unchecked `fread`,
  `rsplit` buffer overrun, `cname_decode` leak.
- **Tooling**: `-Wall -Wextra` with bug-finding warnings promoted to errors; new
  `EXTEMPORE_SANITIZE` build option for ASan/UBSan/TSan; `.clang-format` and
  `.clang-tidy` configs (LLVM-based, no mass reformat).
- **Headless audio**: new `--audio-outfile` offline file driver renders DSP to
  WAV without an OS audio device, enabling audio-assertion tests in CI.
- **Docs**: xtlang tutorial and error-message glossary; new-user onboarding
  overhaul.

## v0.8.9

- bugfix for `@rpath/libportaudio.dylib` bug (introduced in 0.8.8)

## v0.8.8

- upgrade PortAudio (to fix a build error on macOS Big Sur)
- refactoring of LLVM stuff (in preparation for the LLVM 11 upgrade from
  nicdonaldson)
- improvements to the GitHub actinos CI test matrix

## v0.8.7

### Added

- more detailed build instructions (including `BUILDING.md`)

### Removed

- removed support for ogg/flac in libsndfile (since the current binary release
  is broken on platforms without e.g. libvorbis). In the future we should
  provide a CMake option to allow users to control this behaviour, but it's
  turned off in 0.8.7 because it's a pretty bad experience for novice users to
  have it Extempore crash inscrutably anytime libsndfile is loaded

### Changed

- some changes to the testing infrastructure (thanks @pcawley)

## v0.8.4

### Added

### Removed

### Changed

- A bunch of refactoring in `libs/core/instruments-scm.xtm`, mostly around
  naming consistency but also in the way that the optional "parser" function
  argument to `load-sampler` (which maps filenames to sample slots). In
  particular, the parser function used to have to map a list of filenames to a
  list of "parsed" slots/banks, but now just maps a single filename to a single
  slot/bank (see
  [the docs](https://extemporelang.github.io/docs/guides/sampler/), which have
  been updated to reflect the new behaviour). In general if you had some
  existing sample loading code (pre v0.8.4) and it's now broken then have a look
  to see if that's the problem.

## v0.8

### Added

- Extempore pattern language
- analogue synth
- ability to build/export an extempore "app" as a standalone binary

### Removed

- out of date guff, including long-deprecated and non-working AOT compilation
  scripts, the old `extempore.el` (just use MELPA)

### Changed

- changed the way that AOT-compilation works - no longer generating the LLVM IR
  then shelling out to `llc` to compile them at build time to produce a dll, but
  instead writing the LLVM IR out to `*.ll` files in `libs/aot-cache/` and
  loading them on demand

- assets bundle updated, moved to GH (rather than just being a tarball on
  <https://moso.com.au>)

## v0.60

### Major changes

- add xtlang "compiler cache" (see runtime/llvmti.xtm)
- add MCJIT support (-DEXT_MCJIT), on by default
- update LLVM to 3.7
- remove OpenGL bindings from extempore binary (use glfw for context management
  instead)
- refactor graphics pipeline - gl.xtm and gl-compatibility.xtm replace
  opengl.xtm, graphics-pipeline.xtm replaces shaders.xtm
- add cmake build/install option
- replace --runtime option with --sharedir, which should point to the top-level
  extempore directory (--runtime is kept in as an alias for --sharedir, although
  it points one level higher than it did previously)

### Minor changes

- rename code.ir to init.ll
- add docstrings for bind-{val,poly,type,alias}
- improved inline documentation: rich docstrings
- change bind-val for number types to automatically wrap 'value' expressions in
  a call-as-xtlang
- change AOT-compilation artefact location to libs/aot-cache
- add portmidi lib bindings
- add portaudio lib bindings
- add nanovg lib bindings for hardware-accelerated 2D graphics, deprecate
  shivavg
- change auto-compiled type dataconstructors: now, the default zalloc
  constructor is TypeName_z, which is bind-poly'd to TypeName
- add bind-dylib macro, which automatically sets the variable
  _impc:aot:current-load-dylib-info_
- bring PCRE in-tree, remove libpcre.a as a static dependency
