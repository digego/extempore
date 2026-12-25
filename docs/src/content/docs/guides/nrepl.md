---
title: The nREPL server
---

Extempore runs an [nREPL](https://nrepl.org) server beside its eval server on
port 7099. Editors, scripts and coding agents send it code and get back each
form's value, the output it printed, and errors with their kind and line.

It starts with extempore on `127.0.0.1:7888`:

```
nREPL server started on port 7888 on host 127.0.0.1 - nrepl://127.0.0.1:7888
```

| option              | effect                                                                 |
| ------------------- | ---------------------------------------------------------------------- |
| `--nrepl-port N`    | listen on port N; `0` picks a free port and writes it to `.nrepl-port` |
| `--nrepl-bind ADDR` | listen on another IPv4 address (anyone who can reach it can run code)  |
| `--no-nrepl`        | don't start the server                                                 |

If 7888 is taken (by a second extempore, say), extempore prints a warning and
runs without the server. A taken `--nrepl-port` is an error. The eval server on
7099 is the same, and `--legacy-port N` moves it.

`--no-legacy-server` starts a session without the eval server, for when
everything which talks to it speaks nREPL. The eval server turns other machines
away until something calls
[`(ipc:allow-remote)`](/reference/concurrency/#two-machines).

## From the command line

The `extempore` binary is its own client:

```sh
extempore send '(+ 1 2)'
echo '(println "hello")' | extempore send
extempore send --file song.xtm                       # load the whole file
extempore send --file song.xtm --line 12 --column 3  # one form of it
extempore send --process utility '(ipc:get-process-name)'
extempore repl
extempore status
```

`send` prints what the code printed and each form's value on stdout, and errors
and warnings on stderr. Its exit status is 0, 1 if the evaluation failed (it
raised an error, or logged one; a warning is no failure), or 2 if there was
nothing to send or no extempore to send it to. `--file F --line L --column C`
evaluates the top-level form enclosing that position, or the nearest one before
it.

`repl` is an interactive REPL (Linux and macOS). Ctrl-C stops the evaluation
which is running and Ctrl-D leaves. `extempore --repl` starts a session with one
in its own terminal.

Each client sends its evals under a name, which [telemetry](/guides/telemetry/)
passes on so that a display can show who evaluated what: `send`, `repl`, and for
the language server the name its editor gives. `--as NAME` sets another, and so
does `EXTEMPORE_CLIENT` in the environment:

```sh
extempore send --as claude '(+ 1 2)'
```

`status` prints the running extempore's version, its processes, the editors
which are connected and the server's ops: the first thing to try when an editor
isn't getting through.

`buffer` reads and edits a file as an editor has it open, which is how a second
person, a script or a coding agent works in a buffer someone is typing in:

```sh
extempore buffer song.xtm                              # print it, unsaved changes and all
extempore buffer song.xtm --old '(tempo 120)' --new '(tempo 140)'
extempore buffer song.xtm --append '(define bass 36)' --send
extempore send --file song.xtm --buffer --line 12      # evaluate a form of it
```

It asks the editor, through the editor's
[language server](/guides/editor-support/#language-server), so the edit lands in
the buffer itself: beside whatever is being typed there, as a step of the
editor's undo history, and saved when the editor next saves. `--old` is text
which is in the buffer once, and `--append` adds a form after a blank line at
the end. `--show` moves the editor's cursor to the edit, which scrolls it into
view, unless the editor's user has typed in the last few seconds. `--send` then
evaluates the top-level forms the new text is in.
`buffer` prints `edited FILE:LINES` for an edit; its exit status is 0, 1 if the
edit wasn't made (the text isn't there once, or the buffer changed as the edit
arrived: read it again) or what it sent failed, or 2 if no editor connected to
that extempore has the file open.

All of them take `--host` and `--port`. Without `--port` the port is
`$EXTEMPORE_NREPL_PORT`, then the one in a `.nrepl-port` file in the working
directory (for `send --file`, the file's directory) or above it, then 7888.

For a script or coding agent, start `extempore --no-audio --nrepl-port 0` in a
scratch directory and send it code with `extempore send` from there. Libraries
stay loaded between evals.

## The protocol

Code is read and evaluated a form at a time, stopping at the first error. A
request gets

- `out` messages with what the code printed, without terminal colour codes (the
  console shows it too)
- a `value` message per form
- on an error, an `err` message with the report, then one with `ex` (e.g.
  `wrong-type-arg` or `xtlang-type-error`), `status: ["eval-error"]` and an
  `extempore/error` dictionary (`kind`, `message`, `form`, `file`, `line`)
- an `err` message for each warning or error the code logs. A warning leaves the
  eval a success. One which logs an error has failed, though it ran to its end:
  after its values comes `ex` `logged-error`, `status: ["eval-error"]` and an
  `extempore/error` with that `kind` and the first error's `message`
- one message with `status: ["done"]`

Send `file` and `line` with an `eval` so errors name your source file and line.
Output printed later, by a callback or a temporal recursion, goes only to the
console.

A session made with `clone` belongs to one Scheme process: `primary`, or the one
named by `extempore/process` (`"utility"`, or one made with `ipc:new`). A
process evaluates one thing at a time, so evals sent to it queue in arrival
order whichever client sent them. (Callbacks run while one of them
[compiles](/reference/concurrency/#callbacks-and-the-compiler).) A coding agent
working beside a performance is better pointed at the utility process.

An `eval` or `load-file` can name who sent it in `extempore/client`. Nothing in
the server depends on the name; it goes out with the eval's telemetry and to the
editors, as below.

A client which holds buffers (an editor's language server) offers them with
`extempore/editor` and a `name`. That request is never done: each
`extempore/buffer` request another client sends (`file`, an absolute path;
`action` `read`, or `edit` with `old` and `new`, or with `append`, and `show` to
have the cursor moved there) comes to it
as a response to it, numbered in `extempore/buffer`. It answers with
`extempore/buffer-reply` and that number: `not-open` if it hasn't the file, else
whatever is to go back to the asker (`text`, and for an edit the `begin` and
`end` of the new text in it as byte offsets; or `err`). `describe` lists the
editors' names in `aux` as `extempore/editors`.

The same request hears of each `eval` and `load-file` as it ends, whoever sent
it, so that an editor can show what is evaluated: `extempore/evaluated` is the
code, with the `file`, `line` and `extempore/client` it came with. One which
failed or was interrupted has `failed`, and its `extempore/error` if it raised
or logged one.

With `events` in the request, it also hears of each
[event](/guides/telemetry/#events) (a callback, a pattern's note) as it is
scheduled: `extempore/event` is its name, and `in` and `lasts` are how long
until it happens and how long it goes on for, in microseconds. A note of a
studio pattern has `steps`, a list of the steps it came from, each a list of a
quoted sequence's atoms (a string, with a space between them) and the number of
one of them, from 0. A note played by `play`, `play-on` or `mplay` has an empty name and one
step: the atoms of the call, and 0. Telemetry needn't be running. An editor which falls behind
misses some.

`completions` takes a `prefix` and answers with `completions`: each candidate
which is defined and starts with it, with its `type` (`function`, `macro`,
`special-form`, `class` or `var`), from Scheme's globals and the names the
xtlang compiler knows, in alphabetical order. A candidate also has
`extempore/detail` (its arguments, or an xtlang type) and `doc` where they are
known. There are at most 200, and `extempore/more` is 1 when there were more.

A client which knows the call its cursor is in can say so: `extempore/head` (the
function's name), `extempore/arg` (which argument the cursor is in, from 0),
`extempore/before` (a list of the arguments before it, as written) and
`extempore/quoted` (1 if the cursor is in quoted data). Where a library has said
what that argument takes, those values come first, with the `type` `value`; in
quoted data they are the only candidates, and an empty `prefix` gives them all.

`lookup` takes a `sym` and answers with `info`: `arglists-str` and `doc` where
they are known, `file` (an absolute path) and `line` for a name which a loaded
file or an evaluated form defined, and beside them `extempore/type` (an xtlang
type, or each overload's) and `extempore/kind`. It takes the same four keys, and
for a quoted value of an argument answers with the kind `value`, its `doc` and
`extempore/detail`. A name nothing is known of gets the status `no-info`. Both
ops queue behind whatever the process is evaluating.

An `eval` which gives its `file` and `line`, and a `load-file` which gives its
`file-path`, have their definitions noted at that place.
[What a library tells an editor](/guides/editor-support/#completion-values) has
the Scheme side.

`interrupt` stops a session's running eval the next time control is in Scheme
code; compiled xtlang, and LLVM compiling it, run to completion first. An eval
which is still waiting its turn is cancelled, and answers `interrupted` without
running. Evals also stop at the process's time limit (`sys:set-default-timeout`,
60 seconds by default).
