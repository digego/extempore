---
title: Editor support
---

As discussed in the [quickstart](/overview/quickstart/#editor-setup) there are
Extempore plugins for several popular editors. This page shows how to set things
up and lists any editor-specific instructions (e.g. the specific names of the
commands & keybindings).

:::note

If you don't have a favourite text editor, or don't really know what a text
editor is, then that's ok! [VSCode](#vscode) is probably the text editor for
you.

:::

## VSCode {#vscode}

[Visual Studio Code](https://code.visualstudio.com/), which is usually referred
to as just **VSCode**, is a cross-platform text editor from Microsoft. For a
general introduction to VSCode, check out the excellent
[docs](https://code.visualstudio.com/docs).

VSCode has an
[Extempore extension](https://github.com/extemporelang/vscode-extempore), so it
knows how to work with Extempore code. The VSCode setup instructions are
actually listed in the [quickstart](/overview/quickstart/#editor-setup) guide
already, so you should head over there and get started.

## Helix {#helix}

[Helix](https://helix-editor.com) talks to Extempore through its
[language server](#language-server), which is part of the `extempore` binary. In
`~/.config/helix/languages.toml`:

```toml
[language-server.extempore]
command = "extempore"
args = ["lsp"]

[[language]]
name = "extempore"
scope = "source.extempore"
file-types = ["xtm"]
comment-token = ";"
language-servers = ["extempore"]
auto-format = true
```

`auto-format` [formats](#formatting) each file as it's saved. For syntax
highlighting, add the
[tree-sitter grammar](https://github.com/extemporelang/tree-sitter-extempore#helix)
as well. Then <kbd>Space</kbd> <kbd>a</kbd> offers "Evaluate top-level form" and
"Evaluate buffer". For one key each, add this to `config.toml`:

```toml
[keys.normal.","]
e = ':lsp-workspace-command extempore.eval {"uri":"file://%{file_path_absolute}","range":{"start":{"line":%sh{echo $((%{cursor_line}-1))},"character":0},"end":{"line":%sh{echo $((%{cursor_line}-1))},"character":0}}}'
b = ':lsp-workspace-command extempore.evalBuffer {"uri":"file://%{file_path_absolute}"}'
i = ':lsp-workspace-command extempore.interrupt'
```

<kbd>,</kbd> <kbd>e</kbd> evaluates the top-level form the cursor's line is in
(the server counts lines from 0 and Helix from 1, which is what the `%sh{}` is
for), <kbd>,</kbd> <kbd>b</kbd> the whole buffer and <kbd>,</kbd> <kbd>i</kbd>
interrupts an evaluation. The buffer is evaluated as it stands, saved or not.
Values and the first line of output appear in the status line, and an error is
marked on its form until the form is edited or evaluates cleanly. Completion,
signature help, hover (<kbd>Space</kbd> <kbd>k</kbd>) and go to definition
(<kbd>g</kbd> <kbd>d</kbd>) work as for any language. The bindings take over
Helix's <kbd>,</kbd> (keep primary selection); pick another prefix if you use
it. On Windows the path in `%{file_path_absolute}` isn't valid inside the JSON,
so use the <kbd>Space</kbd> <kbd>a</kbd> menu there.

## Mitos {#mitos}

[Mitos](https://mitos.computer) takes the same `languages.toml` as
[Helix](#helix), in `~/.config/mitos`. In `config.toml`:

```toml
[editor.lsp.inlay-hints]
enable = true

[keys.normal.","]
e = ':lsp-workspace-command extempore.eval {"uri":"file://%{file_path_absolute}","lines":[%{selection_line_start},%{selection_line_end}]}'
b = ':lsp-workspace-command extempore.evalBuffer {"uri":"file://%{file_path_absolute}"}'
i = ':lsp-workspace-command extempore.interrupt'
```

The hints are the ticks after evaluated forms. From version 0.3 it also shows
[code as it runs](#running). That stands out more with colours of its own, in a
theme (`~/.config/mitos/themes/live.toml`, say, with `theme = "live"` in
`config.toml`):

```toml
inherits = "term16_dark"
"function.async" = { modifiers = ["bold", "underlined"] }
"variable.other.member.async" = { fg = "black", bg = "light-blue", modifiers = ["bold"] }
"variable.other.member.modification" = { fg = "light-yellow", bg = "gray", modifiers = ["bold"] }
```

## Any editor with a language client {#language-server}

`extempore lsp` is a
[language server](https://microsoft.github.io/language-server-protocol/): point
your editor's language client at that command for `.xtm` files. It is a client
of a running extempore's [nREPL server](/guides/nrepl/), which it finds as
`extempore send` does (`.nrepl-port`, or 7888); the `initializationOptions`
`host`, `port` and `process` say otherwise.

Without a running extempore it reports unbalanced parentheses (when a file is
opened or saved), gives an outline of the definitions in a file and folding
ranges, [formats](#formatting) a document or a range of its lines, completes the
names the buffer defines and the ones bound around the cursor (a `lambda`'s
arguments, what a `let` binds), and goes to a definition in the buffer. With
one, it also:

- completes every name which is defined, Scheme's and xtlang's, each with its
  arguments or type beside it and its docstring
- completes the values an argument takes, where a library has
  [said what they are](#completion-values): after `(ctl '` the studio's tracks,
  after `(ctl 'bass '` that track's parameters, each with its default and what
  it does. These come first, and a `'` brings them up
- shows a function's arguments as you type a call of it (signature help), with
  the one the cursor is in marked
- shows a name's arguments, type and docstring on hover, and for an argument's
  value what the library says of it
- goes to the definition of a name which a loaded file or an evaluated form
  defined, in the libraries and the runtime as well as your own files
- marks each form which is in the extempore as it is written with a `✓` at its
  end (an inlay hint), and the name of who sent it if that was someone else:
  `✓ claude`. The mark goes when the form is edited, when its name is defined
  again as something else, and when the extempore stops
- marks a form whose evaluation failed with the error, whoever sent it

It finds an extempore which is started, or started again, after the editor.

Where the editor has linked editing, changing the name in a definition changes
the places the definition names itself too, so a copy of a temporal recursion
needs renaming once: in `(define (bass beat) ... (callback time 'bass ...))`
both change. A quoted name which isn't a `callback`'s function is left alone,
since it's as likely to be a track's.

It adds three commands, which are also offered as code actions:

| command                | argument       | what it does                                                           |
| ---------------------- | -------------- | ---------------------------------------------------------------------- |
| `extempore.eval`       | `{uri, range}` | evaluates the selection, or with none the top-level form at the cursor |
| `extempore.evalBuffer` | `{uri}`        | evaluates the whole buffer                                             |
| `extempore.interrupt`  |                | stops the evaluation which is running                                  |

The range is an LSP range: lines and characters from 0. In its place
`extempore.eval` takes `lines`, the first and last line of the selection counted
from 1, for an editor whose key bindings know only those: several lines are
evaluated whole, and one is a cursor. Values and the first line of output come
back as `window/showMessage` (after the first warning, if the code logged one),
the whole output as `window/logMessage`, and an error as a diagnostic on the
first line of its form.

A client which sends `"evalResults": "response"` in its `initializationOptions`
gets each evaluation's result as the answer to its `workspace/executeCommand`
request, sent when the evaluation finishes, in place of the two messages:
`values` (one per form), `out` (what it printed), `interrupted`, `warnings` if
it logged any, and when it failed `error` (`message`, and `kind` and `line`
where extempore gives them). `range` is where the code came from: the selection
or form evaluated, or for `extempore.evalBuffer` the form which failed. Errors
are still marked as diagnostics. This suits an editor which shows results beside
the code, as the [VSCode extension](#vscode) does.

The language server offers the extempore the editor's buffers, and
[`extempore buffer`](/guides/nrepl/#from-the-command-line) reads and edits them
from outside. An edit reaches the editor as a `workspace/applyEdit` request,
against the document's version where the editor takes versioned edits, so one
which arrives after the buffer has changed is refused. For `--show` the cursor
is moved with a `window/showDocument` request for the edit's place.

An editor which can only run a shell command can use
[`extempore send`](/guides/nrepl/#from-the-command-line): pipe the selection to
it, or give it `--file` and `--line`.

### Code as it runs {#running}

An editor with semantic highlighting shows what is running where it is written:

- the name of each temporal recursion and pattern which is going: `bass` in
  `(define (bass beat) ...)`, `d1` in `(d1 ...)`. Where a file has several calls
  of `d1`, it is the one which is playing
- the steps of a studio pattern while they sound: the `c3` in
  `(note '(c2 ~ c2 c3))`, and with it the step of `(vel '(0.7 1))` the note took
  its velocity from. A sequence with a name of its own,
  `(define chords '#(...))`, is lit where it is defined
- the `play`, `play-on` or `mplay` of each note while it sounds, in a temporal recursion or
  any other function: of several, the ones whose `if` came up this time
- the name again, for an instant, on the beat of each callback, or as a pattern
  plays a note with no steps to light
- each form as it is evaluated, for an instant: the editor's own as it is sent,
  and one which another client sends (a second editor, `extempore send`) once it
  has been evaluated, if the buffer has it

Nothing has to be added to the code, and it needs no `--telemetry`. A callback
has to name its function with a symbol (`'bass`), and a sequence has to be
written out as a quoted list, vector or symbol: one with something unquoted in
it, or made by a function, can't be found. Where a name is defined more than
once, what is shown is the definition which was last evaluated. A callback is
shown [on the beat](/guides/telemetry/#events) it passes as its first argument,
which is often a little after it runs. The
[pattern language](/guides/pattern-language/) (`:>`) has its names shown and not
its steps.

The language server sends these as semantic tokens, with standard types and
modifiers so that a theme can colour them:

| what                          | type       | modifier       |
| ----------------------------- | ---------- | -------------- |
| a name which is running       | `function` | `async`        |
| a name at the instant it runs | `event`    | `async`        |
| a step or note as it sounds   | `event`    | `modification` |
| a form as it is evaluated     | `function` | `modification` |

A form which is evaluated has a token for each of its lines.

The language server tells the editor to ask again each time they change
(`workspace/semanticTokens/refresh`), so only an editor which supports that is
offered them. What it answers is what is lit at the moment the editor asks, so
an editor which is slow to ask misses what was lit in between and is never shown
something which has gone. Many editors wait a while before they ask (Neovim
takes a fifth of a second), which makes a flicker of the notes and the forms:
with `"running": "names"` in the `initializationOptions`, the language server
shows such an editor only which names are running. To have none of it, turn the
editor's semantic highlighting off.

### What a library tells an editor {#completion-values}

A Scheme function's docstring is a string at the start of its body, and its
arguments are read from the function itself. A function which another function
made has neither of its own, so describe it:

```scheme
(define (louder amount)
  "Make a track louder by amount, in dB."
  ...)

(define vel (studio:control 'vel studio:identity))
(index:describe 'vel '(pattern) "how hard each note is played, 0.0 to 1.0")
```

To have an argument's values complete, publish them as a named set and say which
arguments draw from it:

```scheme
(index:publish "zoo:animals"
               '((wombat "marsupial" "digs, and is out at night")
                 (emu "bird")
                 echidna))
(index:publish "zoo:foods/wombat" '(grass roots bark))

;; feed's first argument is an animal, and each one after it a food of that animal
(index:arguments 'feed '("zoo:animals") '("zoo:foods/{0}"))
```

A value is a name, or a list of a name, a few words to show beside it and a
sentence about it. `index:arguments` takes an entry for each of the first
arguments and, optionally, entries which repeat for the rest; an entry is a
set's name, a list of sets' names, or `#f` for an argument which takes anything.
`{0}` in a set's name stands for the call's first argument as it is written
(`'wombat` or `"wombat"`), `{1}` for its second and so on. Publish a set again
when its values change; an empty list removes it. All of this is data, so
completing calls none of the library's code.

A value is a symbol, so an editor writes it with its quote. Where an argument
takes a variable instead (the instrument in `(play syn1 60 80 1)`), publish the
set with `'names` and its values are written as they are:

```scheme
(index:publish "zoo:keepers" '((kim "mornings") (sam "nights")) 'names)
```

The studio's declarations are at the end of `libs/studio/api.xtm`. Outside the
studio, `make-instrument` publishes each instrument for `play` and `play-note`,
and `libs/core/pc_ivl.xtm` the names of its scales, chords and degrees for
`pc:scale`, `pc:chord` and `pc:diatonic`.

## Formatting {#formatting}

`extempore fmt` formats `.xtm` files: `extempore fmt FILE` or
`extempore fmt DIR` rewrites them in place, `--check` lists the ones which
aren't formatted (and exits 1 if there are any), and with no files it formats
stdin to stdout. It changes whitespace only, and indents as Racket and Clojure
code is indented. A call's arguments align with the first one when it's on the
head's line, and with the head when it isn't; a body form's body (`begin`,
`cond`, `lambda`, `let`, `when`, a `bind-func`, and anything named `define…`,
`def-…` or `with-…`) indents two columns; data (a quoted list, a vector, a list
not headed by a symbol) aligns with its first element. Whitespace at the ends of
lines and of the file goes. Line breaks stay where they are, and so do the lines
of a string or a block comment. The Extempore source tree is formatted this way,
and CI checks that it stays so.

The language server formats too, so an editor with a language client can format
on save ([Helix](#helix) with `auto-format = true`); in [Emacs](#emacs) it's
<kbd>M-x</kbd> `extempore-format-buffer`, or set `extempore-format-on-save`. The
editors' own indentation (Emacs's extempore-mode, and Helix's through
tree-sitter-extempore) follows the same rules as you type.

## Emacs {#emacs}

[extempore-emacs-mode](https://github.com/extemporelang/extempore-emacs-mode)
(Emacs 29.1 or later) is on [MELPA](https://melpa.org/): <kbd>M-x</kbd>
`package-install` <kbd>RET</kbd> `extempore-mode` <kbd>RET</kbd>. It starts
Eglot with the [language server](#language-server), so it finds a running
extempore as `extempore send` does, and shows each result at the end of its
form. Completion, eldoc and errors marked as diagnostics come from the server.

| command                                                        | keybinding         |
| -------------------------------------------------------------- | ------------------ |
| `extempore-send-dwim` (the region, or the top-level form)      | <kbd>C-M-x</kbd>   |
| `extempore-send-buffer`                                        | <kbd>C-c C-k</kbd> |
| `extempore-interrupt`                                          | <kbd>C-c C-b</kbd> |
| `switch-to-extempore` (or start Extempore if it isn't running) | <kbd>C-c C-z</kbd> |
| `extempore-repl` (`extempore repl` in a buffer)                | <kbd>C-c C-e</kbd> |
| `extempore-format-buffer` (with `extempore fmt`)               |                    |

For an extempore older than the nREPL server, set `extempore-transport` to
`legacy` and connect to its eval server with <kbd>C-c C-j</kbd>. The mode's
README has the rest.

## Sublime Text {#sublime-text}

Extempore's [Sublime Text](https://www.sublimetext.com) plugin is available from
[GitHub](https://github.com/benswift/extempore-sublime).

The plugin's commands and key bindings are documented in its
[own repo](https://github.com/benswift/extempore-sublime).

### Known issues {#known-issues}

The syntax highlighting currently doesn't cover a few edge cases---so if you end
up tinkering with `Extempore.JSON-tmLanguage` to fix anything then feel free to
submit a pull request.

## Vim {#vim}

Extempore's [vim plugin](https://github.com/timburgess/extempore.vim) is written
by Tim Burgess.

| command                           | keybinding                    |
| --------------------------------- | ----------------------------- |
| open connection to Extempore      | <kbd>LEADER</kbd><kbd>o</kbd> |
| close connection to Extempore     | <kbd>LEADER</kbd><kbd>x</kbd> |
| send enclosing block to Extempore | <kbd>LEADER</kbd><kbd>w</kbd> |
| send selection to Extempore       | <kbd>LEADER</kbd><kbd>s</kbd> |
| send entire file to Extempore     | <kbd>LEADER</kbd><kbd>a</kbd> |

The vim mode doesn't yet support multiple connections or user-specified
host/port, but pull requests are welcome.
