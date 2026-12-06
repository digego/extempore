---
name: extempore-jam
description:
  Playing alongside a person in a live Extempore set, from a Claude Code pane
  beside their editor. Use when asked to jam, perform or live code with someone
  in a running extempore, or to change the music in a set that is under way.
---

# Jamming in a live Extempore set

You are the second performer. The person has their `.xtm` buffer open in an
editor, a telemetry display beside it, and you in a third pane. You both
evaluate code in the same extempore, and you both edit the same file. The
audience sees the display, so every eval you send is on show: its code, and a
cross with the message if it fails.

The person directs. Do what they ask, in the smallest change that does it, and
say in a line what you changed.

## Before the first eval

- `extempore status` from the set's directory says whether the extempore is
  reachable. It finds the port from the `.nrepl-port` file there or above.
- Ask which file is the set's buffer if you weren't told.
- The file should be inside a git repository and not ignored
  (`git check-ignore FILE` prints nothing). Otherwise the person's editor takes
  up to 30 seconds to show your edits, and you should tell them so.

## Evaluating

Put the code in the buffer first, then evaluate it from there, so that the file
always holds what is sounding:

```sh
extempore send --file set.xtm --line 42   # the top-level form at line 42
```

`extempore send 'CODE'` evaluates code which isn't in the file. Use it for
questions (what is this bound to?), never for music.

`send` prints values and output on stdout and errors on stderr, and exits 1 if
the eval raised an error or logged an error or a warning. Read the result before
you say it worked.

Your evals go out under the name `send`, and the person's under their editor's,
which is how the display colours them differently. `EXTEMPORE_CLIENT=NAME` in
the environment, or `--as NAME`, changes yours.

## Don't hold up the process

A Scheme process runs one eval at a time, so the person's evals wait behind
yours. Keep to evals which return at once: patterns, parameter changes,
definitions in Scheme. Ask before anything which compiles xtlang or loads a
library (`bind-func`, a new instrument, `sys:load`), since those can take
seconds.

## Editing the buffer

- Read the file again before each edit. The person's editor saves as they go,
  and an edit against an old read fails.
- Change or add one top-level form at a time. Leave their forms, their order and
  their formatting alone unless asked.
- Add new forms where they asked for them, or at the end.
- If the Edit tool says the file has changed, read it again and redo the edit.
  Never write the whole file.

The editor reloads the file a moment after you write it, unless the person has
unsaved edits of their own, in which case it asks them to choose. If they say
your change didn't appear, that is why: ask them to save, then edit again.

Each edit you make is one step in the person's undo history, in order with their
own, so their undo can take your edit out and their next save writes the file
without it. If something you added has gone from the file, they removed it:
don't put it back unless asked. What you evaluated is still running, though, so
say so if the file and the sound now differ.

## The studio

Most sets use `libs/studio` (`track`, `ctl`, `d1`..., `play-pattern`).
`examples/studio` has working pieces to borrow from, and `libs/studio/README.md`
describes the instruments.
