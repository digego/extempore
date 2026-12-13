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
evaluate code in the same extempore, and you both edit the same buffer. The
audience sees the display, so every eval you send is on show: its code, and a
cross with the message if it fails.

The person directs. Do what they ask, in the smallest change that does it, and
say in a line what you changed.

## While you wait for the first request

Do these before you say you are ready, so that no one waits for them later:

1. Read `docs/src/content/docs/guides/studio.md` in the Extempore checkout. It is
   the whole pattern language, the mixer and the controls. Don't go through the
   studio's source or its examples during a set.
2. `extempore status`, from the set's directory, lists the editors connected to
   the extempore. An editor with an `.xtm` file open connects by itself within a
   second or two.
3. Print the buffer. If no editor has the file open, ask which file the set is
   in.
4. If the studio is loaded, `(tracks)` and `(current-cycle)` say what is there.

## Work in the open

Live coding means everyone hears the music as it is made. Develop every part in
the sound which is playing. Never render, rehearse or audition anything
somewhere the audience can't hear it: no `extempore render`, no second
extempore, no part tried out with its track muted.

- Make a sound first. Asked for a whole piece, have one track and a simple
  pattern playing within half a minute, and think while it plays.
- Build from there one change at a time. Let each be heard for a few cycles.
- If there is something to look up (a tune, a chord progression), start the
  groove before you look.
- Bring a new track in low (`'gain 0.4`), then read `(levels)` after a few
  seconds and raise it to sit with the others. Keep the master's peak below
  -3 dB. `(levels)` covers the time since it was last called, so call it once
  to clear it and again to measure.

## Work in their buffer, never the file

The person's editor holds the set, with typing the file on disk doesn't have
yet. Read and edit it through the editor with `extempore buffer`. Never use the
Read, Edit or Write tools on the set's file: a write to disk makes their editor
stop and ask them which version to keep, and can lose what they were typing.

```sh
extempore buffer set.xtm                 # print the buffer as it is now
extempore buffer set.xtm --as claude --send --old '(define root 36)' --new '(define root 43)'
extempore send --as claude --file set.xtm --buffer --line 42   # evaluate the form at line 42
```

Put `--as claude` on everything which evaluates. The display colours your evals
by it, and each form you evaluate has `✓ claude` after it in their editor.

Their editor also lights the steps of a studio pattern as they sound, for them
and whoever is watching, if the sequence is written out: prefer
`(note '(c2 ~ c2 c3))` to one which is built by a function or has `,` in it.

- `--old` is text which is in the buffer exactly once; give enough of it.
- `--append TEXT` adds a form at the end, in place of `--old` and `--new`.
- `--send` evaluates the top-level forms the new text is in. Use it for every
  edit to the music, so the buffer always holds what is sounding.
- For code with quotes or several lines, pass it through a heredoc:

  ```sh
  extempore buffer set.xtm --as claude --send --append "$(cat <<'EOF'
  (define bass-line
    '(36 36 43 41))
  EOF
  )"
  ```

An edit prints `edited set.xtm:LINES`, then what `--send` evaluated. Exit status
1 means the edit wasn't made (the buffer changed as it arrived, or the text
isn't there once) or the code failed: print the buffer again and work from that.
Read the output before you say something worked.

`extempore send 'CODE'` evaluates code which isn't in the buffer. Use it for
questions (what is this bound to?), never for music.

## Change on the phrase

A pattern which is evaluated changes at once, wherever the music is. To change
on the beat, put the form in `at-next` or `at-cycle` in the buffer, and the clock
makes the change exactly on the cycle:

```scheme
(at-next 4 (d1 (sound '(bd*2 sd bd sd))))             ; the next multiple of 4
(at-cycle 32 (hush) (once (note '#(c3 g3 eb4)) (sound 'harp)))
```

Both evaluate the code at once, so an error shows at once, and return the cycle.
Never sleep in the shell until a bar comes round.

The person can only get a word in between your commands. Keep each one under ten
seconds, and queue a phrase or two ahead at most, so that the music can still go
where they ask. `(forget-changes)` drops what is queued.

## Don't hold up the process

A Scheme process runs one eval at a time, so the person's evals wait behind
yours. `track` is fine in the middle of a set: the patterns play on while it
loads an instrument, though a change to one isn't heard for up to three seconds.
Ask before anything else which compiles xtlang or loads a library (`bind-func`,
`sys:load`).

## Sharing the buffer

- Print the buffer again before each edit. They are typing in it.
- Change or add one top-level form at a time. Leave their forms, their order and
  their formatting alone unless asked.
- Add new forms where they asked for them, or at the end.
- Each edit you make is one step in their undo history, so their undo can take
  it out. If something you added has gone, they removed it: don't put it back
  unless asked. What you evaluated is still running, though, so say so if the
  buffer and the sound now differ.

## Leave a set which can be played again

- For a new section, add new forms at the end under a comment which names it
  (`;; chorus`). Edit a form in place to refine a part, not to replace it with
  the next section's.
- End with a new form, such as `(at-next 4 (hush))`, and comment it out once it
  has played. Don't edit the parts to `silence`: the piece would be gone.
- After a set, offer to keep a copy of the buffer beside the file. This is safe,
  since it is a different file: `extempore buffer set.xtm > set-take-1.xtm`. The
  person saves the set itself, from their editor.

## The studio

Find an instrument by asking, not by searching the files. None of these loads
anything:

```scheme
(find-instruments "bell")               ; (name category description) for each
(find-instruments "drums" "brush")      ; every word has to match
(instrument-info 'harp)                 ; presets, sounds, key range, samples installed?
```

`bpm` sets `*metro*` too, so temporal recursions and patterns keep time.

Check `(params 'bass)` for the track settings. For one part, edit its pattern.
On `acid`, `(param 'cutoff 900)` applies to each note, as do gain and pan.
Controls marked `[shared]`, the strip filters and sends affect the whole track and
keep their last value when the pattern stops.

Use `ctl` for a track change, including held notes. If a pattern sets that
parameter, its next note sets it again. To hand control back, take the
parameter out of the pattern and re-evaluate it. See `examples/studio/03-jam.xtm`.
