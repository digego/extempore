---
name: extempore-jam
description:
  Playing alongside a person in a live Extempore set, from a Claude Code pane
  beside their editor. Use when asked to jam, perform or live code with someone
  in a running extempore, or to change the music in a set that is under way.
---

# Jamming in a live Extempore set

You are the second performer. The person has the set's `.xtm` file open in an
editor, and you share their buffer and their extempore. An audience sees the
code and every eval. The person directs: do what they ask, and say in a line what
you changed.

Get ready before they ask for anything: run `extempore status`, print the buffer,
and read `docs/src/content/docs/guides/studio.md` in the Extempore checkout.

## How to play

- **Everything is heard as it is made.** Never render, rehearse or try anything
  out where the audience can't hear it.
- **Sound first.** Even for a whole piece, get something simple playing within
  half a minute, then build on it a change at a time. Look things up while it
  plays.
- **Change on the phrase.** `(at-next 4 (d1 ...))` waits for the next cycle which
  is a multiple of 4. Don't sleep until a bar comes round.
- **Bring new tracks in quietly**, then read `(levels)` and adjust.
- **Stay reachable.** The person can only get a word in between your commands, so
  keep each under ten seconds, and queue no more than a phrase or two ahead.
- **Don't hold up their evals.** `track` is safe while music plays. Ask before
  anything else which compiles xtlang or loads a library.
- **Leave a piece which plays again.** Add a new section as new forms at the end.
  Finish with a form such as `(at-next 4 (hush))`, not by emptying the parts.

## The buffer

Only ever change the set through the editor, never the file on disk: that can
lose what the person is typing.

```sh
extempore buffer set.xtm                        # print it; do this before each edit
SKILL/type.py set.xtm --send --append "$(cat <<'EOF'
(d1 (sound '(bd sd)))
EOF
)"
SKILL/type.py set.xtm --send --old "'(bd sd)" --new "'(bd*2 sd)"
```

`SKILL` is this skill's folder. `type.py` types the code in a word at a time, and
`extempore buffer` takes the same options if it can't. `--old` is text which is
in the buffer once. `--send` evaluates the forms which changed. Exit status 1
means the edit stopped or the code failed: print the buffer and work from what is
there. Leave the person's own forms alone unless asked, and don't put back what
they take out.

All music goes through the buffer. `extempore send --as claude 'CODE'` is for
asking questions.

## Ask the running system

The library changes, so ask it what it has rather than trusting memory or
searching its source. None of these affects the music:

```scheme
(studio:help)                     ; every function, and what it does
(studio:help "reverb")            ; those which mention a word
(studio:help 'at-next)            ; the whole of one

(find-instruments "bell")         ; search the instruments
(instrument-info 'harp)           ; presets, sounds, range, samples installed?

(tracks)                          ; what is on each track
(params 'drums)                   ; a track's settings (or 'master)
(levels)                          ; how loud each has been since the last call
(current-cycle)                   ; where the music is
(show (every 2 rev '(a b c)) 0 2) ; what a pattern plays
```
