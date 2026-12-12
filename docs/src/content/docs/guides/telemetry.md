---
title: Telemetry
---

Extempore can report what it is doing as
[OSC](https://opensoundcontrol.stanford.edu) messages over UDP, for a display to
draw: the level and spectrum of the audio output, each piece of code as it is
evaluated, and events, which are anything with a name and a time (a callback, a
note of a pattern, a section of a piece).

Run the display in one terminal pane:

```sh
extras/telemetry/display.py
```

and start extempore with `--telemetry` in another:

```sh
extempore --telemetry
```

The display draws the spectrum, a level meter, a lane for each name which has
events, and the evals, each with a mark for whether it worked: the newest as it
was written, highlighted by
[tree-sitter-extempore](https://github.com/extemporelang/tree-sitter-extempore)
in the terminal's own colours (so it matches an editor which uses those), under
a line for each of the three before it. Each eval sits behind
a thin bar in a colour for whoever sent it, so two people's (or a person's and
an agent's) can be told apart. Where the code has a lane's name, the name is
underlined in the lane's colour and lit as each of the lane's events starts,
which shows the code that is sounding. It uses block characters in 24-bit
colour, so it runs in a pane of the terminal you perform in. It needs
[uv](https://docs.astral.sh/uv/), which builds the grammar the first time the
display runs, and for that a C compiler.

`--colours` draws it in other colours, two or more from the bottom of the
spectrum to the top. The lanes take them too:

```sh
extras/telemetry/display.py --colours 963714,f6821f,fbad41,ffe2b8
```

## Where it goes

Telemetry goes to port 7770 on the same machine, which is where the display
listens. To change that:

| option                  | effect                                        |
| ----------------------- | --------------------------------------------- |
| `--telemetry-port N`    | send to UDP port N (the display's `--port N`) |
| `--telemetry-host HOST` | send to another machine                       |

Either one implies `--telemetry`. A display on another machine has to listen on
an address the telemetry can reach: `display.py --host 0.0.0.0`.

An extempore which is already running starts and stops it from Scheme:

```scheme
(sys:telemetry-start)                     ; to 127.0.0.1:7770
(sys:telemetry-start 7771)                ; to another port
(sys:telemetry-start "192.168.1.20" 7770) ; to another machine
(sys:telemetry-stop)
```

Starting it again sends to the new place instead, and `(sys:telemetry-running?)`
says whether it is on. Before it is started, its only cost is one test of a flag
for each block of audio.

[Events](#events) also go to an editor which
[shows code as it runs](/guides/editor-support/#running), whether telemetry is
on or not. `(sys:telemetry-wanted?)` says whether there is anyone to send one
to.

## The messages

| address                 | arguments        | meaning                                                         |
| ----------------------- | ---------------- | --------------------------------------------------------------- |
| `/extempore/frame`      | `hiff`, 64 × `f` | the time, the sample rate, and the output's level and spectrum  |
| `/extempore/eval/start` | `siss`           | an eval's process, a number for it, its code, and who sent it   |
| `/extempore/eval/done`  | `siss`           | that process and number, how it ended, and an error's message   |
| `/extempore/event`      | `shh`, then more | a name, a time and a duration in frames, and then its arguments |

A frame goes out thirty times a second, from a thread of its own, whatever else
extempore is doing. Every other message waits for the next frame and goes ahead
of it in the same datagram, which is an OSC bundle. So there is one datagram for
each frame, and the frame is its last message. Messages which come to more than
8192 bytes go as several datagrams, with the frame in the last.

A frame's arguments are extempore's clock in frames, the sample rate, the
output's RMS and peak level in dB below full scale, and the level in dB of 64
bands, evenly spaced in pitch from 30 Hz to 16 kHz. The levels measure the mean
of the output channels, so sound which is out of phase between the channels
reads lower than it sounds. Silence is -100 dB.

The time is the clock which `(now)` reads and which callbacks are scheduled by.
`(now)` moves on a block of audio at a time; the time sent is evened out to move
at the sample rate between blocks, and never goes backwards.

Each Scheme process runs its evals one at a time and numbers them from 1, so it
takes the process and the number to tell one eval from another. An eval ends as
`ok`, `error`, `interrupted` or `time-limit`. One which logs an error ends as
`error` even if it goes on to return a value, with the first line it logged as
the message: `extempore send` and the editors report it as an error too. The
code of a `load-file` is reported as `load` and the file's name. Who sent it is
the name its client gave (`send` for `extempore send`, an editor's own name
through the language server; the [nREPL guide](/guides/nrepl/) has how to set
it), or an empty string for a client which gives none. Only evals which arrive
through the nREPL server are reported, which is how the editors send them.

An event's time and duration are whole frames of the same clock, and always `h`.
Its arguments follow, each of the type
[`sys:telemetry-send`](#sending-your-own-messages) would give it, so a pitch
arrives as a number. An argument with no such type (a list, a vector) goes as a
string: the first 100 characters of how it is written.

## Events

`telemetry:event` sends one: a name, the time it happens, how long it lasts (0
for something which just happens), and any arguments.

```scheme
(telemetry:event 'section (*metro* 64) (*metro* 'dur 32) 'coda)
```

The display gives each name a lane across a strip of time, with the past to the
left of a line for now and the next second and a half to its right. An event is
a mark where it starts and a low line for as long as it lasts, moving left as
its time comes and goes. A lane appears with its first event and goes a few
seconds after its last.

Three things send events without being asked:

- a `callback` which names its function with a symbol, under that name, at the
  time it will run, with the arguments the function will be called with
- the studio's patterns, for each note of a pattern, under the name it plays as
  (`d1`, or whatever `play-pattern` was given), with the note's controls: each
  one's name and then its value (`sound`, `bd`, `note`, 36)
- the pattern language (`:>`), for each note, under the pattern's name, with the
  note's value from each of the pattern's lists

So a temporal recursion has a lane as soon as it is running:

```scheme
(define bass-loop
  (lambda (beat dur)
    (play-note (*metro* beat) bass 36 80 dur)
    (callback (*metro* (+ beat (* .5 dur))) 'bass-loop (+ beat dur) dur)))
```

This one is called back half a duration before the beat its note plays on. Its
marks are on the beat, because it passes the beat as its first argument: where
that comes after the time of the callback, and no further after it than the
callback is from now, it is taken to be what the callback is for. A piece which
does it some other way can redefine `telemetry:callback-due` (in
`runtime/scheme.xtm`), which is given the callback's time and a list of its
arguments and returns the time to show.

A loop can also send its own events, which can then have a duration, and
schedule itself with `callback-unreported`, which is `callback` without the
event:

```scheme
(define bass-loop
  (lambda (beat dur)
    (play-note (*metro* beat) bass 36 80 dur)
    (telemetry:event 'bass (*metro* beat) (*metro* 'dur dur) 36)
    (callback-unreported (*metro* (+ beat (* .5 dur))) 'bass-loop (+ beat dur) dur)))
```

The libraries use `callback-unreported` for their own machinery (clocks, polls,
note-offs), which is why none of it has a lane.

The strip of time is in seconds: the display knows of no beats or bars. A piece
with a pulse can give it a lane to read the others against, with an event at
each time it counts:

```scheme
(define pulse
  (lambda (beat)
    (telemetry:event 'pulse (*metro* beat) 0)
    (callback-unreported (*metro* (+ beat .5)) 'pulse (+ beat 1))))

(pulse (*metro* 'get-beat 1))
```

The times are whatever the piece counts in: every fourth beat, each cycle of a
pattern, groups of uneven length, or a lane each for two tempos.

With telemetry off and no editor showing code as it runs, `callback` costs what
it did. With either, a named one takes 2 to 8 microseconds longer to schedule
(measured over 100,000 of them on one machine), which doesn't move the time it
runs. Callbacks scheduled from xtlang aren't events.

## Writing another display

A display needs no timer and no clock. Read a datagram, take in each message of
its bundle, and draw if one of them was a frame. Place everything by the time
the frame carries: an event is `(time - now) / rate` seconds away. `display.py`
keeps only the events and evals it is still drawing, and its dependencies are
only for colouring the code.

## Sending your own messages

`sys:telemetry-send` sends a message to wherever the telemetry is going, with
the next frame:

```scheme
(sys:telemetry-send "/piece/density" 0.4)
(sys:telemetry-send "/piece/section" 'coda 3)
```

Strings and symbols go as OSC strings (cut off at 2048 bytes), integers as `i`
(or `h` if they need 64 bits), other numbers as `f`, and `#t` and `#f` as `T`
and `F`. When telemetry isn't running it sends nothing and returns `#f`, so code
which calls it needn't check first. The display ignores addresses it doesn't
know.

## Reading the audio output from xtlang

The spectrum comes from a tap on the audio device's output, which xtlang can
read as well. `audio_tap_read` copies the newest frames into a buffer, oldest
first:

```xtlang
(bind-func output_peak
  (lambda ()
    (let ((frames:float* (salloc 1024))
          (peak:float 0.0))
      (audio_tap_read frames 1024)
      (doloop (i 1024)
        (if (> (fabs (pref frames i)) peak)
            (set! peak (fabs (pref frames i)))))
      peak)))
```

Each frame is the mean of the output's channels. `audio_tap_read` returns how
many frames the tap has seen, so the difference between two calls' results is
how many of the second call's frames are new. The tap holds the last 16384
frames, and anything older reads as silence. So does everything the first time
it is called, because that call is what switches the tap on.

Only the audio device feeds the tap, so it stays empty under `extempore render`
and `--no-audio`.
