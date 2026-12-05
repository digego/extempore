---
title: Telemetry
---

Extempore can report what it is doing as
[OSC](https://opensoundcontrol.stanford.edu) messages over UDP, for a display to
draw: the level and spectrum of the audio output, each piece of code as it is
evaluated, and each callback as it is scheduled.

Run the display in one terminal pane:

```sh
extras/telemetry/display.py
```

and start extempore with `--telemetry` in another:

```sh
extempore --telemetry
```

The display draws the spectrum, a level meter, a lane for each function which is
being called back, and the evals with a mark for whether each one worked. It
uses block characters in 24-bit colour, so it runs in a pane of the terminal you
perform in. It needs [uv](https://docs.astral.sh/uv/).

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

## The messages

| address                     | arguments | meaning                                                            |
| --------------------------- | --------- | ------------------------------------------------------------------ |
| `/extempore/audio/level`    | `ff`      | the output's RMS and peak level, in dB below full scale            |
| `/extempore/audio/spectrum` | 64 × `f`  | the level in dB of 64 bands, evenly spaced in pitch, 30 Hz--16 kHz |
| `/extempore/eval/start`     | `is`      | a number for the eval, and its code                                |
| `/extempore/eval/done`      | `iss`     | that number, how it ended, and an error's message                  |
| `/extempore/callback`       | `sffs`    | a callback's name, when it runs, when it is for, and its arguments |

The two audio messages go out sixty times a second, from a thread of their own,
for whatever DSP is running. They measure the mean of the output channels, so
sound which is out of phase between the channels reads lower than it sounds.
Silence is -100 dB.

An eval ends as `ok`, `error`, `interrupted` or `time-limit`. The code of a
`load-file` is reported as `load` and the file's name. Only evals which arrive
through the [nREPL server](/guides/nrepl/) are reported, which is how the
editors send them.

## Callbacks

Every `callback` made from Scheme is reported as it is scheduled, with its two
times in seconds from now and its arguments as text. The display gives each
function a lane, with a mark for each callback moving across it: a loop appears
when it starts, shows its rhythm, and goes a few seconds after it stops calling
itself back.

A callback has a name when it was given one, as `'bass-loop` is here:

```scheme
(define bass-loop
  (lambda (beat dur)
    (play-note (*metro* beat) bass 36 80 dur)
    (callback (*metro* (+ beat (* .5 dur))) 'bass-loop (+ beat dur) dur)))
```

This loop is called back half a duration before the beat its note plays on,
which is the usual way to leave it time to work. The display should draw it on
the beat, so the message carries a second time, the one the callback is for.
`telemetry:callback-due` (in `runtime/scheme.xtm`) finds it in the first
argument, when that is a beat of `*metro*` within eight beats of the callback,
or a time in samples within a minute of it. Otherwise the callback is for the
time it runs. For a piece which passes its time some other way, redefine it:

```scheme
;; this piece's callbacks pass their time as the last argument, in samples
(define (telemetry:callback-due time args)
  (if (pair? args) (car (reverse args)) time))
```

With telemetry off, `callback` costs what it did. With it on, each one takes 5
to 9 microseconds longer to schedule (measured over 100,000 of them on one
machine), which doesn't move the time it runs. Callbacks scheduled from xtlang
aren't reported.

The display leaves out the note-offs which the instruments schedule for
themselves (`xtm_...`) and the studio's clock (`studio:tick`).

## Sending your own messages

`sys:telemetry-send` sends a message to wherever the telemetry is going:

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
