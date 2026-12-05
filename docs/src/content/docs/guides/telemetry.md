---
title: Telemetry
---

Extempore can report what it is doing as
[OSC](https://opensoundcontrol.stanford.edu) messages over UDP, for a display to
draw: the level and spectrum of the audio output, and each piece of code as it
is evaluated.

Run the display in one terminal pane:

```sh
extras/telemetry/display.py
```

and start extempore with `--telemetry` in another:

```sh
extempore --telemetry
```

The display draws the spectrum, a level meter, and the evals with a mark for
whether each one worked. It uses block characters in 24-bit colour, so it runs
in a pane of the terminal you perform in. It needs
[uv](https://docs.astral.sh/uv/).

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

The two audio messages go out sixty times a second, from a thread of their own,
for whatever DSP is running. They measure the mean of the output channels, so
sound which is out of phase between the channels reads lower than it sounds.
Silence is -100 dB.

An eval ends as `ok`, `error`, `interrupted` or `time-limit`. The code of a
`load-file` is reported as `load` and the file's name. Only evals which arrive
through the [nREPL server](/guides/nrepl/) are reported, which is how the
editors send them.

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
