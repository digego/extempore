---
id: TASK-073
title: Check the telemetry message rate on a real Mac
status: Done
assignee: []
created_date: '2026-12-05T12:04:58Z'
updated_date: '2026-12-06T05:25:18Z'
labels:
  - macos
  - telemetry
dependencies: []
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
The telemetry thread (watchAudio in src/Telemetry.cpp) waits 33.3 ms between sends, for 30 a second. When it waited 16.7 ms, the macOS CI runners woke it about 100 ms late and it sent about 10 a second, so the rate tests in tests/nrepl/test_telemetry.py were relaxed (bef94e59); they now ask for more than 3. Linux and Windows runners manage the full rate. It's unknown whether a real Mac in an interactive session does too, or whether macOS timer coalescing slows the display there as well. If it does, a candidate fix is raising the thread's QoS to QOS_CLASS_USER_INTERACTIVE (pthread_set_qos_class_self_np). Background: 3cecd29e fixed the --no-audio clock running slow under late wakeups; this task is only about the telemetry thread's own rate.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [x] #1 The rate of /extempore/frame messages is measured on daysy, from a session started in a terminal, both with --no-audio and with an audio device
- [x] #2 If the rate is well under 30 a second, the telemetry thread is changed so a real Mac reaches about 30, and the change builds on every CI platform
- [x] #3 The result is recorded in the task notes, including whether the CI thresholds in test_telemetry.py can be raised again
<!-- AC:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
Measured on daysy (MacBook Pro M3 Max, macOS 27.0.1, on AC power) on 2026-12-06, at 09b3d9a7, where the thread sends 30 frames a second. Twenty seconds of /extempore/frame in each case:

- from an ssh session, --no-audio: 30.0 frames a second; gap between frames median 33.3 ms, p95 37.2, max 38.2
- from an ssh session, audio device (MacBook Pro Speakers, 44100 Hz, 1024 frames): 30.0; median 33.3, p95 37.5, max 38.9
- from Terminal.app, --no-audio: 30.0; median 33.4, p95 37.2, max 38.4
- from Terminal.app, audio device: 30.0; median 33.3, p95 37.4, max 38.6

So a real Mac reaches the full rate and the thread is unchanged (#2 does not apply). macOS wakes it up to 5 ms late and it catches up on the next frame; the clock each frame carries moves as far as the wall clock did (step minus gap: sd under 0.3 ms), so nothing drifts. The same on weddle has an sd of 0.13 ms between frames, against 2.3 ms here.

The CI thresholds stay as they are: they allow for the macOS runners, which this did not measure. It was not measured at 60 frames a second, which the thread no longer sends.
<!-- SECTION:NOTES:END -->
