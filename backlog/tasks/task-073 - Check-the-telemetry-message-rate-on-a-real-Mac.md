---
id: TASK-073
title: Check the telemetry message rate on a real Mac
status: To Do
assignee: []
created_date: '2026-12-05T12:04:58Z'
labels:
  - macos
  - telemetry
dependencies: []
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
The telemetry thread (watchAudio in src/Telemetry.cpp) waits 16.7 ms between sends, for 60 a second. On the macOS CI runners it wakes about 100 ms late and sends about 10 a second, so the rate tests in tests/nrepl/test_telemetry.py were relaxed to more than 5 (bef94e59). Linux and Windows runners manage the full rate. It's unknown whether a real Mac in an interactive session does too, or whether macOS timer coalescing slows the display there as well. If it does, a candidate fix is raising the thread's QoS to QOS_CLASS_USER_INTERACTIVE (pthread_set_qos_class_self_np). Background: 3cecd29e fixed the --no-audio clock running slow under late wakeups; this task is only about the telemetry thread's own rate.
<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria
<!-- AC:BEGIN -->
- [ ] #1 The rate of /extempore/audio/level messages is measured on daysy, from a session started in a terminal, both with --no-audio and with an audio device
- [ ] #2 If the rate is well under 60 a second, the telemetry thread is changed so a real Mac reaches about 60, and the change builds on every CI platform
- [ ] #3 The result is recorded in the task notes, including whether the CI thresholds in test_telemetry.py can be raised again
<!-- AC:END -->
