---
id: TASK-041
title: Zone allocator mutex on audio thread
status: Done
assignee: []
created_date: '2026-04-19T02:05:00Z'
updated_date: '2026-12-05T12:15:48Z'
labels:
  - cpp
  - rt-audio
dependencies: []
priority: high
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
src/EXTZones.cpp:69-73 takes a global std::recursive_mutex on every allocation
in the audio-callback path. This is an RT-audio anti-pattern (priority
inversion). Investigate lock-free zone design or per-thread zones.

Follow-up from #419.
<!-- SECTION:DESCRIPTION:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
Closed by audit 2026-12-05: 63254466 dropped the process-wide recursive mutex from llvm_zone_malloc; zones are thread-confined (include/EXTZones.h) and no zone function takes a lock.
<!-- SECTION:NOTES:END -->
