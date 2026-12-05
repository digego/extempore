---
id: TASK-043
title: Consolidate OSC.cpp UDP/TCP + Windows/POSIX duplication
status: Done
assignee: []
created_date: '2026-04-19T02:05:00Z'
updated_date: '2026-12-05T12:15:48Z'
labels:
  - cpp
  - refactor
dependencies: []
priority: medium
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
src/OSC.cpp — 1700+ lines with UDP and TCP paths each duplicated across Windows
(networking-TS experimental) and POSIX. Byte-swap helpers (lines 93-222)
reimplement \_\_builtin_bswap\*. Std::byteswap (C++23) will eventually replace
them.

Large standalone project — its own PR. Follow-up from #419.
<!-- SECTION:DESCRIPTION:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
Closed by audit 2026-12-05: the Networking TS paths went in d7daeadb, the socket paths were folded into one RAII UdpSocket type in beaa4ac3, and the byte-swap helpers use std::byteswap (a62b9249); src/OSC.cpp is now 832 lines. Remainder: TCP-OSC is still POSIX-only (a Windows stub at src/OSC.cpp:314).
<!-- SECTION:NOTES:END -->
