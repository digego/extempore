---
id: TASK-045
title: Redesign rreplace/rsplit API with explicit capacity
status: Done
assignee: []
created_date: '2026-04-19T02:05:00Z'
updated_date: '2026-12-05T12:15:48Z'
labels:
  - cpp
  - refactor
  - xtlang
dependencies: []
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
rreplace and rsplit currently pass fixed-size char\* buffers from xtlang
(libs/core/adt.xtm uses salloc 2048/4096). #419 added a ceiling check that
returns false if the output would overflow, but the proper fix is an API that
passes capacity, or returns std::string.

Requires coordinated changes in runtime/bitcode.ll type signatures and adt.xtm
callers. Scope it as its own PR.

Follow-up from #419.
<!-- SECTION:DESCRIPTION:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
Closed by audit 2026-12-05: rsplit and rreplace take their buffer sizes, with matching runtime/bitcode.ll declarations and adt.xtm callers, in 147ab7bd.
<!-- SECTION:NOTES:END -->
