---
id: TASK-025
title: Use ORC DefinitionGenerator for adhoc alias resolution
status: To Do
assignee: []
created_date: '2026-02-19T02:23:00Z'
updated_date: '2026-12-05T12:15:57Z'
labels:
  - llvm
  - jit
  - cleanup
dependencies: []
references:
  - src/EXTLLVM.cpp
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
The current adhoc alias map (sAdhocAliases in EXTLLVM.cpp) resolves counter-less
adhoc names by maintaining a std::unordered_map in application code. The more
LLVM-native approach would be to implement a custom ORC DefinitionGenerator that
intercepts failed lookups and resolves the counter-less name to its counter-ful
equivalent at the JIT layer.

This would move the alias resolution into the JIT's own symbol resolution
pipeline rather than wrapping it in getFunctionAddress().
<!-- SECTION:DESCRIPTION:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
Archived by audit 2026-12-05: an alternative to TASK-026; the comment above sAdhocAliases in src/EXTLLVM.cpp (151b1727) prefers resolving the alias at compile time, which is TASK-026's approach.
<!-- SECTION:NOTES:END -->
