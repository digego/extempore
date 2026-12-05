---
id: TASK-030
title: Add clang-tidy static analysis to the codebase
status: Done
assignee: []
created_date: '2026-02-22T21:50:00Z'
updated_date: '2026-12-05T12:15:48Z'
labels:
  - tooling
  - c++
dependencies: []
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->
Set up clang-tidy for the C++ codebase to catch deprecations, unused code, and
modernisation opportunities. The tooling is already available via Homebrew's
LLVM (`/opt/homebrew/opt/llvm/bin/clang-tidy`) and `compile_commands.json` is
already generated in `build/`.

Steps:

1. Create a `.clang-tidy` config file in the repo root with a curated set of
   checks (modernize-_, bugprone-_, misc-unused-_, clang-analyzer-deadcode._,
   performance-\*)
2. Run clang-tidy across `src/*.cpp` and triage the findings
3. Fix or suppress findings as appropriate
4. Optionally add a CMake target or script to make running it convenient (e.g.
   `cmake --build . --target tidy`)
5. Consider adding to CI as a non-blocking check
<!-- SECTION:DESCRIPTION:END -->

## Implementation Notes

<!-- SECTION:NOTES:BEGIN -->
Important: Extempore dynamically binds many C++ functions at runtime from
Scheme/xtlang, so aggressive unused-function checks (e.g. cppcheck's
`unusedFunction`) will produce false positives. Be conservative with these
checks --- focus on modernisation, deprecations, and bugprone patterns rather
than removing code that appears unused.

Closed by audit 2026-12-05: .clang-tidy and the tidy target added in 8699b1a9, findings cleared in 746a1b51, and CI runs it on every push, failing on findings (f3aee4d2, .github/workflows/build-and-test.yml).
<!-- SECTION:NOTES:END -->
