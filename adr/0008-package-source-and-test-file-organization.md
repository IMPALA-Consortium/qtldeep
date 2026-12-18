# 0008. Package source and test file organization

Date: 2026-12-07

## Status

Accepted

## Context

Without a convention, related code spreads across files as a package grows.
Finding the code behind a function, and keeping tests in step with the code
they test, becomes harder. The gsm packages organize source files by
function, and the R Packages book and testthat recommend a one-to-one
correspondence between source and test files.

## Decision

We will organize source and test files as follows.

**Source files**

- Each user-facing function and each result type has its own source file,
  named after it. The file holds the function or type together with its
  methods, constructors and validators.
- Internal helpers are grouped by topic in files with a common prefix that
  marks them as internal.
- One file holds documentation shared across functions and is loaded
  first; one file holds the package-level documentation.

**Test files**

- Each test file mirrors the source file it tests and carries the same
  name with a test prefix.
- Each test is placed in the file of its main subject; tests are not split
  across files.
- Shared test data and test helpers live in testthat helper files in the
  tests folder, not in the package source, so they are neither installed
  nor counted towards test coverage.

## Consequences

- Code and its tests are easy to find, and coverage can be reviewed per
  source file.
- There are more, smaller files.
- Methods sit with their result type rather than with their generic, so all
  behaviour of one type is in one place, while the methods of one generic
  are spread over several files.
- Some tests exercise several source files and are placed by judgement.

## References

- gsm: <https://github.com/Gilead-BioStats/gsm>
- Wickham H, Bryan J. R Packages, 2nd edition, chapter "Designing your
  test suite": <https://r-pkgs.org/testing-design.html>
- testthat, "Special files":
  <https://testthat.r-lib.org/articles/special-files.html>
