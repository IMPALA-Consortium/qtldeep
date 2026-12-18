# 0001. Quality control and way of working

Date: 2026-12-04

## Status

Accepted

## Context

The package produces risk signals for clinical trial oversight. Users must
be able to trust that every change was tested and is traceable to a
documented requirement. Without an agreed process, untested changes reach
the released code, tests drift away from requirements, code style diverges
between contributors and untested code accumulates. A small team cannot
afford to block every change on a second person's review.

## Decision

We will use the following quality control process.

**Branching**

- The main branch is protected. Changes reach it only through pull
  requests with passing checks; direct pushes are not allowed.
- A development branch is optional. It may collect several issues before a
  release; without it, issue branches merge into the main branch.
- Every change starts from an issue and is developed on its own issue
  branch, named after the issue number.

**Required checks**

- A pull request merges only when all required checks pass: R CMD check
  on several operating systems and R versions without errors or warnings,
  the qcthat report without failing or missing tests, and test coverage.

**Pull request review**

- Review of a pull request by another person is explicitly not required.
  The author may merge once the required checks pass.
- Authors may request a review when they want a second opinion, for
  example on statistical methods or the public interface.

**Coding assistants**

- The use of AI coding assistants such as GitHub Copilot and Claude is
  explicitly encouraged for writing code, tests and documentation.
- The author remains responsible for every change, whoever or whatever
  wrote it; the same required checks apply.

**Requirements traceability with qcthat**

- Issues describe requirements. Larger work is split into sub-issues.
- Every issue that changes testable code is linked to at least one test
  that demonstrates the requirement. qcthat reports the linked tests and
  their results on each pull request and release.
- Not every test is linked to an issue. Tests for edge cases, input
  validation, output classes and other boilerplate stand on their own.
- Tests are expressive: their descriptions state the behaviour under test,
  and they cover the main functionality first, then edge cases.

**Code style**

- Code follows the tidyverse style guide and is formatted with styler
  before merging.

**Test coverage**

- Test coverage is 100%. Coverage is measured on every pull request, and a
  drop below 100% must be resolved before merging.
- Code that needs the torch deep learning backend may be excluded from
  coverage in automated checks if the backend cannot be installed there.
  Locally, with the backend installed, all tests run without exclusions and
  coverage stays at 100%.

## Consequences

- Every released change can be traced from requirement to test result,
  which supports audit.
- Without required review, quality rests on the tests, the qcthat links
  and the automated checks; gaps in tests are not caught by a reviewer.
- Changes merge without waiting for a second person, which keeps a small
  team fast.
- Coding assistants speed up writing tests and reaching full coverage;
  generated code must meet the same standards as any other code.
- Protected branches and required checks slow down small fixes; there is
  no shortcut around the checks.
- Linking only requirement-level tests keeps reports readable, but requires
  judgement about which tests demonstrate a requirement.
- 100% coverage forces tests for error paths and rarely used options.
- Excluding backend-dependent code in automated checks means model fitting
  is only verified locally until the backend runs in automated checks;
  contributors must run the full test suite locally before merging.
- Automatic formatting removes style discussions, at the cost of
  occasional large formatting-only diffs.

## References

- qcthat: <https://github.com/gilead-public/qcthat>
- gsm.utils (shared CI workflows): <https://github.com/gilead-public/gsm.utils>
- R CMD check and GitHub Actions for R: <https://github.com/r-lib/actions>
- torch for R: <https://torch.mlverse.org>
- testthat: <https://testthat.r-lib.org>
- covr: <https://covr.r-lib.org>
- styler: <https://styler.r-lib.org>
- The tidyverse style guide: <https://style.tidyverse.org>
- GitHub Copilot: <https://docs.github.com/en/copilot>
- Claude Code: <https://docs.anthropic.com/en/docs/claude-code/overview>
- GitHub, about protected branches:
  <https://docs.github.com/en/repositories/configuring-branches-and-merges-in-your-repository/managing-protected-branches/about-protected-branches>
