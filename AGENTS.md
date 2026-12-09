# Agent instructions

## Test writing style

Tests serve as validation evidence and are read by validation leads, not
only developers. Write them so a reader without R expertise can follow.

### Linking tests to issues

- Issues list **features**, not requirements; features are not split
  into further sub-issues.
- Tag a test with an issue by ending its `test_that()` description with
  `(#N)`. Tag only the few tests that demonstrate a feature of that
  issue; leave other unit tests untagged.
- Test names state the expected behaviour in plain language, e.g.
  “perfect predictions produce no flags (#2)”.
- Keep tagged tests focused on the features of their issues. Move checks
  that belong to no tagged issue into separate, untagged tests.
- A test that introduces an anomaly may check how it is detected and how
  it is explained, and carry one tag per issue, e.g. `(#2, #5)`. Extend
  such a test instead of writing a second test with the same anomaly.

### Comments

- Start every tagged test with a `# Strategy:` comment of a few lines:
  what the test data looks like and which outcome proves the feature,
  e.g. “raise the lab values of one participant; that participant must
  be flagged high for lab”.
- In tagged tests, put a short plain-language comment above every
  statement, saying what it sets up or what the check shows, e.g.
  `# ae is too low: z is negative`.
- Untagged tests follow the general rule: comment only what the code
  cannot show.

### Readable code

- Prefer clear code over compact base R idioms such as
  [`tapply()`](https://rdrr.io/r/base/tapply.html),
  [`setNames()`](https://rdrr.io/r/stats/setNames.html) or
  [`unname()`](https://rdrr.io/r/base/unname.html).

- Work with data frames in dplyr style
  ([`filter()`](https://rdrr.io/r/stats/filter.html), `pull()`,
  `mutate()`, `summarise()`, joins), never by indexing such as
  `df$x[df$y == 1]` or `df[cond, ]`, e.g.

  ``` r

  site01_lab_z <- scr$attribute_scores %>%
    filter(site_id == "site01", attribute == "lab") %>%
    pull(z)
  ```

  dplyr is attached for all tests in `tests/testthat/helper-scoring.R`.

- Do not loop over two or three cases; write each case out.

- Unpack helper results immediately into named variables and use only
  those, e.g.

  ``` r

  simulated <- make_scoring_data()
  data <- simulated$data
  pred <- simulated$pred
  ```

- No cryptic abbreviations such as `sd`, `d`, `p`, `w`.

- Name scoring results (`hsps` objects) `scr`, or `scr_<variant>` when a
  test or document holds several, e.g. `scr_funnel`, `scr_ecdf`,
  `scr_shuffled`; never `res`.

- Name fitted models `m`, or `m_<variant>` when there are several, e.g.
  `m_mse`, `m_lstm`, `m_ae`; never `fit`. This applies to package code,
  tests, examples, vignettes and the README.

- Name single values by what they hold, e.g. `largest_site_id`,
  `top_patient_id`, `first_subject_id`, `exposure_ratio`; name logical
  selections `in_<group>` or `is_<id>`, e.g. `in_site01`, `is_p001`.

### Terminology

- Use “visit deviation scores” (not “visit scores”) in code, tests,
  documentation, ADRs and issues.

## Architecture decision records (ADRs)

ADRs record significant decisions and why they were made. They are
developer facing, not user facing. They live in `adr/` and are excluded
from the package build.

### User control (hard rule)

- **Never create, edit, rename, delete or change the status of an ADR
  unless the user explicitly instructs you to do so for that specific
  ADR.**
- The user decides whether a decision gets an ADR. You may suggest in
  chat that a decision could be worth recording; do not act on the
  suggestion.
- Never cite an ADR number that does not exist in `adr/`.

### When an ADR is appropriate

Use this only to judge whether to suggest an ADR:

- architecture and component boundaries;
- the shape of the public interface;
- statistical or modelling methods;
- data handling, storage and retention;
- QC process, way of working and branching strategy.

Bug fixes, refactors and implementation details do not need an ADR.

### Location and naming

- One file per decision: `adr/NNNN-kebab-case-title.md`.
- `NNNN` is a four-digit sequential number; never reuse or renumber.
- The title part of a file name may change; the number never does.
- `0000` records the decision to use ADRs.

### Template

``` markdown
# NNNN. Title

Date: YYYY-MM-DD

## Status

Draft | Accepted

## Context

The problem, forces and constraints that call for a decision.

## Decision

What was decided, in active voice ("We will ...").

## Consequences

What becomes easier or harder: positive and negative effects and the
trade-offs accepted.

## References

Optional: external sources the decision relies on.
```

### Solution agnostic (hard rule)

ADRs describe concepts, behaviour and methods, never this repository’s
code.

- **Do not name** classes, functions, methods, arguments, files,
  objects, columns or any other identifier of this repository.
- **Do not include** code snippets.
- Describe what the system does instead, for example “the scoring layer
  accepts predictions from any model” or “site-level z-scores are
  corrected for overdispersion”.
- Formulas and named statistical methods are allowed.

An ADR must remain valid after renames and refactoring.

### Direction of references

- Issues, pull requests, code comments and tests may cite an ADR as
  `ADR-NNNN`. In code, use one short comment line, for example
  `# See ADR-0003.`
- User-facing documentation never cites ADRs: no roxygen documentation,
  vignettes or examples. The contributing section of the README may link
  to ADRs about the way of working.
- ADRs **never** refer to this repository’s code, issues, pull requests,
  branches or commits.

### Lifecycle

- **Draft:** may be edited, on the user’s instruction.
- **Accepted:** the decision is not changed. A change of the decision
  requires a new ADR, created on the user’s instruction, whose Context
  names the ADR it replaces. Edits that only clarify, or make ambiguous
  wording more specific without changing the decision, are allowed on
  the user’s instruction.

### Style

- One decision per ADR.
- Plain language, short sentences; aim for one page.
