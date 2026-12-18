# 0006. S3 conventions

Date: 2026-12-04

## Status

Accepted

## Context

The package returns several kinds of results: scores, thresholds, flags,
visit-level deviation scores and inspections. Without shared conventions, each result
gets its own accessor and plotting functions, the interface grows, and
invalid objects fail late and with unclear errors.

## Decision

We will use S3 classes following Advanced R.

- Every class has a constructor, a validator and, where users create
  objects, a helper.
- Fitted models and scoring results are separate classes without
  inheritance between them. A generic scores a fitted model and returns a
  scoring result.
- Scoring results share one parent class with one subclass per scoring
  method. The scoring function returns the subclass of the selected
  method; shared behaviour, such as visit-level deviation scores, is
  defined on the
  parent, and printing, plotting and inspection on each subclass.
- Inspection results follow the same pattern: one parent class and one
  subclass per scoring method.
- The public interface uses generics: scoring, printing, plotting,
  inspection and prediction.
- Plotting has one entry point per class. An argument selects the plot
  type, and the result is always a ggplot object, or a patchwork of ggplot
  objects, so users can modify it.
- Dots are only used in S3 methods. Class names use underscores. Other
  functions have explicit arguments.
- Internal helpers carry no prefix and are marked internal in their
  documentation, as in gsm.

## Consequences

- Users learn a small interface; new result types and plot types plug into
  the existing generics.
- Validation fails early with clear messages.
- The class of a scoring result depends on the selected method; code that
  needs a specific method checks the subclass.
- ggplot output fits into reports and can be themed or extended.
- ggplot2 is a required dependency.

## References

- Wickham H. Advanced R, 2nd edition, chapter S3:
  <https://adv-r.hadley.nz/s3.html>
- Tidyverse design guide: <https://design.tidyverse.org>
- ggplot2: <https://ggplot2.tidyverse.org>
- patchwork: <https://patchwork.data-imaging.com>
- gsm: <https://github.com/Gilead-BioStats/gsm>
