# 0007. Empirical quantile scoring as a separate step

Date: 2026-12-04

## Status

Draft

## Context

The reference method aggregates visit deviation scores to participants and
sites with a choice of aggregation functions, and flags sites above an
empirical quantile of all site scores. The threshold can be tuned by
cross-validation when true site labels are known.

Funnel z-scores are now the primary scoring. Computing both scorings on
every run made the scorer's interface large, ran a calibration nobody used,
and gave the site flags two possible meanings depending on a setting. The
empirical quantile scoring is still needed to reproduce and benchmark the
reference method.

## Decision

We will compute empirical quantile scoring only on request, as a separate
step after the primary scoring.

- The primary scoring produces funnel flags only and has no settings for
  the empirical quantile scoring.
- The reference method's visit scoring by the mean of the largest attribute
  contributions is offered only in the separate step, since it belongs to
  the reference method and conflicts with funnel scores and inspection.
- The separate step works from the standardized residuals stored in the
  primary result, so it needs neither the data nor the predictions, and does
  not rerun a model.
- It returns its own result type with participant and site scores, the
  threshold and its own flags, and its own plot: site scores sorted, flagged
  sites highlighted and the threshold as a line.
- Its result is not a primary result; funnel views do not apply to it. It
  has its own inspection from site to participants, visits and attributes,
  which ranks attributes by their contribution relative to the study mean.
  The empirical quantile scoring has no per-attribute z-scores or flags.
- To support inspection, its result keeps the standardized residuals and
  scoring parameters of the primary result.

## Consequences

- The primary scorer has a smaller interface and site flags have one
  meaning.
- No calibration runs unless it is asked for.
- Reproducing the reference method takes one extra step.
- Users of the earlier combined interface face a breaking change.
- The two scorings can be compared side by side, since both start from the
  same stored residuals.
- An empirical quantile result also contains the residuals, so saving both
  results stores them twice.

## References

- Yin S, Wu Z, Lin J. Assumption-agnostic deep learning framework for
  holistic clinical trial monitoring. Therapeutic Innovation & Regulatory
  Science. 2026;60(3):782-797.
  <https://doi.org/10.1007/s43441-026-00915-1>
