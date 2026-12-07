# 0007. Empirical quantile scoring as a separate step

Date: 2026-12-04

## Status

Draft

## Context

The reference method scores sites by aggregating visit deviation scores
hierarchically and flagging sites above an empirical quantile of all site
scores. Reproducing and benchmarking the reference method requires this
scoring. It has its own settings, a calibration step and its own meaning of
a site flag, and it is not needed for every analysis.

## Decision

We will offer empirical quantile scoring as a separate, optional scoring
method, selected when scoring observed data and predictions.

**Method**

- Visit deviation scores are aggregated per participant with a choice of
  mean, median, sum or maximum, and per site with a choice of mean, trimmed
  mean or median. By default, the site aggregation follows the reference
  method's site-size guideline, applied to the most common site-size class
  of the study, so all sites use the same aggregation.
- Optionally, the visit score is the mean of the largest attribute
  contributions instead of their sum, so a single strongly deviating
  attribute is not diluted by many others. This requires equal weighting
  of attributes.
- The threshold is an empirical quantile of all site scores. The quantile
  is set by the user, or tuned by cross-validation against known site
  labels, maximizing F1, precision or recall.
- Sites above the threshold are flagged. The threshold is in deviation
  score units, so it can be applied to new data scored with the same model
  and recalibrated on rolling windows.

**Result**

- The method shares the computation of standardized residuals and scoring
  parameters with the other scoring methods, and works from observed data
  and predictions of any model.
- It returns its own result type with participant and site scores, the
  threshold and the flags, sharing a parent type with the other scoring
  methods.
- Its plot shows the sorted site scores, highlights flagged sites and draws
  the threshold as a line.
- Its inspection traces a site to participants, visits and attributes, and
  ranks attributes by their contribution relative to the study mean. The
  method has no per-attribute z-scores or flags.

## Consequences

- The reference method can be reproduced and benchmarked with the same
  models and residuals as any other scoring method.
- Calibration runs only when the method is selected.
- Different aggregation settings can be compared by scoring the same
  predictions again, without refitting a model.
- With the mean of the largest contributions, inspection shares describe
  all attributes, not only those that entered the visit score.
- Small sites have a wider spread of aggregated scores, so a single
  quantile threshold flags them more often than large sites.

## References

- Yin S, Wu Z, Lin J. Assumption-agnostic deep learning framework for
  holistic clinical trial monitoring. Therapeutic Innovation & Regulatory
  Science. 2026;60(3):782-797.
  <https://doi.org/10.1007/s43441-026-00915-1>
