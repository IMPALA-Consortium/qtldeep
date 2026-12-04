# 0003. Funnel z-scores for deviation scores and signed residuals

Date: 2026-12-04

## Status

Draft

## Context

Sites in a trial differ widely in size. The mean deviation of a small site
is noisy, so ranking sites by their mean or flagging them above one
empirical quantile mostly flags small sites. Thresholds calibrated on
training and validation data also depend on how the data is split.

A single deviation score per visit tells that something is unusual, but not
which attribute deviates or in which direction. Under-reporting and
over-reporting call for different actions.

## Decision

We will score sites and participants with funnel z-scores corrected for
overdispersion.

**Deviation score**

- Per visit, the deviation score is the weighted sum of squared
  standardized residuals. Each attribute has a direction (over, under or
  two-sided); residuals on the side that does not matter for that
  attribute are set to zero.
- Deviation scores are right-skewed and are transformed with
  $\log(1 + x)$ before aggregation.
- The transformed scores are averaged per site and per participant. The
  exposure of a unit is its number of visits; the number of participants
  can be used instead.

**Funnel z-score**

For a unit with mean $\bar x$ and exposure $n$, with study mean $\mu$ and
standard deviation $\sigma$:

$$z_0 = \frac{\bar x - \mu}{\sigma / \sqrt{n}}, \qquad
\phi = \frac{1}{K}\sum_{k=1}^{K} z_{0,k}^2, \qquad
z = \frac{z_0}{\sqrt{\phi}}$$

where $\phi$ is estimated across all $K$ units and absorbs overdispersion
between units.

- Units are flagged at fixed cut-offs of $\pm 2$ (warning) and $\pm 3$
  (alert), without calibration.
- The deviation funnel is two-sided. A high score means the model fits the
  unit worse than expected; a low score means it fits unusually well, which
  can indicate too little variability, copied or imputed values.

**Signed residuals per attribute**

- The same funnel is applied per attribute to the mean signed standardized
  residual of each site and participant.
- An attribute is flagged only on the side(s) given by its direction, so
  the sign separates under-reporting from over-reporting.

## Consequences

- Sites of different size are comparable on one scale, and small sites are
  not over-flagged.
- No training and validation split is needed to set thresholds.
- Signed attribute scores explain which attribute drives a site signal and
  in which direction.
- Flags are per site and per attribute, without multiplicity adjustment.
- $\phi$ is estimated from all units, including anomalous ones.
  Strong anomalies inflate $\phi$ slightly and shrink all z-scores.
- The normal approximation is weakest for very small units. Low flags on
  the deviation score need mid-size or large sites.

## References

- Zink RC, Dmitrienko A, Dmitrienko A. Rethinking the clinically based
  thresholds of TransCelerate BioPharma for risk-based monitoring.
  Therapeutic Innovation & Regulatory Science. 2018;52(5):560-571.
  <https://doi.org/10.1177/2168479017738981>
- Yin S, Wu Z, Lin J. Assumption-agnostic deep learning framework for
  holistic clinical trial monitoring. Therapeutic Innovation & Regulatory
  Science. 2026;60(3):782-797.
  <https://doi.org/10.1007/s43441-026-00915-1>
