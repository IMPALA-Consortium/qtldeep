# 0010. Missing values in scoring

Date: 2026-12-08

## Status

Accepted

## Context

Observations can be missing at visits that took place. The scoring layer
accepts predictions from any model (ADR-0002), so it cannot rely on what a
model knows about which values were missing. Scoring only complete visits
would discard a whole visit for one missing value.

Visit deviation scores sum the contributions of all attributes (ADR-0003).
A visit with fewer observed attributes would get a smaller score and look
more normal than it is.

## Decision

We will score the observed values and treat missing observations as
missing residuals.

- A missing observation gives a missing residual and a missing
  contribution. The scoring layer needs no information from the model
  about which values were missing.
- A missing prediction for an observed value is an error. A missing
  prediction for a missing observation is accepted.
- The visit deviation score is the sum of the contributions of the
  observed attributes. The contributions themselves are not changed; only
  their sum is rescaled to the full set of $p$ attributes. This rescaling
  of the deviation score is:

  $$s = \frac{p}{n_{obs}} \sum_{j \in obs} c_j$$

  so that deviation scores of visits with and without missing values are
  comparable.
- Correlation-weighted deviation scores use the covariance block of the
  observed attributes only, with the same rescaling of the deviation
  score.
- When only the largest attribute contributions are averaged (ADR-0007),
  they are picked among the observed attributes.
- A visit without any observed value is not scored. The scoring layer
  does not repeat the data checks of ADR-0009.
- Funnel exposure counts observed values (attribute funnels) or scored
  visits (deviation score funnels). Participants and sites without any
  scored visit are not listed.
- Visualizations show missing values as gaps; they are not filled in.

## Consequences

- Predictions of any model can be scored on incomplete data.
- With complete data, $n_{obs} = p$, so the rescaling of the deviation
  score has no effect and all scores are unchanged.
- The rescaling of the deviation score assumes that missing attributes
  would have deviated like the observed ones. Missingness that depends on
  the deviation itself is not corrected for.
- A deviation score based on few observed attributes is noisier but
  carries the same weight in participant and site means.
- The standard deviation used to standardize the residuals of each
  attribute is estimated from its observed values.

## References

- Yin S, Wu Z, Lin J. Assumption-agnostic deep learning framework for
  holistic clinical trial monitoring. Therapeutic Innovation & Regulatory
  Science. 2026;60(3):782-797.
  <https://doi.org/10.1007/s43441-026-00915-1>
