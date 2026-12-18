# 0013. Scoring skewed attributes on the log scale

Date: 2026-12-09

## Status

Accepted

## Context

Positive and skewed attributes, such as most laboratory values, are
modelled on the log scale (ADR-0011). Scoring their residuals on the
original scale judges the model by a different measure than it was trained
on. On the original scale, residuals grow with the level of the attribute:
a participant at twice the expected value deviates ten times more at a
level of 100 than at a level of 10. High values then dominate deviation
scores and funnels, and the long right tail inflates their overdispersion.

For example, two participants are each observed at twice their expected
value:

| | observed | predicted | residual, original scale | residual, log scale |
|---|---|---|---|---|
| participant 1 | 20 | 10 | 10 | log 2 = 0.69 |
| participant 2 | 200 | 100 | 100 | log 2 = 0.69 |

On the original scale, the second residual is ten times larger and its
squared contribution a hundred times larger, although both participants
deviate by the same factor.

## Decision

We will score positive skewed attributes on the log scale.

- Observations and predictions of attributes declared positive and skewed
  are transformed with $\log(x + o)$ before residuals are computed, so a
  residual is a log ratio of observation and prediction.
- When a fitted model is scored, its data types and offsets are used by
  default, so the model is scored on the scale it was trained on. Users may
  override them.
- When predictions from any other model are scored, data types are
  optional. The offset is half the smallest positive observed value unless
  the user supplies one.
- Predictions below zero are set to zero, with a warning. Negative
  observations of a positive skewed attribute are rejected.
- Standardization and all further scoring steps are unchanged.

## Consequences

- A relative deviation counts the same at every level of an attribute.
- The attribute-level funnel metric of a skewed attribute is still the
  mean standardized signed residual, but of the log-transformed
  observations and predictions, so it measures relative rather than
  absolute deviation.
- Without declared data types, scores are unchanged.
- Predictions from other models are scored on the log scale only when the
  user declares the data types.
- The offset bounds the influence of values close to zero.
- Setting negative predictions to zero keeps scoring possible, but hides a
  poorly fitting model except for the warning.

## References

- Yin S, Wu Z, Lin J. Assumption-agnostic deep learning framework for
  holistic clinical trial monitoring. Therapeutic Innovation & Regulatory
  Science. 2026;60(3):782-797.
  <https://doi.org/10.1007/s43441-026-00915-1>
