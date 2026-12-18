# 0012. Missing values and time in modelling

Date: 2026-12-08

## Status

Accepted

## Context

Data are prepared for modelling as recorded in ADR-0011: missing values are
filled with the training mean, and the position of a visit in a sequence
does not tell how much time has passed. A model that sees only the filled
values cannot tell a missing value from an observed average value, and a
model trained to reproduce filled values learns them as if they were
observed.

## Decision

We will give the models the information about missing values and time, and
train them on observed values only.

- For every visit, the models receive the values, an indicator per
  attribute of whether the value was observed, and the time inputs.
  Sequence models receive the days since the first and since the previous
  visit; models of single visits receive the days since the first visit.
- The models reconstruct the attribute values only.
- The reconstruction error is computed on observed values only. It is
  averaged over the observed values of each attribute and then over the
  attributes. Padding never contributes.
- The models predict every visit that took place, including the values
  that were missing.
- Observed values are not hidden on purpose during training.

## Consequences

- The model can tell a missing value from an average value.
- Skipped, delayed and unscheduled visits inform the reconstruction through
  their time inputs.
- An attribute that is often missing keeps its weight in training, but is
  learned from fewer values.
- The model may learn patterns of missingness as part of normal behaviour.
- A prediction for a missing value has no residual and is not scored.
- The model input is about twice as wide as the number of attributes.
- Overfitting is not addressed by hiding values and needs other measures.

## References

- Yin S, Wu Z, Lin J. Assumption-agnostic deep learning framework for
  holistic clinical trial monitoring. Therapeutic Innovation & Regulatory
  Science. 2026;60(3):782-797.
  <https://doi.org/10.1007/s43441-026-00915-1>
