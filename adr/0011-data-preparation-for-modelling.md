# 0011. Data preparation for modelling

Date: 2026-12-08

## Status

Accepted

## Context

Users provide data as collected (ADR-0009): one row per participant and
visit that took place, a date or study day, attributes with their data
type, and missing values left missing. Models need ordered sequences of
comparable numbers without gaps in the values. The preparation in between
is mechanical, but it must be identical when a model is fitted and when it
is applied to new data, or predictions and scores become inconsistent.

Visits can be missed, added or delayed, so the position of a visit in a
sequence does not tell how much time has passed. Positive and skewed
attributes, such as most laboratory values, have long right tails that
dominate squared errors on their original scale.

## Decision

We will prepare data for modelling with parameters learned once from the
training data, stored with the model and reapplied unchanged to new data.

**Ordering and sequences**

- Visits of each participant are ordered by date or study day. Two visits
  of a participant at the same time are rejected.
- A participant's sequence holds only the visits that took place and is
  padded at the end to a common length. A sequence model does not accept
  new data with more visits per participant than seen in training.

**Values**

- Positive and skewed attributes are transformed with $\log(x + o)$. The
  offset $o$ is half the smallest positive training value, so zeros remain
  finite.
- Every attribute is standardized with the mean and standard deviation of
  its observed training values, after transformation.
- Missing values are filled with the training mean, which is 0 after
  standardization. Which values were observed is recorded per attribute and
  visit.

**Time**

- Two time inputs are derived per visit: days since the participant's first
  visit and days since the previous visit. Both are divided by the longest
  follow-up, in days, in the training data.
- Dates and study days are both counted in days.

**Predictions**

- Predictions are returned on the data scale by reversing the
  standardization and, for positive skewed attributes, the transformation:
  $e^{z} - o$.

**Checks**

- Input that breaks the data requirements is rejected with the offending
  participants and visits named: duplicated visits, participants at more
  than one site, missing or tied dates, negative values of positive skewed
  attributes, visits without any observed value, and data types without a
  defined preparation.

## Consequences

- Fitting and applying a model use the same preparation, so predictions on
  new data are on the same scale as on the training data.
- Users do not transform, standardize or impute values themselves.
- Skipped, delayed and unscheduled visits keep their true spacing in time.
- Reversing the log transformation returns the median of the prediction on
  the data scale, not its mean.
- Parameters learned from a small or unusual training set carry over to all
  new data. New data with longer follow-up than the training data gets time
  inputs above one.
- A filled-in value is indistinguishable from an observed average value
  unless the record of observed values is used as well.

## References

- Yin S, Wu Z, Lin J. Assumption-agnostic deep learning framework for
  holistic clinical trial monitoring. Therapeutic Innovation & Regulatory
  Science. 2026;60(3):782-797.
  <https://doi.org/10.1007/s43441-026-00915-1>
