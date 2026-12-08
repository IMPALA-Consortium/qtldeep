# 0009. User data preparation steps

Date: 2026-12-08

## Status

Draft

## Context

Clinical trial data are rarely complete or regular. Participants miss
scheduled visits, drop out early, attend unscheduled visits and have single
measurements missing at visits that took place. Some measurements are taken
more than once per visit.

Because visits can be missed or added, the position of a visit in a
participant's data must not be assumed to stand for a protocol visit.

Some preparation steps need clinical knowledge that only the user has, for
example whether an absent adverse event record means no event or no data.
Other steps are mechanical and easy to get subtly wrong. A clear split of
responsibilities keeps the input simple and the results reproducible.

Event counts per visit do not suit deviation scores. With an expected count
of 0.5 per visit, visits with one event and visits with none deviate by the
same amount in opposite directions; their squared deviations are equal, so
sites that over-report, report as expected or under-report can receive the
same score. Cumulative counts per participant keep the direction and also
show whether events accumulate steadily or at once.

This record covers the data used to fit and apply models.

## Decision

We will require users to provide the data for modelling as follows; all
further preparation for modelling is done by the system.

**The user provides**

- One table with exactly one row per participant and visit that took place
  and one column per attribute. Visits that did not take place have no row;
  gaps stay implicit.
- Identifiers for site, participant and visit. Each participant belongs to
  one site. The visit identifier is unique within a participant and only
  identifies the row; it does not have to encode order.
- The visit date or study day, which defines the order of visits and their
  spacing.
- Attributes as collected, together with the data type of each attribute:
  - continuous;
  - positive and skewed, for example most laboratory values;
  - binary, a state at a visit, for example dose reduced;
  - ordinal, ordered categories, for example a severity grade, with their
    levels in order;
  - nominal, unordered categories, for example visit status, with their
    levels.

  The user neither removes outliers nor transforms, encodes or
  standardizes values.
- One value per attribute and visit. Combining repeated measurements within
  a visit (for example mean, last or worst) is a clinical decision made by
  the user.
- Events, for example adverse events, as cumulative counts per participant
  up to and including each visit, derived by the user from the source
  records. They are continuous attributes. Before the first event the
  count is zero, and a visit without a new event keeps the previous count;
  neither is a missing value.
- Values missing within a visit that took place are left missing, not
  imputed.
- Every row has at least one observed value among the attributes used in
  the model. A visit without any such value carries no information for
  the model and is left out by the user.
- Unscheduled visits may be included or excluded; this is the user's
  choice.

## Consequences

- Users pass data as it is collected; they do not create empty rows for
  missed visits or compute time offsets.
- The input must contain a date or study day per visit; a visit number
  alone is not enough.
- Users state facts about their attributes (the data type) instead of
  making statistical choices such as transformations or outlier removal.
- An attribute declared with the wrong data type is handled
  inappropriately; the declared types must be reviewed together with the
  attribute selection.
- Clinical choices (aggregation of repeated measurements, derivation of
  cumulative event counts, exclusion of unscheduled visits) remain with the
  user and must be documented by the user.
- Events are recorded as cumulative counts, so the timing of events becomes
  part of the pattern the model learns.
- Visits without any observed value among the selected attributes are
  rejected by the model; selecting fewer attributes can make more visits
  ineligible.

## References

- Yin S, Wu Z, Lin J. Assumption-agnostic deep learning framework for
  holistic clinical trial monitoring. Therapeutic Innovation & Regulatory
  Science. 2026;60(3):782-797.
  <https://doi.org/10.1007/s43441-026-00915-1>
