# 0004. Hierarchical inspection of signals

Date: 2026-12-04

## Status

Accepted

## Context

A flagged site is only actionable when a reviewer can see what drives the
signal: which participants, which visits and which attributes. Raw
contributions are misleading, because an attribute the model fits poorly
in every site dominates all sites without being specific to any of them.

## Decision

We will provide a hierarchical inspection of every site and participant.

- A site inspection lists its participants, ranked by their funnel
  z-scores, and its attributes. A participant inspection lists their visits
  and attributes.
- The contribution of each attribute is expressed as a ratio to the study
  mean contribution of that attribute, and as a share of the summed ratios
  in percent. An attribute that the model fits poorly everywhere stays
  near a ratio of one.
- Each attribute is shown with its signed funnel z-score and flag, so the
  direction of a shift is visible.
- Inspection works from the stored standardized residuals and does not need
  the raw data or the predictions.
- All rows are kept in the result; only the printed display is limited to
  the top entries.

## Consequences

- Reviewers can trace a site signal down to participants, visits and
  attributes in one step.
- Normalizing to the study mean removes model-specific baseline differences
  between attributes, but hides attributes that deviate everywhere; those
  are a model or data issue, not a site issue.
- Inspection is fast and works without access to the original data.
- Storing residuals increases the size of the results (see the decision on
  result content).

## References

- Yin S, Wu Z, Lin J. Assumption-agnostic deep learning framework for
  holistic clinical trial monitoring. Therapeutic Innovation & Regulatory
  Science. 2026;60(3):782-797.
  <https://doi.org/10.1007/s43441-026-00915-1>
