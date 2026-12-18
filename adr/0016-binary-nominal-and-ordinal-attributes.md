# 0016. Binary, nominal and ordinal attributes

Date: 2026-12-09

## Status

Accepted

## Context

Trial data contain categorical attributes next to numbers: states at a
visit such as dose reduced, unordered categories such as visit status, and
ordered grades such as severity (ADR-0009). Squared errors on arbitrary
codes treat categories as distances, and a categorical attribute encoded as
several indicator columns would weigh several times in a visit deviation
score. Models and scoring need a convention that respects the categories,
keeps the direction of a deviation visible per category and weighs each
attribute once.

## Decision

We will derive the kind of a categorical attribute from its stored data
type and model and score each kind as follows.

**Kinds**

- Two levels: binary, coded 0 and 1; the second level, or true, is 1.
- More than two unordered levels: nominal, one indicator per level. The
  number of levels is limited, by default to seven; the limit can be
  raised.
- Ordered levels: ordinal, coded by rank 1 to k and treated as continuous.
- Levels are fixed when a model is fitted; new data with other levels are
  rejected.

**Models**

- Missing binary and nominal values are filled with the training share of
  each level; which values were observed is recorded per attribute.
- Binary attributes are reconstructed as a probability, trained with the
  binary cross-entropy.
- Nominal attributes are reconstructed as a probability per level that sums
  to one, trained with the cross-entropy over the levels. They count as one
  attribute in the averaging of the loss.
- Predictions are probabilities; for nominal attributes also the most
  likely level.

**Scoring**

- A binary residual is the observed value minus the predicted probability.
- A nominal attribute has a signed residual per level: the indicator of the
  observed level minus its predicted probability. Per-level residuals show
  which level is over- or under-reported in site and participant funnels.
- Residuals are standardized by the standard deviation of the observed
  indicator.
- The contribution of a nominal attribute to the visit deviation score is
  half the sum of its squared level residuals, a half Brier score:

  $$c = \frac{1}{2} \sum_{k} \left(\mathbb{1}[y = k] - p_k\right)^2$$

  A nominal attribute with two levels scores exactly like a binary one.
- A nominal attribute counts once when visit deviation scores are rescaled
  to all attributes and when the largest contributions are selected.
- Nominal attributes are scored on both sides; their per-level residuals
  are linearly dependent, so correlation weighting covers the other
  attributes and the nominal contributions are added to it.

## Consequences

- Users state categories through the data type; they do not encode them.
- Categorical attributes weigh once, like numeric attributes, whatever
  their number of levels.
- The score is a proper scoring rule: it rewards calibrated probabilities,
  not only a correct most likely level.
- Direction per level is visible in funnels, but cannot be restricted to
  one side in the visit deviation score.
- Ordinal attributes assume equal spacing between levels.
- Attributes with many levels must be grouped by the user to stay within
  the limit; rare levels are estimated from few values.
