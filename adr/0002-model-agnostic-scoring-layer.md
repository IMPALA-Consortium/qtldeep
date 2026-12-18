# 0002. Model-agnostic scoring layer

Date: 2026-12-04

## Status

Accepted

## Context

The reference method learns normal trial behaviour with a deep autoencoder,
turns reconstruction errors into visit deviation scores and aggregates them
from visit to participant to site. In that method, scoring and the model are
one pipeline.

Risk signals should not depend on one model class. Simpler models, such as
regression on covariates or principal component reconstruction, can be
easier to explain and to validate, and detect some anomalies better. A fair
comparison between models needs the same scoring, flags and drill-down for
all of them.

## Decision

We will separate scoring from modelling.

- The scoring layer takes observed values and predicted values from any
  model, matched by site, participant and visit.
- Predictions are on the scale of the observations. Residuals are
  observed minus predicted values, standardized per attribute.
- The deep autoencoder is one producer of predictions among others.
- Fitting a model and scoring its predictions are separate steps with
  separate results. A fitted model can be scored on its training data or on
  new data, as often as needed; scoring returns scores only and never
  carries the model.
- The scoring layer supports several independent scoring methods, for
  example funnel z-scores and empirical quantile scoring. They share the
  computation of standardized residuals and visit deviation scores; one
  method is chosen per scoring.

## Consequences

- Any model can be scored, and models can be compared on identical risk
  signals.
- Scoring can be developed, tested and validated without the deep learning
  backend.
- The scoring layer could later become a separate package.
- Scoring with other settings or another method does not refit the model.
- Scoring methods can be added or compared on the same predictions without
  changing the model or the other methods.
- Views of expected values need the predictions passed explicitly, since
  scores do not carry the model.
- Prediction quality is the responsibility of the model. Models that see the
  value they predict, such as reconstruction models, react to an anomaly
  only where it breaks the relation to other attributes. Models that do not
  see it, such as regression on covariates, show level shifts directly.
  Users must understand this difference to interpret signals.

## References

- Yin S, Wu Z, Lin J. Assumption-agnostic deep learning framework for
  holistic clinical trial monitoring. Therapeutic Innovation & Regulatory
  Science. 2026;60(3):782-797.
  <https://doi.org/10.1007/s43441-026-00915-1>
