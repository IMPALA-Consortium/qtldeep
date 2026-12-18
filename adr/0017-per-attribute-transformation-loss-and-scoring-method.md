# 0017. Per-attribute transformation, loss and scoring method

Date: 2026-12-09

## Status

Accepted

## Context

Attributes differ in how they should be modelled and scored. Laboratory
values are skewed, event counts are discrete with many zeros, and
categorical attributes call for probabilities. One choice per data type
does not cover all cases. Event counts, for example, can be given per
visit or cumulatively, and each form has its own weakness. With an
expected count below one per visit, visits with one event and visits with
none deviate by similar amounts in opposite directions, so their squared
deviations hide the direction. Cumulative counts keep the direction but
let a reconstruction model learn each participant's own event rate, which
can hide under-reporting.

A transformation does not determine a single training loss or a single way
of scoring. Count data, for example, can be scored on a variance-stabilizing
scale or by residuals scaled with the expected count, and a model may
predict its own spread. The framework must leave these choices open and
allow new ones without changing its structure.

## Decision

We will describe the handling of every attribute by three independent
settings:

- **Transformation:** how values are transformed before modelling and
  scoring, and transformed back for predictions.
- **Loss:** the training loss of the model for the attribute.
- **Scoring method:** how observations and predictions are turned into a
  standardized signed residual.

Each setting has a default derived from the attribute's data type, as in
ADR-0013, ADR-0014 and ADR-0016. Users may override any setting for any
attribute. Combinations that cannot work together are rejected.

The model-agnostic scorer (ADR-0002) takes the transformation and the
scoring method per attribute. A scoring method may need further quantities
from the model besides the prediction, for example a predicted variance;
models that provide them can use it.

A fitted model records its transformation and its scoring method per
attribute; the scoring method may be chosen when the model is fitted.
Scoring a fitted model reuses both unless the user overrides them, so the
scorer does not have to guess settings from the model.

Event counts may be given per visit or cumulatively per participant
(ADR-0009).

Which transformations, losses and scoring methods are offered is decided
separately and may grow over time.

## Consequences

- New transformations, losses and scoring methods fit into the framework
  without changing the interface.
- Defaults keep the simple case simple; users who know their data can
  adjust each attribute.
- Models and scoring stay separable: any model can be scored with any
  compatible scoring method.
- More combinations must be validated and tested; incompatible
  combinations need clear errors.
- Settings chosen per attribute must be documented by the user, like other
  data preparation choices.
- Results depend on the chosen settings; comparisons between models or
  trials need the same settings.
- Visit deviation scores, funnels and inspection only use the standardized
  signed residuals. They work the same way for every combination of
  settings and need no change when new settings are added.
